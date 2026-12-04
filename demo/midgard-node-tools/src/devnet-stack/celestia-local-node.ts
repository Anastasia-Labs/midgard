import { execFileSync, spawn } from "node:child_process";
import {
  accessSync,
  closeSync,
  constants as fsConstants,
  cpSync,
  existsSync,
  mkdirSync,
  openSync,
  readFileSync,
  rmSync,
  statSync,
  writeFileSync,
} from "node:fs";
import { delimiter, join, resolve } from "node:path";
import { setTimeout as delay } from "node:timers/promises";

import { HttpCelestiaRpcAdapter } from "@al-ft/midgard-da";

import {
  writeDurableFile,
  writeDurableJson,
  writeOnceFile,
} from "./durable.js";

export type LocalNodeCelestiaState = {
  readonly mode: "local-node";
  readonly home: string;
  readonly chainId: string;
  readonly url: string;
  readonly authFile: string;
  readonly ports: {
    readonly bridge: number;
    readonly rpc: number;
    readonly grpc: number;
  };
  readonly pids: { readonly validator: number; readonly bridge: number };
  readonly validatorUrl: string;
  readonly startHash: string;
  readonly publisher: string;
};

export const MARKER_ENV = "MIDGARD_CELESTIA_DEVNET_MARKER";
export const STATE_FILE = "celestia.json";
export const TOKEN_FILE = "bridge-token";
export const HEAD_TIMEOUT_MS = 2_000;

const INIT_MARKER = ".midgard-initialized";
const BLOCK1_TIMEOUT_MS = 1_000;
const EXEC_TIMEOUT_MS = 30_000;
const POLL_MS = 100;
const SIGKILL_WAIT_MS = 2_000;

class FatalStartupError extends Error {}

export const minimalEnv = (
  extra: Record<string, string | undefined>,
): NodeJS.ProcessEnv => ({
  ...(process.env.PATH !== undefined ? { PATH: process.env.PATH } : {}),
  ...(process.env.HOME !== undefined ? { HOME: process.env.HOME } : {}),
  ...(process.env.TMPDIR !== undefined ? { TMPDIR: process.env.TMPDIR } : {}),
  ...extra,
});

const isExecutableFile = (filePath: string): boolean => {
  try {
    return (
      statSync(filePath).isFile() &&
      (accessSync(filePath, fsConstants.X_OK), true)
    );
  } catch {
    return false;
  }
};

export const resolveCelestiaBinary = (
  name: string,
  binDir?: string,
): string => {
  const configuredDir = binDir?.trim() || process.env.CELESTIA_BIN?.trim();
  if (configuredDir) {
    const dir = resolve(configuredDir);
    if (isExecutableFile(join(dir, name))) return join(dir, name);
    throw new Error(
      `Missing executable "${name}" in ${dir} (from --bin-dir / --celestia-bin-dir / CELESTIA_BIN). Install celestia-appd + celestia there, or use mock mode.`,
    );
  }
  for (const dir of (process.env.PATH ?? "").split(delimiter)) {
    if (dir && isExecutableFile(join(dir, name))) return join(dir, name);
  }
  throw new Error(
    `Missing executable "${name}" on PATH (and --bin-dir / --celestia-bin-dir / CELESTIA_BIN not set). Install celestia-appd + celestia, pass a bin dir, or use mock mode.`,
  );
};

export const isOwned = (pid: number, home: string, role: string): boolean => {
  try {
    const environ = readFileSync(`/proc/${pid}/environ`, "utf8");
    return `\0${environ}\0`.includes(`\0${MARKER_ENV}=${home}#${role}\0`);
  } catch {
    return false;
  }
};

const signalGroup = (pid: number, signal: NodeJS.Signals): void => {
  try {
    process.kill(-pid, signal);
  } catch {
    try {
      process.kill(pid, signal);
    } catch {
      // Already exited.
    }
  }
};

const waitGone = async (
  pid: number,
  home: string,
  role: string,
  timeoutMs: number,
): Promise<boolean> => {
  const deadline = performance.now() + timeoutMs;
  while (performance.now() < deadline) {
    await delay(Math.min(50, Math.max(1, deadline - performance.now())));
    if (!isOwned(pid, home, role)) return true;
  }
  return !isOwned(pid, home, role);
};

export const stopOwned = async (
  home: string,
  entries: readonly (readonly [role: string, pid: number])[],
  stopGraceMs: number,
  alreadyVerified = false,
): Promise<boolean> => {
  let stopped = false;
  for (const [role, pid] of entries) {
    if (!alreadyVerified && !isOwned(pid, home, role)) continue;
    stopped = true;
    signalGroup(pid, "SIGTERM");
    if (!(await waitGone(pid, home, role, stopGraceMs))) {
      signalGroup(pid, "SIGKILL");
      await waitGone(pid, home, role, SIGKILL_WAIT_MS);
    }
  }
  return stopped;
};

export const spawnDetached = (
  command: string,
  args: readonly string[],
  logFile: string,
  env: NodeJS.ProcessEnv,
) => {
  const fd = openSync(logFile, "a", 0o600);
  let child;
  try {
    child = spawn(command, args, {
      detached: true,
      stdio: ["ignore", fd, fd],
      env,
    });
  } finally {
    closeSync(fd);
  }
  child.on("error", () => {});
  child.unref();
  if (child.pid === undefined) throw new Error(`Failed to spawn ${command}`);
  return {
    pid: child.pid,
    alive: () => child.exitCode === null && child.signalCode === null,
  };
};

const waitUntilReady = async <T>(
  what: string,
  probe: (remainingMs: number) => Promise<T | undefined>,
  isAlive: () => boolean,
  timeoutMs: number,
): Promise<T> => {
  const deadline = performance.now() + timeoutMs;
  while (isAlive()) {
    const remaining = deadline - performance.now();
    if (remaining <= 0) break;
    try {
      const value = await probe(Math.max(1, Math.ceil(remaining)));
      if (value !== undefined) return value;
    } catch (error) {
      if (error instanceof FatalStartupError) throw error;
    }
    const sleepMs = Math.min(POLL_MS, deadline - performance.now());
    if (sleepMs <= 0 || !isAlive()) break;
    await delay(sleepMs);
  }
  throw new Error(
    isAlive()
      ? `${what} (timed out after ${timeoutMs} ms)`
      : `${what} (process exited before becoming ready)`,
  );
};

export const waitForHead = (
  what: string,
  url: string,
  authToken: string,
  isAlive: () => boolean,
  timeoutMs: number,
): Promise<true> => {
  const rpc = new HttpCelestiaRpcAdapter({
    url,
    authToken,
    timeoutMs: HEAD_TIMEOUT_MS,
  });
  return waitUntilReady(
    what,
    async (remainingMs) => {
      const signal =
        remainingMs < HEAD_TIMEOUT_MS
          ? AbortSignal.timeout(remainingMs)
          : undefined;
      return (await rpc.getNetworkHeadHeight(signal)) > 0n ? true : undefined;
    },
    isAlive,
    timeoutMs,
  );
};

const patchToml = (
  filePath: string,
  pattern: RegExp,
  buildReplacement: (indent: string) => string,
  required: boolean,
): void => {
  const before = readFileSync(filePath, "utf8");
  let matched = false;
  const after = before.replace(pattern, (_m, indent: string) => {
    matched = true;
    return buildReplacement(indent);
  });
  if (required && !matched) {
    throw new Error(`Expected matching config key in ${filePath}`);
  }
  if (after !== before) writeFileSync(filePath, after, { mode: 0o600 });
};

const fetchBlock1Hash = async (
  validatorUrl: string,
  chainId: string,
  timeoutMs: number,
): Promise<string | undefined> => {
  const response = await fetch(`${validatorUrl}/block?height=1`, {
    signal: AbortSignal.timeout(timeoutMs),
  });
  if (!response.ok) {
    await response.body?.cancel().catch(() => {});
    return undefined;
  }
  const body = (await response.json()) as {
    result?: {
      block?: { header?: { chain_id?: unknown } };
      block_id?: { hash?: unknown };
    };
  };
  const headerChain = body.result?.block?.header?.chain_id;
  if (
    typeof headerChain === "string" &&
    headerChain &&
    headerChain !== chainId
  ) {
    throw new FatalStartupError(
      `Celestia validator at ${validatorUrl} is serving chain_id "${headerChain}", expected "${chainId}"`,
    );
  }
  const hash = body.result?.block_id?.hash;
  return headerChain === chainId && typeof hash === "string" && hash
    ? hash
    : undefined;
};

/** Starts a local `celestia-appd` validator + `celestia bridge` pair pinned to 127.0.0.1. */
export const startLocalNode = async (
  home: string,
  chainId: string,
  ports: {
    readonly bridge: number;
    readonly rpc: number;
    readonly grpc: number;
  },
  appdBin: string,
  celestiaBin: string,
  readyTimeoutMs: number,
  stopGraceMs: number,
): Promise<LocalNodeCelestiaState> => {
  const appHome = join(home, "app");
  const bridgeHome = join(home, "bridge");
  const baseEnv = minimalEnv({ GOMAXPROCS: process.env.GOMAXPROCS ?? "2" });
  const run = (cmd: string, args: readonly string[], env = baseEnv) =>
    execFileSync(cmd, args, {
      encoding: "utf8",
      stdio: "pipe",
      timeout: EXEC_TIMEOUT_MS,
      env,
    }).trim();
  const app = (...args: string[]) => run(appdBin, ["--home", appHome, ...args]);

  const appMarker = join(appHome, INIT_MARKER);
  let publisher: string;
  if (existsSync(appMarker)) {
    const meta = JSON.parse(readFileSync(appMarker, "utf8")) as {
      chainId: string;
      publisher: string;
    };
    if (meta.chainId !== chainId) {
      throw new Error(
        `${home} is initialized for Celestia chainId "${meta.chainId}", not "${chainId}"; stop and reset it (or choose another home)`,
      );
    }
    publisher = meta.publisher;
  } else {
    rmSync(appHome, { recursive: true, force: true });
    app("init", "validator", "--chain-id", chainId);
    patchToml(
      join(appHome, "config/config.toml"),
      /^([ \t]*)priv_validator_grpc_laddr\s*=\s*.*$/mu,
      (indent) => `${indent}priv_validator_grpc_laddr = "127.0.0.1:0"`,
      false,
    );
    app("keys", "add", "validator", "--keyring-backend", "test");
    publisher = app(
      "keys",
      "show",
      "validator",
      "--keyring-backend",
      "test",
      "-a",
    );
    app("genesis", "add-genesis-account", publisher, "1000000000000000utia");
    app(
      "genesis",
      "gentx",
      "validator",
      "5000000000utia",
      "--chain-id",
      chainId,
      "--keyring-backend",
      "test",
      "--fees",
      "500utia",
    );
    app("genesis", "collect-gentxs");
    writeDurableJson(appMarker, { chainId, publisher }, 0o600);
  }

  const started: [string, number][] = [];
  try {
    const validator = spawnDetached(
      appdBin,
      [
        "--home",
        appHome,
        "start",
        "--force-no-bbr",
        "--rpc.laddr",
        `tcp://127.0.0.1:${ports.rpc}`,
        "--p2p.laddr",
        "tcp://127.0.0.1:0",
        "--rpc.grpc_laddr",
        "tcp://127.0.0.1:0",
        "--rpc.pprof_laddr",
        "tcp://127.0.0.1:0",
        "--grpc.enable",
        "--grpc.address",
        `127.0.0.1:${ports.grpc}`,
        "--delayed-precommit-timeout",
        "1s",
      ],
      join(home, "app.log"),
      { ...baseEnv, [MARKER_ENV]: `${home}#validator` },
    );
    started.push(["validator", validator.pid]);

    const validatorUrl = `http://127.0.0.1:${ports.rpc}`;
    const startHash = await waitUntilReady(
      `Celestia validator did not produce block 1 on ${validatorUrl}`,
      (remainingMs) =>
        fetchBlock1Hash(
          validatorUrl,
          chainId,
          Math.min(BLOCK1_TIMEOUT_MS, remainingMs),
        ),
      validator.alive,
      readyTimeoutMs,
    );
    writeOnceFile(join(home, "start-hash"), `${startHash}\n`, 0o600);

    const bridgeEnv: NodeJS.ProcessEnv = {
      ...baseEnv,
      CELESTIA_CUSTOM: `${chainId}:${startHash}`,
      [MARKER_ENV]: `${home}#bridge`,
    };
    const bridgeFlags = [
      "--node.store",
      bridgeHome,
      "--core.ip",
      "127.0.0.1",
      "--core.port",
      String(ports.grpc),
      "--keyring.keyname",
      "validator",
    ];
    const bridgeMarker = join(bridgeHome, INIT_MARKER);
    if (!existsSync(bridgeMarker)) {
      rmSync(bridgeHome, { recursive: true, force: true });
      mkdirSync(join(bridgeHome, "keys"), { recursive: true, mode: 0o700 });
      cpSync(
        join(appHome, "keyring-test"),
        join(bridgeHome, "keys", "keyring-test"),
        { recursive: true },
      );
      run(celestiaBin, ["bridge", "init", ...bridgeFlags], bridgeEnv);
      patchToml(
        join(bridgeHome, "config.toml"),
        /^([ \t]*)ListenAddresses\s*=\s*\[[\s\S]*?\]/mu,
        (indent) => `${indent}ListenAddresses = ["/ip4/127.0.0.1/tcp/0"]`,
        true,
      );
      writeDurableFile(bridgeMarker, "ok\n", 0o600);
    }

    const bridge = spawnDetached(
      celestiaBin,
      [
        "bridge",
        "start",
        ...bridgeFlags,
        "--rpc.addr",
        "127.0.0.1",
        "--rpc.port",
        String(ports.bridge),
      ],
      join(home, "bridge.log"),
      bridgeEnv,
    );
    started.push(["bridge", bridge.pid]);

    const authToken = run(
      celestiaBin,
      ["bridge", "auth", "write", "--node.store", bridgeHome],
      bridgeEnv,
    )
      .split(/\r?\n/u)
      .at(-1)
      ?.trim();
    if (!authToken) {
      throw new Error("Celestia bridge did not issue an auth token");
    }
    const authFile = join(home, TOKEN_FILE);
    writeDurableFile(authFile, `${authToken}\n`, 0o600);

    const url = `http://127.0.0.1:${ports.bridge}`;
    await waitForHead(
      `Celestia bridge did not serve an authenticated header.NetworkHead at ${url}`,
      url,
      authToken,
      () => validator.alive() && bridge.alive(),
      readyTimeoutMs,
    );

    const state: LocalNodeCelestiaState = {
      mode: "local-node",
      home,
      chainId,
      url,
      authFile,
      ports,
      pids: { validator: validator.pid, bridge: bridge.pid },
      validatorUrl,
      startHash,
      publisher,
    };
    writeDurableJson(join(home, STATE_FILE), state, 0o600);
    return state;
  } catch (error) {
    await stopOwned(home, [...started].reverse(), stopGraceMs);
    throw error;
  }
};
