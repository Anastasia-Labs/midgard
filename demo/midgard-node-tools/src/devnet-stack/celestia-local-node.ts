import { cpSync, existsSync, mkdirSync, readFileSync, rmSync } from "node:fs";
import { join } from "node:path";

import {
  CELESTIA_MARKER_ENV,
  CELESTIA_STATE_FILE,
  CELESTIA_TOKEN_FILE,
  celestiaMarkerFor,
  type CelestiaProcessRunner,
  defaultResolveCelestiaBinary,
  type LocalNodeCelestiaState,
  stopOwnedCelestiaProcesses,
  waitForCelestiaHead,
  waitUntilReady,
} from "./celestia-runner.js";
import { writeDurableFile, writeDurableJson } from "./durable.js";

const EXEC_TIMEOUT_MS = 30_000;
const BLOCK1_PROBE_TIMEOUT_MS = 1_000;
const INIT_SENTINEL = ".midgard-initialized";

const patchToml = (
  filePath: string,
  pattern: RegExp,
  buildReplacement: (indent: string) => string,
  required: boolean,
): void => {
  const before = readFileSync(filePath, "utf8");
  let matched = false;
  const after = before.replace(pattern, (_match, indent: string) => {
    matched = true;
    return buildReplacement(indent);
  });
  if (required && !matched) {
    throw new Error(`Expected matching config key in ${filePath}`);
  }
  if (after !== before) {
    writeDurableFile(filePath, after, 0o600);
  }
};

const fetchBlock1Hash = async (
  validatorUrl: string,
  chainId: string,
  fetchImpl: typeof globalThis.fetch,
  timeoutMs: number,
): Promise<string | undefined> => {
  const response = await fetchImpl(`${validatorUrl}/block?height=1`, {
    signal: AbortSignal.timeout(timeoutMs),
  });
  if (!response.ok) return undefined;
  const body = (await response.json()) as {
    readonly result?: {
      readonly block?: { readonly header?: { readonly chain_id?: unknown } };
      readonly block_id?: { readonly hash?: unknown };
    };
  };
  const headerChain = body.result?.block?.header?.chain_id;
  const hash = body.result?.block_id?.hash;
  return headerChain === chainId && typeof hash === "string" && hash.length > 0
    ? hash
    : undefined;
};

/**
 * Starts a local `celestia-appd` validator + `celestia bridge` pair under `home`
 * (all listeners pinned to 127.0.0.1), initializing genesis & bridge store once
 * and continuing the exact same chain on subsequent starts.
 */
export const startLocalNodeCelestia = async (params: {
  readonly home: string;
  readonly chainId: string;
  readonly bridgePort: number;
  readonly rpcPort: number;
  readonly grpcPort: number;
  readonly binDir?: string;
  readonly readyTimeoutMs: number;
  readonly stopGraceMs: number;
  readonly runner: CelestiaProcessRunner;
}): Promise<LocalNodeCelestiaState> => {
  const { home, chainId, bridgePort, rpcPort, grpcPort, runner } = params;
  const resolveBin = runner.resolveBinary ?? defaultResolveCelestiaBinary;
  const appdBin = resolveBin("celestia-appd", params.binDir);
  const celestiaBin = resolveBin("celestia", params.binDir);
  const fetchImpl = runner.fetchImpl ?? globalThis.fetch;

  const appHome = join(home, "app");
  const bridgeHome = join(home, "bridge");
  const baseEnv: NodeJS.ProcessEnv = {
    ...process.env,
    GOMAXPROCS: process.env.GOMAXPROCS ?? "2",
  };
  const app = (...args: string[]) =>
    runner.exec(
      appdBin,
      ["--home", appHome, ...args],
      baseEnv,
      EXEC_TIMEOUT_MS,
    );
  const showValidatorAddress = () =>
    app("keys", "show", "validator", "--keyring-backend", "test", "-a");

  const appReadyMarker = join(appHome, INIT_SENTINEL);
  let publisher: string;
  if (!existsSync(appReadyMarker)) {
    rmSync(appHome, { recursive: true, force: true });
    app("init", "validator", "--chain-id", chainId);
    patchToml(
      join(appHome, "config/config.toml"),
      /^([ \t]*)priv_validator_grpc_laddr\s*=\s*.*$/mu,
      (indent) => `${indent}priv_validator_grpc_laddr = "127.0.0.1:0"`,
      false,
    );
    app("keys", "add", "validator", "--keyring-backend", "test");
    publisher = showValidatorAddress();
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
    writeDurableFile(appReadyMarker, "ok\n", 0o600);
  } else {
    publisher = showValidatorAddress();
  }

  const started: [string, number][] = [];
  try {
    const validator = runner.spawnDetached(
      appdBin,
      [
        "--home",
        appHome,
        "start",
        "--force-no-bbr",
        "--rpc.laddr",
        `tcp://127.0.0.1:${rpcPort}`,
        "--p2p.laddr",
        "tcp://127.0.0.1:0",
        "--rpc.grpc_laddr",
        "tcp://127.0.0.1:0",
        "--rpc.pprof_laddr",
        "tcp://127.0.0.1:0",
        "--grpc.enable",
        "--grpc.address",
        `127.0.0.1:${grpcPort}`,
        "--delayed-precommit-timeout",
        "1s",
      ],
      join(home, "app.log"),
      {
        ...baseEnv,
        [CELESTIA_MARKER_ENV]: celestiaMarkerFor(home, "validator"),
      },
    );
    started.push(["validator", validator.pid]);

    const validatorUrl = `http://127.0.0.1:${rpcPort}`;
    const startHash = await waitUntilReady(
      `Celestia validator did not produce block 1 on ${validatorUrl}`,
      (remainingMs) =>
        fetchBlock1Hash(
          validatorUrl,
          chainId,
          fetchImpl,
          Math.min(BLOCK1_PROBE_TIMEOUT_MS, remainingMs),
        ),
      validator.alive,
      params.readyTimeoutMs,
    );
    const startFile = join(home, "start-hash");
    if (existsSync(startFile)) {
      const recorded = readFileSync(startFile, "utf8").trim();
      if (recorded !== startHash) {
        throw new Error(
          `${home} holds another Celestia chain: recorded start-hash=${recorded}, observed=${startHash}`,
        );
      }
    } else {
      writeDurableFile(startFile, `${startHash}\n`, 0o600);
    }

    const bridgeEnv: NodeJS.ProcessEnv = {
      ...baseEnv,
      CELESTIA_CUSTOM: `${chainId}:${startHash}`,
      [CELESTIA_MARKER_ENV]: celestiaMarkerFor(home, "bridge"),
    };
    const bridgeFlags = [
      "--node.store",
      bridgeHome,
      "--core.ip",
      "127.0.0.1",
      "--core.port",
      String(grpcPort),
      "--keyring.keyname",
      "validator",
    ];
    const bridgeReadyMarker = join(bridgeHome, INIT_SENTINEL);
    if (!existsSync(bridgeReadyMarker)) {
      rmSync(bridgeHome, { recursive: true, force: true });
      mkdirSync(join(bridgeHome, "keys"), { recursive: true, mode: 0o700 });
      cpSync(
        join(appHome, "keyring-test"),
        join(bridgeHome, "keys", "keyring-test"),
        { recursive: true },
      );
      runner.exec(
        celestiaBin,
        ["bridge", "init", ...bridgeFlags],
        bridgeEnv,
        EXEC_TIMEOUT_MS,
      );
      patchToml(
        join(bridgeHome, "config.toml"),
        /^([ \t]*)ListenAddresses\s*=\s*\[[\s\S]*?\]/mu,
        (indent) => `${indent}ListenAddresses = ["/ip4/127.0.0.1/tcp/0"]`,
        true,
      );
      writeDurableFile(bridgeReadyMarker, "ok\n", 0o600);
    }

    const bridge = runner.spawnDetached(
      celestiaBin,
      [
        "bridge",
        "start",
        ...bridgeFlags,
        "--rpc.addr",
        "127.0.0.1",
        "--rpc.port",
        String(bridgePort),
      ],
      join(home, "bridge.log"),
      bridgeEnv,
    );
    started.push(["bridge", bridge.pid]);

    const authOutput = runner.exec(
      celestiaBin,
      ["bridge", "auth", "write", "--node.store", bridgeHome],
      bridgeEnv,
      EXEC_TIMEOUT_MS,
    );
    const authToken = authOutput
      .split(/\r?\n/u)
      .map((line) => line.trim())
      .filter((line) => line.length > 0)
      .at(-1);
    if (authToken === undefined) {
      throw new Error("Celestia bridge did not issue an auth token");
    }
    const authFile = join(home, CELESTIA_TOKEN_FILE);
    writeDurableFile(authFile, `${authToken}\n`, 0o600);

    const url = `http://127.0.0.1:${bridgePort}`;
    await waitForCelestiaHead(
      `Celestia bridge did not serve an authenticated header.NetworkHead at ${url}`,
      url,
      authToken,
      () => validator.alive() && bridge.alive(),
      params.readyTimeoutMs,
      fetchImpl,
    );

    const state: LocalNodeCelestiaState = {
      mode: "local-node",
      home,
      chainId,
      url,
      authFile,
      ports: { bridge: bridgePort, rpc: rpcPort, grpc: grpcPort },
      pids: { validator: validator.pid, bridge: bridge.pid },
      validatorUrl,
      startHash,
      publisher,
    };
    writeDurableJson(join(home, CELESTIA_STATE_FILE), state, 0o600);
    return state;
  } catch (error) {
    await stopOwnedCelestiaProcesses(
      home,
      [...started].reverse(),
      params.stopGraceMs,
      runner,
    );
    throw error;
  }
};
