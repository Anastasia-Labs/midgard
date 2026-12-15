import { randomBytes } from "node:crypto";
import {
  chmodSync,
  existsSync,
  mkdirSync,
  readdirSync,
  readFileSync,
  rmSync,
  statSync,
} from "node:fs";
import { createRequire } from "node:module";
import { homedir } from "node:os";
import { dirname, join, parse, resolve } from "node:path";

import {
  DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
  HttpCelestiaRpcAdapter,
} from "@al-ft/midgard-da";

import {
  HEAD_TIMEOUT_MS,
  isOwned,
  type LocalNodeCelestiaState,
  MARKER_ENV,
  minimalEnv,
  resolveCelestiaBinary,
  spawnDetached,
  startLocalNode,
  STATE_FILE,
  stopOwned,
  TOKEN_FILE,
  waitForHead,
} from "./celestia-local-node.js";
import { writeDurableFile, writeDurableJson } from "./durable.js";
import { acquireLock } from "./lock.js";
import type { ValidatedReadinessProbe } from "./service-readiness.js";

export type LocalCelestiaOptions =
  | {
      readonly home: string;
      readonly mode: "mock";
      readonly ports?: { readonly bridge?: number };
      readonly mockCliPath?: string;
      readonly maxBlobBytes?: number;
      /** Optional runtime code stamp; a live mock with a different stamp is restarted. */
      readonly codeStamp?: string;
      readonly readyTimeoutMs?: number;
      readonly stopGraceMs?: number;
    }
  | {
      readonly home: string;
      readonly mode: "local-node";
      readonly ports?: {
        readonly bridge?: number;
        readonly rpc?: number;
        readonly grpc?: number;
      };
      readonly chainId?: string;
      readonly binDir?: string;
      readonly readyTimeoutMs?: number;
      readonly stopGraceMs?: number;
    };

export type LocalCelestiaState =
  | {
      readonly mode: "mock";
      readonly home: string;
      readonly url: string;
      readonly authFile: string;
      readonly ports: { readonly bridge: number };
      readonly pids: { readonly mock: number };
      readonly codeStamp?: string;
    }
  | LocalNodeCelestiaState;

export type LocalCelestiaStatus = {
  readonly running: boolean;
  readonly ready: boolean;
  readonly state: LocalCelestiaState | null;
  readonly processes: Readonly<
    Record<string, { readonly pid: number; readonly alive: boolean }>
  >;
};

const DEFAULT_PORTS = { bridge: 26758, rpc: 26757, grpc: 9190 } as const;
const DEFAULT_CHAIN_ID = "midgard-devnet";
const MOCK_TOKEN_ENV = "CELESTIA_MOCK_AUTH_TOKEN";
const LOCK_FILE = ".celestia.lock";
const DEFAULT_READY_TIMEOUT_MS = 45_000;
const DEFAULT_STOP_GRACE_MS = 15_000;
const HOME_MARKERS = new Set([
  STATE_FILE,
  TOKEN_FILE,
  LOCK_FILE,
  `${LOCK_FILE}.mutex.sqlite`,
  "mock-data",
  "app",
  "bridge",
  "start-hash",
]);

const resolveHome = (home: string): string => {
  const trimmed = home.trim();
  if (trimmed.length === 0) {
    throw new Error("Celestia home directory must be a non-empty path");
  }
  return resolve(trimmed);
};

const requirePort = (port: number, label: string): number => {
  if (!Number.isSafeInteger(port) || port < 1 || port > 65_535) {
    throw new Error(`${label} must be an integer in 1..65535, got ${port}`);
  }
  return port;
};

const requireChainId = (raw: string): string => {
  const chainId = raw.trim();
  if (chainId.length === 0 || /[:\s]/u.test(chainId)) {
    throw new Error(
      `chainId must be non-empty and contain no whitespace or ":", got ${JSON.stringify(raw)}`,
    );
  }
  return chainId;
};

const resolveMockCliPath = (override?: string): string => {
  let cliPath: string;
  if (override !== undefined) {
    cliPath = resolve(override);
  } else {
    try {
      // Resolves to `<pkg>/dist/index.js` at runtime or `<pkg>/src/index.ts` under Vitest.
      cliPath = resolve(
        dirname(createRequire(import.meta.url).resolve("@al-ft/midgard-da")),
        "../dist/testing/mock-celestia-cli.js",
      );
    } catch (cause) {
      throw new Error(
        "Unable to resolve @al-ft/midgard-da mock CLI. Run: node scripts/contrib.mjs build --package @al-ft/midgard-da",
        { cause },
      );
    }
  }
  if (!existsSync(cliPath)) {
    throw new Error(
      `Missing built @al-ft/midgard-da mock CLI at ${cliPath}. Run: node scripts/contrib.mjs build --package @al-ft/midgard-da`,
    );
  }
  return cliPath;
};

const readState = (home: string): LocalCelestiaState | undefined => {
  const path = join(home, STATE_FILE);
  let raw: string;
  try {
    raw = readFileSync(path, "utf8");
  } catch (error) {
    if ((error as NodeJS.ErrnoException).code === "ENOENT") return undefined;
    throw error;
  }
  let parsed: unknown;
  try {
    parsed = JSON.parse(raw);
  } catch (cause) {
    throw new Error(`Corrupted Celestia state in ${path}`, { cause });
  }
  const s = parsed as Partial<LocalCelestiaState> | null;
  const ok =
    s !== null &&
    typeof s.url === "string" &&
    typeof s.authFile === "string" &&
    typeof s.ports?.bridge === "number" &&
    ((s.mode === "mock" && typeof s.pids?.mock === "number") ||
      (s.mode === "local-node" &&
        typeof s.chainId === "string" &&
        typeof s.pids?.validator === "number" &&
        typeof s.pids?.bridge === "number"));
  if (!ok) throw new Error(`Invalid Celestia state in ${path}`);
  return s as LocalCelestiaState;
};

/** Expected roles in safe stop order (`bridge` before `validator`). */
const roleEntries = (
  state: LocalCelestiaState,
): readonly (readonly [role: string, pid: number])[] =>
  state.mode === "mock"
    ? [["mock", state.pids.mock]]
    : [
        ["bridge", state.pids.bridge],
        ["validator", state.pids.validator],
      ];

const withHomeLock = async <T>(
  home: string,
  fn: () => Promise<T>,
): Promise<T> => {
  const release = acquireLock(join(home, LOCK_FILE));
  try {
    return await fn();
  } finally {
    release();
  }
};

const assertSafeResetHome = (home: string): void => {
  if (home === parse(home).root || home === resolve(homedir())) {
    throw new Error(`Refusing to reset protected directory ${home}`);
  }
  const entries = readdirSync(home);
  if (entries.length > 0 && !entries.some((name) => HOME_MARKERS.has(name))) {
    throw new Error(
      `Refusing to reset ${home}: directory does not contain Celestia devnet state`,
    );
  }
};

const startMock = async (
  home: string,
  bridgePort: number,
  mockCliPath: string,
  maxBlobBytes: number,
  readyTimeoutMs: number,
  stopGraceMs: number,
  codeStamp?: string,
): Promise<LocalCelestiaState> => {
  const authFile = join(home, TOKEN_FILE);
  let authToken = readToken(authFile);
  if (authToken !== undefined) {
    if ((statSync(authFile).mode & 0o777) !== 0o600) chmodSync(authFile, 0o600);
  } else {
    authToken = randomBytes(32).toString("hex");
    writeDurableFile(authFile, `${authToken}\n`, 0o600);
  }
  const dataDir = join(home, "mock-data");
  mkdirSync(dataDir, { recursive: true, mode: 0o700 });
  const child = spawnDetached(
    process.execPath,
    [
      mockCliPath,
      "--listen",
      `127.0.0.1:${bridgePort}`,
      "--auth-token-env",
      MOCK_TOKEN_ENV,
      "--data-dir",
      dataDir,
      "--max-blob-bytes",
      String(maxBlobBytes),
    ],
    join(home, "mock.log"),
    minimalEnv({
      [MOCK_TOKEN_ENV]: authToken,
      [MARKER_ENV]: `${home}#mock`,
    }),
  );
  const url = `http://127.0.0.1:${bridgePort}`;
  try {
    await waitForHead(
      `midgard-celestia-mock did not serve header.NetworkHead at ${url}`,
      url,
      authToken,
      child.alive,
      readyTimeoutMs,
    );
    const state: LocalCelestiaState = {
      mode: "mock",
      home,
      url,
      authFile,
      ports: { bridge: bridgePort },
      pids: { mock: child.pid },
      ...(codeStamp === undefined ? {} : { codeStamp }),
    };
    writeDurableJson(join(home, STATE_FILE), state, 0o600);
    return state;
  } catch (error) {
    await stopOwned(home, [["mock", child.pid]], stopGraceMs);
    throw error;
  }
};

const readToken = (authFile: string): string | undefined => {
  try {
    const token = readFileSync(authFile, "utf8").trim();
    return token.length > 0 ? token : undefined;
  } catch {
    return undefined;
  }
};

const checkHeadOnce = async (
  url: string,
  authFile: string,
  timeoutMs: number,
): Promise<boolean> => {
  const authToken = readToken(authFile);
  if (authToken === undefined) return false;
  try {
    const rpc = new HttpCelestiaRpcAdapter({ url, authToken, timeoutMs });
    return (await rpc.getNetworkHeadHeight()) > 0n;
  } catch {
    return false;
  }
};

/** Validated readiness probe for `devnet-stack` supervisors and standalone callers. */
export const celestiaReadinessProbe = (
  url: string,
  authFile: string,
): ValidatedReadinessProbe => ({
  binding: `celestia-head:${url}#${resolve(authFile)}`,
  check: (timeoutMs) => checkHeadOnce(url, authFile, timeoutMs),
});

/** Inspects whether a local Celestia instance in `home` is running and serving `header.NetworkHead`. */
export const localCelestiaStatus = async (
  home: string,
  timeoutMs = HEAD_TIMEOUT_MS,
): Promise<LocalCelestiaStatus> => {
  const resolvedHome = resolveHome(home);
  const state = readState(resolvedHome);
  if (state === undefined) {
    return { running: false, ready: false, state: null, processes: {} };
  }
  const processes: Record<
    string,
    { readonly pid: number; readonly alive: boolean }
  > = {};
  let running = true;
  for (const [role, pid] of roleEntries(state)) {
    const owned = isOwned(pid, resolvedHome, role);
    processes[role] = { pid, alive: owned };
    if (!owned) running = false;
  }
  const ready = running
    ? await checkHeadOnce(state.url, state.authFile, timeoutMs)
    : false;
  return { running, ready, state, processes };
};

/** Stops owned local Celestia processes under `home`; when `reset` is true, also deletes `home`. */
export const stopLocalCelestia = async (
  home: string,
  options: { readonly stopGraceMs?: number; readonly reset?: boolean } = {},
): Promise<boolean> => {
  const resolvedHome = resolveHome(home);
  if (!existsSync(resolvedHome)) return false;
  const reset = options.reset === true;
  if (reset) assertSafeResetHome(resolvedHome);
  const hasLockOrState =
    existsSync(join(resolvedHome, STATE_FILE)) ||
    existsSync(join(resolvedHome, `${LOCK_FILE}.mutex.sqlite`));
  if (!hasLockOrState) {
    if (reset) rmSync(resolvedHome, { recursive: true, force: true });
    return false;
  }
  const stopGraceMs = options.stopGraceMs ?? DEFAULT_STOP_GRACE_MS;
  return withHomeLock(resolvedHome, async () => {
    let stopped = false;
    try {
      const state = readState(resolvedHome);
      if (state !== undefined) {
        stopped = await stopOwned(
          resolvedHome,
          roleEntries(state),
          stopGraceMs,
        );
      }
    } catch (error) {
      if (!reset) throw error;
    }
    if (reset) rmSync(resolvedHome, { recursive: true, force: true });
    return stopped;
  });
};

/** Starts (or idempotently reuses/continues) a local Celestia DA server under `home`. */
export const ensureLocalCelestia = async (
  options: LocalCelestiaOptions,
): Promise<LocalCelestiaState> => {
  const home = resolveHome(options.home);
  const bridge = requirePort(
    options.ports?.bridge ?? DEFAULT_PORTS.bridge,
    "ports.bridge",
  );
  const readyTimeoutMs = options.readyTimeoutMs ?? DEFAULT_READY_TIMEOUT_MS;
  const stopGraceMs = options.stopGraceMs ?? DEFAULT_STOP_GRACE_MS;

  // Validate mode inputs and binaries before creating `home` or taking the lock.
  const plan =
    options.mode === "mock"
      ? {
          mode: "mock" as const,
          mockCliPath: resolveMockCliPath(options.mockCliPath),
          maxBlobBytes:
            options.maxBlobBytes ?? DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
          codeStamp: options.codeStamp,
          ports: { bridge },
        }
      : (() => {
          const rpc = requirePort(
            options.ports?.rpc ?? DEFAULT_PORTS.rpc,
            "ports.rpc",
          );
          const grpc = requirePort(
            options.ports?.grpc ?? DEFAULT_PORTS.grpc,
            "ports.grpc",
          );
          if (new Set([bridge, rpc, grpc]).size !== 3) {
            throw new Error(
              `Celestia local-node ports must be distinct (bridge=${bridge}, rpc=${rpc}, grpc=${grpc})`,
            );
          }
          return {
            mode: "local-node" as const,
            chainId: requireChainId(options.chainId ?? DEFAULT_CHAIN_ID),
            appdBin: resolveCelestiaBinary("celestia-appd", options.binDir),
            celestiaBin: resolveCelestiaBinary("celestia", options.binDir),
            ports: { bridge, rpc, grpc },
          };
        })();

  mkdirSync(home, { recursive: true, mode: 0o700 });
  return withHomeLock(home, async () => {
    const existing = readState(home);
    if (existing !== undefined) {
      if (existing.mode !== plan.mode) {
        throw new Error(
          `${home} is initialized for Celestia mode "${existing.mode}", not "${plan.mode}"; stop and remove it (or choose another home)`,
        );
      }
      if (
        existing.mode === "local-node" &&
        plan.mode === "local-node" &&
        existing.chainId !== plan.chainId
      ) {
        throw new Error(
          `${home} is initialized for Celestia chainId "${existing.chainId}", not "${plan.chainId}"; stop and reset it (or choose another home)`,
        );
      }
      const roles = roleEntries(existing);
      const live = roles.filter(([role, pid]) => isOwned(pid, home, role));
      if (live.length === roles.length) {
        if (JSON.stringify(existing.ports) !== JSON.stringify(plan.ports)) {
          throw new Error(
            `Celestia (${existing.mode}) is already running in ${home} on ports ${JSON.stringify(existing.ports)}, not ${JSON.stringify(plan.ports)}; stop it first`,
          );
        }
        const stampMatches =
          plan.mode !== "mock" ||
          plan.codeStamp === undefined ||
          (existing.mode === "mock" && existing.codeStamp === plan.codeStamp);
        if (
          stampMatches &&
          (await checkHeadOnce(
            existing.url,
            existing.authFile,
            HEAD_TIMEOUT_MS,
          ))
        ) {
          return existing;
        }
      }
      if (live.length > 0) await stopOwned(home, live, stopGraceMs, true);
    }

    return plan.mode === "mock"
      ? startMock(
          home,
          plan.ports.bridge,
          plan.mockCliPath,
          plan.maxBlobBytes,
          readyTimeoutMs,
          stopGraceMs,
          plan.codeStamp,
        )
      : startLocalNode(
          home,
          plan.chainId,
          plan.ports,
          plan.appdBin,
          plan.celestiaBin,
          readyTimeoutMs,
          stopGraceMs,
        );
  });
};
