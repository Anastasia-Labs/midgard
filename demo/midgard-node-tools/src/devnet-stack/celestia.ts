import { randomBytes } from "node:crypto";
import { existsSync, mkdirSync, readdirSync, rmSync, statSync } from "node:fs";
import { createRequire } from "node:module";
import { homedir } from "node:os";
import { dirname, join, parse, resolve } from "node:path";

import { DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES } from "@al-ft/midgard-da";

import { startLocalNodeCelestia } from "./celestia-local-node.js";
import {
  CELESTIA_MARKER_ENV,
  CELESTIA_STATE_FILE,
  CELESTIA_TOKEN_FILE,
  celestiaMarkerFor,
  type CelestiaProcessRunner,
  celestiaReadinessProbe,
  DEFAULT_HEAD_PROBE_TIMEOUT_MS,
  defaultCelestiaRunner,
  inspectCelestiaProcesses,
  type LocalCelestiaMode,
  type LocalCelestiaState,
  type LocalNodeCelestiaState,
  type MockCelestiaState,
  readCelestiaState,
  readCelestiaTokenFile,
  resolveCelestiaHome,
  roleEntriesFor,
  type SpawnedCelestiaProcess,
  stopOwnedCelestiaProcesses,
  waitForCelestiaHead,
} from "./celestia-runner.js";
import { writeDurableFile, writeDurableJson } from "./durable.js";
import { acquireLock } from "./lock.js";

export {
  type CelestiaProcessRunner,
  celestiaReadinessProbe,
  type LocalCelestiaMode,
  type LocalCelestiaState,
  type LocalNodeCelestiaState,
  type MockCelestiaState,
  type SpawnedCelestiaProcess,
};

type CommonLocalCelestiaOptions = {
  /** Directory owning chain/mock data, logs, bridge-token (0600), and celestia.json. */
  readonly home: string;
  /** Readiness timeout in ms (default: 45_000). */
  readonly readyTimeoutMs?: number;
  /** Stop grace before SIGKILL when restarting an unhealthy instance (default: 15_000). */
  readonly stopGraceMs?: number;
  /** Injectable process/fetch seam for tests. */
  readonly runner?: CelestiaProcessRunner;
};

export type LocalCelestiaOptions =
  | (CommonLocalCelestiaOptions & {
      readonly mode: "mock";
      readonly ports: {
        /** Mock JSON-RPC listener on 127.0.0.1. */
        readonly bridge: number;
      };
      /** Path to `midgard-celestia-mock` JS entry (defaults to workspace `@al-ft/midgard-da`). */
      readonly mockCliPath?: string;
      /** Maximum blob payload bytes (defaults to DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES). */
      readonly maxBlobBytes?: number;
    })
  | (CommonLocalCelestiaOptions & {
      readonly mode: "local-node";
      readonly ports: {
        /** Bridge JSON-RPC listener on 127.0.0.1. */
        readonly bridge: number;
        /** Validator Tendermint RPC on 127.0.0.1 (default: 26757). */
        readonly rpc?: number;
        /** Validator gRPC on 127.0.0.1 (default: 9190). */
        readonly grpc?: number;
      };
      /** Chain ID for `celestia-appd` (default: "midgard-devnet"). */
      readonly chainId?: string;
      /** Directory containing `celestia-appd` and `celestia` (falls back to CELESTIA_BIN / PATH). */
      readonly binDir?: string;
    });

export type LocalCelestiaStatus = {
  readonly running: boolean;
  readonly ready: boolean;
  readonly state: LocalCelestiaState | null;
  readonly processes: Readonly<
    Record<string, { readonly pid: number; readonly alive: boolean }>
  >;
};

export const DEFAULT_LOCAL_CELESTIA_PORTS = Object.freeze({
  bridge: 26758,
  rpc: 26757,
  grpc: 9190,
});
export const DEFAULT_LOCAL_CELESTIA_CHAIN_ID = "midgard-devnet";

const MOCK_TOKEN_ENV = "CELESTIA_MOCK_AUTH_TOKEN";
const DEFAULT_READY_TIMEOUT_MS = 45_000;
const DEFAULT_STOP_GRACE_MS = 15_000;
const CELESTIA_HOME_MARKERS = new Set([
  CELESTIA_STATE_FILE,
  CELESTIA_TOKEN_FILE,
  "mock-data",
  "app",
  "bridge",
  "start-hash",
]);

const requirePort = (port: number, label: string): number => {
  if (!Number.isSafeInteger(port) || port < 1 || port > 65_535) {
    throw new Error(`${label} must be an integer in 1..65535, got ${port}`);
  }
  return port;
};

const requirePositiveInt = (value: number, label: string): number => {
  if (!Number.isSafeInteger(value) || value <= 0) {
    throw new Error(`${label} must be a positive integer, got ${value}`);
  }
  return value;
};

const requireNonNegativeInt = (value: number, label: string): number => {
  if (!Number.isSafeInteger(value) || value < 0) {
    throw new Error(`${label} must be a non-negative integer, got ${value}`);
  }
  return value;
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

const defaultMockCliPath = (): string => {
  const req = createRequire(import.meta.url);
  try {
    // Resolves to `<pkg>/dist/index.js` at runtime or `<pkg>/src/index.ts` under
    // Vitest's `midgard-source` condition; one level up is always the package root.
    return resolve(
      dirname(req.resolve("@al-ft/midgard-da")),
      "../dist/testing/mock-celestia-cli.js",
    );
  } catch (cause) {
    throw new Error(
      "Unable to resolve @al-ft/midgard-da mock CLI. Run: node scripts/contrib.mjs build --package @al-ft/midgard-da",
      { cause },
    );
  }
};

const withHomeLock = async <T>(
  home: string,
  fn: () => Promise<T>,
): Promise<T> => {
  const release = acquireLock(join(home, ".celestia.lock"));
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
  if (
    entries.length > 0 &&
    !entries.some((name) => CELESTIA_HOME_MARKERS.has(name))
  ) {
    throw new Error(
      `Refusing to reset ${home}: directory does not contain Celestia devnet state`,
    );
  }
};

/** Inspects whether a local Celestia instance in `home` is running and serving `header.NetworkHead`. */
export const localCelestiaStatus = async (
  home: string,
  options: {
    readonly timeoutMs?: number;
    readonly runner?: CelestiaProcessRunner;
  } = {},
): Promise<LocalCelestiaStatus> => {
  const resolvedHome = resolveCelestiaHome(home);
  const timeoutMs = requirePositiveInt(
    options.timeoutMs ?? DEFAULT_HEAD_PROBE_TIMEOUT_MS,
    "timeoutMs",
  );
  const runner = options.runner ?? defaultCelestiaRunner;
  const state = readCelestiaState(resolvedHome);
  if (state === undefined) {
    return { running: false, ready: false, state: null, processes: {} };
  }
  const { processes, allAlive } = inspectCelestiaProcesses(
    resolvedHome,
    state,
    runner,
  );
  const ready = allAlive
    ? await celestiaReadinessProbe(
        state.url,
        state.authFile,
        runner.fetchImpl,
      ).check(timeoutMs)
    : false;
  return { running: allAlive, ready, state, processes };
};

/**
 * Stops owned local Celestia processes recorded under `home`, preserving chain/mock
 * data unless `reset` is true (which removes `home` after verifying it is a Celestia home).
 */
export const stopLocalCelestia = async (
  home: string,
  options: {
    readonly stopGraceMs?: number;
    readonly reset?: boolean;
    readonly runner?: CelestiaProcessRunner;
  } = {},
): Promise<boolean> => {
  const resolvedHome = resolveCelestiaHome(home);
  const stopGraceMs = requireNonNegativeInt(
    options.stopGraceMs ?? DEFAULT_STOP_GRACE_MS,
    "stopGraceMs",
  );
  const runner = options.runner ?? defaultCelestiaRunner;
  const reset = options.reset === true;

  let stopped = false;
  if (existsSync(join(resolvedHome, CELESTIA_STATE_FILE))) {
    stopped = await withHomeLock(resolvedHome, async () => {
      let state: LocalCelestiaState | undefined;
      try {
        state = readCelestiaState(resolvedHome);
      } catch (error) {
        if (reset) return false;
        throw error;
      }
      if (state === undefined) return false;
      return stopOwnedCelestiaProcesses(
        resolvedHome,
        roleEntriesFor(state),
        stopGraceMs,
        runner,
      );
    });
  }
  if (reset && existsSync(resolvedHome)) {
    assertSafeResetHome(resolvedHome);
    rmSync(resolvedHome, { recursive: true, force: true });
  }
  return stopped;
};

const ensureMockTokenFile = (authFile: string): string => {
  const existing = readCelestiaTokenFile(authFile);
  if (existing !== undefined) {
    if ((statSync(authFile).mode & 0o777) === 0o600) return existing;
    writeDurableFile(authFile, `${existing}\n`, 0o600);
    return existing;
  }
  const generated = randomBytes(32).toString("hex");
  writeDurableFile(authFile, `${generated}\n`, 0o600);
  return generated;
};

const startMockCelestia = async (params: {
  readonly home: string;
  readonly bridgePort: number;
  readonly mockCliPath: string;
  readonly maxBlobBytes: number;
  readonly readyTimeoutMs: number;
  readonly stopGraceMs: number;
  readonly runner: CelestiaProcessRunner;
}): Promise<MockCelestiaState> => {
  const { home, bridgePort, mockCliPath, maxBlobBytes, runner } = params;
  if (!existsSync(mockCliPath)) {
    throw new Error(
      `Missing built @al-ft/midgard-da mock CLI at ${mockCliPath}. Run: node scripts/contrib.mjs build --package @al-ft/midgard-da`,
    );
  }
  const authFile = join(home, CELESTIA_TOKEN_FILE);
  const authToken = ensureMockTokenFile(authFile);
  const dataDir = join(home, "mock-data");
  mkdirSync(dataDir, { recursive: true, mode: 0o700 });

  const child = runner.spawnDetached(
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
    {
      ...process.env,
      [MOCK_TOKEN_ENV]: authToken,
      [CELESTIA_MARKER_ENV]: celestiaMarkerFor(home, "mock"),
    },
  );
  const url = `http://127.0.0.1:${bridgePort}`;
  try {
    await waitForCelestiaHead(
      `midgard-celestia-mock did not serve header.NetworkHead at ${url}`,
      url,
      authToken,
      child.alive,
      params.readyTimeoutMs,
      runner.fetchImpl,
    );
    const state: MockCelestiaState = {
      mode: "mock",
      home,
      url,
      authFile,
      ports: { bridge: bridgePort },
      pids: { mock: child.pid },
    };
    writeDurableJson(join(home, CELESTIA_STATE_FILE), state, 0o600);
    return state;
  } catch (error) {
    await stopOwnedCelestiaProcesses(
      home,
      [["mock", child.pid]],
      params.stopGraceMs,
      runner,
    );
    throw error;
  }
};

/**
 * Starts (or idempotently reuses/continues) a local Celestia DA server under `home`.
 * - `"mock"`: runs `@al-ft/midgard-da`'s persistent `midgard-celestia-mock` with a `0600` Bearer token.
 * - `"local-node"`: runs one `celestia-appd` validator + one `celestia` bridge node (all on 127.0.0.1).
 */
export const ensureLocalCelestia = async (
  options: LocalCelestiaOptions,
): Promise<LocalCelestiaState> => {
  const home = resolveCelestiaHome(options.home);
  const runner = options.runner ?? defaultCelestiaRunner;
  const bridgePort = requirePort(options.ports.bridge, "ports.bridge");
  const readyTimeoutMs = requirePositiveInt(
    options.readyTimeoutMs ?? DEFAULT_READY_TIMEOUT_MS,
    "readyTimeoutMs",
  );
  const stopGraceMs = requireNonNegativeInt(
    options.stopGraceMs ?? DEFAULT_STOP_GRACE_MS,
    "stopGraceMs",
  );

  const normalized =
    options.mode === "mock"
      ? {
          mode: "mock" as const,
          mockCliPath: options.mockCliPath ?? defaultMockCliPath(),
          maxBlobBytes: requirePositiveInt(
            options.maxBlobBytes ?? DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES,
            "maxBlobBytes",
          ),
        }
      : (() => {
          const rpcPort = requirePort(
            options.ports.rpc ?? DEFAULT_LOCAL_CELESTIA_PORTS.rpc,
            "ports.rpc",
          );
          const grpcPort = requirePort(
            options.ports.grpc ?? DEFAULT_LOCAL_CELESTIA_PORTS.grpc,
            "ports.grpc",
          );
          if (new Set([bridgePort, rpcPort, grpcPort]).size !== 3) {
            throw new Error(
              `Celestia local-node ports must be distinct (bridge=${bridgePort}, rpc=${rpcPort}, grpc=${grpcPort})`,
            );
          }
          return {
            mode: "local-node" as const,
            rpcPort,
            grpcPort,
            chainId: requireChainId(
              options.chainId ?? DEFAULT_LOCAL_CELESTIA_CHAIN_ID,
            ),
            binDir: options.binDir,
          };
        })();

  mkdirSync(home, { recursive: true, mode: 0o700 });
  return withHomeLock(home, async () => {
    const existing = readCelestiaState(home);
    if (existing !== undefined) {
      if (existing.mode !== normalized.mode) {
        throw new Error(
          `${home} is initialized for Celestia mode "${existing.mode}", not "${normalized.mode}"; stop and remove it (or choose another home)`,
        );
      }
      if (
        existing.mode === "local-node" &&
        normalized.mode === "local-node" &&
        existing.chainId !== normalized.chainId
      ) {
        throw new Error(
          `${home} is initialized for Celestia chainId "${existing.chainId}", not "${normalized.chainId}"; stop and reset it (or choose another home)`,
        );
      }
      const { liveEntries, allAlive } = inspectCelestiaProcesses(
        home,
        existing,
        runner,
      );
      if (allAlive) {
        const samePorts =
          existing.mode === "mock"
            ? existing.ports.bridge === bridgePort
            : normalized.mode === "local-node" &&
              existing.ports.bridge === bridgePort &&
              existing.ports.rpc === normalized.rpcPort &&
              existing.ports.grpc === normalized.grpcPort;
        if (!samePorts) {
          const requestedPorts =
            normalized.mode === "mock"
              ? { bridge: bridgePort }
              : {
                  bridge: bridgePort,
                  rpc: normalized.rpcPort,
                  grpc: normalized.grpcPort,
                };
          throw new Error(
            `Celestia (${existing.mode}) is already running in ${home} on ports ${JSON.stringify(existing.ports)}, not ${JSON.stringify(requestedPorts)}; stop it first`,
          );
        }
        if (
          await celestiaReadinessProbe(
            existing.url,
            existing.authFile,
            runner.fetchImpl,
          ).check(DEFAULT_HEAD_PROBE_TIMEOUT_MS)
        ) {
          return existing;
        }
      }
      if (liveEntries.length > 0) {
        await stopOwnedCelestiaProcesses(
          home,
          liveEntries,
          stopGraceMs,
          runner,
        );
      }
    }

    return normalized.mode === "mock"
      ? startMockCelestia({
          home,
          bridgePort,
          mockCliPath: normalized.mockCliPath,
          maxBlobBytes: normalized.maxBlobBytes,
          readyTimeoutMs,
          stopGraceMs,
          runner,
        })
      : startLocalNodeCelestia({
          home,
          chainId: normalized.chainId,
          bridgePort,
          rpcPort: normalized.rpcPort,
          grpcPort: normalized.grpcPort,
          binDir: normalized.binDir,
          readyTimeoutMs,
          stopGraceMs,
          runner,
        });
  });
};
