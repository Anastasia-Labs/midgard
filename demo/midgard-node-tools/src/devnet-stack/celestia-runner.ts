import { type ChildProcess, execFileSync, spawn } from "node:child_process";
import {
  accessSync,
  closeSync,
  constants as fsConstants,
  existsSync,
  mkdirSync,
  openSync,
  readFileSync,
  statSync,
} from "node:fs";
import { delimiter, dirname, join, resolve } from "node:path";
import { setTimeout as delay } from "node:timers/promises";

import { HttpCelestiaRpcAdapter } from "@al-ft/midgard-da";

import { alive } from "./lock.js";
import type { ValidatedReadinessProbe } from "./service-readiness.js";

export type LocalCelestiaMode = "mock" | "local-node";

export type MockCelestiaState = {
  readonly mode: "mock";
  readonly home: string;
  readonly url: string;
  readonly authFile: string;
  readonly ports: {
    readonly bridge: number;
  };
  readonly pids: {
    readonly mock: number;
  };
};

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
  readonly pids: {
    readonly validator: number;
    readonly bridge: number;
  };
  readonly validatorUrl: string;
  readonly startHash: string;
  readonly publisher: string;
};

export type LocalCelestiaState = MockCelestiaState | LocalNodeCelestiaState;

export type SpawnedCelestiaProcess = {
  readonly pid: number;
  readonly alive: () => boolean;
};

/** Seam for OS process execution and HTTP probes, injectable for tests. */
export type CelestiaProcessRunner = {
  readonly exec: (
    command: string,
    args: readonly string[],
    env: NodeJS.ProcessEnv,
    timeoutMs: number,
  ) => string;
  readonly spawnDetached: (
    command: string,
    args: readonly string[],
    logFile: string,
    env: NodeJS.ProcessEnv,
  ) => SpawnedCelestiaProcess;
  readonly isProcessOwned: (pid: number, marker: string) => boolean;
  readonly killProcess: (pid: number, signal: NodeJS.Signals) => void;
  readonly resolveBinary?: (name: string, binDir?: string) => string;
  readonly fetchImpl?: typeof globalThis.fetch;
};

export const CELESTIA_MARKER_ENV = "MIDGARD_CELESTIA_DEVNET_MARKER";
export const CELESTIA_STATE_FILE = "celestia.json";
export const CELESTIA_TOKEN_FILE = "bridge-token";
export const DEFAULT_HEAD_PROBE_TIMEOUT_MS = 2_000;

const POLL_INTERVAL_MS = 100;
const SIGKILL_WAIT_MS = 2_000;

export const resolveCelestiaHome = (home: string): string => {
  const trimmed = home.trim();
  if (trimmed.length === 0) {
    throw new Error("Celestia home directory must be a non-empty path");
  }
  return resolve(trimmed);
};

export const celestiaMarkerFor = (home: string, role: string): string =>
  `${home}#${role}`;

const isExecutableFile = (filePath: string): boolean => {
  try {
    if (!statSync(filePath).isFile()) return false;
    accessSync(filePath, fsConstants.X_OK);
    return true;
  } catch {
    return false;
  }
};

export const defaultResolveCelestiaBinary = (
  name: string,
  binDir?: string,
): string => {
  const configuredDir = binDir?.trim() || process.env.CELESTIA_BIN?.trim();
  if (configuredDir !== undefined && configuredDir.length > 0) {
    const resolvedDir = resolve(configuredDir);
    const candidate = join(resolvedDir, name);
    if (isExecutableFile(candidate)) return candidate;
    throw new Error(
      `Missing executable "${name}" in ${resolvedDir} (from --bin-dir / CELESTIA_BIN). Install celestia-appd + celestia there, or use --mode mock.`,
    );
  }
  const pathDirs = (process.env.PATH ?? "").split(delimiter).filter(Boolean);
  for (const dir of pathDirs) {
    const candidate = join(dir, name);
    if (isExecutableFile(candidate)) return candidate;
  }
  throw new Error(
    `Missing executable "${name}" on PATH (and --bin-dir / CELESTIA_BIN not set). Install celestia-appd + celestia, pass --bin-dir, or use --mode mock.`,
  );
};

const defaultIsProcessOwned = (pid: number, marker: string): boolean => {
  if (!Number.isSafeInteger(pid) || pid <= 0 || !alive(pid)) return false;
  try {
    const environ = readFileSync(`/proc/${pid}/environ`, "utf8");
    return environ.split("\0").includes(`${CELESTIA_MARKER_ENV}=${marker}`);
  } catch {
    // Fail closed if /proc/<pid>/environ cannot be verified so recycled PIDs are never signaled.
    return false;
  }
};

const defaultKillProcess = (pid: number, signal: NodeJS.Signals): void => {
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

export const defaultCelestiaRunner: CelestiaProcessRunner = {
  exec: (command, args, env, timeoutMs) =>
    execFileSync(command, [...args], {
      encoding: "utf8",
      stdio: "pipe",
      timeout: timeoutMs,
      env,
    }).trim(),
  spawnDetached: (command, args, logFile, env) => {
    mkdirSync(dirname(logFile), { recursive: true, mode: 0o700 });
    const fd = openSync(logFile, "a", 0o600);
    let child: ChildProcess;
    try {
      child = spawn(command, [...args], {
        detached: true,
        stdio: ["ignore", fd, fd],
        env,
      });
    } finally {
      closeSync(fd);
    }
    // Swallow async spawn errors so synchronous pid === undefined throws cleanly without crashing cleanup.
    child.on("error", () => {});
    child.unref();
    if (child.pid === undefined) {
      throw new Error(`Failed to spawn ${command}`);
    }
    return {
      pid: child.pid,
      alive: () => child.exitCode === null && child.signalCode === null,
    };
  },
  isProcessOwned: defaultIsProcessOwned,
  killProcess: defaultKillProcess,
  resolveBinary: defaultResolveCelestiaBinary,
};

export const readCelestiaTokenFile = (authFile: string): string | undefined => {
  try {
    const token = readFileSync(authFile, "utf8").trim();
    return token.length > 0 ? token : undefined;
  } catch {
    return undefined;
  }
};

export const checkCelestiaHead = async (
  url: string,
  authToken: string,
  timeoutMs: number,
  fetchImpl?: typeof globalThis.fetch,
): Promise<boolean> => {
  try {
    const rpc = new HttpCelestiaRpcAdapter({
      url,
      authToken,
      timeoutMs,
      fetchImpl,
    });
    const height = await rpc.getNetworkHeadHeight();
    return height > 0n;
  } catch {
    return false;
  }
};

/**
 * Validated readiness probe for `devnet-stack` supervisors and standalone callers:
 * reads the `0600` bridge token file and verifies authenticated `header.NetworkHead`.
 */
export const celestiaReadinessProbe = (
  url: string,
  authFile: string,
  fetchImpl?: typeof globalThis.fetch,
): ValidatedReadinessProbe => ({
  binding: `celestia-head:${url}#${resolve(authFile)}`,
  check: async (timeoutMs) => {
    const token = readCelestiaTokenFile(authFile);
    if (token === undefined) return false;
    return checkCelestiaHead(url, token, timeoutMs, fetchImpl);
  },
});

export const waitUntilReady = async <T>(
  what: string,
  probe: (remainingMs: number) => Promise<T | undefined>,
  isAlive: () => boolean,
  timeoutMs: number,
): Promise<T> => {
  const deadline = performance.now() + timeoutMs;
  while (isAlive()) {
    const remaining = deadline - performance.now();
    if (remaining <= 0) break;
    const value = await probe(Math.max(1, Math.ceil(remaining))).catch(
      () => undefined,
    );
    if (value !== undefined) return value;
    const sleepMs = Math.min(POLL_INTERVAL_MS, deadline - performance.now());
    if (sleepMs <= 0 || !isAlive()) break;
    await delay(sleepMs);
  }
  throw new Error(
    isAlive()
      ? `${what} (timed out after ${timeoutMs} ms)`
      : `${what} (process exited before becoming ready)`,
  );
};

export const waitForCelestiaHead = (
  what: string,
  url: string,
  authToken: string,
  isAlive: () => boolean,
  timeoutMs: number,
  fetchImpl?: typeof globalThis.fetch,
): Promise<true> =>
  waitUntilReady(
    what,
    async (remainingMs) =>
      (await checkCelestiaHead(
        url,
        authToken,
        Math.min(DEFAULT_HEAD_PROBE_TIMEOUT_MS, remainingMs),
        fetchImpl,
      ))
        ? true
        : undefined,
    isAlive,
    timeoutMs,
  );

const waitUntilNotOwned = async (
  pid: number,
  marker: string,
  timeoutMs: number,
  runner: CelestiaProcessRunner,
): Promise<boolean> => {
  const deadline = performance.now() + timeoutMs;
  let owned = runner.isProcessOwned(pid, marker);
  while (owned && performance.now() < deadline) {
    await delay(50);
    owned = runner.isProcessOwned(pid, marker);
  }
  return owned;
};

export const stopOwnedCelestiaProcesses = async (
  home: string,
  entries: readonly (readonly [role: string, pid: number])[],
  stopGraceMs: number,
  runner: CelestiaProcessRunner,
): Promise<boolean> => {
  let stoppedAny = false;
  for (const [role, pid] of entries) {
    const marker = celestiaMarkerFor(home, role);
    if (!runner.isProcessOwned(pid, marker)) continue;
    stoppedAny = true;
    runner.killProcess(pid, "SIGTERM");
    if (await waitUntilNotOwned(pid, marker, stopGraceMs, runner)) {
      runner.killProcess(pid, "SIGKILL");
      await waitUntilNotOwned(pid, marker, SIGKILL_WAIT_MS, runner);
    }
  }
  return stoppedAny;
};

const isRecord = (value: unknown): value is Record<string, unknown> =>
  value !== null && typeof value === "object" && !Array.isArray(value);

const isNonEmptyString = (value: unknown): value is string =>
  typeof value === "string" && value.length > 0;

const isPositiveInt = (value: unknown): value is number =>
  typeof value === "number" && Number.isSafeInteger(value) && value > 0;

export const readCelestiaState = (
  home: string,
): LocalCelestiaState | undefined => {
  const path = join(home, CELESTIA_STATE_FILE);
  if (!existsSync(path)) return undefined;
  let parsed: unknown;
  try {
    parsed = JSON.parse(readFileSync(path, "utf8"));
  } catch (cause) {
    throw new Error(`Corrupted Celestia state in ${path}`, { cause });
  }
  if (
    !isRecord(parsed) ||
    !isNonEmptyString(parsed.home) ||
    !isNonEmptyString(parsed.url) ||
    !isNonEmptyString(parsed.authFile) ||
    !isRecord(parsed.ports) ||
    !isRecord(parsed.pids) ||
    !isPositiveInt(parsed.ports.bridge)
  ) {
    throw new Error(`Invalid Celestia state schema in ${path}`);
  }
  if (parsed.mode === "mock" && isPositiveInt(parsed.pids.mock)) {
    return parsed as MockCelestiaState;
  }
  if (
    parsed.mode === "local-node" &&
    isNonEmptyString(parsed.chainId) &&
    isNonEmptyString(parsed.validatorUrl) &&
    isNonEmptyString(parsed.startHash) &&
    isNonEmptyString(parsed.publisher) &&
    isPositiveInt(parsed.ports.rpc) &&
    isPositiveInt(parsed.ports.grpc) &&
    isPositiveInt(parsed.pids.validator) &&
    isPositiveInt(parsed.pids.bridge)
  ) {
    return parsed as LocalNodeCelestiaState;
  }
  throw new Error(`Invalid Celestia state schema in ${path}`);
};

/** Expected roles in safe stop order (`bridge` before `validator`). */
export const roleEntriesFor = (
  state: LocalCelestiaState,
): readonly (readonly [role: string, pid: number])[] =>
  state.mode === "mock"
    ? [["mock", state.pids.mock]]
    : [
        ["bridge", state.pids.bridge],
        ["validator", state.pids.validator],
      ];

export const inspectCelestiaProcesses = (
  home: string,
  state: LocalCelestiaState,
  runner: CelestiaProcessRunner,
): {
  readonly processes: Record<
    string,
    { readonly pid: number; readonly alive: boolean }
  >;
  readonly liveEntries: readonly (readonly [role: string, pid: number])[];
  readonly allAlive: boolean;
} => {
  const expected = roleEntriesFor(state);
  const processes: Record<
    string,
    { readonly pid: number; readonly alive: boolean }
  > = {};
  const liveEntries: [string, number][] = [];
  for (const [role, pid] of expected) {
    const owned = runner.isProcessOwned(pid, celestiaMarkerFor(home, role));
    processes[role] = { pid, alive: owned };
    if (owned) liveEntries.push([role, pid]);
  }
  return {
    processes,
    liveEntries,
    allAlive: liveEntries.length === expected.length,
  };
};
