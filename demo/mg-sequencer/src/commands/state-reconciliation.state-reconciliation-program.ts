import { cp, mkdtemp, rm, stat, writeFile } from "node:fs/promises";
import { tmpdir } from "node:os";
import { basename, join } from "node:path";

import {
  assertPinnedOwnerBinary,
  inspectNativeKvRoot,
} from "@al-ft/midgard-mpf-native";
import { Effect, Either } from "effect";

import { NodeConfig } from "../services/config.make-config.js";
import { Database } from "../services/database.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { READINESS_ENDPOINT } from "./readiness.js";
import { evaluateStateReconciliation } from "./state-reconciliation.check-ledger-cache.js";
import {
  collectL1StateView,
  l1Fingerprint,
} from "./state-reconciliation.collect-l1-state-view.js";
import {
  collectSqlStateSnapshot,
  committedTipSelector,
  HEX_32,
} from "./state-reconciliation.collect-sql-state-snapshot.js";
import {
  type L1Observation,
  type NativeRootObservation,
  type ReconciliationReport,
  type SqlStateSnapshot,
} from "./state-reconciliation.compares.js";
import {
  describeError,
  redactSensitive,
} from "./state-reconciliation.walk-merged-chain.js";

/** Reads the Architecture-G owner's durable root from node readiness. */
export const readNativeRootFromReadiness = async (
  nodeUrl: string,
  timeoutMs = 5_000,
): Promise<NativeRootObservation> => {
  let response: Response;
  try {
    response = await fetch(new URL(`/${READINESS_ENDPOINT}`, nodeUrl), {
      signal: AbortSignal.timeout(timeoutMs),
    });
  } catch (error) {
    return {
      kind: "unavailable",
      reason: `node readiness endpoint unreachable (${describeError(error)})`,
    };
  }
  if (response.status !== 200 && response.status !== 503) {
    return {
      kind: "unavailable",
      reason: `node readiness endpoint answered HTTP ${response.status.toString()}`,
    };
  }
  let body: unknown;
  try {
    body = await response.json();
  } catch {
    return {
      kind: "unavailable",
      reason: "node readiness response is not JSON",
    };
  }
  const owner =
    typeof body === "object" && body !== null
      ? (body as { nativeMpfOwner?: unknown }).nativeMpfOwner
      : undefined;
  if (owner === null || owner === undefined || typeof owner !== "object") {
    return {
      kind: "unavailable",
      reason: "node readiness carries no native MPF owner diagnostics",
    };
  }
  const { healthy, durableRoot, error } = owner as {
    healthy?: unknown;
    durableRoot?: unknown;
    error?: unknown;
  };
  if (healthy !== true) {
    return {
      kind: "unhealthy",
      reason: `node reports its native MPF owner unhealthy (${redactSensitive(String(error))})`,
    };
  }
  if (typeof durableRoot !== "string" || !HEX_32.test(durableRoot)) {
    return {
      kind: "unavailable",
      reason: "node readiness durableRoot is malformed",
    };
  }
  return { kind: "observed", root: durableRoot, source: "node-readiness" };
};

/**
 * Reads the persisted durable root marker from a private copy of the MPF KV
 * directory. The live store is never opened (Fjall holds an exclusive lock and
 * opening can recover/write), so this is safe beside a running node; a copy
 * taken mid-write may be stale, which the before/after comparison catches.
 */
export const readNativeRootFromLevelCopy = async (
  dbPath: string,
  options?: {
    readonly binaryPath?: string;
    readonly binarySha256?: string;
  },
): Promise<NativeRootObservation> => {
  try {
    const info = await stat(dbPath);
    if (!info.isDirectory()) {
      return {
        kind: "unavailable",
        reason: "LEDGER_MPF_DB_PATH is not a directory",
      };
    }
  } catch {
    return {
      kind: "unavailable",
      reason: "no MPF KV store exists at LEDGER_MPF_DB_PATH",
    };
  }
  const binaryPath = options?.binaryPath?.trim() || undefined;
  const binarySha256 = options?.binarySha256?.trim() || undefined;
  const copy = await mkdtemp(join(tmpdir(), "midgard-state-reconcile-"));
  try {
    if (binaryPath !== undefined && binarySha256 !== undefined) {
      await assertPinnedOwnerBinary(binaryPath, binarySha256);
    }
    await cp(dbPath, copy, {
      recursive: true,
      filter: (source) => {
        const name = basename(source);
        return name !== "lock" && name !== "LOCK";
      },
    });
    // Fjall requires an existing `lock` file when reopening an existing DB dir;
    // creating a fresh file in the private copy keeps the live lock untouched.
    await writeFile(join(copy, "lock"), "");
    const marker = await inspectNativeKvRoot(copy, binaryPath);
    if (marker === undefined) {
      return {
        kind: "unavailable",
        reason: "MPF KV copy has no durable root marker",
      };
    }
    return {
      kind: "observed",
      root: marker,
      source: "leveldb-copy",
    };
  } catch (error) {
    return {
      kind: "unavailable",
      reason: `MPF KV copy unreadable (${describeError(error)})`,
    };
  } finally {
    await rm(copy, { recursive: true, force: true });
  }
};

export type NativeRootSourceOptions = {
  readonly nodeUrl?: string;
};

export const readNativeRoot = (
  options: NativeRootSourceOptions,
): Effect.Effect<NativeRootObservation, never, NodeConfig> =>
  Effect.gen(function* () {
    const config = yield* NodeConfig;
    const url = options.nodeUrl ?? `http://127.0.0.1:${config.PORT.toString()}`;
    const fromReadiness = yield* Effect.promise(() =>
      readNativeRootFromReadiness(url),
    );
    // The copy stands in only for a default-URL node that gave no owner
    // answer: an explicit --node-url, or an owner reported unhealthy, is
    // the result itself.
    if (fromReadiness.kind !== "unavailable" || options.nodeUrl !== undefined)
      return fromReadiness;
    const fromCopy = yield* Effect.promise(() =>
      readNativeRootFromLevelCopy(config.LEDGER_MPF_DB_PATH, {
        binaryPath: config.MPF_NATIVE_OWNER_BINARY_PATH,
        binarySha256: config.MPF_NATIVE_OWNER_BINARY_SHA256,
      }),
    );
    return fromCopy.kind === "observed"
      ? fromCopy
      : {
          kind: "unavailable",
          reason: `${fromReadiness.reason}; ${fromCopy.reason}`,
        };
  });

export type StateReconciliationOptions = NativeRootSourceOptions & {
  readonly allowInFlight?: boolean;
  readonly maxAttempts?: number;
};

const nativeKey = (native: NativeRootObservation): string =>
  native.kind === "observed" ? `${native.source}:${native.root}` : native.kind;

/**
 * Collects L1, native root and SQL, re-reads L1 and the native root after the
 * SQL snapshot, and retries until both were stable across it. Returns the
 * evaluated report; never writes.
 */
export const stateReconciliationProgram = (
  options: StateReconciliationOptions = {},
): Effect.Effect<
  ReconciliationReport,
  unknown,
  Database | Lucid | MidgardContracts | NodeConfig
> =>
  Effect.gen(function* () {
    const maxAttempts = Math.max(1, Math.floor(options.maxAttempts ?? 3));
    let last:
      | {
          readonly l1: L1Observation;
          readonly native: NativeRootObservation;
          readonly sql: SqlStateSnapshot;
        }
      | undefined;
    let attempts = 0;
    for (let attempt = 1; attempt <= maxAttempts; attempt += 1) {
      attempts = attempt;
      const l1Before = yield* Effect.either(collectL1StateView);
      const nativeBefore = yield* readNativeRoot(options);
      const sql = yield* collectSqlStateSnapshot({
        committedTipHeaderHash: committedTipSelector(
          Either.isRight(l1Before) ? l1Before.right : null,
        ),
      });
      const l1After = yield* Effect.either(collectL1StateView);
      const nativeAfter = yield* readNativeRoot(options);
      const nativeStable = nativeKey(nativeBefore) === nativeKey(nativeAfter);
      const native: NativeRootObservation = nativeStable
        ? nativeAfter
        : {
            kind: "unavailable",
            reason: `native root changed while SQL was read, in each of ${attempt.toString()} snapshot attempts`,
          };
      let l1: L1Observation;
      let l1Stable = false;
      if (Either.isLeft(l1Before)) {
        l1 = {
          kind: "unavailable",
          reason: `L1 read failed: ${describeError(l1Before.left)}`,
        };
      } else if (Either.isLeft(l1After)) {
        l1 = {
          kind: "unavailable",
          reason: `L1 read failed: ${describeError(l1After.left)}`,
        };
      } else if (
        l1Fingerprint(l1Before.right) !== l1Fingerprint(l1After.right)
      ) {
        l1 = {
          kind: "unavailable",
          reason: `L1 state changed while SQL was read, in each of ${attempt.toString()} snapshot attempts; L1 comparisons need a quiescent window`,
        };
      } else {
        l1 = { kind: "observed", view: l1After.right };
        l1Stable = true;
      }
      last = { l1, native, sql };
      if (l1Stable && nativeStable) break;
    }
    if (last === undefined) {
      return yield* Effect.fail(
        new Error("state reconciliation took no snapshot"),
      );
    }
    const final = last;
    const { l1, native } = final;
    return evaluateStateReconciliation({
      l1,
      sql: final.sql,
      native,
      allowInFlight: options.allowInFlight === true,
      attempts,
    });
  });
