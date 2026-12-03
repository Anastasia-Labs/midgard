import { asAbortError, resolveOperationSignal } from "./errors.js";
import type {
  DaBlockRef,
  DaFetchOptions,
  DaReader,
  DaReadSnapshot,
  VerifiedDaBlock,
} from "./types.js";

const cacheKey = (ref: DaBlockRef): string => {
  const published =
    ref.challengeStatus?.kind === "Published"
      ? ref.challengeStatus.terminalCommitment.toLowerCase()
      : "";
  return `${ref.headerHash.toLowerCase()}:${ref.daCommitment.toString("hex")}:${published}`;
};

type InflightEntry = {
  readonly promise: Promise<VerifiedDaBlock>;
  readonly controller: AbortController;
  waiters: number;
};

const raceWithSignal = (
  entry: InflightEntry,
  signal: AbortSignal | undefined,
  onCallerDone: () => void,
): Promise<VerifiedDaBlock> => {
  if (signal === undefined) {
    return entry.promise.finally(onCallerDone);
  }
  const aborted = asAbortError(signal);
  if (aborted !== null) {
    onCallerDone();
    return Promise.reject(aborted);
  }
  return new Promise<VerifiedDaBlock>((resolve, reject) => {
    let settled = false;
    const finish = () => {
      if (settled) return;
      settled = true;
      signal.removeEventListener("abort", onAbort);
      onCallerDone();
    };
    const onAbort = () => {
      finish();
      reject(asAbortError(signal) ?? new Error("DA operation was aborted"));
    };
    signal.addEventListener("abort", onAbort, { once: true });
    entry.promise.then(
      (value) => {
        finish();
        resolve(value);
      },
      (error: unknown) => {
        finish();
        reject(error instanceof Error ? error : new Error(String(error)));
      },
    );
  });
};

/**
 * Per-replay verified-block cache + in-flight singleflight deduplication over a
 * keyless `DaReader`. Guarantees that repeated lookups of the same
 * `(headerHash, daCommitment, challengeStatus)` during a replay or proving pass
 * hit the underlying DA backend at most once, while isolating each caller's
 * abort signal / timeout and `allowL1Fallback` preference.
 */
export const createDaReadSnapshot = (reader: DaReader): DaReadSnapshot => {
  const byKey = new Map<string, VerifiedDaBlock>();
  const byHeader = new Map<string, VerifiedDaBlock>();
  const inflight = new Map<string, InflightEntry>();

  return {
    get size(): number {
      return byKey.size;
    },
    peek(headerHash: string): VerifiedDaBlock | undefined {
      return byHeader.get(headerHash.toLowerCase());
    },
    async fetch(
      ref: DaBlockRef,
      opts?: DaFetchOptions,
    ): Promise<VerifiedDaBlock> {
      const callerSignal = resolveOperationSignal(opts);
      const aborted = asAbortError(callerSignal);
      if (aborted !== null) throw aborted;

      const key = cacheKey(ref);
      const cached = byKey.get(key);
      if (cached !== undefined) {
        return cached;
      }
      const allowL1Fallback = opts?.allowL1Fallback !== false;
      const inflightKey = `${key}:${allowL1Fallback ? "l1" : "no-l1"}`;
      let entry = inflight.get(inflightKey);
      if (entry === undefined) {
        const controller = new AbortController();
        const created: InflightEntry = {
          controller,
          waiters: 0,
          promise: reader
            .fetch(ref, { allowL1Fallback, signal: controller.signal })
            .then((block) => {
              byKey.set(key, block);
              byHeader.set(ref.headerHash.toLowerCase(), block);
              if (inflight.get(inflightKey) === created) {
                inflight.delete(inflightKey);
              }
              return block;
            })
            .catch((error: unknown) => {
              if (inflight.get(inflightKey) === created) {
                inflight.delete(inflightKey);
              }
              throw error;
            }),
        };
        // Avoid unhandled rejection if all waiters abort before rejection settles.
        created.promise.catch(() => {});
        inflight.set(inflightKey, created);
        entry = created;
      }
      entry.waiters += 1;
      const activeEntry = entry;
      return raceWithSignal(activeEntry, callerSignal, () => {
        activeEntry.waiters -= 1;
        if (activeEntry.waiters === 0) {
          if (inflight.get(inflightKey) === activeEntry) {
            inflight.delete(inflightKey);
          }
          if (!activeEntry.controller.signal.aborted) {
            activeEntry.controller.abort();
          }
        }
      });
    },
  };
};
