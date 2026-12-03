import { asAbortError, resolveOperationSignal } from "./errors.js";
import type {
  DaBlockRef,
  DaFetchOptions,
  DaReader,
  DaReadSnapshot,
  VerifiedDaBlock,
} from "./types.js";

const cacheKey = (ref: DaBlockRef): string =>
  `${ref.headerHash.toLowerCase()}:${ref.daCommitment.toString("hex")}`;

const raceWithSignal = <T>(
  promise: Promise<T>,
  signal: AbortSignal | undefined,
): Promise<T> => {
  if (signal === undefined) return promise;
  const aborted = asAbortError(signal);
  if (aborted !== null) return Promise.reject(aborted);
  return new Promise<T>((resolve, reject) => {
    const onAbort = () => {
      reject(asAbortError(signal) ?? new Error("DA operation was aborted"));
    };
    signal.addEventListener("abort", onAbort, { once: true });
    promise.then(
      (value) => {
        signal.removeEventListener("abort", onAbort);
        resolve(value);
      },
      (error: unknown) => {
        signal.removeEventListener("abort", onAbort);
        reject(error instanceof Error ? error : new Error(String(error)));
      },
    );
  });
};

/**
 * Per-replay verified-block cache + in-flight singleflight deduplication over a
 * keyless `DaReader`. Guarantees that repeated lookups of the same
 * `(headerHash, daCommitment)` during a replay or proving pass hit the
 * underlying DA backend at most once, while isolating each caller's abort
 * signal / timeout and `allowL1Fallback` preference.
 */
export const createDaReadSnapshot = (reader: DaReader): DaReadSnapshot => {
  const byKey = new Map<string, VerifiedDaBlock>();
  const byHeader = new Map<string, VerifiedDaBlock>();
  const inflight = new Map<string, Promise<VerifiedDaBlock>>();

  return {
    get size(): number {
      return byKey.size;
    },
    peek(headerHash: string): VerifiedDaBlock | undefined {
      return byHeader.get(headerHash.toLowerCase());
    },
    fetch(ref: DaBlockRef, opts?: DaFetchOptions): Promise<VerifiedDaBlock> {
      const callerSignal = resolveOperationSignal(opts);
      const aborted = asAbortError(callerSignal);
      if (aborted !== null) return Promise.reject(aborted);

      const key = cacheKey(ref);
      const cached = byKey.get(key);
      if (cached !== undefined) {
        return Promise.resolve(cached);
      }
      const allowL1Fallback = opts?.allowL1Fallback !== false;
      const inflightKey = `${key}:${allowL1Fallback ? "l1" : "no-l1"}`;
      let pending = inflight.get(inflightKey);
      if (pending === undefined) {
        pending = reader
          .fetch(ref, { allowL1Fallback })
          .then((block) => {
            byKey.set(key, block);
            byHeader.set(ref.headerHash.toLowerCase(), block);
            inflight.delete(inflightKey);
            return block;
          })
          .catch((error: unknown) => {
            inflight.delete(inflightKey);
            throw error;
          });
        inflight.set(inflightKey, pending);
      }
      return raceWithSignal(pending, callerSignal);
    },
  };
};
