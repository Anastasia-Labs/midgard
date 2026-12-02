import type {
  DaBlockRef,
  DaFetchOptions,
  DaReader,
  DaReadSnapshot,
  VerifiedDaBlock,
} from "./types.js";

const cacheKey = (ref: DaBlockRef): string =>
  `${ref.headerHash.toLowerCase()}:${ref.daCommitment.toString("hex")}`;

/**
 * Per-replay verified-block cache + in-flight singleflight deduplication over a
 * keyless `DaReader`. Guarantees that repeated lookups of the same
 * `(headerHash, daCommitment)` during a replay or proving pass hit the
 * underlying DA backend at most once.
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
      const key = cacheKey(ref);
      const cached = byKey.get(key);
      if (cached !== undefined) {
        return Promise.resolve(cached);
      }
      const existing = inflight.get(key);
      if (existing !== undefined) {
        return existing;
      }
      const pending = reader
        .fetch(ref, opts)
        .then((block) => {
          byKey.set(key, block);
          byHeader.set(ref.headerHash.toLowerCase(), block);
          inflight.delete(key);
          return block;
        })
        .catch((error: unknown) => {
          inflight.delete(key);
          throw error;
        });
      inflight.set(key, pending);
      return pending;
    },
  };
};
