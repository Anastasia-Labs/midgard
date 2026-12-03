const DEFAULT_CHUNK_CACHE_MAX_ENTRIES = 4;
const DEFAULT_CHUNK_CACHE_MAX_BYTES = 16 * 1024 * 1024;
const DEFAULT_CHUNK_CACHE_TTL_MS = 15_000;

type CachedChunkTransfer = {
  readonly headerHashHex: string;
  readonly payloadBytes: Buffer;
  readonly chunkHashes: readonly Buffer[];
  readonly expiresAt: number;
};

/**
 * Short-lived bounded FIFO cache of recently served DA payloads, so a burst of
 * `payload-chunk` RPCs reads each payload once. An entry stored while answering
 * a by-header request also keeps that payload's per-chunk SHA-256 manifest;
 * otherwise its `chunkHashes` is empty. Callers must validate store liveness
 * before serving cached chunks so pruned or conflicted rows are never returned.
 */
export class BoundedChunkTransferCache {
  private readonly entries = new Map<string, CachedChunkTransfer>();
  private totalBytes = 0;

  constructor(
    private readonly maxEntries = DEFAULT_CHUNK_CACHE_MAX_ENTRIES,
    private readonly maxBytes = DEFAULT_CHUNK_CACHE_MAX_BYTES,
    private readonly ttlMs = DEFAULT_CHUNK_CACHE_TTL_MS,
  ) {}

  get(
    headerHashHex: string,
    payloadHashHex: string,
  ): CachedChunkTransfer | undefined {
    const key = `${headerHashHex}:${payloadHashHex}`;
    const entry = this.entries.get(key);
    if (entry === undefined) return undefined;
    if (entry.expiresAt <= Date.now()) {
      this.entries.delete(key);
      this.totalBytes -= entry.payloadBytes.length;
      return undefined;
    }
    return entry;
  }

  set(
    headerHashHex: string,
    payloadHashHex: string,
    payloadBytes: Buffer,
    chunkHashes: readonly Buffer[],
  ): void {
    if (payloadBytes.length > this.maxBytes) return;
    const now = Date.now();
    for (const [k, v] of this.entries) {
      if (v.expiresAt <= now) {
        this.entries.delete(k);
        this.totalBytes -= v.payloadBytes.length;
      }
    }
    const key = `${headerHashHex}:${payloadHashHex}`;
    const prior = this.entries.get(key);
    if (prior !== undefined) {
      this.entries.delete(key);
      this.totalBytes -= prior.payloadBytes.length;
    }
    while (
      this.entries.size >= this.maxEntries ||
      this.totalBytes + payloadBytes.length > this.maxBytes
    ) {
      const oldest = this.entries.entries().next().value;
      if (oldest === undefined) break;
      this.entries.delete(oldest[0]);
      this.totalBytes -= oldest[1].payloadBytes.length;
    }
    this.entries.set(key, {
      headerHashHex,
      payloadBytes,
      chunkHashes,
      expiresAt: now + this.ttlMs,
    });
    this.totalBytes += payloadBytes.length;
  }

  evictHeader(headerHashHex: string): void {
    for (const [k, v] of this.entries) {
      if (v.headerHashHex === headerHashHex) {
        this.entries.delete(k);
        this.totalBytes -= v.payloadBytes.length;
      }
    }
  }
}
