import { DatabaseSync, type StatementSync } from "node:sqlite";

import {
  type DaStreamChunk,
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "./da-stream-codec.js";
import { SOFT_FEED_MAX_MESSAGE_BYTES } from "./soft-feed.types.js";

// Each new publisher stream starts at one within a new range. The signed
// sequence distinguishes a restart on the same parent from a gap in gossip.
export const SOFT_FEED_SEQUENCE_RANGE = 1n << 24n;
export const SOFT_FEED_REPLAY_PAGE = 64;
export const softFeedReplayProtocol = (topic: string) => `${topic}/replay/1`;

// Only sequencers expose the origin protocol on outbound relay connections.
// A cache miss can never result in two relays asking one another indefinitely.
export const softFeedOriginProtocol = (topic: string) =>
  `${softFeedReplayProtocol(topic)}/origin`;

/** A landing removes the same prefix on both ends of an uninterrupted feed.
 * Keep one length per signed batch. Only the first surviving batch can split. */
export const dropSoftFeedPrefix = (sizes: number[], count: number) => {
  let removed = 0;
  while (removed < sizes.length && count >= sizes[removed]!) {
    count -= sizes[removed++]!;
  }
  sizes.splice(0, removed);
  if (sizes.length) sizes[0] = sizes[0]! - count;
  return { removed, split: count };
};

type ReplayStream = AsyncIterable<DaStreamChunk> & {
  send(data: Uint8Array): boolean;
  onDrain?(): Promise<void>;
  close?(): Promise<void> | void;
  abort?(error: Error): void;
};

const sequenceKey = (seq: bigint): Buffer => {
  const bytes = Buffer.allocUnsafe(8);
  bytes.writeBigUInt64BE(seq);
  return bytes;
};

// Requests name the deployment via the protocol, then signer, parent and
// exclusive cursor. Responses are ordinary signed frames, never trusted data.
export const softFeedReplayRequest = (
  operator: string,
  parent: string,
  after: bigint,
) => Buffer.concat([Buffer.from(operator + parent, "hex"), sequenceKey(after)]);

/** Private temporary storage for compressed, signed frames. */
class ReplayFrames {
  private readonly db = new DatabaseSync("");
  private readonly insert: StatementSync;
  private readonly evict: StatementSync;
  private readonly latest: StatementSync;
  private readonly frame: StatementSync;
  private bytes = 0;

  constructor() {
    this.db.exec(`
      PRAGMA journal_mode = OFF;
      PRAGMA synchronous = OFF;
      CREATE TABLE frames (signer TEXT, parent TEXT, seq BLOB, wire BLOB, UNIQUE(signer,parent,seq));
    `);
    this.insert = this.db.prepare(
      "INSERT OR IGNORE INTO frames VALUES(?,?,?,?)",
    );
    this.evict = this.db.prepare(
      "DELETE FROM frames WHERE rowid = (SELECT min(rowid) FROM frames) RETURNING length(wire) AS n",
    );
    this.latest = this.db.prepare(
      "SELECT seq FROM frames WHERE signer=? AND parent=? ORDER BY seq DESC LIMIT 1",
    );
    this.frame = this.db.prepare(
      "SELECT wire FROM frames WHERE signer=? AND parent=? AND seq=?",
    );
  }

  remember(
    signer: string,
    parent: string,
    seq: bigint,
    wire: Uint8Array,
    canRefetch: boolean,
  ) {
    if (!this.insert.run(signer, parent, sequenceKey(seq), wire).changes)
      return;
    if (!canRefetch) return;
    this.bytes += wire.byteLength + 256;
    while (this.bytes > 4 * 1024 ** 3) {
      const row = this.evict.get()!;
      this.bytes -= Number(row.n) + 256;
    }
  }

  lastSequence(signer: string, parent: string) {
    const high = this.latest.get(signer, parent)?.seq;
    return high instanceof Uint8Array
      ? Buffer.from(high).readBigUInt64BE()
      : 0n;
  }

  read(signer: string, parent: string, seq: bigint) {
    return this.frame.get(signer, parent, sequenceKey(seq))?.wire as
      | Uint8Array
      | undefined;
  }

  close() {
    this.db.close();
  }
}

/** The origin owns one pending stream. Only a relay can evict a prefix
 * by size, because only a relay can fetch missing frames from an upstream. */
export class SoftFeedReplay {
  private frames = new ReplayFrames();

  constructor(
    private readonly fetchMissing?: (
      signer: string,
      parent: string,
      after: bigint,
    ) => Promise<void>,
  ) {}

  remember(signer: string, parent: string, seq: bigint, wire: Uint8Array) {
    this.frames.remember(
      signer,
      parent,
      seq,
      wire,
      this.fetchMissing !== undefined,
    );
  }

  /** Switch the origin atomically. The publisher owns the previous file
   * until it has re-signed the surviving suffix. */
  rotate(): Pick<ReplayFrames, "read" | "close"> {
    const previous = this.frames;
    this.frames = new ReplayFrames();
    return previous;
  }

  readonly serve = async (stream: ReplayStream) => {
    const timeout = setTimeout(
      () => stream.abort?.(new Error("Soft feed replay timed out")),
      10_000,
    );
    timeout.unref();
    try {
      const request = await readSingleDaStreamFrame(stream, {
        maxFrameBytes: 64,
      });
      if (request.length !== 64)
        throw new Error("Invalid soft feed replay request");
      const signer = request.toString("hex", 0, 28);
      const parent = request.toString("hex", 28, 56);
      let cursor = request.readBigUInt64BE(56);
      let sent = 0;
      // Read one contiguous page. A relay can repair the first gap even
      // midway through the page. No SQLite cursor stays open across I/O.
      let repair = this.fetchMissing;
      const frames = this.frames;
      while (frames === this.frames) {
        const latest = frames.lastSequence(signer, parent);
        const base = latest - (latest % SOFT_FEED_SEQUENCE_RANGE);
        if (cursor < base) cursor = base;
        while (cursor < latest && sent < SOFT_FEED_REPLAY_PAGE) {
          if (frames !== this.frames) break;
          const wire = frames.read(signer, parent, cursor + 1n);
          if (!wire) break;
          await writeDaStreamFrame(stream, wire, {
            maxFrameBytes: SOFT_FEED_MAX_MESSAGE_BYTES,
          });
          cursor++;
          sent++;
        }
        if (
          !repair ||
          sent === SOFT_FEED_REPLAY_PAGE ||
          (sent > 0 && cursor === latest)
        )
          break;
        await repair(signer, parent, cursor);
        repair = undefined;
      }
      await stream.close?.();
    } catch (error) {
      stream.abort?.(error instanceof Error ? error : new Error(String(error)));
    } finally {
      clearTimeout(timeout);
    }
  };

  close() {
    this.frames.close();
  }
}
