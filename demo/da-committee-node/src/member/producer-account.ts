import {
  DA_BLOCK_MAX_BLOBS,
  DA_PRODUCER_MAX_OFFERED_IDS,
  DA_PRODUCER_MAX_OPEN_BLOCKS,
  DA_PRODUCER_MAX_UNSIGNED_BLOBS,
} from "@al-ft/midgard-core/da-blob";
import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";

import type { BlobCheckResult } from "../da/blob-check.js";

/** The most unsigned blobs a producer can make a member hold: the quota,
 * and past it the blobs of that producer's oldest unsigned block. */
export const PRODUCER_MAX_HELD_BLOBS =
  DA_PRODUCER_MAX_UNSIGNED_BLOBS + DA_BLOCK_MAX_BLOBS;

/**
 * Where a block the member does not hold stands:
 * - `opening`: its manifest was accepted and the member looks for its row
 *   and for its blob files;
 * - `collecting`: its blobs arrive;
 * - `completing`: every blob passed; the per-header check, the commitment
 *   and the hold run;
 * - `waiting`: complete while the DA parameters do not match;
 * - `rejected`: a blob failed its checks, the manifest gave a wrong length,
 *   or the per-header check refused it;
 * - `gone`: it left memory.
 */
export type BlockState =
  | "opening"
  | "collecting"
  | "completing"
  | "waiting"
  | "rejected"
  | "gone";

/** A block in the member's memory, as the manifest gave it. */
export interface AccountedBlock {
  readonly headerHash: Buffer;
  readonly header: Uint8Array;
  readonly blockSlot: bigint;
  readonly blockTimeMs: bigint;
  /** The blobs in manifest order. */
  readonly blobs: readonly DaBlobRef[];
  /** The manifest as it was received. */
  readonly manifest: Uint8Array;
  readonly state: BlockState;
}

export type Block = AccountedBlock & {
  readonly key: string;
  readonly producer: ProducerAccount;
  /** The place of its manifest among those accepted, lower first. */
  readonly order: number;
  blockSlot: bigint;
  blockTimeMs: bigint;
  state: BlockState;
};

/** An unsigned blob: `unheld` until its bytes are taken, then `checking`,
 * then `passed` with its leaves or `bad`. */
export type Entry = {
  readonly id: Buffer;
  readonly key: string;
  /** The producer whose offer or manifest named it first. */
  readonly producer: ProducerAccount;
  state: "unheld" | "checking" | "passed" | "bad";
  /** An offer names it and it is not held. */
  offered: boolean;
  /** The blocks in memory that name it, apart from rejected ones. */
  readonly blocks: Set<Block>;
  byteLength: number;
  leaves: BlobCheckResult | undefined;
  /** The order the network was last asked with, while it is wanted. */
  asked: { order: number | undefined } | undefined;
};

/** A block that still needs blobs or is being signed. */
export const isUnsigned = (block: Block): boolean =>
  block.state === "collecting" ||
  block.state === "completing" ||
  block.state === "waiting";

/** A blob held and checked that no block in memory names. */
const evictable = (entry: Entry): boolean =>
  (entry.state === "passed" || entry.state === "bad") &&
  entry.blocks.size === 0;

/** How many more unheld blobs of a producer fit: under the quota, and under
 * the hard bound that only its oldest unsigned block's blobs may reach. */
export type Room = { quota: number; hard: number };

/**
 * One producer's blocks in a member's memory and the unsigned blobs charged
 * to it, with the bounds on them: `DA_PRODUCER_MAX_OPEN_BLOCKS` blocks,
 * `DA_PRODUCER_MAX_OFFERED_IDS` offered ids it does not hold, and
 * `DA_PRODUCER_MAX_UNSIGNED_BLOBS` held blobs. One past the quota evicts the
 * oldest held blob no block names, by arrival; with none, only the blobs of
 * the oldest unsigned block are taken, up to `PRODUCER_MAX_HELD_BLOBS`.
 */
export class ProducerAccount {
  /** Its blocks in memory, oldest manifest first. */
  readonly blocks = new Map<string, Block>();
  /** Offered ids it does not hold, oldest offer first. */
  readonly offered = new Map<string, Entry>();
  /** The unsigned blobs it holds, by local arrival. */
  readonly stored = new Map<string, Entry>();

  /** Whether another block fits in memory. */
  canOpen(): boolean {
    return this.blocks.size < DA_PRODUCER_MAX_OPEN_BLOCKS;
  }

  /** Remembers an offered blob it does not hold; returns the oldest offered
   * one it forgets past the bound. */
  remember(entry: Entry): Entry | undefined {
    entry.offered = true;
    this.offered.set(entry.key, entry);
    if (this.offered.size <= DA_PRODUCER_MAX_OFFERED_IDS) {
      return undefined;
    }
    const [oldest] = this.offered.values();
    this.offered.delete(oldest!.key);
    oldest!.offered = false;
    return oldest;
  }

  /** Whether `entry` fits as one more held blob: `true`, the blob to evict
   * for it, or `false`. */
  admit(entry: Entry): Entry | boolean {
    if (this.stored.size < DA_PRODUCER_MAX_UNSIGNED_BLOBS) {
      return true;
    }
    for (const candidate of this.stored.values()) {
      if (evictable(candidate)) {
        return candidate;
      }
    }
    return (
      this.stored.size < PRODUCER_MAX_HELD_BLOBS && this.namedByOldest(entry)
    );
  }

  /** Whether the oldest unsigned block names `entry`. */
  namedByOldest(entry: Entry): boolean {
    for (const block of this.blocks.values()) {
      if (isUnsigned(block)) {
        return entry.blocks.has(block);
      }
    }
    return false;
  }

  room(): Room {
    let evictions = 0;
    for (const entry of this.stored.values()) {
      evictions += Number(evictable(entry));
    }
    const { size } = this.stored;
    return {
      quota: Math.max(0, DA_PRODUCER_MAX_UNSIGNED_BLOBS - size) + evictions,
      hard: Math.max(0, PRODUCER_MAX_HELD_BLOBS - size) + evictions,
    };
  }
}
