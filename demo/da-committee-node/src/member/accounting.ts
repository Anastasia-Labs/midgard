import type { DaBlobRef } from "@al-ft/midgard-core/da-messages";

import type { BlobCheckResult } from "../da/blob-check.js";
import {
  type AccountedBlock,
  type Block,
  type Entry,
  ProducerAccount,
  type Room,
} from "./producer-account.js";

/** Why the accounting refused a block: it names a blob that broke a
 * per-blob rule, or a blob whose length is not the one its manifest gives. */
export type AccountingRefusal = "blob_refused" | "blob_length_mismatch";

/** What the accounting tells the member to do. */
export interface AccountingEffects {
  /** The accounting refused the block. Not called for `reject`. */
  rejected(block: AccountedBlock, reason: AccountingRefusal): void;
  /** Ask peers for the blob; `manifestOrder` as the network's `want`. */
  want(blobId: Buffer, manifestOrder: number | undefined): void;
  unwant(blobId: Buffer): void;
  /** Every blob of the block passed its checks. */
  complete(block: AccountedBlock): void;
  /** The member stops keeping these blobs: their files go by the deleting
   * rule. */
  release(blobIds: readonly Buffer[]): void;
}

const keyOf = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

/**
 * The member's account of blobs it has not signed for and of blocks it does
 * not hold, per producer. It does no I/O: it reports what to ask the
 * network for, which blocks are complete and which blob files it stops
 * keeping, through `effects`. Each blob is charged to one producer, whose
 * bounds it counts against. The blobs wanted are those that will fit, the
 * earliest manifest's first, then offered ones by offer.
 */
export class BlobAccounting {
  readonly #effects: AccountingEffects;
  readonly #producers = new Map<string, ProducerAccount>();
  readonly #entries = new Map<string, Entry>();
  /** Every block in memory, oldest manifest first. */
  readonly #blocks = new Map<string, Block>();
  readonly #asked = new Set<Entry>();
  #nextOrder = 0;
  #released: Buffer[] = [];
  #completed: Block[] = [];

  constructor(effects: AccountingEffects) {
    this.#effects = effects;
  }

  /** Whether the member keeps the blob's file: an offer or a block in
   * memory names it, or it is an unsigned blob the member holds, and it is
   * not bad. A block names its blobs from its manifest until it leaves. */
  isNamed(blobId: Uint8Array): boolean {
    const entry = this.#entries.get(keyOf(blobId));
    return entry !== undefined && entry.state !== "bad";
  }

  /** The block in memory with this header hash. */
  block(headerHash: Uint8Array): AccountedBlock | undefined {
    return this.#blocks.get(keyOf(headerHash));
  }

  /** Updates the commit clock of a matching in-flight manifest before signing. */
  updateBlockTime(
    headerHash: Uint8Array,
    manifestBytes: Uint8Array,
    blockTimeMs: bigint,
    blockSlot: bigint,
  ): void {
    const existing = this.#blocks.get(keyOf(headerHash));
    if (
      existing === undefined ||
      (existing.state !== "opening" &&
        existing.state !== "collecting" &&
        existing.state !== "waiting") ||
      !Buffer.from(existing.manifest).equals(manifestBytes)
    )
      return;
    existing.blockTimeMs = blockTimeMs;
    existing.blockSlot = blockSlot;
  }

  /** An accepted offer. A blob held, already offered or charged to another
   * producer is left as it is. */
  offer(producerId: string, refs: readonly DaBlobRef[]): void {
    const producer = this.#producer(producerId);
    for (const ref of refs) {
      const key = keyOf(ref.blobId);
      const entry =
        this.#entries.get(key) ?? this.#entry(ref.blobId, key, producer);
      if (
        entry.producer === producer &&
        entry.state === "unheld" &&
        !entry.offered
      ) {
        const forgotten = producer.remember(entry);
        if (forgotten !== undefined) {
          this.#unnamed(forgotten);
        }
      }
    }
    this.#finish();
  }

  /**
   * An accepted manifest: the block is `opening` and names its blobs from
   * now on, but wants none yet. `undefined` when the block is in memory
   * already or the producer has no room for another.
   */
  open(
    producerId: string,
    block: Omit<AccountedBlock, "state">,
  ): AccountedBlock | undefined {
    const key = keyOf(block.headerHash);
    const producer = this.#producer(producerId);
    if (this.#blocks.has(key) || !producer.canOpen()) {
      return undefined;
    }
    const opened: Block = {
      ...block,
      key,
      producer,
      order: this.#nextOrder++,
      state: "opening",
    };
    this.#blocks.set(key, opened);
    producer.blocks.set(key, opened);
    for (const ref of opened.blobs) {
      const blobKey = keyOf(ref.blobId);
      const entry =
        this.#entries.get(blobKey) ??
        this.#entry(ref.blobId, blobKey, producer);
      entry.blocks.add(opened);
    }
    this.#finish();
    return opened;
  }

  /** The block's blobs the member does not hold. */
  unheldOf(block: AccountedBlock): Buffer[] {
    return block.blobs
      .map((ref) => this.#entries.get(keyOf(ref.blobId))!)
      .filter((entry) => entry.state === "unheld")
      .map((entry) => entry.id);
  }

  /**
   * An opening block has no row: it is `collecting`, or `rejected` when it
   * names a bad blob. `onFile` are its blobs found in files, which are taken
   * like blobs that arrive; returns those taken, whose checks the caller
   * runs. Nothing for a block no longer opening.
   */
  collect<Ref extends DaBlobRef>(
    block: AccountedBlock,
    onFile: readonly Ref[],
  ): readonly Ref[] {
    const collected = this.#blocks.get(keyOf(block.headerHash));
    if (collected?.state !== "opening") {
      return [];
    }
    collected.state = "collecting";
    let taken: Ref[] = [];
    if (this.#entriesOf(collected).some((entry) => entry.state === "bad")) {
      this.#reject(collected, "blob_refused");
    } else {
      taken = onFile.filter((ref) => this.#take(ref.blobId, ref.byteLength));
      this.#tryComplete(collected);
    }
    this.#finish();
    return taken;
  }

  /**
   * A whole copy of a blob arrived from the network. True when the member
   * takes it: it then writes it, checks it and reports `checked`. False
   * when the blob is not wanted any more or does not fit the quota; the
   * network has forgotten it either way.
   */
  arrived(blobId: Uint8Array, byteLength: number): boolean {
    const entry = this.#entries.get(keyOf(blobId));
    if (this.#take(blobId, byteLength)) {
      this.#finish();
      return true;
    }
    if (entry?.asked !== undefined && entry.state === "unheld") {
      entry.asked = undefined;
      this.#asked.delete(entry);
    }
    return false;
  }

  /** The checks of a taken blob ended: its leaves, or `undefined` for a blob
   * that broke a per-blob rule. A bad blob rejects the blocks that name it. */
  checked(blobId: Uint8Array, leaves: BlobCheckResult | undefined): void {
    const entry = this.#entries.get(keyOf(blobId));
    if (entry?.state !== "checking") {
      return;
    }
    if (leaves === undefined) {
      entry.state = "bad";
      this.#released.push(entry.id);
      for (const block of [...entry.blocks]) {
        if (block.state === "collecting") {
          this.#reject(block, "blob_refused");
        }
      }
    } else {
      entry.state = "passed";
      entry.leaves = leaves;
      for (const block of entry.blocks) {
        this.#tryComplete(block);
      }
    }
    this.#finish();
  }

  /** The leaves of a complete block's blobs, in manifest order. */
  leavesOf(block: AccountedBlock): BlobCheckResult[] {
    return block.blobs.map(
      (ref) => this.#entries.get(keyOf(ref.blobId))!.leaves!,
    );
  }

  /** The per-header check refused a completing block. */
  reject(block: AccountedBlock): void {
    const rejected = this.#live(block);
    if (rejected !== undefined) {
      this.#reject(rejected);
      this.#finish();
    }
  }

  /** A completing block waits for the DA parameters to match. */
  wait(block: AccountedBlock): void {
    const waiting = this.#live(block);
    if (waiting?.state === "completing") {
      waiting.state = "waiting";
    }
  }

  /** The waiting blocks, oldest manifest first, now completing again. */
  resume(): AccountedBlock[] {
    const resumed = [...this.#blocks.values()].filter(
      (block) => block.state === "waiting",
    );
    for (const block of resumed) {
      block.state = "completing";
    }
    return resumed;
  }

  /** The member holds the block now: it leaves memory, and so do its blobs
   * and their leaves unless another block in memory names them. */
  held(block: AccountedBlock): void {
    const held = this.#live(block);
    if (held === undefined) {
      return;
    }
    this.#forgetBlock(held);
    for (const entry of this.#entriesOf(held)) {
      entry.blocks.delete(held);
      if (entry.blocks.size === 0) {
        // Retention may have dropped the last row during the hold's file
        // moves, keeping the file for this name. Release it like any other
        // last name. The member rechecks committed references off the signing path.
        this.#remove(entry);
      }
    }
    this.#finish();
  }

  /** The block leaves memory without being held. Its blobs the member holds
   * stay, named by no block; the others go unless something names them. */
  drop(block: AccountedBlock): void {
    const dropped = this.#live(block);
    if (dropped !== undefined) {
      this.#drop(dropped);
      this.#finish();
    }
  }

  /** Blocks at or below the follower's prune boundary can no longer land:
   * every one in memory but a completing one leaves, which its hold will
   * refuse. */
  prunedThrough(boundary: bigint): void {
    for (const block of [...this.#blocks.values()]) {
      if (block.blockSlot <= boundary && block.state !== "completing") {
        this.#drop(block);
      }
    }
    this.#finish();
  }

  #producer(id: string): ProducerAccount {
    let producer = this.#producers.get(id);
    if (producer === undefined) {
      producer = new ProducerAccount();
      this.#producers.set(id, producer);
    }
    return producer;
  }

  #entry(blobId: Uint8Array, key: string, producer: ProducerAccount): Entry {
    const entry: Entry = {
      id: Buffer.from(blobId),
      key,
      producer,
      state: "unheld",
      offered: false,
      blocks: new Set(),
      byteLength: 0,
      leaves: undefined,
      asked: undefined,
    };
    this.#entries.set(key, entry);
    return entry;
  }

  #entriesOf(block: Block): Entry[] {
    return block.blobs.map((ref) => this.#entries.get(keyOf(ref.blobId))!);
  }

  #live(block: AccountedBlock): Block | undefined {
    const live = this.#blocks.get(keyOf(block.headerHash));
    return live === block ? live : undefined;
  }

  /** Takes an unheld blob's bytes if the quota lets it. */
  #take(blobId: Uint8Array, byteLength: number): boolean {
    const entry = this.#entries.get(keyOf(blobId));
    if (entry?.state !== "unheld") {
      return false;
    }
    const admitted = entry.producer.admit(entry);
    if (admitted === false) {
      return false;
    }
    if (admitted !== true) {
      this.#remove(admitted);
    }
    entry.state = "checking";
    entry.byteLength = byteLength;
    entry.offered = false;
    entry.producer.offered.delete(entry.key);
    entry.producer.stored.set(entry.key, entry);
    this.#unask(entry);
    return true;
  }

  #tryComplete(block: Block): void {
    if (block.state !== "collecting") {
      return;
    }
    let lengthsMatch = true;
    for (const ref of block.blobs) {
      const entry = this.#entries.get(keyOf(ref.blobId))!;
      if (entry.state !== "passed") return;
      if (ref.byteLength !== entry.byteLength) lengthsMatch = false;
    }
    if (!lengthsMatch) {
      this.#reject(block, "blob_length_mismatch");
      return;
    }
    block.state = "completing";
    this.#completed.push(block);
  }

  /** `refusal`: the accounting's own reason, reported to `rejected`. */
  #reject(block: Block, refusal?: AccountingRefusal): void {
    block.state = "rejected";
    this.#detach(block);
    if (refusal !== undefined) {
      this.#effects.rejected(block, refusal);
    }
  }

  #drop(block: Block): void {
    // A rejected block counts against the manifest quota, but has already
    // released its entries. Some may no longer be in the table at prune.
    if (block.state !== "rejected") this.#detach(block);
    this.#forgetBlock(block);
  }

  #detach(block: Block): void {
    for (const entry of this.#entriesOf(block)) {
      entry.blocks.delete(block);
      this.#unnamed(entry);
    }
  }

  #forgetBlock(block: Block): void {
    block.state = "gone";
    this.#blocks.delete(block.key);
    block.producer.blocks.delete(block.key);
  }

  /** An unheld blob nothing names any more leaves the table. */
  #unnamed(entry: Entry): void {
    if (entry.state === "unheld" && !entry.offered && entry.blocks.size === 0) {
      this.#remove(entry);
    }
  }

  /** The blob leaves the table and its file goes by the deleting rule. */
  #remove(entry: Entry): void {
    this.#forgetEntry(entry);
    this.#released.push(entry.id);
  }

  #forgetEntry(entry: Entry): void {
    this.#entries.delete(entry.key);
    entry.producer.offered.delete(entry.key);
    entry.producer.stored.delete(entry.key);
    this.#unask(entry);
  }

  #unask(entry: Entry): void {
    if (entry.asked !== undefined) {
      entry.asked = undefined;
      this.#asked.delete(entry);
      this.#effects.unwant(entry.id);
    }
  }

  /** Tells the network what is wanted now, then what to release and which
   * blocks are complete. */
  #finish(): void {
    const wanted = this.#wanted();
    for (const entry of [...this.#asked]) {
      if (!wanted.has(entry)) {
        this.#unask(entry);
      }
    }
    for (const [entry, order] of wanted) {
      const asked = entry.asked;
      if (
        asked === undefined ||
        (order !== undefined && (asked.order ?? Infinity) > order)
      ) {
        entry.asked = { order };
        this.#asked.add(entry);
        this.#effects.want(entry.id, order);
      }
    }
    const released = this.#released;
    this.#released = [];
    if (released.length > 0) {
      this.#effects.release(released);
    }
    const completed = this.#completed;
    this.#completed = [];
    for (const block of completed) {
      this.#effects.complete(block);
    }
  }

  /** The unheld blobs that will fit, each with the place of the earliest
   * unsigned block naming it, in the order to ask for them. */
  #wanted(): Map<Entry, number | undefined> {
    const room = new Map<ProducerAccount, Room>();
    for (const producer of this.#producers.values()) {
      room.set(producer, producer.room());
    }
    const wanted = new Map<Entry, number | undefined>();
    const consider = (entry: Entry, order: number | undefined) => {
      if (entry.state !== "unheld" || wanted.has(entry)) {
        return;
      }
      const left = room.get(entry.producer)!;
      if (
        left.quota > 0 ||
        (left.hard > 0 && entry.producer.namedByOldest(entry))
      ) {
        wanted.set(entry, order);
        left.quota -= 1;
        left.hard -= 1;
      }
    };
    for (const block of this.#blocks.values()) {
      // A completing or waiting block already has every blob.
      if (block.state === "collecting") {
        for (const entry of this.#entriesOf(block)) {
          consider(entry, block.order);
        }
      }
    }
    for (const producer of this.#producers.values()) {
      for (const entry of producer.offered.values()) {
        consider(entry, undefined);
      }
    }
    return wanted;
  }
}
