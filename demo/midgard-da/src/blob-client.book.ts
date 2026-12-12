import {
  DA_BLOCK_MAX_BLOBS,
  DA_SEQUENCER_BACKPRESSURE_BLOBS,
  DaBlobCutter,
  daBlobId,
  type DaCutList,
  type DaEntry,
  encodeDaEntry,
  encodeDaEntryList,
  MAX_COMMIT_BLOCKS,
} from "@al-ft/midgard-core/da-blob";

import { DaError } from "./errors.js";

/** A transaction as the sequencer accepted it: its id and its bytes. */
export type DaBlobClientTransaction = {
  readonly id: Uint8Array;
  readonly bytes: Uint8Array;
};

/** A closed transaction list, in offer order. The digest commits to the
 * full canonical entries, including the witnesses. */
export type DaTransactionCut = {
  readonly count: number;
  readonly digest: Uint8Array;
  readonly byteLength: number;
};

/** A closed blob that no sealed block lists yet. */
export type DaBookBlob = {
  readonly id: Buffer;
  readonly byteLength: number;
  /** SHA-256 of the uncompressed canonical list, including witness bytes. */
  readonly digest: Buffer;
  readonly traceCount?: number;
  /** Hex ids of its transactions. */
  readonly txIds: readonly string[];
};

/** An entry list closed from a single selection. */
export type DaBookList = {
  readonly inner: Buffer;
  readonly traceCount?: number;
  readonly txIds: readonly string[];
};

/** What a block is made of, as the book decided at seal. */
export type DaSealCut = {
  /** Closed blobs the block lists, in the order they were cut. */
  readonly listed: readonly DaBookBlob[];
  /** Unused offers from this selection. */
  readonly dropped: readonly DaBookBlob[];
  /** Entry lists of the block's new blobs, listed after `listed`. */
  readonly lists: readonly Buffer[];
};

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

const transactionEntry = (tx: DaBlobClientTransaction): Uint8Array =>
  encodeDaEntry({ kind: "transaction", tx: tx.bytes });

/**
 * The sequencer's blobs before seal: the open entry list that accepted
 * transactions are appended to, and the closed blobs no sealed block lists.
 * No I/O: the caller writes, offers and deletes the files.
 */
export class DaCutBook {
  #open = new DaBlobCutter();
  #trace = new DaBlobCutter();
  #openTxIds: string[] = [];
  readonly #closed = new Map<string, DaBookBlob>();
  /** Closed blobs no sealed block lists. */
  get closedCount(): number {
    return this.#closed.size;
  }

  transactionCuts(): DaTransactionCut[] {
    const cuts: DaTransactionCut[] = [];
    for (const blob of this.#closed.values()) {
      if (blob.traceCount === undefined)
        cuts.push({
          count: blob.txIds.length,
          digest: blob.digest,
          byteLength: blob.byteLength,
        });
    }
    return cuts;
  }

  holds(blobId: Uint8Array): boolean {
    return this.#closed.has(hex(blobId));
  }

  /** Closes the open list when the next entry does not fit. */
  append(tx: DaBlobClientTransaction): DaBookList | undefined {
    const txId = hex(tx.id);
    const closed = this.#open.append(transactionEntry(tx));
    const list =
      closed === undefined ? undefined : this.#takeOpen(closed.inner);
    this.#openTxIds.push(txId);
    return list;
  }

  /** Closes the open list, if it holds anything. */
  close(): DaBookList | undefined {
    const closed = this.#open.close();
    return closed === undefined ? undefined : this.#takeOpen(closed.inner);
  }

  #takeOpen(inner: Buffer): DaBookList {
    const list = { inner, txIds: this.#openTxIds };
    this.#openTxIds = [];
    return list;
  }

  /** A trace has its own cutter so a changed state never invalidates an
   * already distributed transaction blob. Batches need not end on a cut. */
  *trace(entries: readonly DaEntry[], final: boolean): Generator<DaBookList> {
    const list = ({ inner, entries: cut }: DaCutList): DaBookList => ({
      inner,
      txIds: [],
      traceCount: cut.length,
    });
    for (const entry of entries) {
      const closed = this.#trace.append(encodeDaEntry(entry));
      if (closed !== undefined) yield list(closed);
    }
    if (final) {
      const closed = this.#trace.close();
      if (closed !== undefined) yield list(closed);
    }
  }

  /** Records a closed list once its blob is written. */
  add(
    { inner, ...selection }: DaBookList,
    id: Buffer,
    byteLength: number,
  ): DaBookBlob {
    const blob = { ...selection, id, byteLength, digest: daBlobId(inner) };
    this.#closed.set(hex(id), blob);
    return blob;
  }

  /** The next commit selects and offers its own prefix. A partial cut
   * changes every subsequent boundary, including those of untouched blobs. */
  retire(): DaBookBlob[] {
    const retired = [...this.#closed.values()];
    this.#closed.clear();
    this.#trace = new DaBlobCutter();
    this.#open = new DaBlobCutter();
    this.#openTxIds = [];
    return retired;
  }

  /** List each fully covered offer once. Recut the rest from the final
   * bytes, or the whole block if reuse would exceed the blob count. */
  cutForSeal(
    transactions: readonly DaBlobClientTransaction[],
    entries: readonly DaEntry[],
  ): DaSealCut {
    const inBlock = new Map<string, Uint8Array>();
    const txIds = transactions.map((tx) => {
      const id = hex(tx.id);
      inBlock.set(id, tx.bytes);
      return id;
    });
    const covered = new Set<string>();
    const listable = ({ txIds: ids, digest }: DaBookBlob) => {
      if (ids.some((id) => !inBlock.has(id) || covered.has(id))) return false;
      // A restarted port can append an already offered prefix again.
      if (new Set(ids).size !== ids.length) return false;
      // A transaction id commits to the body alone. Bind the witnesses
      // too, in offer order even if the final selection was reordered.
      const inner = encodeDaEntryList(
        ids.map((id) => ({ kind: "transaction", tx: inBlock.get(id)! })),
      );
      return daBlobId(inner).equals(digest);
    };
    let listed: DaBookBlob[] = [];
    const dropped: DaBookBlob[] = [];
    // A replacement parent can change a trace without changing any tx id.
    // Only consume a contiguous prefix of the final paired trace. An open
    // tail, skipped batch or stale offer is recut from the seal itself.
    const first = entries.findIndex(
      (entry) =>
        entry.kind === "transitionStep" || entry.kind === "eventToStep",
    );
    let cursor = first;
    for (const blob of this.retire()) {
      if (blob.traceCount !== undefined) {
        const end = cursor + blob.traceCount;
        if (
          cursor >= 0 &&
          end <= entries.length &&
          daBlobId(encodeDaEntryList(entries.slice(cursor, end))).equals(
            blob.digest,
          )
        ) {
          listed.push(blob);
          cursor = end;
        } else {
          dropped.push(blob);
        }
        continue;
      }
      if (listable(blob)) {
        listed.push(blob);
        for (const id of blob.txIds) covered.add(id);
      } else {
        dropped.push(blob);
      }
    }

    // Feed the cutter directly. A block can contain many thousands of
    // entries. Keep only the open list's individual encodings in memory.
    const rest = () => {
      const cutter = new DaBlobCutter();
      const lists: Buffer[] = [];
      const append = (entry: Uint8Array) => {
        const closed = cutter.append(entry);
        if (closed !== undefined) lists.push(closed.inner);
      };
      for (const [index, tx] of transactions.entries()) {
        if (!covered.has(txIds[index]!)) append(transactionEntry(tx));
      }
      for (const [index, entry] of entries.entries()) {
        if (index < first || index >= cursor) append(encodeDaEntry(entry));
      }
      const last = cutter.close();
      if (last !== undefined) lists.push(last.inner);
      return lists;
    };
    let lists = rest();
    if (listed.length + lists.length > DA_BLOCK_MAX_BLOBS) {
      dropped.push(...listed);
      listed = [];
      covered.clear();
      cursor = first;
      lists = rest();
    }
    if (listed.length + lists.length === 0) {
      lists.push(new DaBlobCutter().closeOrEmpty().inner);
    }

    return { listed, dropped, lists };
  }
}

/** Selection boundaries are local. A shared file and one early offer can
 * serve the tail of one selection and the head of the next. */
export class DaCutQueue {
  readonly #books = [new DaCutBook()];
  readonly #consumed = new Set<string>();
  readonly #waiting = new Map<string, DaBookBlob>();

  get current(): DaCutBook {
    return this.#books.at(-1)!;
  }

  get closedCount(): number {
    return this.#books.reduce((n, book) => n + book.closedCount, 0);
  }

  atLimit(outstanding: number): boolean {
    return (
      this.current.closedCount >= DA_SEQUENCER_BACKPRESSURE_BLOBS ||
      outstanding >= DA_SEQUENCER_BACKPRESSURE_BLOBS * this.#books.length
    );
  }

  advance(): void {
    if (this.#books.length === MAX_COMMIT_BLOCKS || this.#consumed.size !== 0)
      throw new DaError(
        "invalid_input",
        "Cannot extend a full append or one already sealing",
      );
    this.#books.push(new DaCutBook());
  }

  /** A stored header alone cannot distinguish a restarted selection from
   * a repeated seal in the current append. Remember only the retired prefix. */
  take(header: string): DaCutBook {
    if (this.#consumed.has(header)) return new DaCutBook();
    if (this.#books.length === 1) {
      this.#consumed.clear();
      return this.current;
    }
    this.#consumed.add(header);
    return this.#books.shift()!;
  }

  #holds(id: Uint8Array): boolean {
    return this.#books.some((book) => book.holds(id));
  }

  add(list: DaBookList, id: Buffer, byteLength: number): void {
    const shared = this.#holds(id);
    const blob = this.current.add(list, id, byteLength);
    if (!shared) this.#waiting.set(hex(id), blob);
  }

  /** Only the original network allowance can be advertised ahead of
   * manifests, even when later selections have locally closed blobs. */
  takeWaiting(outstanding: number): DaBookBlob[] {
    const early = outstanding - this.#waiting.size;
    const room = Math.max(0, DA_SEQUENCER_BACKPRESSURE_BLOBS - early);
    if (room === 0) return [];
    const offers = [...this.#waiting.values()].slice(0, room);
    for (const blob of offers) this.#waiting.delete(hex(blob.id));
    return offers;
  }

  /** Any listed blob not offered early is advertised with its manifest. */
  takeDeferred(blob: DaBookBlob): boolean {
    return this.#waiting.delete(hex(blob.id));
  }

  drop(blob: DaBookBlob): boolean {
    if (this.#holds(blob.id)) return false;
    this.#waiting.delete(hex(blob.id));
    return true;
  }

  discard(): void {
    this.#books.splice(0, this.#books.length, new DaCutBook());
    this.#consumed.clear();
    this.#waiting.clear();
  }
}
