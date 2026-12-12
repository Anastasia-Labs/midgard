import {
  DA_BLOCK_MAX_BLOBS,
  DaBlobCutter,
  daBlobId,
  type DaCutList,
  type DaEntry,
  encodeDaEntry,
  encodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";

/** A transaction as the sequencer accepted it: its id and its bytes. */
export type DaBlobClientTransaction = {
  readonly id: Uint8Array;
  readonly bytes: Uint8Array;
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
  /** The largest acceptance number of its transactions. */
  readonly last: number;
};

/** An entry list closed from accepted transactions, with their hex ids and
 * the largest acceptance number among them. */
export type DaBookList = {
  readonly inner: Buffer;
  readonly traceCount?: number;
  readonly txIds: readonly string[];
  readonly last: number;
};

/** What a block is made of, as the book decided at seal. */
export type DaSealCut = {
  /** Closed blobs the block lists, in the order they were cut. */
  readonly listed: readonly DaBookBlob[];
  /** Closed blobs that hold a transaction of the block and are not listed,
   * and those the block passes over: their files are deleted. */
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
  #openLast = -1;
  readonly #closed = new Map<string, DaBookBlob>();
  readonly #waiting = new Set<DaBookBlob>();
  /** Acceptance numbers by hex transaction id, in acceptance order, of the
   * transactions no sealed block has reached. */
  readonly #numbers = new Map<string, number>();
  #accepted = 0;

  /** Closed blobs no sealed block lists. */
  get closedCount(): number {
    return this.#closed.size;
  }

  holds(blobId: Uint8Array): boolean {
    return this.#closed.has(hex(blobId));
  }

  /** The acceptance number of a transaction: a transaction given again
   * keeps its first. */
  #number(txId: string): number {
    let number = this.#numbers.get(txId);
    if (number === undefined) {
      number = this.#accepted;
      this.#accepted += 1;
      this.#numbers.set(txId, number);
    }
    return number;
  }

  /** Numbers an accepted transaction that is skipped under backpressure. */
  skip(tx: DaBlobClientTransaction): void {
    this.#number(hex(tx.id));
  }

  /** Numbers an accepted transaction and appends `[0, tx]` to the open
   * list; returns the list it closed when the entry did not fit. */
  append(tx: DaBlobClientTransaction): DaBookList | undefined {
    const txId = hex(tx.id);
    const number = this.#number(txId);
    const closed = this.#open.append(transactionEntry(tx));
    const list =
      closed === undefined ? undefined : this.#takeOpen(closed.inner);
    this.#openTxIds.push(txId);
    this.#openLast = Math.max(this.#openLast, number);
    return list;
  }

  /** Closes the open list, if it holds anything. */
  close(): DaBookList | undefined {
    const closed = this.#open.close();
    return closed === undefined ? undefined : this.#takeOpen(closed.inner);
  }

  #takeOpen(inner: Buffer): DaBookList {
    const list = { inner, txIds: this.#openTxIds, last: this.#openLast };
    this.#openTxIds = [];
    this.#openLast = -1;
    return list;
  }

  /** A trace has its own cutter so a changed state never invalidates an
   * already distributed transaction blob. Batches need not end on a cut. */
  *trace(entries: readonly DaEntry[], final: boolean): Generator<DaBookList> {
    const list = ({ inner, entries: cut }: DaCutList): DaBookList => ({
      inner,
      txIds: [],
      last: -1,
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
    waitForPeer = false,
  ): DaBookBlob {
    const blob = { ...selection, id, byteLength, digest: daBlobId(inner) };
    this.#closed.set(hex(id), blob);
    if (waitForPeer) this.#waiting.add(blob);
    return blob;
  }

  /** Offers that closed offline and still belong to the book. */
  takeWaiting(): DaBookBlob[] {
    const waiting = [...this.#waiting];
    this.#waiting.clear();
    return waiting;
  }

  /** Both a first seal and a retry retire the selection. A retry already
   * has a manifest, so it never needs to encode or cut these entries. */
  retire(transactions: readonly DaBlobClientTransaction[]) {
    const inBlock = new Map<string, Uint8Array>();
    let newest = -1;
    const txIds = transactions.map((tx) => {
      const id = hex(tx.id);
      inBlock.set(id, tx.bytes);
      newest = Math.max(newest, this.#numbers.get(id) ?? -1);
      return id;
    });
    const retired: DaBookBlob[] = [];
    for (const [id, blob] of this.#closed) {
      if (
        blob.traceCount === undefined &&
        blob.last >= newest &&
        !blob.txIds.some((txId) => inBlock.has(txId))
      ) {
        continue;
      }
      this.#closed.delete(id);
      this.#waiting.delete(blob);
      retired.push(blob);
    }

    this.#trace = new DaBlobCutter();
    if (this.#openTxIds.some((id) => inBlock.has(id))) {
      this.#open = new DaBlobCutter();
      this.#openTxIds = [];
      this.#openLast = -1;
    }
    // Numbers are in acceptance order, so those up to `newest` lead.
    for (const [id, number] of this.#numbers) {
      if (number > newest) break;
      this.#numbers.delete(id);
    }
    return { txIds, inBlock, retired };
  }

  /**
   * Decides the blobs of a block and takes the closed blobs it lists or
   * drops out of the book.
   *
   * A closed blob is listed when every transaction in it is in the block
   * byte for byte and no blob listed before it holds one of them; one holding a
   * transaction of the block that is not listed is dropped.
   *
   * A closed blob holding none of the block's transactions is dropped too
   * when the block holds a transaction accepted after all of its own: the
   * block passes it over. Commit rounds take pending transactions in
   * acceptance order, so the blob's transactions were refused or held back,
   * and one that lands later is cut again at its seal: a wrong drop costs a
   * re-cut, never a wrong block. Acceptance is told by the number `append`
   * or `skip` gave a transaction; a block transaction with none (sealed
   * before its accept, or reached by an earlier seal and forgotten) tells
   * nothing, so a block with no numbered transaction passes over nothing.
   * The seal forgets the numbers up to the newest it reached.
   *
   * The open list is discarded when it holds a transaction of the block,
   * and stays open otherwise. Every transaction of the block no listed blob
   * holds is cut into new lists, then the entries. A block of nothing is one
   * empty list. A block that would pass DA_BLOCK_MAX_BLOBS drops every
   * closed blob it lists as well and is cut afresh.
   */
  cutForSeal(
    transactions: readonly DaBlobClientTransaction[],
    entries: readonly DaEntry[],
  ): DaSealCut {
    const { txIds, inBlock, retired } = this.retire(transactions);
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
    for (const blob of retired) {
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
