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
  /** The digest covers the exact entry encodings, including both roots. */
  readonly trace?: { readonly count: number; readonly digest: Buffer };
  /** Hex ids of its transactions. */
  readonly txIds: readonly string[];
  /** The largest acceptance number of its transactions. */
  readonly last: number;
};

/** An entry list closed from accepted transactions, with their hex ids and
 * the largest acceptance number among them. */
export type DaBookList = {
  readonly inner: Buffer;
  readonly trace?: DaBookBlob["trace"];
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

/** Cuts encoded entries into lists, closing the last one. */
const cutAll = (entries: Iterable<Uint8Array>): Buffer[] => {
  const cutter = new DaBlobCutter();
  const lists: Buffer[] = [];
  for (const entry of entries) {
    const closed = cutter.append(entry);
    if (closed !== undefined) {
      lists.push(closed.inner);
    }
  }
  const last = cutter.close();
  return last === undefined ? lists : [...lists, last.inner];
};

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
      trace: { count: cut.length, digest: daBlobId(inner) },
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
  add(blob: DaBookBlob): void {
    this.#closed.set(hex(blob.id), blob);
  }

  /**
   * Decides the blobs of a block and takes the closed blobs it lists or
   * drops out of the book.
   *
   * A closed blob is listed when every transaction in it is in the block
   * and no blob listed before it holds one of them; one holding a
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
    const inBlock = new Set(transactions.map((tx) => hex(tx.id)));
    let newest = -1;
    for (const id of inBlock) {
      newest = Math.max(newest, this.#numbers.get(id) ?? -1);
    }
    const covered = new Set<string>();
    const listable = (txIds: readonly string[]) =>
      txIds.every((id) => inBlock.has(id) && !covered.has(id)) &&
      // A port can close after posting half a selection, before mark().
      // A restarted round may append that prefix again to the same list.
      new Set(txIds).size === txIds.length;
    const cover = (txIds: readonly string[]) => {
      for (const id of txIds) {
        covered.add(id);
      }
    };

    let listed: DaBookBlob[] = [];
    const dropped: DaBookBlob[] = [];
    // A replacement parent can change a trace without changing any tx id.
    // Only consume a contiguous prefix of the final paired trace. An open
    // tail, skipped batch or stale offer is recut from the seal itself.
    this.#trace = new DaBlobCutter();
    const first = entries.findIndex(
      (entry) =>
        entry.kind === "transitionStep" || entry.kind === "eventToStep",
    );
    let cursor = first;
    for (const blob of this.#closed.values()) {
      if (blob.trace !== undefined) {
        const end = cursor + blob.trace.count;
        if (
          cursor >= 0 &&
          end <= entries.length &&
          daBlobId(encodeDaEntryList(entries.slice(cursor, end))).equals(
            blob.trace.digest,
          )
        ) {
          listed.push(blob);
          cursor = end;
        } else {
          dropped.push(blob);
        }
        continue;
      }
      if (!blob.txIds.some((id) => inBlock.has(id))) {
        if (blob.last < newest) {
          dropped.push(blob);
        }
        continue;
      }
      if (listable(blob.txIds)) {
        listed.push(blob);
        cover(blob.txIds);
      } else {
        dropped.push(blob);
      }
    }
    for (const blob of [...listed, ...dropped]) {
      this.#closed.delete(hex(blob.id));
    }

    // The open list was never sent: its transactions in the block are cut
    // with the rest, and any others wait for their own seal.
    if (this.#openTxIds.some((id) => inBlock.has(id))) {
      this.close();
    }

    const rest = (skip: ReadonlySet<string>, remaining: readonly DaEntry[]) =>
      cutAll([
        ...transactions
          .filter((tx) => !skip.has(hex(tx.id)))
          .map(transactionEntry),
        ...remaining.map(encodeDaEntry),
      ]);
    let lists = rest(
      covered,
      first === cursor
        ? entries
        : [...entries.slice(0, first), ...entries.slice(cursor)],
    );
    if (listed.length + lists.length > DA_BLOCK_MAX_BLOBS) {
      dropped.push(...listed);
      listed = [];
      lists = rest(new Set(), entries);
    }
    if (listed.length + lists.length === 0) {
      lists.push(new DaBlobCutter().closeOrEmpty().inner);
    }

    // Numbers are in acceptance order, so those up to `newest` lead.
    for (const [id, number] of this.#numbers) {
      if (number > newest) {
        break;
      }
      this.#numbers.delete(id);
    }
    return { listed, dropped, lists };
  }
}
