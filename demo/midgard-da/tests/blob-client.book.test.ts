import { randomBytes } from "node:crypto";

import {
  DA_BLOB_CLOSE_INNER_BYTES,
  DA_BLOCK_MAX_BLOBS,
  type DaEntry,
  decodeDaEntryList,
} from "@al-ft/midgard-core/da-blob";
import { describe, expect, it } from "vitest";

import {
  type DaBlobClientTransaction,
  type DaBookBlob,
  DaCutBook,
} from "../src/blob-client.book.js";

const tx = (byteLength = 64): DaBlobClientTransaction => ({
  id: randomBytes(32),
  bytes: randomBytes(byteLength),
});

const hex = (bytes: Uint8Array) => Buffer.from(bytes).toString("hex");

/** Appends the transactions, closes the list and records it as a blob. */
const early = (
  book: DaCutBook,
  transactions: readonly DaBlobClientTransaction[],
): DaBookBlob => {
  for (const one of transactions) {
    expect(book.append(one)).toBeUndefined();
  }
  const list = book.close()!;
  return book.add(list, randomBytes(32), list.inner.length);
};

/** The transaction bytes and entries a list holds, as hex, in order. */
const contents = (inner: Uint8Array): string[] =>
  decodeDaEntryList(inner).map((entry) =>
    entry.kind === "transaction"
      ? hex(entry.tx)
      : `${entry.kind}:${hex(entry.key)}`,
  );

const txHex = (transactions: readonly DaBlobClientTransaction[]) =>
  transactions.map((one) => hex(one.bytes));

const withdrawal: DaEntry = {
  kind: "withdrawal",
  key: Buffer.alloc(8, 1),
  value: Buffer.alloc(8, 2),
};

describe("DaCutBook", () => {
  it("closes a list when the next transaction would not fit, with the ids of what it holds", () => {
    const book = new DaCutBook();
    const big = Math.floor(DA_BLOB_CLOSE_INNER_BYTES / 2.5);
    const [t1, t2, t3] = [tx(big), tx(big), tx(big)];

    expect(book.append(t1)).toBeUndefined();
    expect(book.append(t2)).toBeUndefined();
    const closed = book.append(t3)!;

    expect(closed.txIds).toEqual([hex(t1.id), hex(t2.id)]);
    expect(contents(closed.inner)).toEqual(txHex([t1, t2]));
    expect(book.close()!.txIds).toEqual([hex(t3.id)]);
    expect(book.close()).toBeUndefined();
  });

  it("lists a blob made early whose transactions are all in the block, and cuts only the rest", () => {
    const book = new DaCutBook();
    const [t1, t2, t3] = [tx(), tx(), tx()];
    const made = early(book, [t1, t2]);

    const cut = book.cutForSeal([t2, t3, t1], [withdrawal]);

    expect(cut.listed).toEqual([made]);
    expect(cut.dropped).toEqual([]);
    expect(cut.lists.map(contents)).toEqual([
      [...txHex([t3]), `withdrawal:${hex(withdrawal.key)}`],
    ]);
    expect(book.closedCount).toBe(0);
  });

  it("drops a blob holding a transaction outside the block and cuts the block's transactions again", () => {
    const book = new DaCutBook();
    const [t1, t2, outside] = [tx(), tx(), tx()];
    const mixed = early(book, [t1, outside]);

    const cut = book.cutForSeal([t1, t2], []);

    expect(cut.listed).toEqual([]);
    expect(cut.dropped).toEqual([mixed]);
    expect(cut.lists.map(contents)).toEqual([txHex([t1, t2])]);
    expect(book.closedCount).toBe(0);
  });

  it("retires unused closed and open offers when only events make the block", () => {
    const book = new DaCutBook();
    const closed = early(book, [tx()]);
    book.append(tx());

    const cut = book.cutForSeal([], [withdrawal]);

    expect(cut.listed).toEqual([]);
    expect(cut.dropped).toEqual([closed]);
    expect(cut.lists.map(contents)).toEqual([
      [`withdrawal:${hex(withdrawal.key)}`],
    ]);
    expect(book.closedCount).toBe(0);
    expect(book.close()).toBeUndefined();
  });

  it("cuts a transaction it never saw", () => {
    const book = new DaCutBook();
    const unseen = tx();

    const cut = book.cutForSeal([unseen], []);

    expect(cut.listed).toEqual([]);
    expect(cut.lists.map(contents)).toEqual([txHex([unseen])]);
  });

  it("lists a transaction that two early blobs hold once, and drops the second blob", () => {
    const book = new DaCutBook();
    const [t1, t2, t3] = [tx(), tx(), tx()];
    const first = early(book, [t1, t2]);
    const second = early(book, [t2, t3]);

    const cut = book.cutForSeal([t1, t2, t3], []);

    expect(cut.listed).toEqual([first]);
    expect(cut.dropped).toEqual([second]);
    expect(cut.lists.map(contents)).toEqual([txHex([t3])]);
  });

  it("makes a block with no entries one blob with an empty list", () => {
    const cut = new DaCutBook().cutForSeal([], []);

    expect(cut.listed).toEqual([]);
    expect(cut.lists.map(contents)).toEqual([[]]);
  });

  it("cuts the block's transactions in the open list again and discards the list", () => {
    const book = new DaCutBook();
    const [t1, t2, outside] = [tx(), tx(), tx()];
    book.append(t1);
    book.append(outside);

    const cut = book.cutForSeal([t1, t2], []);

    expect(cut.lists.map(contents)).toEqual([txHex([t1, t2])]);
    expect(book.close()).toBeUndefined();
  });

  it.each([
    { early: DA_BLOCK_MAX_BLOBS - 1, afresh: false },
    { early: DA_BLOCK_MAX_BLOBS, afresh: true },
  ])(
    "with $early blobs made early and one transaction more, cuts afresh: $afresh",
    ({ early: count, afresh }) => {
      const book = new DaCutBook();
      const transactions = Array.from({ length: count }, () => tx());
      const made = transactions.map((one) => early(book, [one]));
      const unseen = tx();

      const cut = book.cutForSeal([...transactions, unseen], []);

      expect(cut.lists).toHaveLength(1);
      if (afresh) {
        expect(cut.listed).toEqual([]);
        expect(cut.dropped).toEqual(made);
        expect(contents(cut.lists[0]!)).toEqual(
          txHex([...transactions, unseen]),
        );
      } else {
        expect(cut.listed).toEqual(made);
        expect(cut.dropped).toEqual([]);
        expect(contents(cut.lists[0]!)).toEqual(txHex([unseen]));
      }
      expect(book.closedCount).toBe(0);
    },
  );
});
