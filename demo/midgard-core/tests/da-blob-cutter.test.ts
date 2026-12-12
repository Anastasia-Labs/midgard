import { afterEach, describe, expect, it, vi } from "vitest";

import { encodeDaBlob } from "../src/da-blob.blob.js";
import {
  DA_BLOB_CLOSE_INNER_BYTES,
  DA_BLOB_MAX_BYTES,
} from "../src/da-blob.constants.js";
import { DaBlobCutter, type DaCutList } from "../src/da-blob.cutter.js";
import { decodeDaEntryList, encodeDaEntry } from "../src/da-blob.entries.js";
import {
  expectWireReason,
  prng,
  randomBytes,
  randomEntry,
} from "./da-blob.fixtures.js";

const CLOSE = DA_BLOB_CLOSE_INNER_BYTES;

/** Bytes of a canonical head whose argument is `value`. */
const headSize = (value: number) =>
  value < 24 ? 1 : value < 256 ? 2 : value < 65_536 ? 3 : 5;

/** A real encoded entry of exactly `size` bytes (at least 3). */
const entryOfSize = (size: number): Buffer => {
  for (const head of [1, 2, 3, 5]) {
    const tx = size - 2 - head;
    if (tx >= 0 && headSize(tx) === head) {
      return encodeDaEntry({ kind: "transaction", tx: Buffer.alloc(tx) });
    }
    const value = size - 3 - head;
    if (value >= 0 && headSize(value) === head) {
      return encodeDaEntry({
        kind: "withdrawal",
        key: Buffer.alloc(0),
        value: Buffer.alloc(value),
      });
    }
  }
  throw new Error(`no entry of ${size.toString()} bytes`);
};

const feed = (cutter: DaBlobCutter, entries: readonly Uint8Array[]) =>
  entries.flatMap((entry) => cutter.append(entry) ?? []);

describe("DaBlobCutter", () => {
  afterEach(() => {
    vi.restoreAllMocks();
  });

  it("closes only when the next entry would pass the close point", () => {
    const cutter = new DaBlobCutter();
    const first = entryOfSize(CLOSE - 1);
    expect(cutter.append(first)).toBeUndefined();
    expect(cutter.pendingInnerBytes).toBe(CLOSE);
    const next = entryOfSize(3);
    const closed = cutter.append(next);
    expect(closed?.inner.length).toBe(CLOSE);
    expect(closed?.entries).toHaveLength(1);
    expect(closed?.entries[0]).toBe(first);
    const rest = cutter.close();
    expect(rest?.entries).toHaveLength(1);
    expect(rest?.entries[0]).toBe(next);
  });

  it.each([
    [24, 2],
    [256, 3],
    [65_536, 5],
  ])(
    "counts the array head growing at %i entries to %i bytes",
    (count, head) => {
      const small = entryOfSize(3);
      const before = Array.from({ length: count - 1 }, () => small);
      const room = CLOSE - head - 3 * (count - 1);

      const fits = new DaBlobCutter();
      expect(feed(fits, [...before, entryOfSize(room)])).toEqual([]);
      const full = fits.close();
      expect(full?.inner.length).toBe(CLOSE);
      expect(decodeDaEntryList(full!.inner)).toHaveLength(count);

      const over = new DaBlobCutter();
      const closed = feed(over, [...before, entryOfSize(room + 1)]);
      expect(closed).toHaveLength(1);
      expect(closed[0]?.entries).toHaveLength(count - 1);
      expect(over.close()?.entries).toHaveLength(1);
    },
  );

  it("refuses an entry too large for an empty blob and keeps its list", async () => {
    const cutter = new DaBlobCutter();
    const kept = entryOfSize(3);
    cutter.append(kept);
    await expectWireReason(
      () => cutter.append(entryOfSize(CLOSE)),
      "entry_too_large",
    );
    expect(cutter.close()?.entries).toEqual([kept]);
    expect(new DaBlobCutter().append(entryOfSize(CLOSE - 1))).toBeUndefined();
  });

  it("closes the pending list on an explicit call and yields nothing when none is pending", () => {
    const cutter = new DaBlobCutter();
    expect(cutter.close()).toBeUndefined();
    const entries = [entryOfSize(10), entryOfSize(20)];
    feed(cutter, entries);
    const closed = cutter.close();
    expect(closed?.entries).toEqual(entries);
    expect(closed?.inner).toEqual(
      Buffer.concat([Buffer.from([0x82]), ...entries]),
    );
    expect(cutter.close()).toBeUndefined();
    expect(cutter.pendingInnerBytes).toBe(1);
  });

  it("gives the empty list only on the call a block with no entries makes", () => {
    const cutter = new DaBlobCutter();
    const empty = cutter.closeOrEmpty();
    expect(empty.entries).toEqual([]);
    expect(decodeDaEntryList(empty.inner)).toEqual([]);
    const entry = entryOfSize(5);
    cutter.append(entry);
    expect(cutter.closeOrEmpty().entries).toEqual([entry]);
  });

  it("over seeded random incompressible entries: keeps order, never passes the close point, closes only when full, and every list fits a blob", async () => {
    for (const seed of [1, 2, 3]) {
      const next = prng(seed);
      const encoded: Buffer[] = [];
      let total = 0;
      while (total < 3 * DA_BLOB_MAX_BYTES) {
        const entry =
          next() % 16 === 0
            ? encodeDaEntry({
                kind: "transaction",
                tx: randomBytes(next, next() % 300_000),
              })
            : encodeDaEntry(randomEntry(next, 400));
        encoded.push(entry);
        total += entry.length;
      }
      const cutter = new DaBlobCutter();
      const lists: { list: DaCutList; full: boolean }[] = [];
      encoded.forEach((entry, i) => {
        const closed = cutter.append(entry);
        if (closed !== undefined) {
          lists.push({ list: closed, full: true });
        }
        if (next() % 400 === 0 || i === encoded.length - 1) {
          const marked = cutter.close();
          if (marked !== undefined) {
            lists.push({ list: marked, full: false });
          }
        }
      });

      const flat = lists.flatMap(({ list }) => list.entries);
      expect(flat).toHaveLength(encoded.length);
      expect(flat.every((entry, i) => entry === encoded[i])).toBe(true);
      let index = 0;
      for (const { list, full } of lists) {
        expect(list.inner.length).toBeLessThanOrEqual(CLOSE);
        const decoded = decodeDaEntryList(list.inner).map(encodeDaEntry);
        expect(Buffer.concat(decoded).equals(Buffer.concat(list.entries))).toBe(
          true,
        );
        index += list.entries.length;
        if (full) {
          expect(
            headSize(list.entries.length + 1) -
              headSize(list.entries.length) +
              list.inner.length +
              encoded[index]!.length,
          ).toBeGreaterThan(CLOSE);
        }
        expect((await encodeDaBlob(list.inner)).length).toBeLessThanOrEqual(
          DA_BLOB_MAX_BYTES,
        );
      }
      expect(lists.filter(({ full }) => full).length).toBeGreaterThan(1);
    }
  });

  it("copies each entry's bytes once, whatever the list length", () => {
    const entries = Array.from({ length: 3_000 }, () => entryOfSize(1_000));
    const input = entries.reduce((sum, entry) => sum + entry.length, 0);
    const concat = Buffer.concat.bind(Buffer);
    let copied = 0;
    vi.spyOn(Buffer, "concat").mockImplementation((list, totalLength) => {
      const out = concat(list, totalLength);
      copied += out.length;
      return out;
    });
    const cutter = new DaBlobCutter();
    const lists = [...feed(cutter, entries), cutter.close()!];
    expect(lists.length).toBeGreaterThan(1);
    expect(copied).toBeGreaterThanOrEqual(input);
    expect(copied).toBeLessThanOrEqual(input + 16 * lists.length);
  });
});
