import { describe, expect, it } from "vitest";

import { encodeCbor } from "../src/codec/cbor.js";
import {
  type DaEntry,
  decodeDaEntryList,
  encodeDaEntry,
  encodeDaEntryList,
} from "../src/da-blob.entries.js";
import {
  expectEntriesEqual,
  expectWireReason,
  prng,
  randomEntry,
} from "./da-blob.fixtures.js";

const b = (hex: string) => Buffer.from(hex, "hex");
const one = b("01");
const two = b("02");
const three = b("03");

describe("DA entry codec", () => {
  it.each([
    [{ kind: "transaction", tx: one }, "820041" + "01"],
    [{ kind: "withdrawal", key: one, value: two }, "8301410141" + "02"],
    [{ kind: "deposit", key: one, value: two }, "8302410141" + "02"],
    [
      { kind: "forcedTransaction", key: one, value: two, tx: three },
      "84034101410241" + "03",
    ],
    [{ kind: "transitionStep", key: one, value: two }, "8304410141" + "02"],
    [{ kind: "eventToStep", key: one, value: two }, "8305410141" + "02"],
  ] as [DaEntry, string][])(
    "writes %o as the canonical array %s and reads it back",
    (entry, hex) => {
      expect(encodeDaEntry(entry).toString("hex")).toBe(hex);
      expect(decodeDaEntryList(b("81" + hex))).toEqual([entry]);
    },
  );

  it("reads the one-byte empty list as no entries", () => {
    expect(encodeDaEntryList([])).toEqual(b("80"));
    expect(decodeDaEntryList(b("80"))).toEqual([]);
  });

  it("reads back every list it writes, over seeded random lists", () => {
    const next = prng(0xda_b10b);
    for (let round = 0; round < 300; round += 1) {
      const entries = Array.from({ length: next() % 30 }, () =>
        randomEntry(next, 300),
      );
      expectEntriesEqual(
        decodeDaEntryList(encodeDaEntryList(entries)),
        entries,
      );
    }
  });

  it("writes byte strings at their head-size boundaries canonically", () => {
    for (const length of [0, 23, 24, 255, 256, 65_535, 65_536]) {
      const entry: DaEntry = { kind: "transaction", tx: Buffer.alloc(length) };
      const inner = encodeDaEntryList([entry]);
      expect(inner.equals(encodeCbor([[0, entry.tx]]))).toBe(true);
      expectEntriesEqual(decodeDaEntryList(inner), [entry]);
    }
  });

  describe("refuses bytes the encoder would not write", () => {
    const valid = "81" + "820041" + "01";

    it("accepts the valid list these cases are cut from", () => {
      expect(decodeDaEntryList(b(valid))).toEqual([
        { kind: "transaction", tx: one },
      ]);
    });

    it.each([
      ["a non-minimal list head", "9801" + "820041" + "01"],
      ["a non-minimal entry head", "81" + "980200" + "4101"],
      ["a non-minimal kind", "81" + "82" + "1800" + "4101"],
      ["a non-minimal byte-string head", "81" + "8200" + "5801" + "01"],
      ["an indefinite list", "9f" + "820041" + "01" + "ff"],
      ["an indefinite entry", "81" + "9f00" + "4101" + "ff"],
      ["an indefinite byte string", "81" + "8200" + "5f" + "4101" + "ff"],
      ["an integer field", "81" + "8200" + "01"],
      ["a text field", "81" + "8200" + "6101"],
      ["a negative kind", "81" + "8220" + "4101"],
      ["an entry that is not an array", "81" + "4101"],
      ["a list that is not an array", "4101"],
      ["a truncated field", "81" + "8200" + "4201"],
      ["a truncated list", "82" + "820041" + "01"],
      ["no bytes", ""],
    ])("%s", async (_name, hex) => {
      await expectWireReason(() => decodeDaEntryList(b(hex)), "malformed_cbor");
    });

    it.each([
      ["kind 6", "81" + "8306" + "4101" + "4102"],
      ["the largest kind", "81" + "82" + "1bffffffffffffffff" + "4101"],
    ])("an unknown entry kind: %s", async (_name, hex) => {
      await expectWireReason(
        () => decodeDaEntryList(b(hex)),
        "unknown_entry_kind",
      );
    });

    it.each([
      ["a transaction with two fields", "81" + "8300" + "4101" + "4102"],
      ["a withdrawal with one field", "81" + "8201" + "4101"],
      ["a deposit with three fields", "81" + "8402" + "4101" + "4102" + "4103"],
      ["a forced transaction with two fields", "81" + "8303" + "4101" + "4102"],
      ["a transition step with one field", "81" + "8204" + "4101"],
      ["an event-to-step with no fields", "81" + "8105"],
    ])("a wrong item count: %s", async (_name, hex) => {
      await expectWireReason(
        () => decodeDaEntryList(b(hex)),
        "wrong_item_count",
      );
    });

    it("trailing bytes after the list", async () => {
      await expectWireReason(
        () => decodeDaEntryList(b(valid + "00")),
        "trailing_bytes",
      );
    });
  });
});
