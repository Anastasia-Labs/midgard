import type { LedgerRead } from "@al-ft/midgard-fault-proofs/ledger-store";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import * as Ledger from "../src/database/utils/ledger.js";
import * as Tx from "../src/database/utils/tx.js";
import { admissionCertRulesKey } from "../src/mpf/admission-rules-key.js";
import {
  acceptCertifiedNormalPrefix,
  type AdmittedTxValidationCert,
} from "../src/mpf/admission-validation-cert.js";
import { ledgerPointState } from "../src/mpf/ledger-point-state.js";

const buf = (hex: string): Buffer => Buffer.from(hex, "hex");

const makeLedger = (
  entries: ReadonlyMap<string, Buffer>,
  readLog?: string[],
) => ({
  read: async (keys: readonly Uint8Array[]) => {
    const out = new Map<string, LedgerRead>();
    for (const key of keys) {
      const hex = Buffer.from(key).toString("hex");
      readLog?.push(hex);
      const value = entries.get(hex);
      if (value !== undefined)
        out.set(hex, {
          output: value,
          proof: () => Promise.reject(new Error("Unexpected proof request")),
        });
    }
    return out;
  },
});

const rulesKey = admissionCertRulesKey("0:44:155381:profile", {
  zeroTime: 1_700_000_000_000,
  zeroSlot: 0,
  slotLength: 1_000,
});

const TX1 = "11".repeat(32);
const TX2 = "22".repeat(32);
const U0 = "aa".repeat(33);
const U1 = "bb".repeat(33);
const U2 = "cc".repeat(33);
const REF0 = "dd".repeat(33);

const buildFixture = () => {
  const preState = new Map<string, Buffer>([
    [U0, buf("a001")],
    [REF0, buf("d001")],
  ]);
  const cert = (
    input: string,
    references: string[],
    until: bigint,
  ): AdmittedTxValidationCert => ({
    rulesKey,
    fee: 0n,
    spentOutRefHexes: [input],
    referenceOutRefHexes: references,
    validityIntervalStart: 100n,
    validityIntervalEnd: until,
  });
  const certs = new Map([
    [TX1, cert(U0, [REF0], 200n)],
    [TX2, cert(U1, [], 150n)],
  ]);
  const entry1 = {
    [Tx.Columns.TX_ID]: buf(TX1),
    [Tx.Columns.TX]: buf("84a0a0f5f6"),
    [Tx.Columns.TIMESTAMPTZ]: new Date(1_700_000_120_000),
  };
  const entry2 = {
    [Tx.Columns.TX_ID]: buf(TX2),
    [Tx.Columns.TX]: buf("84a1a0f5f6"),
    [Tx.Columns.TIMESTAMPTZ]: new Date(1_700_000_121_000),
  };
  const decodedByTxHash = new Map([
    [
      TX1,
      {
        entry: entry1,
        txHash: buf(TX1),
        txCbor: buf("84a0a0f5f6"),
        produced: [
          {
            [Ledger.Columns.OUTREF]: buf(U1),
            [Ledger.Columns.OUTPUT]: buf("b001"),
          },
        ],
      },
    ],
    [
      TX2,
      {
        entry: entry2,
        txHash: buf(TX2),
        txCbor: buf("84a1a0f5f6"),
        produced: [
          {
            [Ledger.Columns.OUTREF]: buf(U2),
            [Ledger.Columns.OUTPUT]: buf("c001"),
          },
        ],
      },
    ],
  ]);
  return { preState, certs, entries: [entry1, entry2], decodedByTxHash };
};

describe("admission validation certificate fast path", () => {
  it.each([false, true])(
    "applies a certified chain to the ledger view only for an uncached suffix (suffix=%s)",
    async (suffix) => {
      const { preState, certs, entries, decodedByTxHash } = buildFixture();
      if (suffix)
        entries.push({
          ...entries[0]!,
          [Tx.Columns.TX_ID]: buf("ff".repeat(32)),
        });
      const readLog: string[] = [];
      const normalState = ledgerPointState(
        makeLedger(preState, readLog),
        "mempool",
      );
      const accepted = await Effect.runPromise(
        acceptCertifiedNormalPrefix({
          entries,
          decodedByTxHash,
          certs,
          rulesKey,
          blockSlot: 120n,
          normalState,
        }),
      );
      expect(accepted.map((m) => m.txIdHex)).toEqual([TX1, TX2]);
      expect(readLog).toEqual([U0, REF0]);
      const post = await Effect.runPromise(
        normalState.read([U0, U1, U2, REF0]),
      );
      expect(post).toEqual(
        suffix
          ? new Map([
              [U2, buf("c001")],
              [REF0, buf("d001")],
            ])
          : preState,
      );
    },
  );

  it.each(["spentOutRefHexes", "referenceOutRefHexes"] as const)(
    "stops when %s uses a key spent earlier in the certified prefix",
    async (field) => {
      const { preState, certs, entries, decodedByTxHash } = buildFixture();
      const stale = new Map(certs);
      stale.set(TX2, { ...certs.get(TX2)!, [field]: [U0] });
      const normalState = ledgerPointState(makeLedger(preState), "mempool");
      const accepted = await Effect.runPromise(
        acceptCertifiedNormalPrefix({
          entries,
          decodedByTxHash,
          certs: stale,
          rulesKey,
          blockSlot: 120n,
          normalState,
        }),
      );
      expect(accepted.map((match) => match.txIdHex)).toEqual([TX1]);
      const post = await Effect.runPromise(normalState.read([U0, U1, U2]));
      expect([...post.keys()]).toEqual([U1]);
    },
  );

  it("stops the prefix on slot expiry and leaves the suffix for fallback", async () => {
    const { preState, certs, entries, decodedByTxHash } = buildFixture();
    const normalState = ledgerPointState(makeLedger(preState), "mempool");
    const accepted = await Effect.runPromise(
      acceptCertifiedNormalPrefix({
        entries,
        decodedByTxHash,
        certs,
        rulesKey,
        blockSlot: 150n, // valid for TX1 (<200), expired for TX2 (>=150)
        normalState,
      }),
    );
    expect(accepted.map((m) => m.txIdHex)).toEqual([TX1]);
    const post = await Effect.runPromise(normalState.read([U0, U1]));
    expect(post.has(U0)).toBe(false);
    expect(post.get(U1)?.toString("hex")).toBe("b001");
  });

  it("falls back on rulesKey mismatch or spent/missing input or reference input", async () => {
    const { preState, certs, entries, decodedByTxHash } = buildFixture();

    const wrongRules = await Effect.runPromise(
      acceptCertifiedNormalPrefix({
        entries,
        decodedByTxHash,
        certs,
        rulesKey: `${rulesKey}:changed`,
        blockSlot: 120n,
        normalState: ledgerPointState(makeLedger(preState), "mempool"),
      }),
    );
    expect(wrongRules).toEqual([]);

    const missingRefState = ledgerPointState(makeLedger(preState), "mempool");
    missingRefState.delete(REF0);
    const missingRef = await Effect.runPromise(
      acceptCertifiedNormalPrefix({
        entries,
        decodedByTxHash,
        certs,
        rulesKey,
        blockSlot: 120n,
        normalState: missingRefState,
      }),
    );
    expect(missingRef).toEqual([]);

    const spentState = ledgerPointState(makeLedger(preState), "mempool");
    spentState.delete(U0);
    const missingInput = await Effect.runPromise(
      acceptCertifiedNormalPrefix({
        entries,
        decodedByTxHash,
        certs,
        rulesKey,
        blockSlot: 120n,
        normalState: spentState,
      }),
    );
    expect(missingInput).toEqual([]);
  });
});
