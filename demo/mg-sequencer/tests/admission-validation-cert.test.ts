import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import * as Ledger from "../src/database/utils/ledger.js";
import * as Tx from "../src/database/utils/tx.js";
import {
  acceptCertifiedNormalPrefix,
  admissionCertRulesKey,
  type AdmittedTxValidationCert,
  buildAdmittedTxValidationCerts,
  putAdmittedValidationCerts,
} from "../src/mpf/admission-validation-cert.js";
import { ledgerPointState } from "../src/mpf/ledger-point-state.js";

const buf = (hex: string): Buffer => Buffer.from(hex, "hex");

const makeCandidate = ({
  txIdHex,
  spentOutRefHexes,
  referenceOutRefHexes = [],
  produced,
  validityIntervalStart,
  validityIntervalEnd,
}: {
  readonly txIdHex: string;
  readonly spentOutRefHexes: readonly string[];
  readonly referenceOutRefHexes?: readonly string[];
  readonly produced: readonly {
    readonly outRefHex: string;
    readonly outputHex: string;
  }[];
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
}): PhaseAValidatedTx =>
  ({
    ledgerTx: {
      txId: buf(txIdHex),
      validityIntervalStart,
      validityIntervalEnd,
    },
    graph: {
      spentOutRefHexes,
      referenceOutRefHexes,
      produced: produced.map(({ outRefHex, outputHex }) => ({
        [Ledger.Columns.OUTREF]: buf(outRefHex),
        [Ledger.Columns.OUTPUT]: buf(outputHex),
      })),
    },
  }) as unknown as PhaseAValidatedTx;

const makeLedger = (
  entries: ReadonlyMap<string, Buffer>,
  readLog?: string[],
) => ({
  read: async (keys: readonly Uint8Array[]) => {
    const out = new Map<string, { readonly output: Uint8Array }>();
    for (const key of keys) {
      const hex = Buffer.from(key).toString("hex");
      readLog?.push(hex);
      const value = entries.get(hex);
      if (value !== undefined) out.set(hex, { output: value });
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
  const c1 = makeCandidate({
    txIdHex: TX1,
    spentOutRefHexes: [U0],
    referenceOutRefHexes: [REF0],
    produced: [{ outRefHex: U1, outputHex: "b001" }],
    validityIntervalStart: 100n,
    validityIntervalEnd: 200n,
  });
  const c2 = makeCandidate({
    txIdHex: TX2,
    spentOutRefHexes: [U1],
    produced: [{ outRefHex: U2, outputHex: "c001" }],
    validityIntervalStart: 100n,
    validityIntervalEnd: 150n,
  });
  const certs = buildAdmittedTxValidationCerts([c1, c2], rulesKey);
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
        produced: c1.graph.produced,
      },
    ],
    [
      TX2,
      {
        entry: entry2,
        txHash: buf(TX2),
        txCbor: buf("84a1a0f5f6"),
        produced: c2.graph.produced,
      },
    ],
  ]);
  return { preState, certs, entries: [entry1, entry2], decodedByTxHash };
};

describe("admission validation certificate fast path", () => {
  it("retains the oldest pending prefix on overflow and reuses released slots", () => {
    const { certs } = buildFixture();
    const cache = new Map<string, AdmittedTxValidationCert>();
    putAdmittedValidationCerts(cache, certs, 1);
    expect([...cache.keys()]).toEqual([TX1]);
    cache.delete(TX1);
    putAdmittedValidationCerts(cache, new Map([[TX2, certs.get(TX2)!]]), 1);
    expect([...cache.keys()]).toEqual([TX2]);
  });

  it("accepts a chained certified prefix, skips reading in-block outputs from baseLedger, and advances normalState", async () => {
    const { preState, certs, entries, decodedByTxHash } = buildFixture();
    const readLog: string[] = [];
    const normalState = ledgerPointState(
      makeLedger(preState, readLog) as never,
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
    const post = await Effect.runPromise(normalState.read([U0, U1, U2, REF0]));
    expect(post.has(U0)).toBe(false);
    expect(post.has(U1)).toBe(false);
    expect(post.get(U2)?.toString("hex")).toBe("c001");
    expect(post.get(REF0)?.toString("hex")).toBe("d001");
  });

  it.each(["spentOutRefHexes", "referenceOutRefHexes"] as const)(
    "stops when %s uses a key spent earlier in the certified prefix",
    async (field) => {
      const { preState, certs, entries, decodedByTxHash } = buildFixture();
      const stale = new Map(certs);
      stale.set(TX2, { ...certs.get(TX2)!, [field]: [U0] });
      const normalState = ledgerPointState(
        makeLedger(preState) as never,
        "mempool",
      );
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
    const normalState = ledgerPointState(
      makeLedger(preState) as never,
      "mempool",
    );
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
        normalState: ledgerPointState(makeLedger(preState) as never, "mempool"),
      }),
    );
    expect(wrongRules).toEqual([]);

    const missingRefState = ledgerPointState(
      makeLedger(preState) as never,
      "mempool",
    );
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

    const spentState = ledgerPointState(
      makeLedger(preState) as never,
      "mempool",
    );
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
