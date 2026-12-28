import { computeHash32 } from "@al-ft/midgard-core";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { DirectScriptSourceBound } from "../src/fraud-proof/direct-script-derivation-source.js";

const bytes = (tag: number, length: number): string =>
  tag.toString(16).padStart(length * 2, "0");

/** Every field carries a distinct value, so any field reorder changes the
 * encoding. The same value and digest are pinned on-chain in
 * onchain/aiken/lib/midgard/fraud-proofs/direct-script-derivation/types.test.ak. */
const sourceBound = (): DirectScriptSourceBound => ({
  subject: {
    version: 1n,
    direction: 2n,
    source_kind: 3n,
    transaction_id: bytes(4, 32),
    source_key: bytes(5, 32),
    rejection_reason: null,
  },
  header: {
    prevUtxosRoot: bytes(11, 32),
    utxosRoot: bytes(12, 32),
    withdrawalsRoot: bytes(13, 32),
    forcedTransactionsRoot: bytes(14, 32),
    transactionsRoot: bytes(15, 32),
    depositsRoot: bytes(16, 32),
    transitionTraceRoot: bytes(17, 32),
    eventToStepRoot: bytes(18, 32),
    withdrawalCount: 20n,
    forcedTransactionCount: 21n,
    l2TransactionCount: 22n,
    depositCount: 23n,
    startTime: 27n,
    endTime: 28n,
    totalFees: 37n,
    prevHeaderHash: bytes(33, 28),
    operatorVkey: bytes(34, 28),
  },
  compact_cbor: bytes(36, 3),
});

describe("direct script derivation SourceBoundV1 wire twin", () => {
  it("encodes the carried source bound exactly as on-chain", () => {
    const cbor = Data.to(sourceBound(), DirectScriptSourceBound);
    expect(computeHash32(Buffer.from(cbor, "hex")).toString("hex")).toBe(
      "4564d1bbf35a2c971cada6bfad0d7a3c3201e9248185d5a0b42a27afb8554433",
    );
    expect(Data.from(cbor, DirectScriptSourceBound)).toStrictEqual(
      sourceBound(),
    );
  });
});
