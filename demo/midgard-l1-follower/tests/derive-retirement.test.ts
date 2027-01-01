import { Constr, Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { resolveTxRetirementEvidence } from "../src/events/derive-retirement.js";
import type { OutRef, TxSummary } from "../src/types.js";

const RETIREMENT_SCRIPT_HASH = "ab".repeat(28);
const NETWORK_ID = 0;

const listConfig = () => ({
  retirementScriptHash: RETIREMENT_SCRIPT_HASH,
});

const outRef = (fill: number, index: number): OutRef => ({
  txHash: Buffer.alloc(32, fill),
  index,
});

const makeTx = (inputs: readonly OutRef[], redeemerData: Data): TxSummary => ({
  hash: Buffer.alloc(32, 0x99),
  index: 0,
  isValid: true,
  bodyCbor: Buffer.alloc(0),
  witnessCbor: Buffer.alloc(0),
  auxCbor: null,
  inputs,
  referenceInputs: [],
  collaterals: [],
  outputs: [],
  collateralReturn: null,
  mint: new Map(),
  withdrawals: [
    {
      rewardAccount: Buffer.concat([
        Buffer.of(0xf0 | NETWORK_ID),
        Buffer.from(RETIREMENT_SCRIPT_HASH, "hex"),
      ]),
      amount: 0n,
    },
  ],
  redeemers: [
    {
      purpose: "reward",
      index: 0,
      data: Buffer.from(Data.to(redeemerData), "hex"),
    },
  ],
  invalidBefore: null,
  invalidAfter: null,
});

describe("resolveTxRetirementEvidence positional decoding", () => {
  it("decodes AbsorbDeposits even with extra trailing fields on Args, action, and segments", () => {
    const order = outRef(0x01, 0);
    const action = new Constr(0, [
      0n,
      [new Constr(0, [0n, 0n, [1n], 999n])],
      [1n],
      2n,
      "deadbeef",
    ]);
    const redeemer = new Constr(0, [0n, action, 42n]);
    const lookup = resolveTxRetirementEvidence(
      makeTx([outRef(0x00, 0), order], redeemer),
      listConfig(),
      NETWORK_ID,
    );
    expect(lookup(order)).toStrictEqual({
      reason: "absorbed",
      observerRedeemerIndex: 0,
      witnessCbor: Buffer.from(Data.to(action), "hex"),
    });
  });

  it("decodes SettleWithdrawals with extra trailing fields on every constructor admitted on-chain", () => {
    const pred = outRef(0x01, 0);
    const settledOrder = outRef(0x02, 0);
    const refundedOrder = outRef(0x03, 1);
    const untouchedOrder = outRef(0x04, 0);

    // Extra trailing fields on:
    // - Args (field 2)
    // - SettleWithdrawals (field 4)
    // - RemovalSegment (field 3)
    // - External Some (field 1)
    // - ProofStep / Neighbor (extra fields inside proof)
    // - RefundInvalid (field 1)
    // - WithdrawalRetirementItem (field 5)
    const proofWithExtras = [
      new Constr(0, [0n, "00".repeat(32), 77n]),
      new Constr(1, [
        0n,
        new Constr(0, [0n, "11".repeat(32), "22".repeat(32), 88n]),
        99n,
      ]),
    ];
    const settledItem = new Constr(0, [
      1n,
      0n,
      new Constr(1, []),
      proofWithExtras,
      new Constr(0, []),
      "cafe",
    ]);
    const refundedItem = new Constr(0, [
      2n,
      0n,
      new Constr(0, [3n, 123n]),
      proofWithExtras,
      new Constr(1, [new Constr(1, []), 456n]),
      "babe",
    ]);
    const action = new Constr(1, [
      0n,
      [new Constr(0, [0n, 0n, [1n, 2n], 7n])],
      [settledItem, refundedItem],
      [new Constr(0, [0n, [], "feed"])],
      999n,
    ]);
    const redeemer = new Constr(0, [0n, action, 0n, "beef"]);

    // Pass unsorted inputs to verify ledger sorting by (txHash, index).
    const lookup = resolveTxRetirementEvidence(
      makeTx([refundedOrder, pred, settledOrder], redeemer),
      listConfig(),
      NETWORK_ID,
    );
    const expectedWitness = Buffer.from(Data.to(action), "hex");
    expect(lookup(settledOrder)).toStrictEqual({
      reason: "settled",
      observerRedeemerIndex: 0,
      witnessCbor: expectedWitness,
    });
    expect(lookup(refundedOrder)).toStrictEqual({
      reason: "refunded",
      observerRedeemerIndex: 0,
      witnessCbor: expectedWitness,
    });
    expect(lookup(untouchedOrder)).toStrictEqual({
      reason: null,
      observerRedeemerIndex: 0,
      witnessCbor: expectedWitness,
    });
  });

  it("returns unreadable evidence on malformed redeemers", () => {
    const order = outRef(0x01, 0);
    for (const malformed of [
      new Constr(1, [0n, new Constr(0, [0n, [], [], 0n])]),
      new Constr(0, [0n, new Constr(2, [0n, [], [], 0n])]),
      new Constr(0, [
        0n,
        new Constr(1, [
          0n,
          [new Constr(0, [0n, 0n, [0n]])],
          [new Constr(0, [0n, 0n, new Constr(1, []), [], new Constr(0, [1n])])],
          [],
        ]),
      ]),
    ]) {
      const lookup = resolveTxRetirementEvidence(
        makeTx([order], malformed),
        listConfig(),
        NETWORK_ID,
      );
      expect(lookup(order)).toStrictEqual({
        reason: null,
        observerRedeemerIndex: 0,
        witnessCbor: null,
      });
    }
  });
});
