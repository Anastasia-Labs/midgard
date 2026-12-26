import {
  computeMidgardNativeTxId,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core";
import {
  deriveMidgardForcedTxProofSource,
  encodeMidgardForcedTxCanonical,
} from "@al-ft/midgard-core/codec/forced";
import { materializeMidgardForcedTxFromCanonical } from "@al-ft/midgard-core/codec/forced";
import { forcedVerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";
import { describe, expect, it } from "vitest";

import {
  detectNetworkIdWrongfulRejections,
  networkIdOfOutput,
  networkIdWrongfulRejectionCloses,
  type NetworkIdWrongfulRejectionEvidence,
} from "../src/network-id/wrongful-rejection.js";
import { makeNativeTx } from "./support/emulator/native-tx.js";

const output = (networkId: number) =>
  encodeMidgardTxOutput({
    address: Buffer.concat([
      Buffer.from([0x60 | networkId]),
      Buffer.alloc(28, 0x44),
    ]),
    value: { lovelace: 2_000_000n, assets: new Map() },
  });

const forcedBlock = (
  outputNetworkIds: readonly number[],
  reason: "NetworkIdMismatch" | "EmptyInputs" = "NetworkIdMismatch",
) => {
  const submitted = makeNativeTx({
    spendInputCbors: [],
    fee: 0n,
    outputCbors: outputNetworkIds.map(output),
  });
  const invalid = materializeMidgardForcedTxFromCanonical(submitted);
  const txId = computeMidgardNativeTxId(invalid).toString("hex");
  const source = deriveMidgardForcedTxProofSource(invalid);
  return {
    headerHash: "04".repeat(28),
    header: { expectedNetworkId: 0n },
    reconstruction: {
      forcedTransactions: [
        {
          key: { transactionId: "05".repeat(32), outputIndex: 0n },
          value: {
            tx_id: txId,
            submitted_source: {
              compact_cbor: source.compactCbor.toString("hex"),
              witness_set_compact_cbor:
                source.witnessSetCompactCbor.toString("hex"),
              field_preimage_lengths_cbor:
                source.fieldPreimageLengthsCbor.toString("hex"),
            },
            verdict: { ForcedTxInvalid: { reason } },
          },
          fullTransactionCbor: encodeMidgardForcedTxCanonical(invalid),
        },
      ],
    },
  } as never;
};

describe("networkId wrongful-rejection V1", () => {
  it("derives complete equality evidence from the authenticated forced leaf", () => {
    const detections = detectNetworkIdWrongfulRejections({
      block: forcedBlock([0, 0]),
      expectedNetworkId: 0n,
    });
    expect(detections).toHaveLength(1);
    expect(detections[0]!.evidence.outputNetworkIds).toEqual([0n, 0n]);
    expect(networkIdWrongfulRejectionCloses(detections[0]!.evidence)).toBe(
      true,
    );
  });

  it("refuses an honest rejection when one authenticated output mismatches", () => {
    expect(
      detectNetworkIdWrongfulRejections({
        block: forcedBlock([0, 1]),
        expectedNetworkId: 0n,
      }),
    ).toHaveLength(0);
  });

  it("refuses another typed reason", () => {
    expect(
      detectNetworkIdWrongfulRejections({
        block: forcedBlock([0], "EmptyInputs"),
        expectedNetworkId: 0n,
      }),
    ).toHaveLength(0);
  });

  it("binds transaction identity and rejects source substitution", () => {
    const block = forcedBlock([0]) as any;
    block.reconstruction.forcedTransactions[0].value.tx_id = "ff".repeat(32);
    expect(() =>
      detectNetworkIdWrongfulRejections({ block, expectedNetworkId: 0n }),
    ).toThrow(/preimage differs/u);
  });

  it("the pure terminal predicate refuses a forged mismatch", () => {
    const evidence: NetworkIdWrongfulRejectionEvidence = {
      subject: forcedVerdictSubject({
        transactionId: "01".repeat(32),
        sourceKey: { transactionId: "02".repeat(32), outputIndex: 0n },
        rejectionReason: "NetworkIdMismatch",
      }),
      expectedNetworkId: 0n,
      committedNetworkId: 0n,
      outputNetworkIds: [1n],
      outputsItemCbors: [],
      outputsPreimageCbor: "80",
    };
    expect(networkIdWrongfulRejectionCloses(evidence)).toBe(false);
  });

  it("reads the output network id from the O(1) address prefix even with non-canonical value/datum tails", () => {
    const nonCanonicalTailNet0 = Buffer.concat([
      Buffer.from("a300581d60", "hex"),
      Buffer.alloc(28, 0x33),
      Buffer.from("01821a00000001a002ff", "hex"),
    ]);
    const nonCanonicalTailNet1Base = Buffer.concat([
      Buffer.from("a200583901", "hex"),
      Buffer.alloc(56, 0x77),
      Buffer.from("01deadbeef", "hex"),
    ]);
    expect(networkIdOfOutput(nonCanonicalTailNet0)).toBe(0n);
    expect(networkIdOfOutput(nonCanonicalTailNet1Base)).toBe(1n);
    expect(networkIdOfOutput(Buffer.from("a100581d60", "hex"))).toBeNull();
    expect(
      networkIdOfOutput(
        Buffer.concat([Buffer.from("a200581d60", "hex"), Buffer.alloc(10)]),
      ),
    ).toBeNull();
  });
});
