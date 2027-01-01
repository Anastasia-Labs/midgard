import {
  decodeMidgardFieldPreimage,
  deriveMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import type * as SDK from "@al-ft/midgard-sdk/core";
import {
  forcedVerdictSubject,
  type MinFeeStep02State,
  minimumFeeFromProofSource,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "./evidence/canonical-block-evidence.js";
import { forcedTxFromCoreCompact } from "./step-support.js";
import { buildForcedTransactionLeafMembershipProof } from "./transition-trace/witnesses.build-source-membership-proof.js";
import { forcedTransactionSubject } from "./workflow/detection-subject.js";

export type MinFeeForcedReplayInput = Readonly<{
  headerHash: string;
  observation: Readonly<{
    protocolFees?: Readonly<{ minFeeA: bigint; minFeeB: bigint }>;
  }>;
  reconstruction: Readonly<{
    forcedTransactions: readonly Readonly<{
      key: SDK.OutputReference;
      value: SDK.ForcedInclusionTxV1;
      fullTransactionCbor: Uint8Array;
    }>[];
  }>;
}>;

export const detectMinFeeForcedReplay = (block: MinFeeForcedReplayInput) => {
  const fees = block.observation.protocolFees;
  if (fees === undefined)
    throw new Error("Replay requires the live protocol parameters");
  return block.reconstruction.forcedTransactions.flatMap(
    (transaction, forcedIndex) => {
      const verdict = transaction.value.verdict;
      if (
        verdict === "ForcedTxValid" ||
        verdict.ForcedTxInvalid.reason !== "FeeBelowMinimum"
      )
        return [];
      const material = deriveMidgardForcedTxFaultEvidenceMaterial(
        transaction.fullTransactionCbor,
      );
      const source = transaction.value.submitted_source;
      if (
        material.transactionId.toString("hex") !== transaction.value.tx_id ||
        material.proofSource.compactCbor.toString("hex") !==
          source.compact_cbor ||
        material.proofSource.witnessSetCompactCbor.toString("hex") !==
          source.witness_set_compact_cbor ||
        material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
          source.field_preimage_lengths_cbor
      )
        throw new Error(
          "minFee: forced preimage differs from authenticated leaf",
        );
      const boundary = minimumFeeFromProofSource({
        sourceKind: "forced",
        source: material.proofSource,
        minFeeA: fees.minFeeA,
        minFeeB: fees.minFeeB,
      });
      if (material.canonical.body.fee < boundary.minimumFee) return [];
      const state: MinFeeStep02State = {
        subject: forcedVerdictSubject({
          transactionId: transaction.value.tx_id,
          sourceKey: transaction.key,
          rejectionReason: "FeeBelowMinimum",
        }),
        bad_tx: forcedTxFromCoreCompact(material.compact),
        bad_tx_id: transaction.value.tx_id,
        min_fee_a: fees.minFeeA,
        min_fee_b: fees.minFeeB,
      };
      const witness = deriveMidgardNativeTxWitnessSetCompact(
        material.canonical.witnessSet,
      );
      return [
        Object.freeze({
          ...forcedTransactionSubject(transaction.key),
          detectionId: `min-fee:forced:${forcedIndex.toString()}:${transaction.value.tx_id}`,
          violationId: "min-fee" as const,
          headerHash: block.headerHash,
          position: BigInt(forcedIndex),
          forcedIndex,
          transactionId: transaction.value.tx_id,
          evidence: Object.freeze({
            subject: state.subject,
            state,
            nativeTxCompactCbor: source.compact_cbor,
            witnessSet: {
              addr_tx_wits_hash: witness.addrTxWitsHash.toString("hex"),
              script_tx_wits_hash: witness.scriptTxWitsHash.toString("hex"),
              redeemer_tx_wits_hash: witness.redeemerTxWitsHash.toString("hex"),
            },
            fieldItemCbors: material.fieldPreimages.map((field) =>
              decodeMidgardFieldPreimage(field).map((item) =>
                Buffer.from(item).toString("hex"),
              ),
            ),
            fee: state.bad_tx.body.fee,
            ...boundary,
          }),
        }),
      ];
    },
  );
};

export const prepareMinFeeForcedPlan = async ({
  block,
  detectionId,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly detectionId?: string;
}) => {
  const detections = detectMinFeeForcedReplay(block);
  const detection =
    detectionId === undefined
      ? detections[0]
      : detections.find((value) => value.detectionId === detectionId);
  if (detection === undefined)
    throw new Error("minFee: no authenticated wrongful rejection");
  const transaction =
    block.reconstruction.forcedTransactions[detection.forcedIndex]!;
  const membership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: block.reconstruction,
    eventKey: { ForcedTransactionEventKey: { tx_order_id: transaction.key } },
  });
  return Object.freeze({
    ...detection,
    forcedSource: {
      header: block.header,
      membership,
    },
  });
};
