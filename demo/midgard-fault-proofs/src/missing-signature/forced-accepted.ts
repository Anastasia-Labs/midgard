/** Detection and preparation for `ForcedTxValid` missing-signature faults. */
import {
  decodeMidgardForcedTxFullFromCanonicalCbor,
  decodeMidgardNativeByteListPreimage,
  deriveMidgardNativeTxWitnessSetCompact,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import type {
  MidgardAddressWitness,
  NativeTxWitnessSetCompact,
} from "@al-ft/midgard-sdk/core";
import {
  decodeAddressWitnessPreimage,
  forcedVerdictSubject,
  MISSING_SIGNATURE_VIOLATION_ID,
  missingSignatureRequiredSignerIsPresent,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { buildForcedTransactionLeafMembershipProof } from "../transition-trace/witnesses.build-source-membership-proof.js";
import { forcedTransactionSubject } from "../workflow/detection-subject.js";

export type MissingSignatureForcedAcceptedEvidence = Readonly<{
  subject: VerdictSubject;
  accusedRequiredSignerIndex: bigint;
  accusedRequiredSignerHash: string;
  requiredSignerHashes: readonly string[];
  addrTxWits: readonly MidgardAddressWitness[];
}>;

export const detectMissingSignatureForcedAcceptedTransaction = (
  forced: Pick<
    CanonicalBlockEvidence["reconstruction"]["forcedTransactions"][number],
    "key" | "value" | "fullTransactionCbor"
  >,
  headerHash: string,
  forcedIndex: number,
) => {
  if (forced.value.verdict !== "ForcedTxValid") return [];
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(
    forced.fullTransactionCbor,
  );
  if (
    material.transactionId.toString("hex") !== forced.value.tx_id ||
    material.proofSource.compactCbor.toString("hex") !==
      forced.value.submitted_source.compact_cbor ||
    material.proofSource.witnessSetCompactCbor.toString("hex") !==
      forced.value.submitted_source.witness_set_compact_cbor ||
    material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
      forced.value.submitted_source.field_preimage_lengths_cbor
  ) {
    throw new Error(
      "missingSignature: retained forced transaction differs from its authenticated leaf",
    );
  }
  const decoded = material.canonical;
  const requiredSignerHashes = decodeMidgardNativeByteListPreimage(
    decoded.body.requiredSignersPreimageCbor,
  ).map((hash) => Buffer.from(hash).toString("hex"));
  const addrTxWits = decodeAddressWitnessPreimage(
    decoded.witnessSet.addrTxWitsPreimageCbor,
  );
  const missingIndex = requiredSignerHashes.findIndex(
    (signerHash) =>
      !missingSignatureRequiredSignerIsPresent({
        signerHash,
        txId: forced.value.tx_id,
        addrTxWits,
      }),
  );
  if (missingIndex < 0) return [];
  const accusedRequiredSignerHash = requiredSignerHashes[missingIndex]!;
  const evidence: MissingSignatureForcedAcceptedEvidence = {
    subject: forcedVerdictSubject({
      transactionId: forced.value.tx_id,
      sourceKey: forced.key,
      rejectionReason: null,
    }),
    accusedRequiredSignerIndex: BigInt(missingIndex),
    accusedRequiredSignerHash,
    requiredSignerHashes,
    addrTxWits,
  };
  return [
    {
      ...forcedTransactionSubject(forced.key),
      detectionId: `${MISSING_SIGNATURE_VIOLATION_ID}:forced:${forcedIndex.toString()}:${missingIndex.toString()}:${forced.value.tx_id}:${accusedRequiredSignerHash}`,
      headerHash,
      violationId: MISSING_SIGNATURE_VIOLATION_ID,
      position: BigInt(forcedIndex),
      forcedIndex,
      transactionId: forced.value.tx_id,
      evidence,
    },
  ];
};

export const detectMissingSignatureForcedAccepted = ({
  block,
}: {
  readonly block: CanonicalBlockEvidence;
}) =>
  block.reconstruction.forcedTransactions.flatMap((forced, index) =>
    detectMissingSignatureForcedAcceptedTransaction(
      forced,
      block.headerHash,
      index,
    ),
  );

export const prepareMissingSignatureForcedAccepted = async ({
  block,
}: {
  readonly block: CanonicalBlockEvidence;
}) => {
  const detection = detectMissingSignatureForcedAccepted({ block })[0];
  if (detection === undefined) {
    throw new Error(
      "missingSignature: no authenticated ForcedTxValid missing-signature fault",
    );
  }
  const forced =
    block.reconstruction.forcedTransactions[detection.forcedIndex]!;
  const decoded = decodeMidgardForcedTxFullFromCanonicalCbor(
    forced.fullTransactionCbor,
  );
  const witnessSet = deriveMidgardNativeTxWitnessSetCompact(decoded.witnessSet);
  const witnessSetCompact: NativeTxWitnessSetCompact = {
    addr_tx_wits_hash: witnessSet.addrTxWitsHash.toString("hex"),
    script_tx_wits_hash: witnessSet.scriptTxWitsHash.toString("hex"),
    redeemer_tx_wits_hash: witnessSet.redeemerTxWitsHash.toString("hex"),
  };
  return {
    ...detection,
    nativeTxCompactCbor: forced.value.submitted_source.compact_cbor,
    witnessSetCompact,
    verifiedWitnessSetHash: deriveMidgardForcedTxFaultEvidenceMaterial(
      forced.fullTransactionCbor,
    ).compact.transactionWitnessSetHash.toString("hex"),
    forcedSource: {
      header: block.header,
      membership: await buildForcedTransactionLeafMembershipProof({
        reconstruction: block.reconstruction,
        eventKey: { ForcedTransactionEventKey: { tx_order_id: forced.key } },
      }),
    },
  };
};

export type PreparedMissingSignatureForcedAccepted = Awaited<
  ReturnType<typeof prepareMissingSignatureForcedAccepted>
>;
