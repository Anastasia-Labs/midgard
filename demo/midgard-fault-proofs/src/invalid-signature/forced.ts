import {
  decodeMidgardAddressWitnessFieldPreimage,
  deriveMidgardNativeTxWitnessSetCompact,
  MidgardTxCodecError,
} from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import type {
  MidgardAddressWitness,
  NativeTxWitnessSetCompact,
} from "@al-ft/midgard-sdk/core";
import {
  findInvalidAddressWitnessIndex,
  forcedVerdictSubject,
  INVALID_SIGNATURE_VIOLATION_ID,
  invalidSignatureTerminalContradiction,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { CanonicalViolationDetection } from "../workflow/classification.js";
import { verdictDetectionSubject } from "../workflow/detection-subject.js";

export const INVALID_SIGNATURE_WRONGFUL_REJECTION_VIOLATION_ID =
  "invalid-signature-wrongful-rejection" as const;
export type InvalidSignatureForcedEvidence = Readonly<{
  subject: VerdictSubject;
  witnessIndex: bigint;
  witnessSetHash: string;
  witnessSet: NativeTxWitnessSetCompact;
  addressWitnesses: readonly MidgardAddressWitness[];
  nativeTxCompactCbor: string;
}>;

/** Reopen the exact rejected coordinate, or the first invalid witness of an
 * accepted order. Neither the caller nor a retained artifact picks the index. */
export const invalidSignatureEvidenceFromForcedSource = (
  forced: Pick<
    CanonicalBlockEvidence["reconstruction"]["forcedTransactions"][number],
    "key" | "value" | "fullTransactionCbor"
  >,
): InvalidSignatureForcedEvidence | null => {
  const { verdict } = forced.value;
  const reason =
    verdict === "ForcedTxValid" ? null : verdict.ForcedTxInvalid.reason;
  if (
    reason !== null &&
    (typeof reason !== "object" ||
      !("AddressWitnessSignatureInvalid" in reason))
  )
    return null;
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
  )
    throw new Error(
      "invalidSignature: forced preimage differs from authenticated leaf",
    );
  const subject = forcedVerdictSubject({
    transactionId: forced.value.tx_id,
    sourceKey: forced.key,
    rejectionReason: reason,
  });
  let addressWitnesses: readonly MidgardAddressWitness[];
  try {
    addressWitnesses = decodeMidgardAddressWitnessFieldPreimage(
      material.canonical.witnessSet.addrTxWitsPreimageCbor,
    ).map(({ verificationKey, signature }) => ({
      verification_key: Buffer.from(verificationKey).toString("hex"),
      signature: Buffer.from(signature).toString("hex"),
    }));
  } catch (cause) {
    // A malformed field cannot be opened as canonical signature evidence.
    if (cause instanceof MidgardTxCodecError) return null;
    throw cause;
  }
  let witnessIndex: bigint;
  if (reason === null) {
    const index = findInvalidAddressWitnessIndex({
      txId: subject.transaction_id,
      addrTxWits: addressWitnesses,
    });
    if (index === null) return null;
    witnessIndex = BigInt(index);
  } else {
    witnessIndex = reason.AddressWitnessSignatureInvalid.witness_index;
    if (
      !invalidSignatureTerminalContradiction({
        subject,
        witnessIndex,
        addressWitnesses,
      })
    )
      return null;
  }
  const compact = deriveMidgardNativeTxWitnessSetCompact(
    material.canonical.witnessSet,
  );
  return Object.freeze({
    subject,
    witnessIndex,
    witnessSetHash: material.compact.transactionWitnessSetHash.toString("hex"),
    witnessSet: {
      addr_tx_wits_hash: compact.addrTxWitsHash.toString("hex"),
      script_tx_wits_hash: compact.scriptTxWitsHash.toString("hex"),
      redeemer_tx_wits_hash: compact.redeemerTxWitsHash.toString("hex"),
    },
    addressWitnesses: Object.freeze(addressWitnesses),
    nativeTxCompactCbor: forced.value.submitted_source.compact_cbor,
  });
};

/** Stable identity shared by classification and the admitted proof opening. */
export const invalidSignatureForcedIdentity = (
  { subject, witnessIndex }: InvalidSignatureForcedEvidence,
  position: bigint,
) => {
  const txId = subject.transaction_id;
  return subject.rejection_reason === null
    ? {
        violationId: INVALID_SIGNATURE_VIOLATION_ID,
        detectionId: `${INVALID_SIGNATURE_VIOLATION_ID}:forced:${position.toString()}:${txId}:${witnessIndex.toString()}`,
      }
    : {
        violationId: INVALID_SIGNATURE_WRONGFUL_REJECTION_VIOLATION_ID,
        detectionId: `${INVALID_SIGNATURE_WRONGFUL_REJECTION_VIOLATION_ID}:${position.toString()}:${txId}`,
      };
};

export const detectInvalidSignatureForcedReplay = (
  block: CanonicalBlockEvidence,
): readonly CanonicalViolationDetection[] =>
  block.reconstruction.forcedTransactions.flatMap((forced, forcedIndex) => {
    const evidence = invalidSignatureEvidenceFromForcedSource(forced);
    if (evidence === null) return [];
    const { subject, witnessIndex } = evidence;
    const txId = subject.transaction_id;
    const position = BigInt(forcedIndex);
    return [
      {
        ...verdictDetectionSubject(subject),
        ...invalidSignatureForcedIdentity(evidence, position),
        headerHash: block.headerHash,
        position,
        diagnostic:
          subject.rejection_reason === null
            ? `forced transaction ${txId} carries invalid address witness ${witnessIndex.toString()}`
            : `forced transaction ${txId} has no invalid signature at its authenticated rejected coordinate`,
      },
    ];
  });
