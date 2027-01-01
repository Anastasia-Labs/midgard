import {
  decodeMidgardAddressWitnessItem,
  decodeMidgardFieldPreimage,
  decodeMidgardVersionedScript,
  deriveMidgardNativeTxWitnessSetCompact,
  MIDGARD_POSIX_TIME_NONE,
  verifyMidgardNativeScript,
} from "@al-ft/midgard-core";
import { MidgardTxCodecError } from "@al-ft/midgard-core/codec";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  forcedVerdictSubject,
  missingSignatureVkeyHash,
  type VerdictSubject,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import {
  claimedFieldItems,
  claimedItem,
} from "../evidence/claimed-coordinate.js";
import { buildForcedTransactionLeafMembershipProof } from "../transition-trace/witnesses.build-source-membership-proof.js";
import { forcedTransactionSubject } from "../workflow/detection-subject.js";
import { nativeScriptInvalidSignerSet } from "./evidence-machine.native-script-invalid-signer-set.js";

/** The witness item's script, or undefined when the item does not decode. */
export const decodedWitnessScript = (item: Uint8Array) => {
  try {
    return decodeMidgardVersionedScript(item);
  } catch (cause) {
    if (cause instanceof MidgardTxCodecError) return undefined;
    throw cause;
  }
};

/** Signer hashes for Direction A (`ForcedTxValid`, where Ed25519 is unchecked). */
const acceptedWitnessSignerHashes = (
  witnesses: readonly Uint8Array[],
): ReadonlySet<string> | undefined => {
  const hashes = new Set<string>();
  for (const item of witnesses) {
    try {
      const witness = decodeMidgardAddressWitnessItem(item);
      hashes.add(
        missingSignatureVkeyHash(
          Buffer.from(witness.verificationKey).toString("hex"),
        ),
      );
    } catch (cause) {
      if (cause instanceof MidgardTxCodecError) return undefined;
      throw cause;
    }
  }
  return hashes;
};

export const detectNativeScriptInvalidForcedReplay = (
  block: CanonicalBlockEvidence,
) =>
  block.reconstruction.forcedTransactions.flatMap(
    (transaction, forcedIndex) => {
      const verdict = transaction.value.verdict;
      const isForcedAccepted = verdict === "ForcedTxValid";
      if (
        !isForcedAccepted &&
        (typeof verdict.ForcedTxInvalid.reason === "string" ||
          !("WitnessNativeScriptFalse" in verdict.ForcedTxInvalid.reason))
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
          "native-script-invalid: forced preimage differs from authenticated leaf",
        );
      // A malformed field 6 is the field-shape families' to prove.
      const scripts = claimedFieldItems(material.fieldPreimages[6]!);
      if (scripts === undefined) return [];
      const body = material.canonical.body;
      const validityIntervalStart =
        body.validityIntervalStart === MIDGARD_POSIX_TIME_NONE
          ? undefined
          : body.validityIntervalStart;
      const validityIntervalEnd =
        body.validityIntervalEnd === MIDGARD_POSIX_TIME_NONE
          ? undefined
          : body.validityIntervalEnd;
      const witness = deriveMidgardNativeTxWitnessSetCompact(
        material.canonical.witnessSet,
      );
      const buildFinding = (
        witnesses: readonly Uint8Array[],
        subject: VerdictSubject,
        scriptIndex: bigint,
        scriptItemCbor: string,
      ) => ({
        ...forcedTransactionSubject(transaction.key),
        detectionId: `native-script-invalid:forced:${forcedIndex.toString()}:${transaction.value.tx_id}:${scriptIndex.toString()}`,
        violationId: "native-script-invalid" as const,
        headerHash: block.headerHash,
        position: BigInt(forcedIndex),
        forcedIndex,
        transactionId: transaction.value.tx_id,
        evidence: {
          subject,
          state: {
            subject,
            bad_tx_id: transaction.value.tx_id,
            bad_tx_witness_set_hash:
              material.compact.transactionWitnessSetHash.toString("hex"),
            validity_interval_start: body.validityIntervalStart,
            validity_interval_end: body.validityIntervalEnd,
            grammar_checkpoint_hash: "",
            grammar_complete: false,
            script_checkpoint_hash: "",
          },
          nativeTxCompactCbor: source.compact_cbor,
          nativeTxCanonicalCbor: Buffer.from(
            transaction.fullTransactionCbor,
          ).toString("hex"),
          scriptIndex,
          scriptItemCbor,
          addrWitnessItemCbors: witnesses.map((value) =>
            Buffer.from(value).toString("hex"),
          ),
          scriptWitnessItemCbors: scripts.map((value) =>
            Buffer.from(value).toString("hex"),
          ),
          witnessSet: {
            addr_tx_wits_hash: witness.addrTxWitsHash.toString("hex"),
            script_tx_wits_hash: witness.scriptTxWitsHash.toString("hex"),
            redeemer_tx_wits_hash: witness.redeemerTxWitsHash.toString("hex"),
          },
        },
      });
      if (isForcedAccepted) {
        const witnesses = claimedFieldItems(material.fieldPreimages[7]!);
        if (witnesses === undefined) return [];
        const witnessSigners = acceptedWitnessSignerHashes(witnesses);
        if (witnessSigners === undefined) return [];
        const subject = forcedVerdictSubject({
          transactionId: transaction.value.tx_id,
          sourceKey: transaction.key,
          rejectionReason: null,
        });
        return scripts.flatMap((item, index) => {
          const script = decodedWitnessScript(item);
          if (
            script === undefined ||
            script.language !== "NativeCardano" ||
            verifyMidgardNativeScript(script.nativeScript, {
              witnessSigners,
              validityIntervalStart,
              validityIntervalEnd,
            })
          )
            return [];
          return [
            buildFinding(
              witnesses,
              subject,
              BigInt(index),
              Buffer.from(item).toString("hex"),
            ),
          ];
        });
      }
      const reason = verdict.ForcedTxInvalid.reason;
      if (typeof reason !== "object" || !("WitnessNativeScriptFalse" in reason))
        return [];
      const scriptIndex = reason.WitnessNativeScriptFalse.script_index;
      // A position field 6 lacks names no script, so canonical validation
      // evaluated none there; step 02 closes it from the field's count.
      const item = claimedItem(scripts, scriptIndex);
      const script =
        item === undefined ? undefined : decodedWitnessScript(item);
      // An item that does not decode is witnessScriptDecoding's to prove; a
      // valid non-native witness script (e.g. PlutusV3/V4) routes to step 02's
      // absent-script close because canonical validation evaluates no native
      // script there.
      if (item !== undefined && script === undefined) return [];
      const witnesses = decodeMidgardFieldPreimage(material.fieldPreimages[7]!);
      const signers = nativeScriptInvalidSignerSet(
        witnesses,
        transaction.value.tx_id,
      );
      if (
        script !== undefined &&
        script.language === "NativeCardano" &&
        !verifyMidgardNativeScript(script.nativeScript, {
          witnessSigners: new Set(
            signers.hashes.map((hash) => hash.toString("hex")),
          ),
          validityIntervalStart,
          validityIntervalEnd,
        })
      )
        return [];
      const subject = forcedVerdictSubject({
        transactionId: transaction.value.tx_id,
        sourceKey: transaction.key,
        rejectionReason: reason,
      });
      return [
        buildFinding(
          witnesses,
          subject,
          scriptIndex,
          item === undefined || script?.language !== "NativeCardano"
            ? ""
            : Buffer.from(item).toString("hex"),
        ),
      ];
    },
  );

export const prepareNativeScriptInvalidForcedPlan = async ({
  block,
  detectionId,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly detectionId?: string;
}) => {
  const findings = detectNativeScriptInvalidForcedReplay(block);
  const finding =
    detectionId === undefined
      ? findings[0]
      : findings.find((value) => value.detectionId === detectionId);
  if (finding === undefined)
    throw new Error(
      "native-script-invalid: no authenticated wrongful rejection",
    );
  const transaction =
    block.reconstruction.forcedTransactions[finding.forcedIndex]!;
  const membership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: block.reconstruction,
    eventKey: { ForcedTransactionEventKey: { tx_order_id: transaction.key } },
  });
  return {
    ...finding,
    forcedSource: {
      header: block.header,
      membership,
    },
  };
};
