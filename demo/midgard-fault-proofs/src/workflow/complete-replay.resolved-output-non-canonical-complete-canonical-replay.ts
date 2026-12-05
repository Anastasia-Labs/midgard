import { encodeProofThreadForcedSourceKey } from "@al-ft/midgard-sdk/fraud-proof";
import { type VerdictSubject } from "@al-ft/midgard-sdk/fraud-proof";

import { detectDistinctAssetAccumulationLimitReplay } from "../distinct-asset-accumulation-limit/replay.js";
import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { detectExecutionNativeScriptInvalidReplay } from "../execution-native-script-invalid/replay.js";
import { detectExecutionSourceScriptDecodingReplay } from "../execution-source-script-decoding/replay.js";
import { detectFieldItemWidthIllegalCompleteReplay } from "../field-item-width-illegal/replay.js";
import { detectFieldPreimageLengthCompleteReplay } from "../field-preimage-length-mismatch/evidence.js";
import { detectInvalidSignatureWrongfulRejections } from "../invalid-signature/wrongful-rejection.js";
import { detectMinAdaForcedReplay } from "../min-ada/forced.js";
import { detectMinFeeForcedReplay } from "../min-fee-forced.js";
import { detectMintDeclaredAssetLimitForcedReplay } from "../mint-declared-asset-limit/replay.js";
import { detectMissingRedeemerReplay } from "../missing-redeemer/replay.js";
import { detectMissingScriptSourceReplay } from "../missing-script-source/replay.js";
import { detectNativeScriptDecodingReplay } from "../native-script-decoding/replay.js";
import { detectNativeScriptInvalidForcedReplay } from "../native-script-invalid/forced.js";
import { detectObserversForbiddenForcedReplay } from "../observers-forbidden-on-untagged-network/replay.js";
import { detectOutputReferenceScriptDecodingCanonicalViolations } from "../output-reference-script-decoding/output-reference-script-decoding.canonical-findings.js";
import { detectProtectedOutputSignerMissingCompleteReplay } from "../protected-output-signer-missing/protected-output-signer-missing.js";
import { protectedOutputSignerEvidenceIdentity } from "../protected-output-signer-missing/workflow.js";
import { detectReceivePurposeLanguageReplay } from "../receive-purpose-language/replay.js";
import {
  detectResolvedOutputNonCanonicalEvent,
  resolvedOutputEvidenceIdentity,
  resolvedOutputReplayEvents,
} from "../resolved-output-non-canonical/resolved-output-non-canonical.js";
import { detectScriptIntegrityHashMismatchReplay } from "../script-integrity-hash-mismatch/replay.js";
import { detectScriptIntegrityHashMissingFromCanonicalEvidence } from "../script-integrity-hash-missing/replay.js";
import {
  detectSpendInputSignerMissingEvent,
  spendInputSignerReplayEvents,
} from "../spend-input-signer-missing/spend-input-signer-missing.js";
import { spendInputSignerWorkflowEvidenceIdentity } from "../spend-input-signer-missing/workflow.js";
import { detectTransactionOutputNonCanonicalCompleteReplay } from "../transaction-output-non-canonical/workflow.detect-transaction-output-non-canonical-complete-replay.js";
import { detectUnusedRedeemerReplay } from "../unused-redeemer/replay.js";
import { detectUnusedScriptWitnessReplay } from "../unused-script-witness/replay.js";
import { detectWitnessScriptDecodingCompleteReplay } from "../witness-script-decoding/workflow.detect-witness-script-decoding-complete-replay.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import {
  detectL2TxMistags,
  detectMinFees,
} from "./complete-replay.detect-accepted-transaction-faults.js";
import {
  completeReplayer,
  detectDoubleWithdraws,
  detectReferenceInputNoIdxViolations,
} from "./complete-replay.detect-double-withdraws.js";
import {
  detectInputNoIdxViolations,
  detectInputSetUniqueness,
  detectInvalidSignatures,
  detectMinAda,
  detectNativeScriptInvalid,
} from "./complete-replay.detect-min-ada.js";
import { type CompleteCanonicalReplay } from "./complete-replay.replay-context-identity.js";
import { subjectOf, verdictDetectionSubject } from "./detection-subject.js";
import {
  type FabricatedDepositEvidenceAuthority,
  requireFabricatedDepositEvidenceAuthority,
} from "./fabricated-deposit-evidence.js";
import {
  type FabricatedWithdrawalEvidenceAuthority,
  requireFabricatedWithdrawalEvidenceAuthority,
} from "./fabricated-withdrawal-evidence.js";
import { collectReplayFindingBatches } from "./replay-prerequisite.js";

/** Complete Ed25519 verification of every committed address witness. */
export const INVALID_SIGNATURE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["invalidSignature"],
  async (evidence) => [
    ...(await detectInvalidSignatures(evidence)),
    ...detectInvalidSignatureWrongfulRejections({ block: evidence }).map(
      (detection) => ({
        ...subjectOf(detection),
        detectionId: detection.detectionId,
        headerHash: detection.headerHash,
        violationId: detection.violationId,
        position: detection.position,
        diagnostic: `forced transaction ${detection.transactionId} has no invalid signature at its authenticated rejected coordinate`,
      }),
    ),
  ],
);

/**
 * Complete committed-deposit scan with each candidate classified against the
 * concrete public L1 authority. The returned replayer is opaque-admitted like
 * every fixed replay bundle; structural evidence-authority copies are refused.
 */
export const createFabricatedDepositCompleteCanonicalReplay = ({
  authority,
  owner,
}: {
  readonly authority: FabricatedDepositEvidenceAuthority;
  readonly owner: string;
}): CompleteCanonicalReplay => {
  const admitted = requireFabricatedDepositEvidenceAuthority(authority);
  return completeReplayer(["fabricatedDeposit"], async (evidence) =>
    (await admitted.detect(evidence, owner)).map(({ detection }) => detection),
  );
};

/** Complete committed-withdrawal scan against the concrete public L1 authority. */
export const createFabricatedWithdrawalCompleteCanonicalReplay = ({
  authority,
  owner,
}: {
  readonly authority: FabricatedWithdrawalEvidenceAuthority;
  readonly owner: string;
}): CompleteCanonicalReplay => {
  const admitted = requireFabricatedWithdrawalEvidenceAuthority(authority);
  return completeReplayer(["fabricatedWithdrawal"], async (evidence) =>
    (await admitted.detect(evidence, owner)).map(({ detection }) => detection),
  );
};

/** Complete evaluation of all accepted native script witnesses. */
export const NATIVE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["nativeScriptDecoding"],
    async (evidence, context) =>
      await detectNativeScriptDecodingReplay({
        block: evidence,
        predecessor: completeCanonicalReplayPredecessorStoreLedger({
          evidence,
          context,
        }),
      }),
  );

/** Complete missing-redeemer replay: script purposes of admitted transactions,
 * forced `RedeemerMissing` rejections, and forced rejections whose reason
 * names no purpose. */
export const MISSING_REDEEMER_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["missingRedeemer"],
  async (evidence, context) =>
    await detectMissingRedeemerReplay({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

/** Complete missing-script-source replay: script purposes of admitted
 * transactions, forced `ScriptSourceMissing` and `RedeemerMissing`
 * rejections, and forced rejections whose reason names no purpose. */
export const MISSING_SCRIPT_SOURCE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["missingScriptSource"],
  async (evidence, context) =>
    await detectMissingScriptSourceReplay({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

/** Complete unused-redeemer replay: admitted transactions with a redeemer,
 * forced `UnusedRedeemer` rejections, and forced rejections with a redeemer
 * recorded at or after the unused audit. */
export const UNUSED_REDEEMER_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["unusedRedeemer"],
  async (evidence, context) =>
    await detectUnusedRedeemerReplay({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

/** Complete receive-purpose-language replay: admitted transactions with a
 * redeemer, and forced rejections recording
 * `ReceivePurposePlutusV3Forbidden`. */
export const RECEIVE_PURPOSE_LANGUAGE_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["receivePurposeLanguage"],
    async (evidence, context) =>
      await detectReceivePurposeLanguageReplay({
        block: evidence,
        predecessor: completeCanonicalReplayPredecessorStoreLedger({
          evidence,
          context,
        }),
      }),
  );

/** Complete script-integrity-hash-mismatch replay: admitted transactions,
 * forced rejections recording the mismatch, and forced rejections whose
 * reason ranks after the script-integrity phase. */
export const SCRIPT_INTEGRITY_HASH_MISMATCH_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["scriptIntegrityHashMismatch"],
    async (evidence, context) =>
      await detectScriptIntegrityHashMismatchReplay({
        block: evidence,
        predecessor: completeCanonicalReplayPredecessorStoreLedger({
          evidence,
          context,
        }),
      }),
  );

/** Complete execution-source-script-decoding replay: forced rejections
 * recording a native script decoding reason. */
export const EXECUTION_SOURCE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["executionSourceScriptDecoding"],
    async (evidence, context) =>
      await detectExecutionSourceScriptDecodingReplay({
        block: evidence,
        predecessor: completeCanonicalReplayPredecessorStoreLedger({
          evidence,
          context,
        }),
      }),
  );

/** Complete execution-native-script-invalid replay: admitted transactions
 * with a script purpose, forced `ExecutionNativeScriptFalse` rejections, and
 * forced rejections whose reason ranks at or after the execution phase. */
export const EXECUTION_NATIVE_SCRIPT_INVALID_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["executionNativeScriptInvalid"],
    async (evidence, context) =>
      await detectExecutionNativeScriptInvalidReplay({
        block: evidence,
        predecessor: completeCanonicalReplayPredecessorStoreLedger({
          evidence,
          context,
        }),
      }),
  );

/** Complete distinct-asset-accumulation-limit replay: admitted transactions
 * and forced rejections whose reason ranks in or after the value phase. */
export const DISTINCT_ASSET_ACCUMULATION_LIMIT_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["distinctAssetAccumulationLimit"],
    async (evidence, context) =>
      await detectDistinctAssetAccumulationLimitReplay({
        block: evidence,
        predecessor: completeCanonicalReplayPredecessorStoreLedger({
          evidence,
          context,
        }),
      }),
  );
/** Complete unused-script-witness replay: admitted transactions carrying a
 * script witness, forced rejections recording an unused witness, and forced
 * rejections whose reason ranks at or after the unused audit. */
export const UNUSED_SCRIPT_WITNESS_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["unusedScriptWitness"],
  async (evidence, context) =>
    await detectUnusedScriptWitnessReplay({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    }),
);

export const NATIVE_SCRIPT_INVALID_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["nativeScriptInvalid"],
  async (evidence) => [
    ...(await detectNativeScriptInvalid(evidence)),
    ...detectNativeScriptInvalidForcedReplay(evidence),
  ],
);

/** Complete accepted and forced transaction-output min-Ada scan. */
export const MIN_ADA_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["minAda"],
  async (evidence) => [
    ...(await detectMinAda(evidence)),
    ...detectMinAdaForcedReplay(evidence),
  ],
);

/** Complete same-block input/producer output-count scan. */
export const INPUT_NO_IDX_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["nonExistentInputNoIndex"],
  detectInputNoIdxViolations,
);

/** Complete same-block reference-input/producer output-count scan. */
export const REFERENCE_INPUT_NO_IDX_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["referenceInputNoIdx"], async (evidence) =>
    detectReferenceInputNoIdxViolations(evidence),
  );

/** Complete scan of every committed withdrawal pair in the accused block. */
export const DOUBLE_WITHDRAW_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["doubleWithdraw"],
  async (evidence) => detectDoubleWithdraws(evidence),
);

/** Complete scan of every normal transactions-root leaf for code-1 mistags. */
export const L2_TX_MISTAG_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["l2TxMistag"],
  detectL2TxMistags,
);

/** Complete exact-size/header-schedule fee scan of every transaction leaf. */
export const MIN_FEE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["minFee"],
  async (evidence) => [
    ...(await detectMinFees(evidence)),
    ...detectMinFeeForcedReplay(evidence),
  ],
);

/** Complete input-set scan for every accepted transaction leaf. */
export const INPUT_SET_UNIQUENESS_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["inputSetUniqueness"],
  detectInputSetUniqueness,
);

/** Complete scan of forced field-length wrongful-rejection contradictions. */
export const FIELD_PREIMAGE_LENGTH_MISMATCH_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["fieldPreimageLengthMismatch"], async (evidence) =>
    detectFieldPreimageLengthCompleteReplay(evidence),
  );

/** Complete scan of every output and mint item for illegal committed width. */
export const FIELD_ITEM_WIDTH_ILLEGAL_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["fieldItemWidthIllegal"], async (evidence) =>
    detectFieldItemWidthIllegalCompleteReplay(evidence),
  );

/**
 * Complete accepted and forced scan for malformed field-6 native scripts and
 * undecodable field-6 Plutus scripts.
 */
export const WITNESS_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["witnessScriptDecoding"], async (evidence) =>
    detectWitnessScriptDecodingCompleteReplay(evidence),
  );

/** Complete accepted and forced scan for missing required integrity hashes. */
export const SCRIPT_INTEGRITY_HASH_MISSING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["scriptIntegrityHashMissing"], async (evidence) =>
    detectScriptIntegrityHashMissingFromCanonicalEvidence(evidence),
  );

/** Complete accepted and forced scan for non-canonical transaction outputs. */
export const TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["transactionOutputNonCanonical"], async (evidence) =>
    detectTransactionOutputNonCanonicalCompleteReplay(evidence),
  );

/** Complete resolved-input scan, each input against the ledger before its
 * own event. */
export const RESOLVED_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(
    ["resolvedOutputNonCanonical"],
    async (evidence, context) => {
      const predecessor = completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      });
      return await collectReplayFindingBatches(
        resolvedOutputReplayEvents(evidence),
        async (event) =>
          (
            await detectResolvedOutputNonCanonicalEvent({
              block: evidence,
              predecessor,
              event,
            })
          ).map((finding) => ({
            ...verdictDetectionSubject(finding.subject),
            detectionId: `resolved-output-non-canonical:${resolvedOutputEvidenceIdentity(finding)}`,
            headerHash: evidence.headerHash,
            violationId: "resolved-output-non-canonical",
            position: verdictSubjectReplayPosition(evidence, finding.subject),
            diagnostic: "authenticated resolved output is non-canonical",
          })),
      );
    },
  );

/** Complete exact forced-rejection scan; accepted crossings use the raw route. */
export const MINT_DECLARED_ASSET_LIMIT_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["mintDeclaredAssetLimit"], async (evidence) =>
    detectMintDeclaredAssetLimitForcedReplay(evidence),
  );

const verdictSubjectReplayPosition = (
  evidence: CanonicalBlockEvidence,
  subject: VerdictSubject,
): bigint => {
  const index =
    subject.source_kind === 0n
      ? evidence.transactions.findIndex(
          (transaction) => transaction.nodeTxId === subject.transaction_id,
        )
      : evidence.reconstruction.forcedTransactions.findIndex(
          (transaction) =>
            transaction.value.tx_id === subject.transaction_id &&
            encodeProofThreadForcedSourceKey(transaction.key).toString(
              "hex",
            ) === subject.source_key,
        );
  if (index < 0) {
    throw new Error(
      "signer replay finding does not belong to its authenticated transaction frontier",
    );
  }
  return BigInt(index);
};

/** Complete spend-signature scan against the classifier-admitted predecessor ledger. */
export const SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["spendInputSignerMissing"], async (evidence, context) => {
    const predecessor = completeCanonicalReplayPredecessorStoreLedger({
      evidence,
      context,
    });
    return await collectReplayFindingBatches(
      spendInputSignerReplayEvents(evidence),
      async (event) =>
        (
          await detectSpendInputSignerMissingEvent({
            block: evidence,
            predecessor,
            event,
          })
        ).map((finding) => ({
          ...verdictDetectionSubject(finding.subject),
          detectionId: `spend-input-signer-missing:${spendInputSignerWorkflowEvidenceIdentity(finding)}`,
          headerHash: evidence.headerHash,
          violationId: "spend-input-signer-missing",
          position: verdictSubjectReplayPosition(evidence, finding.subject),
          diagnostic:
            "authenticated spend input has no valid matching key witness",
        })),
    );
  });

/** Complete protected-output signature scan over accepted and exact forced subjects. */
export const PROTECTED_OUTPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["protectedOutputSignerMissing"], async (evidence) =>
    detectProtectedOutputSignerMissingCompleteReplay(evidence).map(
      (finding) => ({
        ...verdictDetectionSubject(finding.subject),
        detectionId: `protected-output-signer-missing:${protectedOutputSignerEvidenceIdentity(finding)}`,
        headerHash: evidence.headerHash,
        violationId: "protected-output-signer-missing",
        position: verdictSubjectReplayPosition(evidence, finding.subject),
        diagnostic:
          "authenticated protected output has no valid matching key witness",
      }),
    ),
  );

/** Forced half of the observer rule; accepted crossings use the raw route. */
export const OBSERVERS_FORBIDDEN_ON_UNTAGGED_NETWORK_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["observersForbiddenOnUntaggedNetwork"], async (evidence) =>
    detectObserversForbiddenForcedReplay(evidence),
  );

/**
 * Complete accepted and forced scan for malformed native and undecodable
 * Plutus output reference scripts.
 */
export const OUTPUT_REFERENCE_SCRIPT_DECODING_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["outputReferenceScriptDecoding"], async (evidence) =>
    detectOutputReferenceScriptDecodingCanonicalViolations(evidence),
  );
