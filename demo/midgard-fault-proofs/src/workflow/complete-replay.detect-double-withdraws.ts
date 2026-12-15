import { type FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";
import {
  committedWithdrawalKeyBytes,
  DOUBLE_WITHDRAW_VIOLATION_ID,
  isPayableWithdrawalLeaf,
  REFERENCE_INPUT_NO_IDX_VIOLATION_ID,
  WITHDRAWN_REFERENCE_INPUT_VIOLATION_ID,
} from "@al-ft/midgard-sdk/fraud-proof";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { detectMissingSignatureWrongfulRejections } from "../missing-signature/wrongful-rejection.js";
import { detectNoReferenceInputWrongfulRejections } from "../no-reference-input/wrongful-rejection.js";
import { detectNonExistentInputWrongfulRejections } from "../non-existent-input/wrongful-rejection.js";
import { detectReferenceInputNoIdxViolationsFromTransactions } from "../prepare-reference-input-no-idx.decode-tx.js";
import { type CanonicalViolationDetection } from "./classification.js";
import {
  completeCanonicalReplayPredecessorStoreLedger,
  detectDoubleSpends,
  detectLedgerRelativeMissingInputs,
  detectNetworkIds,
} from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import {
  detectCanonicalDecodability,
  detectCommittedFieldShape,
  detectInvalidRanges,
  detectMissingSignatures,
  detectZeroInputs,
} from "./complete-replay.detect-accepted-transaction-faults.js";
import { detectWithdrawnTxInputs } from "./complete-replay.detect-min-ada.js";
import {
  admittedDecisions,
  admittedReplayers,
  COMPLETE_CANONICAL_REPLAY,
  type CompleteCanonicalReplay,
  type CompleteCanonicalReplayContext,
  type CompleteCanonicalReplayDecision,
  replayContextIdentity,
} from "./complete-replay.replay-context-identity.js";
import {
  acceptedTransactionSubject,
  withdrawalSubject,
} from "./detection-subject.js";

/** Complete same-block accepted reference-input/withdrawal intersection. */
export const detectWithdrawnReferenceInputs = (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> =>
  detectWithdrawnTxInputs(evidence, {
    field: "referenceInputs",
    violationId: WITHDRAWN_REFERENCE_INPUT_VIOLATION_ID,
    inputLabel: "reference input",
    verb: "names",
  });

export const detectReferenceInputNoIdxViolations = (
  evidence: CanonicalBlockEvidence,
): readonly CanonicalViolationDetection[] =>
  detectReferenceInputNoIdxViolationsFromTransactions(
    evidence.transactions,
  ).map((detection) => ({
    ...acceptedTransactionSubject(detection.badTxId),
    detectionId: `${REFERENCE_INPUT_NO_IDX_VIOLATION_ID}:${detection.badTxIndex.toString()}:${detection.badReferenceInputIndex.toString()}:${detection.badTxId}:${detection.producingTxId}:${detection.badReferenceInputOutputIndex.toString()}:${detection.producingTxOutputCount.toString()}`,
    headerHash: evidence.headerHash,
    violationId: REFERENCE_INPUT_NO_IDX_VIOLATION_ID,
    position: BigInt(detection.badTxIndex),
    diagnostic: `transaction ${detection.badTxId} reference input ${detection.badReferenceInputIndex.toString()} names output ${detection.badReferenceInputOutputIndex.toString()} beyond same-block producer ${detection.producingTxId}'s ${detection.producingTxOutputCount.toString()} outputs`,
  }));

const sameOutputReference = (
  left: {
    readonly transactionId: string;
    readonly outputIndex: bigint;
  },
  right: {
    readonly transactionId: string;
    readonly outputIndex: bigint;
  },
): boolean =>
  left.transactionId.toLowerCase() === right.transactionId.toLowerCase() &&
  left.outputIndex === right.outputIndex;

/**
 * Complete same-block scan for two distinct payable withdrawal leaves which
 * drain the same L2 output. The reconstruction has already re-admitted every
 * leaf from public DA against the L1-committed counted withdrawals root.
 */
export const detectDoubleWithdraws = (
  evidence: CanonicalBlockEvidence,
): readonly CanonicalViolationDetection[] => {
  const withdrawals = evidence.reconstruction.withdrawals;
  const byOutRef = new Map<
    string,
    {
      readonly withdrawal: (typeof withdrawals)[number];
      readonly index: number;
    }[]
  >();
  for (let index = 0; index < withdrawals.length; index += 1) {
    const withdrawal = withdrawals[index]!;
    if (!isPayableWithdrawalLeaf(withdrawal.value)) continue;
    const outRef = withdrawal.value.body.l2_outref;
    const key = `${outRef.transactionId.toLowerCase()}#${outRef.outputIndex.toString()}`;
    const bucket = byOutRef.get(key);
    if (bucket === undefined) {
      byOutRef.set(key, [{ withdrawal, index }]);
    } else {
      bucket.push({ withdrawal, index });
    }
  }
  const detections: {
    readonly firstIndex: number;
    readonly secondIndex: number;
    readonly detection: CanonicalViolationDetection;
  }[] = [];
  for (const bucket of byOutRef.values()) {
    if (bucket.length < 2) continue;
    for (let i = 0; i < bucket.length; i += 1) {
      const { withdrawal: first, index: firstIndex } = bucket[i]!;
      const firstKey = committedWithdrawalKeyBytes(first.key);
      for (let j = i + 1; j < bucket.length; j += 1) {
        const { withdrawal: second, index: secondIndex } = bucket[j]!;
        if (sameOutputReference(first.key, second.key)) continue;
        const secondKey = committedWithdrawalKeyBytes(second.key);
        detections.push({
          firstIndex,
          secondIndex,
          detection: {
            ...withdrawalSubject(first.key, second.key),
            detectionId: `${DOUBLE_WITHDRAW_VIOLATION_ID}:${firstIndex.toString()}:${secondIndex.toString()}:${firstKey}:${secondKey}`,
            headerHash: evidence.headerHash,
            violationId: DOUBLE_WITHDRAW_VIOLATION_ID,
            position: BigInt(secondIndex),
            diagnostic: `withdrawal leaves ${firstIndex.toString()} and ${secondIndex.toString()} are both payable for the same L2 output`,
          },
        });
      }
    }
  }
  if (detections.length > 1) {
    detections.sort(
      (a, b) => a.firstIndex - b.firstIndex || a.secondIndex - b.secondIndex,
    );
  }
  return detections.map(({ detection }) => detection);
};

/** Bind the admitted context before replay can stage any ledger edits. */
export const beginReplay = (
  launchScope: CompleteCanonicalReplay["launchScope"],
  evidence: CanonicalBlockEvidence,
  context: CompleteCanonicalReplayContext | undefined,
) => {
  const identity = replayContextIdentity({ evidence, context });
  return (
    detections: readonly CanonicalViolationDetection[],
  ): CompleteCanonicalReplayDecision => {
    const decision: CompleteCanonicalReplayDecision = Object.freeze({
      replayVersion: COMPLETE_CANONICAL_REPLAY,
      launchScope,
      headerHash: evidence.headerHash,
      payloadEnvelopeSha256: evidence.payloadEnvelopeSha256,
      payloadSha256: evidence.payloadSha256,
      context: identity,
      detections: Object.freeze(
        detections.map((detection) => Object.freeze({ ...detection })),
      ),
    });
    admittedDecisions.add(decision);
    return decision;
  };
};

export const completeReplayer = (
  launchScope: readonly FraudProofCatalogueCategoryName[],
  replay: (
    evidence: CanonicalBlockEvidence,
    context: CompleteCanonicalReplayContext | undefined,
  ) => Promise<readonly CanonicalViolationDetection[]>,
): CompleteCanonicalReplay => {
  const frozenScope = Object.freeze([...launchScope]);
  const replayer: CompleteCanonicalReplay = Object.freeze({
    replayVersion: COMPLETE_CANONICAL_REPLAY,
    launchScope: frozenScope,
    replay: async (
      evidence: CanonicalBlockEvidence,
      context?: CompleteCanonicalReplayContext,
    ) => {
      const seal = beginReplay(frozenScope, evidence, context);
      return seal(await replay(evidence, context));
    },
  });
  admittedReplayers.add(replayer);
  return replayer;
};

/** Runtime admission for application-installed replay bundles. */
export const requireCompleteCanonicalReplayBundle = (
  replayer: CompleteCanonicalReplay,
): readonly FraudProofCatalogueCategoryName[] => {
  if (
    !admittedReplayers.has(replayer) ||
    replayer.replayVersion !== COMPLETE_CANONICAL_REPLAY
  ) {
    throw new Error(
      "production workflow requires a closed canonical replay bundle",
    );
  }
  return replayer.launchScope;
};

/** Complete replay for the constrained double-spend family surface. */
export const DOUBLE_SPEND_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["doubleSpend"],
  detectDoubleSpends,
);

/** Complete accepted spend-input scan at each authenticated event pre-state. */
export const NON_EXISTENT_INPUT_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["nonExistentInput"],
  async (evidence, context) => [
    ...(await detectLedgerRelativeMissingInputs({
      evidence,
      context,
      kind: "spend",
    })),
    ...(await detectNonExistentInputWrongfulRejections({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    })),
  ],
);

/** Complete replay for every transaction/output covered by the network-id family. */
export const NETWORK_ID_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["networkId"],
  async (evidence) => detectNetworkIds(evidence),
);

/** Complete replay for the two-step invalid-range family. */
export const INVALID_RANGE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["invalidRange"],
  detectInvalidRanges,
);

/** Complete replay for the two-step zero-input family. */
export const ZERO_INPUT_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["zeroInput"],
  detectZeroInputs,
);

/** Complete accepted and wrongful-rejected reference-input scan. */
export const NO_REFERENCE_INPUT_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["noReferenceInput"],
  async (evidence, context) => [
    ...(await detectLedgerRelativeMissingInputs({
      evidence,
      context,
      kind: "reference",
    })),
    ...(await detectNoReferenceInputWrongfulRejections({
      block: evidence,
      predecessor: completeCanonicalReplayPredecessorStoreLedger({
        evidence,
        context,
      }),
    })),
  ],
);

/**
 * Canonical reconstruction derives every normal key and leaf from its full
 * transaction and authenticates the root. It cannot expose a key mismatch.
 */
export const DA_HASH_PREIMAGE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["daHashPreimage"],
  async () => [],
);

/** Complete replay for all nine committed native-transaction field slots. */
export const COMMITTED_FIELD_SHAPE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["committedFieldShape"],
  async (evidence) => detectCommittedFieldShape(evidence),
);

/** Complete total-envelope scan over all nine fields of every transaction. */
export const CANONICAL_DECODABILITY_COMPLETE_CANONICAL_REPLAY =
  completeReplayer(["canonicalDecodability"], async (evidence) =>
    detectCanonicalDecodability(evidence),
  );

/** Complete required-signer scan of every committed accepted transaction. */
export const MISSING_SIGNATURE_COMPLETE_CANONICAL_REPLAY = completeReplayer(
  ["missingSignature"],
  async (evidence) => [
    ...(await detectMissingSignatures(evidence)),
    ...detectMissingSignatureWrongfulRejections({ block: evidence }),
  ],
);
