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
import { decodeTransactionMaterial } from "../prepare-double-spend.resolve-double-spend-pair.js";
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
import { indexValidWithdrawalsByOutRef } from "./complete-replay.detect-min-ada.js";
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
export const detectWithdrawnReferenceInputs = async (
  evidence: CanonicalBlockEvidence,
): Promise<readonly CanonicalViolationDetection[]> => {
  const validWithdrawalsByOutRef = indexValidWithdrawalsByOutRef(
    evidence.reconstruction.withdrawals,
  );
  if (validWithdrawalsByOutRef.size === 0) return [];
  const transactions = await Promise.all(
    evidence.transactions.map(decodeTransactionMaterial),
  );
  const detections: CanonicalViolationDetection[] = [];
  for (
    let transactionIndex = 0;
    transactionIndex < transactions.length;
    transactionIndex += 1
  ) {
    const transaction = transactions[transactionIndex]!;
    if (transaction.nativeTxCompact.validity_code !== 0n) continue;
    for (
      let inputIndex = 0;
      inputIndex < transaction.referenceInputs.length;
      inputIndex += 1
    ) {
      const input = transaction.referenceInputs[inputIndex]!;
      const matches = validWithdrawalsByOutRef.get(
        `${input.transactionId}#${input.outputIndex.toString()}`,
      );
      if (matches === undefined) continue;
      for (const { withdrawal, withdrawalIndex } of matches) {
        detections.push({
          ...acceptedTransactionSubject(transaction.nodeTxId),
          detectionId: `${WITHDRAWN_REFERENCE_INPUT_VIOLATION_ID}:${transactionIndex.toString()}:${inputIndex.toString()}:${withdrawalIndex.toString()}:${transaction.nodeTxId}:${committedWithdrawalKeyBytes(withdrawal.key)}`,
          headerHash: evidence.headerHash,
          violationId: WITHDRAWN_REFERENCE_INPUT_VIOLATION_ID,
          position: BigInt(transactionIndex),
          diagnostic: `accepted transaction ${transaction.nodeTxId} reference input ${inputIndex.toString()} names the valid withdrawal leaf at ordinal ${withdrawalIndex.toString()}`,
        });
      }
    }
  }
  return detections;
};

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
      const contextIdentity = replayContextIdentity({ evidence, context });
      const detections = Object.freeze(
        (await replay(evidence, context)).map((detection) =>
          Object.freeze({ ...detection }),
        ),
      );
      const decision: CompleteCanonicalReplayDecision = Object.freeze({
        replayVersion: COMPLETE_CANONICAL_REPLAY,
        launchScope: frozenScope,
        headerHash: evidence.headerHash,
        payloadEnvelopeSha256: evidence.payloadEnvelopeSha256,
        payloadSha256: evidence.payloadSha256,
        context: contextIdentity,
        detections,
      });
      admittedDecisions.add(decision);
      return decision;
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
 * Complete da-hash-preimage absence decision after canonical reconstruction succeeds. A
 * malformed source leaf is routed before this replay by the authenticated raw
 * source-leaf branch; reaching canonical evidence proves every source leaf was
 * canonical and key/body-id bound, so the closed detector result is empty.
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
