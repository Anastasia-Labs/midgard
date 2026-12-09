import {
  computeMidgardNativeTxId,
  decodeMidgardForcedTxCompact,
  decodeMidgardNativeTxCompact,
} from "@al-ft/midgard-core/codec";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import {
  detection,
  orderedTrace,
  sourceForStep,
  type TransitionTraceDetection,
} from "./detect.detect-count-faults.js";
import { type TransitionTraceReconstruction } from "./reconstruct.transition-trace-reconstruction.js";
import {
  buildIndexedTraceProof,
  buildRawL2TransactionSourceMembershipProof,
  leafKeyMembershipProof,
} from "./witnesses.build-source-membership-proof.js";

/**
 * O(1) structural fee-accounting detector. Every fee fault is provable from the
 * block's own DA payload without a predecessor ledger:
 * - Withdrawal/Deposit steps must leave `fees_collected` unchanged.
 * - Accepted L2Transaction steps must advance `fees_collected` by `body.fee`.
 * - Accepted ForcedTransaction steps (`ForcedTxValid`) must advance
 *   `fees_collected` by `body.fee`.
 * (Rejected forced transactions are checked by `detectInvalidNoOpTransitions`.)
 */
export const detectStepFeeFaults = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const step of orderedTrace(reconstruction)) {
    if (step.phase === "Withdrawal" || step.phase === "Deposit") {
      if (step.post_fees_collected !== step.pre_fees_collected) {
        const trace_proof = await buildIndexedTraceProof({
          reconstruction,
          stepIndex: step.step_index,
        });
        detections.push(
          detection({
            reconstruction,
            kind: "stepFeeFault",
            invariant: "non_fee_step_fee_unchanged",
            diagnostic: `${step.phase} trace step ${step.step_index.toString()} changes fees_collected from ${step.pre_fees_collected.toString()} to ${step.post_fees_collected.toString()}.`,
            fault: SDKFraudProof.stepFeeFault({
              NonFeeStepFeeDelta: { trace_proof },
            }),
          }),
        );
      }
      continue;
    }

    const source = sourceForStep(reconstruction, step);

    if (
      step.phase === "L2Transaction" &&
      source?.phase === "L2Transaction" &&
      "L2TransactionEventKey" in step.event_key &&
      source.entry.txId === step.event_key.L2TransactionEventKey.tx_id
    ) {
      let expectedFee: bigint;
      try {
        const compact = decodeMidgardNativeTxCompact(
          Buffer.from(source.entry.value.source.compact_cbor, "hex"),
        );
        if (
          compact.validity !== "TxIsValid" ||
          computeMidgardNativeTxId(compact).toString("hex") !==
            source.entry.txId
        ) {
          continue;
        }
        expectedFee = compact.transactionBody.fee;
      } catch {
        continue;
      }
      if (step.post_fees_collected !== step.pre_fees_collected + expectedFee) {
        const [trace_proof, source_membership] = await Promise.all([
          buildIndexedTraceProof({
            reconstruction,
            stepIndex: step.step_index,
          }),
          buildRawL2TransactionSourceMembershipProof({
            reconstruction,
            txId: source.entry.txId,
          }),
        ]);
        detections.push(
          detection({
            reconstruction,
            kind: "stepFeeFault",
            invariant: "accepted_l2_tx_step_fee_matches_body",
            diagnostic: `L2 transaction trace step ${step.step_index.toString()} advances fees_collected from ${step.pre_fees_collected.toString()} to ${step.post_fees_collected.toString()}, expected ${(step.pre_fees_collected + expectedFee).toString()} (fee=${expectedFee.toString()}).`,
            fault: SDKFraudProof.stepFeeFault({
              AcceptedL2TxFeeFault: {
                trace_proof,
                source_membership,
              },
            }),
          }),
        );
      }
      continue;
    }

    if (
      step.phase === "ForcedTransaction" &&
      source?.phase === "ForcedTransaction" &&
      source.entry.value.verdict === "ForcedTxValid" &&
      "ForcedTransactionEventKey" in step.event_key
    ) {
      let expectedFee: bigint;
      try {
        const compact = decodeMidgardForcedTxCompact(
          Buffer.from(source.entry.value.submitted_source.compact_cbor, "hex"),
        );
        if (
          computeMidgardNativeTxId(compact).toString("hex") !==
          source.entry.value.tx_id
        ) {
          continue;
        }
        expectedFee = compact.transactionBody.fee;
      } catch {
        continue;
      }
      if (step.post_fees_collected !== step.pre_fees_collected + expectedFee) {
        const [trace_proof, source_membership] = await Promise.all([
          buildIndexedTraceProof({
            reconstruction,
            stepIndex: step.step_index,
          }),
          leafKeyMembershipProof({
            root: reconstruction.rootData.forcedTransactions,
            entry: source.entry,
          }),
        ]);
        detections.push(
          detection({
            reconstruction,
            kind: "stepFeeFault",
            invariant: "accepted_forced_tx_step_fee_matches_body",
            diagnostic: `Accepted forced transaction trace step ${step.step_index.toString()} advances fees_collected from ${step.pre_fees_collected.toString()} to ${step.post_fees_collected.toString()}, expected ${(step.pre_fees_collected + expectedFee).toString()} (fee=${expectedFee.toString()}).`,
            fault: SDKFraudProof.stepFeeFault({
              AcceptedForcedTxFeeFault: {
                trace_proof,
                source_membership,
              },
            }),
          }),
        );
      }
    }
  }
  return detections;
};
