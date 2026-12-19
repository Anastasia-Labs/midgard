import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";

import {
  detection,
  type OrderedTrace,
  type TransitionTraceDetection,
} from "./detect.detect-count-faults.js";
import { type TransitionTraceReconstruction } from "./reconstruct.transition-trace-reconstruction.js";
import {
  buildIndexedTraceProof,
  buildTypedL2TransactionSourceMembershipProof,
  membershipProof,
} from "./witnesses.build-source-membership-proof.js";

/**
 * Each fee fault is provable from the DA payload alone.
 * - Withdrawal/Deposit steps must leave `fees_collected` unchanged.
 * - Accepted L2Transaction steps must advance `fees_collected` by `body.fee`.
 * - Accepted ForcedTransaction steps (`ForcedTxValid`) must advance
 *   `fees_collected` by `body.fee`.
 * (Rejected forced transactions are checked by `detectInvalidNoOpTransitions`.)
 */
export const detectStepFeeFaults = async (
  reconstruction: TransitionTraceReconstruction,
  steps: OrderedTrace,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const { step, source } of steps) {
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

    if (
      step.phase === "L2Transaction" &&
      source?.phase === "L2Transaction" &&
      "L2TransactionEventKey" in step.event_key &&
      source.entry.txId === step.event_key.L2TransactionEventKey.tx_id &&
      source.entry.validity === "TxIsValid"
    ) {
      const expectedFee = source.entry.fee;
      if (step.post_fees_collected !== step.pre_fees_collected + expectedFee) {
        const [trace_proof, source_membership] = await Promise.all([
          buildIndexedTraceProof({
            reconstruction,
            stepIndex: step.step_index,
          }),
          buildTypedL2TransactionSourceMembershipProof({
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
      const expectedFee = source.entry.fee;
      if (step.post_fees_collected !== step.pre_fees_collected + expectedFee) {
        const [trace_proof, source_membership] = await Promise.all([
          buildIndexedTraceProof({
            reconstruction,
            stepIndex: step.step_index,
          }),
          membershipProof({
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
