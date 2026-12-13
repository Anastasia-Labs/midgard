import { decodeMidgardLedgerOutputCommitment } from "@al-ft/midgard-core";
import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import {
  detectCountFaults,
  detection,
  detectTraceBoundaryFaults,
  orderedTrace,
  type TransitionTraceDetection,
  type TransitionTraceDetectionEvidence,
} from "./detect.detect-count-faults.js";
import {
  detectDuplicateTraceEvents,
  detectEventToStepMismatches,
  detectInvalidNoOpTransitions,
  detectSourceMembershipMismatches,
  detectTraceLinkFaults,
} from "./detect.detect-source-membership-mismatches.js";
import { detectStepFeeFaults } from "./detect.detect-step-fee-faults.js";
import {
  mpfProofFromWitness,
  normalizedMpfRoot,
  requireDeletionKeepsTwoChildren,
} from "./detect.mpf-proof-from-witness.js";
import { detectL2TransactionTransitions } from "./detect.replay-l2-transaction-transition.js";
import {
  eventKeyFingerprint,
  eventKeyPhase,
  type TransitionTraceReconstruction,
} from "./reconstruct.transition-trace-reconstruction.js";
import {
  buildOmittedDueL1EventFault,
  buildValidDepositTransitionWitness,
  type OmittedDueL1EventEvidence,
  type OutOfWindowSourceEventEvidence,
} from "./witnesses.build-omitted-due-l1-event-fault.js";
import { buildOutOfWindowSourceEventFault } from "./witnesses.build-out-of-window-source-event-fault.js";
import { buildValidWithdrawalTransitionWitness } from "./witnesses.build-source-non-membership-proof.js";

const detectSingleLedgerTransitions = async (
  reconstruction: TransitionTraceReconstruction,
  evidence: TransitionTraceDetectionEvidence,
): Promise<readonly TransitionTraceDetection[]> => {
  const results: TransitionTraceDetection[] = [];
  for (const kind of ["deposit", "withdrawal"] as const) {
    const items =
      kind === "deposit"
        ? (evidence.depositTransitions ?? [])
        : (evidence.withdrawalTransitions ?? []);
    for (const item of items) {
      const inserting = "projectedUtxo" in item;
      const witness = inserting
        ? await buildValidDepositTransitionWitness({
            reconstruction,
            stepIndex: item.stepIndex,
            evidence: item,
          })
        : await buildValidWithdrawalTransitionWitness({
            reconstruction,
            stepIndex: item.stepIndex,
            evidence: item,
          });
      const source =
        "ValidDepositTransition" in witness
          ? witness.ValidDepositTransition
          : "ValidWithdrawalTransition" in witness
            ? witness.ValidWithdrawalTransition
            : undefined;
      if (source === undefined)
        throw new Error(
          "Single ledger transition witness has a different kind",
        );
      const mutation = inserting ? item.projectedUtxo : item.spentUtxo;
      const outRef =
        "ValidDepositTransition" in witness
          ? witness.ValidDepositTransition.source_membership.key
          : (
              witness as Extract<
                SDK.InvalidOneStepTransitionWitness,
                { ValidWithdrawalTransition: unknown }
              >
            ).ValidWithdrawalTransition.source_membership.value.body.l2_outref;
      const key = encodeMidgardSpendInputItem({
        txId: Buffer.from(outRef.transactionId, "hex"),
        outputIndex: Number(outRef.outputIndex),
      });
      if (mutation.key !== key.toString("hex"))
        throw new Error(
          "Single ledger transition key differs from authenticated source",
        );
      decodeMidgardLedgerOutputCommitment(Buffer.from(mutation.value, "hex"));
      const proof = mpfProofFromWitness({
        key,
        value: Buffer.from(mutation.value, "hex"),
        proof:
          "insert_proof" in mutation
            ? mutation.insert_proof
            : mutation.delete_proof,
        label: `${kind} transition mutation`,
      });
      if (!("insert_proof" in mutation))
        requireDeletionKeepsTwoChildren({
          proof: mutation.delete_proof,
          opening: mutation.opening,
          label: `${kind} transition mutation`,
        });
      if (
        normalizedMpfRoot(proof.verify(!inserting), "transition pre-root") !==
        source.trace_proof.value.pre_utxos_root
      )
        throw new Error(
          "Single ledger transition proof differs from authenticated pre-root",
        );
      const after = normalizedMpfRoot(
        proof.verify(inserting),
        "transition post-root",
      );
      if (after !== source.trace_proof.value.post_utxos_root)
        results.push(
          detection({
            reconstruction,
            kind: "invalidOneStepTransition",
            invariant: `${kind}_transition_matches_authenticated_replay`,
            diagnostic: `${kind} trace step ${item.stepIndex} differs from its authenticated ledger mutation.`,
            fault: SDK.invalidOneStepTransitionFault(witness),
          }),
        );
    }
  }
  return results;
};

const detectOmittedDueL1Events = async (
  reconstruction: TransitionTraceReconstruction,
  evidence: readonly OmittedDueL1EventEvidence[],
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const item of evidence) {
    const eventKey =
      item.kind === "deposit"
        ? ({
            DepositEventKey: { deposit_id: item.depositId },
          } as SDKCore.EventKey)
        : item.kind === "withdrawal"
          ? ({
              WithdrawalEventKey: { withdrawal_id: item.withdrawalId },
            } as SDKCore.EventKey)
          : ({
              ForcedTransactionEventKey: { tx_order_id: item.txOrderId },
            } as SDKCore.EventKey);
    const fingerprint = eventKeyFingerprint(eventKey);
    if (!reconstruction.sourceEventsByFingerprint.has(fingerprint)) {
      detections.push(
        detection({
          reconstruction,
          kind: "omittedDueL1Event",
          invariant: "due_l1_event_is_in_source_root",
          diagnostic: `Due ${item.kind} L1 event ${fingerprint} is absent from the committed ${eventKeyPhase(
            eventKey,
          )} source root.`,
          fault: await buildOmittedDueL1EventFault({
            reconstruction,
            evidence: item,
          }),
        }),
      );
    }
  }
  return detections;
};

const detectOutOfWindowSourceEvents = async (
  reconstruction: TransitionTraceReconstruction,
  evidence: readonly OutOfWindowSourceEventEvidence[],
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const item of evidence) {
    const eventKey =
      item.kind === "deposit"
        ? ({
            DepositEventKey: { deposit_id: item.depositId },
          } as SDKCore.EventKey)
        : item.kind === "withdrawal"
          ? ({
              WithdrawalEventKey: { withdrawal_id: item.withdrawalId },
            } as SDKCore.EventKey)
          : ({
              ForcedTransactionEventKey: { tx_order_id: item.txOrderId },
            } as SDKCore.EventKey);
    const fingerprint = eventKeyFingerprint(eventKey);
    if (reconstruction.sourceEventsByFingerprint.has(fingerprint)) {
      detections.push(
        detection({
          reconstruction,
          kind: "outOfWindowSourceEvent",
          invariant: "source_event_is_within_block_window",
          diagnostic: `Out-of-window ${item.kind} L1 event ${fingerprint} is present in the committed source root.`,
          fault: await buildOutOfWindowSourceEventFault({
            reconstruction,
            evidence: item,
          }),
        }),
      );
    }
  }
  return detections;
};

export const detectTransitionTraceFaults = async (
  reconstruction: TransitionTraceReconstruction,
  evidence: TransitionTraceDetectionEvidence = {},
): Promise<readonly TransitionTraceDetection[]> => {
  const steps = orderedTrace(reconstruction);
  return [
    ...detectCountFaults(reconstruction),
    ...(await detectTraceBoundaryFaults(reconstruction)),
    ...(await detectTraceLinkFaults(reconstruction, steps)),
    ...(await detectDuplicateTraceEvents(reconstruction, steps)),
    ...(await detectEventToStepMismatches(reconstruction, steps)),
    ...(await detectSourceMembershipMismatches(reconstruction, steps)),
    ...(await detectStepFeeFaults(reconstruction, steps)),
    ...(await detectInvalidNoOpTransitions(reconstruction, steps)),
    ...(await detectL2TransactionTransitions(
      reconstruction,
      evidence.l2TransactionTransitions ?? [],
    )),
    ...(await detectSingleLedgerTransitions(reconstruction, evidence)),
    ...(await detectOmittedDueL1Events(
      reconstruction,
      evidence.omittedDueL1Events ?? [],
    )),
    ...(await detectOutOfWindowSourceEvents(
      reconstruction,
      evidence.outOfWindowSourceEvents ?? [],
    )),
  ];
};
