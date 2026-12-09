import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import {
  detection,
  maybeUnsupported,
  orderedTrace,
  sourceForStep,
  type TransitionTraceDetection,
} from "./detect.detect-count-faults.js";
import { traceStepPhaseFault } from "./phase-band.js";
import {
  eventKeyFingerprint,
  type TransitionTraceReconstruction,
} from "./reconstruct.transition-trace-reconstruction.js";
import { buildInvalidForcedTransactionNoOpWitness } from "./witnesses.build-omitted-due-l1-event-fault.js";
import { buildDuplicateTraceEventFault } from "./witnesses.build-out-of-window-source-event-fault.js";
import {
  buildEventToStepMismatchFault,
  buildInvalidWithdrawalNoOpWitness,
  buildMappedEventMissingFromSourceFault,
  buildSourceEventMissingTraceFault,
  buildSourcePhaseMismatchFault,
  buildTraceLinkFault,
} from "./witnesses.build-source-non-membership-proof.js";

export const detectTraceLinkFaults = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  const steps = orderedTrace(reconstruction);
  for (let index = 0; index < steps.length - 1; index += 1) {
    const lower = steps[index]!;
    const upper = steps[index + 1]!;
    if (
      lower.post_utxos_root !== upper.pre_utxos_root ||
      lower.post_fees_collected !== upper.pre_fees_collected
    ) {
      const rootMismatch = lower.post_utxos_root !== upper.pre_utxos_root;
      detections.push(
        detection({
          reconstruction,
          kind: "traceLink",
          invariant: rootMismatch
            ? "adjacent_trace_roots"
            : "adjacent_trace_fees",
          diagnostic: rootMismatch
            ? `Trace step ${lower.step_index.toString()} post_utxos_root ${lower.post_utxos_root} does not equal step ${upper.step_index.toString()} pre_utxos_root ${upper.pre_utxos_root}.`
            : `Trace step ${lower.step_index.toString()} post_fees_collected ${lower.post_fees_collected.toString()} does not equal step ${upper.step_index.toString()} pre_fees_collected ${upper.pre_fees_collected.toString()}.`,
          fault: await buildTraceLinkFault({
            reconstruction,
            lowerStepIndex: lower.step_index,
          }),
        }),
      );
    }
  }
  return detections;
};

export const detectDuplicateTraceEvents = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const seen = new Map<string, SDKCore.TransitionStep>();
  const detections: TransitionTraceDetection[] = [];
  for (const step of orderedTrace(reconstruction)) {
    const fingerprint = eventKeyFingerprint(step.event_key);
    const prior = seen.get(fingerprint);
    if (prior !== undefined && prior.step_index !== step.step_index) {
      detections.push(
        detection({
          reconstruction,
          kind: "duplicateTraceEvent",
          invariant: "trace_event_key_unique",
          diagnostic: `Trace steps ${prior.step_index.toString()} and ${step.step_index.toString()} both commit event key ${fingerprint}.`,
          fault: await buildDuplicateTraceEventFault({
            reconstruction,
            leftStepIndex: prior.step_index,
            rightStepIndex: step.step_index,
          }),
        }),
      );
    } else {
      seen.set(fingerprint, step);
    }
  }
  return detections;
};

export const detectEventToStepMismatches = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const step of orderedTrace(reconstruction)) {
    const mapped = reconstruction.eventToStepByFingerprint.get(
      eventKeyFingerprint(step.event_key),
    );
    const mapMismatch =
      mapped === undefined ||
      mapped.value.step_index !== step.step_index ||
      mapped.value.phase !== step.phase;
    // An e2s entry that agrees with the trace still proves the step
    // misplaced when the step breaks its header phase band or its own event
    // key's phase (the same EventToStepMismatch arm).
    const phaseFault = mapMismatch
      ? undefined
      : traceStepPhaseFault(reconstruction.header, step);
    if (mapMismatch || phaseFault !== undefined) {
      const mappedText =
        mapped === undefined
          ? "absent"
          : `step_index=${mapped.value.step_index.toString()},phase=${mapped.value.phase}`;
      detections.push(
        detection({
          reconstruction,
          kind: "eventToStepMismatch",
          invariant: phaseFault?.invariant ?? "event_to_step_matches_trace",
          diagnostic:
            phaseFault?.diagnostic ??
            `Trace step ${step.step_index.toString()} maps event key ${eventKeyFingerprint(
              step.event_key,
            )}, but event_to_step is ${mappedText}.`,
          fault: await buildEventToStepMismatchFault({
            reconstruction,
            stepIndex: step.step_index,
          }),
        }),
      );
    }
  }
  return detections;
};

export const detectSourceMembershipMismatches = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const mapped of reconstruction.eventToStep) {
    const fingerprint = eventKeyFingerprint(mapped.key);
    const source = reconstruction.sourceEventsByFingerprint.get(fingerprint);
    const trace = reconstruction.traceByStepIndex.get(mapped.value.step_index);
    if (source === undefined && trace !== undefined) {
      detections.push(
        await maybeUnsupported(
          async () =>
            detection({
              reconstruction,
              kind: "sourceMembershipMismatch",
              invariant: "mapped_event_has_source_member",
              diagnostic: `event_to_step maps event key ${fingerprint}, but the source root for phase ${mapped.value.phase} has no matching member.`,
              fault: await buildMappedEventMissingFromSourceFault({
                reconstruction,
                stepIndex: mapped.value.step_index,
                eventKey: mapped.key,
              }),
            }),
          {
            kind: "sourceMembershipMismatch",
            invariant: "mapped_event_has_source_member",
            diagnostic: `event_to_step maps event key ${fingerprint}, but the source root for phase ${mapped.value.phase} has no matching member.`,
            reason: "",
          },
        ),
      );
    }
  }
  for (const source of reconstruction.sourceEvents) {
    if (!reconstruction.eventToStepByFingerprint.has(source.fingerprint)) {
      detections.push(
        await maybeUnsupported(
          async () =>
            detection({
              reconstruction,
              kind: "sourceMembershipMismatch",
              invariant: "source_event_has_event_to_step_member",
              diagnostic: `Source event ${source.fingerprint} is committed in ${source.phase}, but event_to_step has no matching member.`,
              fault: await buildSourceEventMissingTraceFault({
                reconstruction,
                eventKey: source.eventKey,
              }),
            }),
          {
            kind: "sourceMembershipMismatch",
            invariant: "source_event_has_event_to_step_member",
            diagnostic: `Source event ${source.fingerprint} is committed in ${source.phase}, but event_to_step has no matching member.`,
            reason: "",
          },
        ),
      );
    }
  }
  for (const step of orderedTrace(reconstruction)) {
    const source = sourceForStep(reconstruction, step);
    if (source !== undefined && source.phase !== step.phase) {
      detections.push(
        await maybeUnsupported(
          async () =>
            detection({
              reconstruction,
              kind: "sourceMembershipMismatch",
              invariant: "source_phase_matches_trace_phase",
              diagnostic: `Trace step ${step.step_index.toString()} phase ${step.phase} does not match source phase ${source.phase}.`,
              fault: await buildSourcePhaseMismatchFault({
                reconstruction,
                stepIndex: step.step_index,
              }),
            }),
          {
            kind: "sourceMembershipMismatch",
            invariant: "source_phase_matches_trace_phase",
            diagnostic: `Trace step ${step.step_index.toString()} phase ${step.phase} does not match source phase ${source.phase}.`,
            reason: "",
          },
        ),
      );
    }
  }
  return detections;
};

export const detectInvalidNoOpTransitions = async (
  reconstruction: TransitionTraceReconstruction,
): Promise<readonly TransitionTraceDetection[]> => {
  const detections: TransitionTraceDetection[] = [];
  for (const step of orderedTrace(reconstruction)) {
    const source = sourceForStep(reconstruction, step);
    if (source === undefined) {
      continue;
    }
    if (
      source.phase === "Withdrawal" &&
      source.entry.value.validity !== "WithdrawalIsValid" &&
      (step.pre_utxos_root !== step.post_utxos_root ||
        step.pre_fees_collected !== step.post_fees_collected)
    ) {
      const witness = await buildInvalidWithdrawalNoOpWitness({
        reconstruction,
        stepIndex: step.step_index,
      });
      detections.push(
        detection({
          reconstruction,
          kind: "invalidOneStepTransition",
          invariant: "invalid_withdrawal_is_no_op",
          diagnostic:
            step.pre_utxos_root !== step.post_utxos_root
              ? `Invalid withdrawal trace step ${step.step_index.toString()} changes UTxO root from ${step.pre_utxos_root} to ${step.post_utxos_root}.`
              : `Invalid withdrawal trace step ${step.step_index.toString()} changes fees_collected from ${step.pre_fees_collected.toString()} to ${step.post_fees_collected.toString()}.`,
          fault: SDK.invalidOneStepTransitionFault(witness),
        }),
      );
    }
    if (
      source.phase === "ForcedTransaction" &&
      source.entry.value.verdict !== "ForcedTxValid" &&
      (step.pre_utxos_root !== step.post_utxos_root ||
        step.pre_fees_collected !== step.post_fees_collected)
    ) {
      const witness = await buildInvalidForcedTransactionNoOpWitness({
        reconstruction,
        stepIndex: step.step_index,
      });
      detections.push(
        detection({
          reconstruction,
          kind: "invalidOneStepTransition",
          invariant: "invalid_forced_transaction_is_no_op",
          diagnostic:
            step.pre_utxos_root !== step.post_utxos_root
              ? `Invalid forced transaction trace step ${step.step_index.toString()} changes UTxO root from ${step.pre_utxos_root} to ${step.post_utxos_root}.`
              : `Invalid forced transaction trace step ${step.step_index.toString()} changes fees_collected from ${step.pre_fees_collected.toString()} to ${step.post_fees_collected.toString()}.`,
          fault: SDK.invalidOneStepTransitionFault(witness),
        }),
      );
    }
  }
  return detections;
};
