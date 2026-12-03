/** The claim material for the event a validation-trace detection names, from
 * the same DA replay the detector ran: the detection's single subject event,
 * its pre-state ledger over the admitted predecessor from the block's one
 * walk the detector advanced, and its honest trace. */
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";

import { ledgerBeforeStep } from "../event-ledger.ledger.js";
import { EventLedgerReplayRefusal } from "../event-ledger.steps.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type {
  CanonicalBlockClassification,
  CanonicalViolationDetection,
} from "../workflow/classification.js";
import { completeCanonicalReplayPredecessorStoreLedger } from "../workflow/complete-replay.admit-complete-canonical-replay-predecessor.js";
import { VALIDATION_TRACE_VIOLATION_ID } from "../workflow/complete-replay.detect-accepted-transaction-faults.js";
import type { CompleteCanonicalReplayContext } from "../workflow/complete-replay.replay-context-identity.js";
import type { WorkflowJsonObject } from "../workflow/identity.js";
import { encodeValidationTraceDisputeArtifact } from "./artifact.js";
import {
  buildValidationTraceClaimMaterial,
  validationTraceClaimBuildHeld,
  type ValidationTraceClaimMaterial,
} from "./claim-material.js";
import { type CommittedL2Event, eventRunsPlutus } from "./replay.js";

export type DetectedValidationTraceClaim = {
  readonly event: CommittedL2Event;
  readonly material: ValidationTraceClaimMaterial;
};

export const detectedValidationTraceClaim = async ({
  evidence,
  context,
  detection,
  l1SlotConfig,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly context: CompleteCanonicalReplayContext | undefined;
  readonly detection: CanonicalViolationDetection;
  readonly l1SlotConfig: L1SlotConfig;
}): Promise<DetectedValidationTraceClaim> => {
  if (
    detection.violationId !== VALIDATION_TRACE_VIOLATION_ID ||
    detection.headerHash !== evidence.headerHash ||
    detection.frontier !== "accepted" ||
    detection.subjectEventKeyCbors.length !== 1
  )
    throw new Error(
      "validation claim: the detection is not one validation-trace event of this block",
    );
  const [subject] = detection.subjectEventKeyCbors;
  const event = evidence.reconstruction.sourceEvents.find(
    (candidate) => candidate.fingerprint === subject,
  );
  if (event === undefined || !eventRunsPlutus(event))
    throw new Error(
      "validation claim: the detected event is not an accepted normal transaction that runs Plutus",
    );
  const opening = evidence.reconstruction.eventToStepByFingerprint.get(
    event.fingerprint,
  );
  if (opening === undefined || opening.value.phase !== event.phase)
    throw new Error(
      "validation claim: the detected event has no committed event-to-step opening",
    );
  const predecessor = completeCanonicalReplayPredecessorStoreLedger({
    evidence,
    context,
  });
  const ledger = await ledgerBeforeStep({
    block: evidence,
    eventKey: event.eventKey,
    stepIndex: opening.value.step_index,
    predecessor,
  }).catch((cause: unknown) => {
    // A refused pre-state is the block's own, and decides; a read that
    // failed otherwise is held, as the detector holds it.
    throw cause instanceof EventLedgerReplayRefusal
      ? cause
      : validationTraceClaimBuildHeld(cause);
  });
  return {
    event,
    material: await buildValidationTraceClaimMaterial({
      evidence,
      event,
      ledger,
      l1SlotConfig,
    }),
  };
};

type FaultClassification = Extract<
  CanonicalBlockClassification,
  { readonly decision: "fault_detected" }
>;

/** The workflow artifact for the classification's selected detection. */
export const prepareValidationTraceArtifact = async ({
  evidence,
  context,
  classification,
  l1SlotConfig,
  onMaterial,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly context: CompleteCanonicalReplayContext | undefined;
  readonly classification: FaultClassification;
  readonly l1SlotConfig: L1SlotConfig;
  /** Receives the claim material the artifact was built from. */
  readonly onMaterial?: (material: ValidationTraceClaimMaterial) => void;
}): Promise<WorkflowJsonObject> => {
  if (classification.category !== "validationTraceDispute")
    throw new Error("validation-trace adapter received another family");
  const { material } = await detectedValidationTraceClaim({
    evidence,
    context,
    detection: classification.selected,
    l1SlotConfig,
  });
  onMaterial?.(material);
  return encodeValidationTraceDisputeArtifact({
    headerHash: evidence.headerHash,
    material,
  });
};
