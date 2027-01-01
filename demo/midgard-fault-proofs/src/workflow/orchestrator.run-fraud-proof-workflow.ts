import {
  admitAuthenticatedStateQueueHeaderObservation,
  type AuthenticatedStateQueueHeaderObservation,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { prepareDaHashPreimageFromCommittedLeaves } from "../prepare-da-hash-preimage.js";
import {
  type CanonicalViolationDetection,
  classifyCanonicalBlockViolations,
} from "./classification.classify-canonical-block-violations.js";
import type { CompleteCanonicalReplayContext } from "./complete-replay.js";
import { daHashPreimageArtifact } from "./da-hash-preimage.artifact-input.js";
import type {
  FraudProofWorkflowRegistry,
  FraudProofWorkflowTerminalVerifier,
} from "./orchestrator.fraud-proof-family-workflow-adapter.js";
import type { FraudProofWorkflowRunResult } from "./orchestrator.fraud-proof-workflow-run-result.js";
import { verifiedReleaseFinality } from "./orchestrator.immutable-fraud-proof-workflow-registry.js";
import { runAdmittedFraudProofWorkflow } from "./orchestrator.run-admitted-fraud-proof-workflow.js";
import type { FraudProofReleaseFinalityAuthority } from "./release-finality-policy.js";
import type { WorkflowRun } from "./workflow-run.js";

/** Canonical-block classified workflow entry retained for all ordinary families. */
export const runFraudProofWorkflow = async ({
  hubOraclePolicyId,
  evidence,
  detections,
  replayContext,
  registry,
  run,
  terminalVerifier,
  releaseFinalityAuthority,
  maxActions,
}: {
  readonly hubOraclePolicyId: string;
  readonly evidence: CanonicalBlockEvidence;
  readonly detections: readonly CanonicalViolationDetection[];
  readonly replayContext?: CompleteCanonicalReplayContext;
  readonly registry: FraudProofWorkflowRegistry;
  readonly run: WorkflowRun;
  readonly terminalVerifier: FraudProofWorkflowTerminalVerifier;
  readonly releaseFinalityAuthority: FraudProofReleaseFinalityAuthority;
  readonly maxActions?: number;
}): Promise<FraudProofWorkflowRunResult> => {
  const verified = await verifiedReleaseFinality({
    hubOraclePolicyId,
    authority: releaseFinalityAuthority,
  });
  const classification = await classifyCanonicalBlockViolations({
    evidence,
    detections,
    minimumConfirmationDepth: 1,
  });
  if (classification.decision !== "fault_detected") {
    return { kind: classification.decision, classification };
  }
  return await runAdmittedFraudProofWorkflow({
    hubOraclePolicyId: verified.hubOraclePolicyId,
    category: classification.category,
    headerHash: evidence.headerHash,
    prepareFamilyArtifact: async (adapter) =>
      await adapter.prepare({
        evidence,
        classification,
        ...(replayContext === undefined ? {} : { replayContext }),
      }),
    registry,
    run,
    terminalVerifier,
    releaseFinality: verified.releaseFinality,
    ...(maxActions === undefined ? {} : { maxActions }),
  });
};

/**
 * Explicit raw leaves are untrusted. Rebuild their counted root against the
 * admitted L1 observation before handing an artifact to the workflow.
 */
export const runDaHashPreimageWorkflowFromCommittedLeaves = async ({
  hubOraclePolicyId,
  observation,
  entries,
  registry,
  run,
  terminalVerifier,
  releaseFinalityAuthority,
  maxActions,
}: {
  readonly hubOraclePolicyId: string;
  readonly observation: AuthenticatedStateQueueHeaderObservation;
  readonly entries: readonly (readonly [string, string])[];
  readonly registry: FraudProofWorkflowRegistry;
  readonly run: WorkflowRun;
  readonly terminalVerifier: FraudProofWorkflowTerminalVerifier;
  readonly releaseFinalityAuthority: FraudProofReleaseFinalityAuthority;
  readonly maxActions?: number;
}): Promise<FraudProofWorkflowRunResult> => {
  const scope = [...registry.keys()];
  if (scope.length !== 1 || scope[0] !== "daHashPreimage") {
    throw new Error(
      `dedicated da-hash-preimage workflow requires the exact daHashPreimage registry; found=${scope.join(",")}`,
    );
  }
  const verified = await verifiedReleaseFinality({
    hubOraclePolicyId,
    authority: releaseFinalityAuthority,
  });
  const admitted = await admitAuthenticatedStateQueueHeaderObservation({
    observation,
    minimumConfirmationDepth: 1,
  });
  const plan = await prepareDaHashPreimageFromCommittedLeaves({
    headerHash: admitted.headerHash,
    committedTransactionsRoot: admitted.header.transactionsRoot,
    l2TransactionCount: admitted.header.l2TransactionCount,
    entries,
  });
  return await runAdmittedFraudProofWorkflow({
    hubOraclePolicyId: verified.hubOraclePolicyId,
    category: "daHashPreimage",
    headerHash: plan.headerHash,
    prepareFamilyArtifact: () => daHashPreimageArtifact(plan),
    registry,
    run,
    terminalVerifier,
    releaseFinality: verified.releaseFinality,
    ...(maxActions === undefined ? {} : { maxActions }),
  });
};
