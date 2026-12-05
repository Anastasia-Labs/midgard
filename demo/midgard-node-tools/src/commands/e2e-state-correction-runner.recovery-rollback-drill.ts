import { createHash } from "node:crypto";

import {
  assertWorkflowActuationPermitIdentity,
  createWorkflowActuationPermitController,
  isWorkflowActuationRevokedError,
} from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import { decodeBlock } from "@al-ft/midgard-l1-follower";
import {
  closeWatcherJournalDatabase,
  createWatcherFaultProofSupervisor,
  openWatcherFaultDecisionJournal,
  readWatcherFaultDecisionEvidence,
  watcherFaultProofDeadline,
} from "mg-challenger";

import {
  completedRunnerOutcome,
  DRILL_LAUNCH_SCOPE,
  type DrillExecutionResult,
  journalFileSha256,
  makeDecisionAndObservations,
  waitUntil,
} from "./e2e-state-correction-runner.recovery-fixture.js";
import {
  buildCommitFaultTx,
  h32,
} from "./e2e-state-correction-runner.recovery-sim-chain.js";

export const runRollbackDrill = async ({
  drillId,
  journalRoot,
  hubOraclePolicyId,
  blueprintHash,
  releaseDepth,
  ordinal,
}: {
  readonly drillId:
    | "l1-rollback-before-finality"
    | "l1-rollback-after-finality-within-k";
  readonly journalRoot: string;
  readonly hubOraclePolicyId: string;
  readonly blueprintHash: string;
  readonly releaseDepth: number;
  readonly ordinal: number;
}): Promise<DrillExecutionResult> => {
  const authKey = createHash("sha256")
    .update(`recovery-auth:${hubOraclePolicyId}:${drillId}`)
    .digest();
  const fixture = await makeDecisionAndObservations({
    hubOraclePolicyId,
    blueprintHash,
    releaseDepth,
    ordinal,
  });
  try {
    const blocksBeforeRollback =
      drillId === "l1-rollback-before-finality" ? 1 : releaseDepth;
    await fixture.advanceEmptyBlocks(blocksBeforeRollback);
    const preRollbackObs = await fixture.readObservation(1);
    const classified = await fixture.classifyFromObservation(
      preRollbackObs,
      "available",
    );
    if (classified.decision !== "fault_detected") {
      throw new Error(`${drillId} failed to classify fault before rollback`);
    }
    const journal = await openWatcherFaultDecisionJournal({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
      authenticationKey: authKey,
    });
    await journal.appendLiveDecision(classified);

    const gen0Controller = createWorkflowActuationPermitController({
      decision: classified,
      rollbackGeneration: "0",
    });
    const gen0Permit = gen0Controller.permit;
    const submissionsByGen = new Map<string, number>();
    let revokedObserved = false;
    const removalTxHash = h32(0xd0 + (ordinal % 20));
    let completed = false;
    const finalDepth = fixture.securityParameter + 1;

    const supervisor = createWatcherFaultProofSupervisor({
      journalRoot,
      hubOraclePolicyId,
      deadlineAlertHeadroomMs: 60_000,
      queueAuthenticationKey: authKey,
      proofRetention: fixture.proofRetention,
      execution: {
        execute: async ({ job, actuationPermit }) => {
          if (job.rollbackGeneration === "0") {
            gen0Controller.revoke("l1_rollback_detected");
            try {
              assertWorkflowActuationPermitIdentity({
                permit: actuationPermit,
                category: job.category,
                rollbackGeneration: job.rollbackGeneration,
              });
            } catch (error) {
              if (isWorkflowActuationRevokedError(error)) {
                revokedObserved = true;
                return { kind: "authority_revoked" as const, error };
              }
              throw error;
            }
          }
          submissionsByGen.set(
            job.rollbackGeneration,
            (submissionsByGen.get(job.rollbackGeneration) ?? 0) + 1,
          );
          completed = true;
          return completedRunnerOutcome(
            hubOraclePolicyId,
            job,
            removalTxHash,
            finalDepth,
          );
        },
        verifyCompleted: async () =>
          completed
            ? {
                kind: "applicable" as const,
                terminal: {
                  correction: { removalTxHash },
                  observedAt: { confirmationDepth: finalDepth },
                } as never,
              }
            : { kind: "pending" as const, reason: "awaiting canonical branch" },
      },
    });
    await supervisor.requestProgress({
      observation: preRollbackObs,
      rollbackGeneration: "0",
      fault: {
        decision: classified,
        actuationPermit: gen0Permit,
        deadline: watcherFaultProofDeadline(
          preRollbackObs.finalizedHeaders[0]!,
        ),
      },
    });
    await waitUntil(
      `${drillId} rollback revocation`,
      () => supervisor.status().activeJob === null,
    );
    await supervisor.close();
    closeWatcherJournalDatabase(journalRoot);
    const beforeJournalSha256 = await journalFileSha256(journalRoot);
    if (!revokedObserved) {
      throw new Error(`${drillId} did not observe actuation permit revocation`);
    }

    const rewound = await fixture.store.rewind(fixture.commitPointBeforeFault);
    if (rewound.kind !== "rewound") {
      throw new Error(
        `${drillId} follower rewind failed: ${rewound.kind} (${"reason" in rewound ? `${rewound.reason}: ${rewound.detail}` : "error" in rewound ? String(rewound.error) : "noop"})`,
      );
    }
    fixture.chain.backward(1 + blocksBeforeRollback);
    const reCommit = fixture.chain.forward([
      buildCommitFaultTx(
        fixture.deployment,
        { txHash: fixture.initTxHash, index: 2 },
        { txHash: fixture.initTxHash, index: 1 },
        fixture.fault,
        901_001 + ordinal,
      ),
    ]);
    const appliedReCommit = await fixture.store.applyBlock(
      decodeBlock(reCommit.encoded.raw),
    );
    if (appliedReCommit.kind !== "applied") {
      throw new Error(
        `${drillId} canonical branch re-commit failed: ${appliedReCommit.kind}`,
      );
    }
    await fixture.advanceEmptyBlocks(releaseDepth);
    const postRollbackObs = await fixture.readObservation(1);
    const { permit: gen1Permit } = createWorkflowActuationPermitController({
      decision: classified,
      rollbackGeneration: "1",
    });
    const recoveredSupervisor = createWatcherFaultProofSupervisor({
      journalRoot,
      hubOraclePolicyId,
      deadlineAlertHeadroomMs: 60_000,
      queueAuthenticationKey: authKey,
      proofRetention: fixture.proofRetention,
      execution: {
        execute: async ({ job }) => {
          submissionsByGen.set(
            job.rollbackGeneration,
            (submissionsByGen.get(job.rollbackGeneration) ?? 0) + 1,
          );
          completed = true;
          return completedRunnerOutcome(
            hubOraclePolicyId,
            job,
            removalTxHash,
            finalDepth,
          );
        },
        verifyCompleted: async () => ({
          kind: "applicable" as const,
          terminal: {
            correction: { removalTxHash },
            observedAt: { confirmationDepth: finalDepth },
          } as never,
        }),
      },
    });
    await recoveredSupervisor.requestProgress({
      observation: postRollbackObs,
      rollbackGeneration: "1",
      fault: {
        decision: classified,
        actuationPermit: gen1Permit,
        deadline: watcherFaultProofDeadline(
          postRollbackObs.finalizedHeaders[0]!,
        ),
      },
    });
    await waitUntil(
      `${drillId} canonical recovery`,
      () =>
        recoveredSupervisor.status().activeJob === null &&
        recoveredSupervisor.status().queuedJobCount === 0,
    );
    const status = recoveredSupervisor.status();
    await recoveredSupervisor.close();
    closeWatcherJournalDatabase(journalRoot);
    const afterJournalSha256 = await journalFileSha256(journalRoot);

    const persisted = readWatcherFaultDecisionEvidence({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
    });
    return {
      beforeJournalSha256,
      afterJournalSha256,
      duplicateSubmissionCount: Math.max(
        0,
        (submissionsByGen.get("1") ?? 0) - 1,
      ),
      lostEvidenceCount: persisted.length === 0 ? 1 : 0,
      verifiedBeforeReconciliationCount: 0,
      unrecoverableWorkflowCount:
        status.phase === "accepting" && status.unfinishedObjectiveCount === 0
          ? 0
          : 1,
      manualRepairCount: 0,
    };
  } finally {
    closeWatcherJournalDatabase(journalRoot);
    await fixture.close();
  }
};
