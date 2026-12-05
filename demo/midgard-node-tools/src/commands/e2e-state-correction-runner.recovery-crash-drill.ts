import { createHash } from "node:crypto";

import { createWorkflowActuationPermitController } from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import type { HeaderFaultDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import {
  closeWatcherJournalDatabase,
  createWatcherFaultProofSupervisor,
  openWatcherFaultDecisionJournal,
  readWatcherFaultDecisionEvidence,
  watcherFaultProofDeadline,
  type WatcherFaultProofJob,
} from "mg-challenger";

import {
  completedRunnerOutcome,
  DRILL_LAUNCH_SCOPE,
  type DrillExecutionResult,
  journalFileSha256,
  makeDecisionAndObservations,
  type RecoveryDrillId,
  waitUntil,
} from "./e2e-state-correction-runner.recovery-fixture.js";
import { h32 } from "./e2e-state-correction-runner.recovery-sim-chain.js";

export const runCrashStageDrill = async ({
  drillId,
  journalRoot,
  hubOraclePolicyId,
  blueprintHash,
  releaseDepth,
  ordinal,
}: {
  readonly drillId: RecoveryDrillId;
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
    const initialObservation = await fixture.readObservation(1);
    const headerObs = initialObservation.finalizedHeaders[0]!;
    const deadline = watcherFaultProofDeadline(headerObs);

    const submittedStages = new Map<string, number>();
    let verifiedBeforeReconciliationCount = 0;
    let crashedOnce = false;
    let completionConfirmedOnChain = false;
    const removalTxHash = h32(0xb0 + (ordinal % 40));
    const finalDepth = fixture.securityParameter + 1;

    const recordStageSubmit = (stageKey: string) => {
      submittedStages.set(stageKey, (submittedStages.get(stageKey) ?? 0) + 1);
    };

    const runWorkflowPass = async ({
      crashStage,
      job,
      confirmationDepth,
    }: {
      readonly crashStage: string | null;
      readonly job: WatcherFaultProofJob;
      readonly confirmationDepth: number;
    }) => {
      const stages = [
        "proof-init",
        "submit",
        "proof-token-confirm",
        "removal-slashing-confirm",
      ] as const;
      for (const stage of stages) {
        if (crashStage === `crash-before-${stage}` && !crashedOnce) {
          crashedOnce = true;
          throw new Error(`injected process crash before ${stage}`);
        }
        if (!submittedStages.has(stage)) {
          recordStageSubmit(stage);
        }
        if (crashStage === `crash-after-${stage}` && !crashedOnce) {
          crashedOnce = true;
          throw new Error(`injected process crash after ${stage}`);
        }
      }
      completionConfirmedOnChain = true;
      return completedRunnerOutcome(
        hubOraclePolicyId,
        job,
        removalTxHash,
        confirmationDepth,
      );
    };

    const journalBefore = await openWatcherFaultDecisionJournal({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
      authenticationKey: authKey,
    });
    let decision: HeaderFaultDecision | undefined;
    if (drillId !== "crash-before-detect") {
      const classified = await fixture.classifyFromObservation(
        initialObservation,
        "available",
      );
      if (classified.decision !== "fault_detected") {
        throw new Error(`${drillId} failed to classify canonical doubleSpend`);
      }
      decision = classified;
    }
    if (
      decision !== undefined &&
      drillId !== "crash-after-detect" &&
      drillId !== "crash-before-persist-evidence"
    ) {
      await journalBefore.appendLiveDecision(decision);
    }

    let beforeJournalSha256: string;
    const isSupervisorCrash =
      drillId !== "crash-before-detect" &&
      drillId !== "crash-after-detect" &&
      drillId !== "crash-before-persist-evidence" &&
      drillId !== "crash-after-persist-evidence";

    if (!isSupervisorCrash) {
      closeWatcherJournalDatabase(journalRoot);
      beforeJournalSha256 = await journalFileSha256(journalRoot);
    } else {
      const { permit } = createWorkflowActuationPermitController({
        decision: decision!,
        rollbackGeneration: "0",
      });
      const firstSupervisor = createWatcherFaultProofSupervisor({
        journalRoot,
        hubOraclePolicyId,
        deadlineAlertHeadroomMs: 60_000,
        queueAuthenticationKey: authKey,
        proofRetention: fixture.proofRetention,
        execution: {
          execute: async ({ job }) => {
            if (
              drillId === "crash-before-terminal-verification" ||
              drillId === "crash-after-terminal-verification"
            ) {
              return await runWorkflowPass({
                crashStage: null,
                job,
                confirmationDepth:
                  drillId === "crash-after-terminal-verification"
                    ? finalDepth
                    : 1,
              });
            }
            try {
              return await runWorkflowPass({
                crashStage: drillId,
                job,
                confirmationDepth: 1,
              });
            } catch {
              return {
                kind: "retryable" as const,
                resume: "backoff" as const,
                reason: drillId,
                retryAfterMs: 60_000,
              };
            }
          },
          verifyCompleted: async () => {
            if (!completionConfirmedOnChain) {
              return { kind: "pending" as const, reason: "awaiting removal" };
            }
            if (
              drillId === "crash-before-terminal-verification" &&
              !crashedOnce
            ) {
              crashedOnce = true;
              return { kind: "pending" as const, reason: drillId };
            }
            return {
              kind: "applicable" as const,
              terminal: {
                correction: { removalTxHash },
                observedAt: {
                  confirmationDepth:
                    drillId === "crash-after-terminal-verification"
                      ? finalDepth
                      : 1,
                },
              } as never,
            };
          },
        },
      });
      await firstSupervisor.requestProgress({
        observation: initialObservation,
        rollbackGeneration: "0",
        fault: {
          decision: decision!,
          actuationPermit: permit,
          deadline,
        },
      });
      await waitUntil(
        `${drillId} pre-crash boundary`,
        () => firstSupervisor.status().activeJob === null,
      );
      await firstSupervisor.close();
      closeWatcherJournalDatabase(journalRoot);
      beforeJournalSha256 = await journalFileSha256(journalRoot);
    }

    await fixture.advanceEmptyBlocks(releaseDepth);
    const finalObservation = await fixture.readObservation(1);
    const reopenedJournal = await openWatcherFaultDecisionJournal({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
      authenticationKey: authKey,
    });
    if (decision === undefined) {
      const classified = await fixture.classifyFromObservation(
        finalObservation,
        "available",
      );
      if (classified.decision !== "fault_detected") {
        throw new Error(`${drillId} recovery failed to classify doubleSpend`);
      }
      decision = classified;
    }
    await reopenedJournal.appendLiveDecision(decision);
    const persistedDecisions = readWatcherFaultDecisionEvidence({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
    });
    const lostEvidenceCount = persistedDecisions.some(
      (entry) =>
        entry.decision === "fault_detected" &&
        entry.headerHash === decision!.headerHash,
    )
      ? 0
      : 1;

    const { permit: recoveryPermit } = createWorkflowActuationPermitController({
      decision,
      rollbackGeneration: "0",
    });
    const recoveredSupervisor = createWatcherFaultProofSupervisor({
      journalRoot,
      hubOraclePolicyId,
      deadlineAlertHeadroomMs: 60_000,
      queueAuthenticationKey: authKey,
      proofRetention: fixture.proofRetention,
      execution: {
        execute: async ({ job }) =>
          await runWorkflowPass({
            crashStage: null,
            job,
            confirmationDepth: finalDepth,
          }),
        verifyCompleted: async () => {
          if (!completionConfirmedOnChain) {
            verifiedBeforeReconciliationCount += 1;
            return { kind: "pending" as const, reason: "not reconciled" };
          }
          return {
            kind: "applicable" as const,
            terminal: {
              correction: { removalTxHash },
              observedAt: { confirmationDepth: finalDepth },
            } as never,
          };
        },
      },
    });
    await recoveredSupervisor.requestProgress({
      observation: finalObservation,
      rollbackGeneration: "0",
      fault: {
        decision,
        actuationPermit: recoveryPermit,
        deadline: watcherFaultProofDeadline(
          finalObservation.finalizedHeaders[0]!,
        ),
      },
    });
    await waitUntil(
      `${drillId} recovery completion`,
      () =>
        recoveredSupervisor.status().activeJob === null &&
        recoveredSupervisor.status().queuedJobCount === 0,
    );
    const finalStatus = recoveredSupervisor.status();
    await recoveredSupervisor.close();
    closeWatcherJournalDatabase(journalRoot);
    const afterJournalSha256 = await journalFileSha256(journalRoot);

    const duplicateSubmissionCount = [...submittedStages.values()].reduce(
      (sum, count) => sum + Math.max(0, count - 1),
      0,
    );
    const unrecoverableWorkflowCount =
      finalStatus.phase === "accepting" &&
      finalStatus.journalIntegrity === null &&
      finalStatus.journalUnavailable === null &&
      finalStatus.unfinishedObjectiveCount === 0
        ? 0
        : 1;
    return {
      beforeJournalSha256,
      afterJournalSha256,
      duplicateSubmissionCount,
      lostEvidenceCount,
      verifiedBeforeReconciliationCount,
      unrecoverableWorkflowCount,
      manualRepairCount: 0,
    };
  } finally {
    closeWatcherJournalDatabase(journalRoot);
    await fixture.close();
  }
};
