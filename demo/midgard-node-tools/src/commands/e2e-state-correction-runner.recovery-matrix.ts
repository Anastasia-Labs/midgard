import { mkdir, mkdtemp, rm } from "node:fs/promises";
import { join, resolve } from "node:path";

import type { DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";

import {
  type RecoveryDrill,
  REQUIRED_STATE_CORRECTION_RECOVERY_DRILL_IDS,
} from "./e2e-state-correction-acceptance.required-state-correction-recovery-drill-ids.js";
import type { LocalAuthorityDeployment } from "./e2e-state-correction-local-authority.fetch-json.js";
import {
  E2E_STATE_CORRECTION_RECOVERY_OBSERVATION_SCHEMA_VERSION,
  type RecoveryObservation,
} from "./e2e-state-correction-reconciliation.final-snapshot.js";
import { writeJsonWithSha256 } from "./e2e-state-correction-runner.l1-observations.js";
import { runCrashStageDrill } from "./e2e-state-correction-runner.recovery-crash-drill.js";
import { runDegradationDrill } from "./e2e-state-correction-runner.recovery-degradation-drill.js";
import type {
  DrillExecutionResult,
  RecoveryDrillId,
} from "./e2e-state-correction-runner.recovery-fixture.js";
import { runRollbackDrill } from "./e2e-state-correction-runner.recovery-rollback-drill.js";

export type ExecutedRecoveryDrill = {
  readonly id: RecoveryDrillId;
  readonly observationPath: string;
  readonly observation: RecoveryObservation;
  readonly claim: RecoveryDrill;
};

/**
 * Executes all 22 required watcher crash, L1 rollback, and source/DA/manifest
 * degradation drills in canonical order against real `mg-challenger` SQLite
 * journals, fault-proof supervisors, and `@al-ft/midgard-l1-follower` stores.
 */
export const runWatcherRecoveryMatrix = async ({
  runId,
  hubOraclePolicyId,
  manifest,
  deployment,
  blueprintSha256,
  outDir,
}: {
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly manifest: DeploymentManifest;
  readonly deployment: LocalAuthorityDeployment;
  readonly blueprintSha256: string;
  readonly outDir: string;
}): Promise<readonly ExecutedRecoveryDrill[]> => {
  const recoveryDir = join(outDir, "recovery");
  const resolvedRecoveryDir = resolve(recoveryDir);
  const needsDurableWorkFallback =
    resolvedRecoveryDir === "/tmp" || resolvedRecoveryDir.startsWith("/tmp/");
  const workDir = needsDurableWorkFallback
    ? await mkdtemp(join("/var/tmp", "midgard-state-correction-recovery-"))
    : join(recoveryDir, "work");
  await mkdir(recoveryDir, { recursive: true });
  await mkdir(workDir, { recursive: true });
  const releaseDepth = deployment.finalityPolicy.confirmationDepth;
  const results: ExecutedRecoveryDrill[] = [];

  try {
    for (const [
      index,
      drillId,
    ] of REQUIRED_STATE_CORRECTION_RECOVERY_DRILL_IDS.entries()) {
      const journalRoot = join(
        workDir,
        `${String(index + 1).padStart(2, "0")}-${drillId}`,
      );
      await rm(journalRoot, { recursive: true, force: true });
      await mkdir(journalRoot, { recursive: true });
      let outcome: DrillExecutionResult;
      if (
        drillId === "l1-rollback-before-finality" ||
        drillId === "l1-rollback-after-finality-within-k"
      ) {
        outcome = await runRollbackDrill({
          drillId,
          journalRoot,
          hubOraclePolicyId,
          blueprintHash: blueprintSha256,
          releaseDepth,
          ordinal: index + 1,
        });
      } else if (
        drillId === "configured-source-inconsistency" ||
        drillId === "external-provider-disagreement" ||
        drillId === "missing-da" ||
        drillId === "withholding" ||
        drillId === "stale-manifest" ||
        drillId === "recorded-live-chain-rewind"
      ) {
        outcome = await runDegradationDrill({
          drillId,
          journalRoot,
          hubOraclePolicyId,
          manifest,
          deployment,
          blueprintHash: blueprintSha256,
          releaseDepth,
          ordinal: index + 1,
        });
      } else {
        outcome = await runCrashStageDrill({
          drillId,
          journalRoot,
          hubOraclePolicyId,
          blueprintHash: blueprintSha256,
          releaseDepth,
          ordinal: index + 1,
        });
      }

      if (
        outcome.duplicateSubmissionCount !== 0 ||
        outcome.lostEvidenceCount !== 0 ||
        outcome.verifiedBeforeReconciliationCount !== 0 ||
        outcome.unrecoverableWorkflowCount !== 0 ||
        outcome.manualRepairCount !== 0
      ) {
        throw new Error(
          `watcher recovery drill ${drillId} failed invariant check: ${JSON.stringify(outcome)}`,
        );
      }

      const observation: RecoveryObservation = {
        schemaVersion: E2E_STATE_CORRECTION_RECOVERY_OBSERVATION_SCHEMA_VERSION,
        runId,
        hubOraclePolicyId,
        id: drillId,
        beforeJournalSha256: outcome.beforeJournalSha256,
        afterJournalSha256: outcome.afterJournalSha256,
        duplicateSubmissionCount: outcome.duplicateSubmissionCount,
        lostEvidenceCount: outcome.lostEvidenceCount,
        verifiedBeforeReconciliationCount:
          outcome.verifiedBeforeReconciliationCount,
        unrecoverableWorkflowCount: outcome.unrecoverableWorkflowCount,
        manualRepairCount: outcome.manualRepairCount,
        terminalState: "recovered",
        watcherState: "ready_after_reconciliation",
      };
      const fileName = `${String(index + 1).padStart(2, "0")}-${drillId}.json`;
      const written = await writeJsonWithSha256(
        join(recoveryDir, fileName),
        observation,
      );
      results.push({
        id: drillId,
        observationPath: written.path,
        observation,
        claim: {
          id: drillId,
          status: "recovered",
          failClosed: true,
          duplicateSubmissions: 0,
          lostEvidence: 0,
          falseVerifiedStates: 0,
          unrecoverableWorkflows: 0,
          manualRepair: false,
          watcherReadyAfterRecovery: true,
          evidenceSha256: written.sha256,
        },
      });
    }
  } finally {
    await rm(workDir, { recursive: true, force: true });
  }
  return results;
};
