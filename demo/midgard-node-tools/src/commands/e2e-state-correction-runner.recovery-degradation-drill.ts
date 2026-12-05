import { createHash } from "node:crypto";

import {
  type DeploymentManifest,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { createWorkflowActuationPermitController } from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import {
  closeWatcherJournalDatabase,
  createWatcherFaultProofSupervisor,
  openWatcherFaultDecisionJournal,
  parseWatcherConfig,
  readWatcherFaultDecisionEvidence,
  watcherFaultProofDeadline,
} from "mg-challenger";

import { assertAtOrAfter } from "./e2e-state-correction-local-authority.assert-at-or-after.js";
import { createLocalKupmiosStateCorrectionAuthority } from "./e2e-state-correction-local-authority.create-local-kupmios-state-correction-authority.js";
import type { LocalAuthorityDeployment } from "./e2e-state-correction-local-authority.fetch-json.js";
import {
  completedRunnerOutcome,
  DRILL_LAUNCH_SCOPE,
  type DrillExecutionResult,
  journalFileSha256,
  makeDecisionAndObservations,
  waitUntil,
} from "./e2e-state-correction-runner.recovery-fixture.js";
import { h32 } from "./e2e-state-correction-runner.recovery-sim-chain.js";

export type DegradationDrillId =
  | "configured-source-inconsistency"
  | "external-provider-disagreement"
  | "missing-da"
  | "withholding"
  | "stale-manifest"
  | "recorded-live-chain-rewind";

export const runDegradationDrill = async ({
  drillId,
  journalRoot,
  hubOraclePolicyId,
  manifest,
  deployment,
  blueprintHash,
  releaseDepth,
  ordinal,
}: {
  readonly drillId: DegradationDrillId;
  readonly journalRoot: string;
  readonly hubOraclePolicyId: string;
  readonly manifest: DeploymentManifest;
  readonly deployment: LocalAuthorityDeployment;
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
    const journal = await openWatcherFaultDecisionJournal({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
      authenticationKey: authKey,
    });
    closeWatcherJournalDatabase(journalRoot);
    const beforeJournalSha256 = await journalFileSha256(journalRoot);

    let refusedFailClosed = false;
    if (drillId === "configured-source-inconsistency") {
      try {
        parseWatcherConfig({
          schemaVersion: "midgard-watcher-config-v1",
          mode: "production",
          network: "Preprod",
          l1: { provider: "blockfrost", failover: true },
        });
      } catch {
        refusedFailClosed = true;
      }
      if (!refusedFailClosed) {
        throw new Error(
          "configured-source-inconsistency failed to reject inconsistent watcher config",
        );
      }
    } else if (drillId === "external-provider-disagreement") {
      const includedAt = { slot: "100", blockHash: h32(1) };
      const disagreeAuthority = createLocalKupmiosStateCorrectionAuthority({
        providerFailover: undefined,
        kupoUrl: "http://127.0.0.1:1442",
        ogmiosUrl: "http://127.0.0.1:1337",
        ...deployment,
        observeDatabase: async () => ({ pendingFinalizations: 0 }),
        source: {
          observeTransaction: async () => ({
            kupoIncludedAt: includedAt,
            ogmiosIncludedAt: { ...includedAt, blockHash: h32(99) },
            liveTip: { slot: "150", blockHash: h32(2), height: 150 },
            confirmationDepth: releaseDepth + 1,
          }),
          observeOutput: async () => null,
          observeEconomicTransaction: async () => {
            throw new Error("unused");
          },
          observeUnspentAddress: async () => [],
          observeStateQueue: async () => ({ depth: 0 }),
          observeTip: async () => ({
            slot: "150",
            blockHash: h32(2),
            height: 150,
          }),
          observeDatabase: async () => ({ pendingFinalizations: 0 }),
        },
      });
      try {
        await disagreeAuthority.authenticateTransaction({
          txHash: h32(5),
          kupoOutputIndex: 0,
          includedAt,
          observedAtTip: {
            slot: "150",
            blockHash: h32(2),
            confirmationDepth: releaseDepth + 1,
          },
          rawSourceDigests: {
            kupoResponseSha256: h32(10),
            ogmiosBlockResponseSha256: h32(11),
            ogmiosTipResponseSha256: h32(12),
          },
        });
      } catch {
        refusedFailClosed = true;
      }
      if (!refusedFailClosed) {
        throw new Error(
          "external-provider-disagreement failed to reject Kupo/Ogmios disagreement",
        );
      }
    } else if (drillId === "missing-da" || drillId === "withholding") {
      try {
        const daDecision = await fixture.classifyFromObservation(
          initialObservation,
          drillId === "missing-da" ? "missing" : "withholding",
        );
        if (daDecision.decision !== "fault_detected") {
          refusedFailClosed = true;
        }
      } catch {
        refusedFailClosed = true;
      }
      if (!refusedFailClosed) {
        throw new Error(
          `${drillId} improperly emitted fault_detected without public DA`,
        );
      }
    } else if (drillId === "stale-manifest") {
      const stale = structuredClone(manifest) as Record<string, unknown>;
      stale.manifestDigest = "00".repeat(32);
      try {
        verifyFinalizedDeploymentManifest(stale);
      } catch {
        refusedFailClosed = true;
      }
      if (!refusedFailClosed) {
        throw new Error(
          "stale-manifest failed to reject a tampered/stale deployment manifest",
        );
      }
    } else if (drillId === "recorded-live-chain-rewind") {
      try {
        assertAtOrAfter(
          { slot: "99", blockHash: h32(9), height: 99 },
          { slot: "100", blockHash: h32(10) },
          "recorded live tip",
        );
      } catch {
        refusedFailClosed = true;
      }
      if (!refusedFailClosed) {
        throw new Error(
          "recorded-live-chain-rewind failed to reject a rewound live tip",
        );
      }
    }

    await fixture.advanceEmptyBlocks(releaseDepth);
    const recoveredObs = await fixture.readObservation(1);
    const recoveredDecision = await fixture.classifyFromObservation(
      recoveredObs,
      "available",
    );
    if (recoveredDecision.decision !== "fault_detected") {
      throw new Error(`${drillId} failed to recover once condition cleared`);
    }
    const reopenedJournal = await openWatcherFaultDecisionJournal({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
      authenticationKey: authKey,
    });
    await reopenedJournal.appendLiveDecision(recoveredDecision);
    const { permit } = createWorkflowActuationPermitController({
      decision: recoveredDecision,
      rollbackGeneration: "0",
    });
    let submissions = 0;
    const removalTxHash = h32(0xe0 + (ordinal % 16));
    const finalDepth = fixture.securityParameter + 1;
    const supervisor = createWatcherFaultProofSupervisor({
      journalRoot,
      hubOraclePolicyId,
      deadlineAlertHeadroomMs: 60_000,
      queueAuthenticationKey: authKey,
      proofRetention: fixture.proofRetention,
      execution: {
        execute: async ({ job }) => {
          submissions += 1;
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
    await supervisor.requestProgress({
      observation: recoveredObs,
      rollbackGeneration: "0",
      fault: {
        decision: recoveredDecision,
        actuationPermit: permit,
        deadline: watcherFaultProofDeadline(recoveredObs.finalizedHeaders[0]!),
      },
    });
    await waitUntil(
      `${drillId} recovery`,
      () =>
        supervisor.status().activeJob === null &&
        supervisor.status().queuedJobCount === 0,
    );
    const status = supervisor.status();
    await supervisor.close();
    closeWatcherJournalDatabase(journalRoot);
    const afterJournalSha256 = await journalFileSha256(journalRoot);
    const persisted = readWatcherFaultDecisionEvidence({
      directory: journalRoot,
      hubOraclePolicyId,
      launchScope: DRILL_LAUNCH_SCOPE,
    });

    void journal;
    return {
      beforeJournalSha256,
      afterJournalSha256,
      duplicateSubmissionCount: Math.max(0, submissions - 1),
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
