import { RetainedDaPayloadUnavailableError } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import type {
  WatcherMergedHeaderProof,
  WatcherRemovedHeaderProof,
} from "@al-ft/midgard-replica/state-queue";
import type { DaAvailabilityChallengeStatus } from "@al-ft/midgard-sdk/core";

import type { WatcherFaultProofSupervisor } from "../../src/fault-proofs/fault-proof-supervisor.validate-job.js";
import {
  createWatcherOperationsObservability,
  type WatcherVerificationDiagnostic,
} from "../../src/runtime/operations-observability.js";
import { DEPLOYMENT } from "./fault-decision-bridge.observation.js";

export const ATTESTED: DaAvailabilityChallengeStatus | null = null;

export const MERGE_TX = "4d".repeat(32);

export const REMOVAL_TX = "4f".repeat(32);

export const operations = () =>
  createWatcherOperationsObservability({
    hubOraclePolicyId: DEPLOYMENT,
    supervisor: {
      status: () => ({
        phase: "accepting",
        recovered: true,
        queuedJobCount: 0,
        activeJob: null,
        blockedJob: null,
        deadlineHealth: "safe",
        earliestDeadlineJob: null,
        remainingSafeStartMs: "1000",
        journalDecisionMissing: [],
        objectiveCleanupFailures: [],
      }),
    } as unknown as WatcherFaultProofSupervisor,
    launchScopeStatus: () => ({
      installedCategoryCount: 54,
      requiredCategoryCount: 54,
    }),
    retainedDaTransportStatus: () => ({ state: "idle", failure: null }),
  });

export const records = (observability: ReturnType<typeof operations>) =>
  observability.api.diagnostics({ kind: "verification" })
    .records as WatcherVerificationDiagnostic[];

export const outcomes = (observability: ReturnType<typeof operations>) =>
  records(observability).map(({ headerHash, outcome }) => ({
    headerHash,
    outcome,
  }));

export const detectorFailures = (
  observability: ReturnType<typeof operations>,
) =>
  observability.api
    .status()
    .activeAlerts.filter(({ code }) => code === "fault_detector_failed")
    .map(({ subjectDigest }) => subjectDigest);

export const detectorFailureRecords = (
  observability: ReturnType<typeof operations>,
) =>
  observability.api
    .diagnostics({ kind: "alert" })
    .records.filter(
      (record) => "code" in record && record.code === "fault_detector_failed",
    );

export const proof = (headerHash: string): WatcherMergedHeaderProof =>
  Object.freeze({
    headerHash,
    mergeTransactionHash: MERGE_TX,
    mergeBlockHash: "4e".repeat(32),
    mergeSlot: "1200",
    mergeBlockNo: "120",
    confirmationDepth: "3",
  });

export const removedProof = (headerHash: string): WatcherRemovedHeaderProof =>
  Object.freeze({
    headerHash,
    removalTransactionHash: REMOVAL_TX,
    removalKind: "RemoveUnavailableBlockAfterTimeout",
    removalBlockHash: "50".repeat(32),
    removalSlot: "1300",
    removalBlockNo: "130",
    confirmationDepth: "3",
  });

export const unavailable = (headerHash: string) =>
  new RetainedDaPayloadUnavailableError(
    headerHash,
    `no public retained-DA source served header ${headerHash}`,
  );
