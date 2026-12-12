import { type WatcherFollowerRuntime } from "@al-ft/midgard-replica/l1-follower";

import { createWatcherFaultDetectorAlert } from "../fault-proofs/fault-detector-isolation.js";
import { createWatcherFaultProofApplication } from "../fault-proofs/fault-proof-application.create-watcher-fault-proof-readiness-application.js";
import { WATCHER_INSTALLED_WORKFLOW_CATEGORIES } from "../fault-proofs/fault-proof-application.production-dependencies.js";
import {
  WATCHER_STARTUP_READINESS_HEADER_HASH,
  type WatcherFaultProofApplication,
  type WatcherFaultProofL1,
  type WatcherFaultProofStartupReadiness,
} from "../fault-proofs/fault-proof-application.production-dependencies.js";
import type { WatcherReplayedLedger } from "../fault-proofs/replayed-ledger.js";
import { createWatcherValidationTraceReplayStuckAlert } from "../fault-proofs/validation-trace-replay-stuck-alert.js";
import { type WatcherOperationsSink } from "./operations-observability.watcher-operations-metrics.js";
import { type WatcherProcessConfig } from "./process-config.fault-proof-infrastructure.js";
import {
  createWatcherStartupProgress,
  WatcherStartupStageHeld,
} from "./startup-progress.js";
import { prepareWatcherRuntimeAuthority } from "./watcher-runtime.prepare-authority.js";
/**
 * Holds startup, process up, until the L1 follower has initialized its store
 * and reported a status at the tip: every later stage reads L1 through that
 * store. Catching up from the origin has no deadline, and a reason only an
 * operator clears (no origin, a rollback beyond k) holds here by name.
 */
export const untilFollowerReady = async (
  follower: Pick<WatcherFollowerRuntime, "status" | "readiness">,
  startup: ReturnType<typeof createWatcherStartupProgress>,
): Promise<void> =>
  await startup("l1_follower_ready", async () => {
    const status = follower.status();
    if (status !== null && status.readiness.length === 0) return;
    const reasons = await follower.readiness();
    throw new WatcherStartupStageHeld(
      `the L1 follower is not ready: ${
        reasons
          .map(({ reason, detail }) => `${reason}: ${detail}`)
          .join("; ") || "no status at the tip yet"
      }`,
    );
  });

export const prepareWatcherRuntimeWorkflows = async (
  input: Readonly<{ config: WatcherProcessConfig }>,
  options: Pick<
    Awaited<ReturnType<typeof prepareWatcherRuntimeAuthority>>,
    "deploymentAuthority" | "deploymentIdentity" | "fundingProfileOverlay"
  > &
    Readonly<{
      startup: ReturnType<typeof createWatcherStartupProgress>;
      replayedLedger: WatcherReplayedLedger;
      follower: Pick<WatcherFollowerRuntime, "status" | "readiness">;
      l1: WatcherFaultProofL1;
      onAllocated: (application: WatcherFaultProofApplication) => void;
      /** Alerted when a classifier's script re-execution gets stuck. */
      operationsSink: Pick<WatcherOperationsSink, "setAlert">;
    }>,
) => {
  const {
    deploymentAuthority,
    deploymentIdentity,
    fundingProfileOverlay,
    startup,
    replayedLedger,
    follower,
    l1,
    onAllocated,
    operationsSink,
  } = options;
  await untilFollowerReady(follower, startup);
  // Raised by the application's detector isolation and its replay holds; the
  // fault decision bridge clears each once a header leaves the queue.
  const faultDetectorAlert = createWatcherFaultDetectorAlert(operationsSink);
  const replayStuckAlert =
    createWatcherValidationTraceReplayStuckAlert(operationsSink);
  return await startup("workflow_readiness", async ({ retryL1Read }) => {
    const faultProofApplication = createWatcherFaultProofApplication({
      watcherConfig: input.config.watcherConfig,
      l1,
      replayedLedger,
      deploymentAuthority,
      infrastructure: input.config.faultProofInfrastructure,
      fundingProfileOverlay,
      onValidationTraceReplayStuck: replayStuckAlert.stuck,
      faultDetectorAlert,
    });
    onAllocated(faultProofApplication);
    const startupInvocations = WATCHER_INSTALLED_WORKFLOW_CATEGORIES.map(
      (category) => ({
        category,
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
        headerHash: WATCHER_STARTUP_READINESS_HEADER_HASH,
      }),
    );
    const faultProofReadiness: readonly WatcherFaultProofStartupReadiness[] =
      faultProofApplication.assertStartupReadyBatch !== undefined
        ? await retryL1Read(() =>
            faultProofApplication.assertStartupReadyBatch!(startupInvocations),
          )
        : await (async () => {
            const results: WatcherFaultProofStartupReadiness[] = [];
            for (const invocation of startupInvocations) {
              // Readiness only reads L1 and builds nothing: an L1 transient
              // repeats this read, never the allocation above.
              results.push(
                await retryL1Read(() =>
                  faultProofApplication.assertStartupReady(invocation),
                ),
              );
            }
            return results;
          })();
    return {
      faultProofApplication,
      faultProofReadiness,
      perHeaderAlerts: [faultDetectorAlert, replayStuckAlert],
    };
  });
};
