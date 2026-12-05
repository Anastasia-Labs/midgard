/**
 * Production block-commit worker entrypoint.
 * This module orchestrates MPF root processing, commit transaction
 * assembly, submission, and recovery by composing the smaller worker helpers.
 */

import { parentPort } from "node:worker_threads";

import { startProductionCommitWorker } from "./commit-block-header.warm-worker.js";

if (parentPort !== null) {
  startProductionCommitWorker(parentPort);
}

export {
  commitExplicitBlockHeaderProgram,
  type ExplicitBlockHeaderCommitOutput,
  type ExplicitBlockHeaderCommitParams,
  shouldPreserveCommitMpfRoots,
  shouldShortCircuitIdleCommitAttempt,
  workerPreIngestionDueWorkOutputFromPlan,
} from "./commit-block-header.commit-explicit-block-header-program.js";
export {
  type CommitLucidFactory,
  followerCommitLucidFactory,
  provideCommitBlockWorkerServices,
} from "./commit-block-header.pending-user-event-counts-up-to.js";
export {
  captureCommitWorkerFailure,
  runCommitBlockHeaderWorkerProgram,
} from "./commit-block-header.run-commit-block-header-worker-program.js";
export {
  serveWarmCommitWorker,
  startProductionCommitWorker,
} from "./commit-block-header.warm-worker.js";
