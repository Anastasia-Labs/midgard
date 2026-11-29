/**
 * Production block-commit worker entrypoint.
 * This module orchestrates MPF root processing, commit transaction
 * assembly, submission, and recovery by composing the smaller worker helpers.
 */

import "node:crypto";
import "@al-ft/midgard-sdk";
import "@effect/sql";
import "@lucid-evolution/lucid";
import "effect";
import "../database/index.js";
import "../database/utils/common.js";
import "../database/utils/ledger.js";
import "../database/utils/tx.js";
import "../lucid-time.js";
import "../mpf/index.js";
import "../services/follower-write-gate.js";
import "../services/history-commit-window.js";
import "../services/index.js";
import "../transactions/state-queue/confirmed-ledger-snapshot.js";
import "../transactions/utils.js";
import "../tx-context.js";
import "./commit-block-header/build-unsigned-tx.js";
import "./commit-block-header/event-roots.js";
import "./commit-block-header/state-queue.js";
import "./commit-block-header/submission.js";
import "./commit-block-header/transition-commitments.js";
import "./utils/commit-block-header.js";
import "./utils/commit-block-planner.js";
import "./utils/commit-end-time.js";
import "./utils/scheduler-refresh.js";
import "./commit-block-header.pending-user-event-counts-up-to.js";
import "./commit-block-header.resolve-commit-base.js";
import "./commit-block-header.commit-explicit-block-header-program.js";
import "./commit-block-header.database-operations-program.js";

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
