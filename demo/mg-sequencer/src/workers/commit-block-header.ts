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
