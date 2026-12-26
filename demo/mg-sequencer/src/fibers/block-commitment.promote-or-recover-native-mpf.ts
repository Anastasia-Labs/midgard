import { Effect, Metric } from "effect";

import { PendingBlockFinalizationsDB } from "../database/index.js";
import type {
  NativeMpfGenerationHandle,
  NativeMpfOwnerService,
} from "../services/mpf-native-owner/index.js";
import { recoverNativeMpfJournals } from "../services/mpf-native-owner/recover-journal.js";

export {
  type CommitWorkerMessage,
  takeCommitWorkerOutput,
} from "../workers/commit-worker-message.js";
import { Database } from "../services/index.js";

/**
 * Background block-commitment loop that packages processed L2 transactions into
 * L1 commitment transactions.
 *
 * The fiber relies on a worker thread for the heavy lifting, then translates
 * the worker's outcome into updates of the node's shared global state and
 * operational metrics.
 */
export const commitBlockNumTxGauge = Metric.gauge("commit_block_num_tx_count", {
  description:
    "A gauge for tracking the current number of transactions in the commit block",
  bigint: true,
});

export const totalTxSizeGauge = Metric.gauge("total_tx_size", {
  description:
    "A gauge for tracking the total size of transactions in the commit block",
});

export const commitBlockCounter = Metric.counter("commit_block_count", {
  description: "A counter for tracking the number of committed blocks",
  bigint: true,
  incremental: true,
});

export const commitBlockTxCounter = Metric.counter("commit_block_tx_count", {
  description:
    "A counter for tracking the number of transactions in the commit block",
  bigint: true,
  incremental: true,
});

export const commitBlockTxSizeGauge = Metric.gauge("commit_block_tx_size", {
  description: "A gauge for tracking the size of the commit block transaction",
});

export const commitWorkerDurationTimer = Metric.timer(
  "commit_worker_duration",
  "Duration of one block commitment worker attempt in milliseconds",
);

export const BLOCK_COMMITMENT_DUE_WORK_KIND =
  "commit_scheduler_refresh" as const;

export const BLOCK_COMMITMENT_DUE_WORK_KEY = "block_commitment";

export const recoverNativeMpfFromLiveJournalAfterWorkerFailure = (
  owner: NativeMpfOwnerService,
): Effect.Effect<boolean, unknown, Database> =>
  Effect.gen(function* () {
    const live = yield* PendingBlockFinalizationsDB.retrieveLiveChain();
    return yield* Effect.tryPromise(() =>
      recoverNativeMpfJournals(owner, live),
    );
  });

export const promoteOrRecoverNativeMpf = ({
  owner,
  handle,
  blockCount,
  submittedTxHash,
}: {
  readonly owner: NativeMpfOwnerService;
  readonly handle: NativeMpfGenerationHandle;
  readonly blockCount?: number;
  readonly submittedTxHash: string;
}): Effect.Effect<void, unknown, Database> =>
  Effect.tryPromise(() => owner.promote(handle, blockCount)).pipe(
    Effect.catchAll((promotionError) =>
      Effect.gen(function* () {
        const diagnostics = yield* Effect.tryPromise(() => owner.diagnostics());
        if (
          Buffer.from(diagnostics.ownerEpoch).equals(
            Buffer.from(handle.ownerEpoch),
          )
        ) {
          return yield* Effect.fail(promotionError);
        }
        const live = yield* PendingBlockFinalizationsDB.retrieveLiveChain();
        yield* Effect.tryPromise(() =>
          recoverNativeMpfJournals(owner, live, {
            submittedTxHash,
            baseRoot: handle.baseRoot,
          }),
        );
        yield* Effect.logWarning(
          `Architecture G recovered post-submit promotion after native child restart base_root=${handle.baseRoot},candidate_root=${owner.currentDurableRoot()}`,
        );
      }),
    ),
  );
