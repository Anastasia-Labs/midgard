import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { Effect, Option, Ref } from "effect";

import { PendingBlockFinalizationsDB } from "../database/index.js";
import { setUnresolvedBlockSubmission } from "../fibers/unresolved-block-submission.js";
import { Globals } from "../services/globals.globals.js";
import {
  landedStateQueueSnapshot,
  refreshStateQueueGlobalsFromSnapshot,
} from "../services/landed-state-queue.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";

/** Fills the cached commit base and queue length from the landed state queue. */
export const hydrateStateQueueGlobalsOnStartup = Effect.gen(function* () {
  const contracts = yield* MidgardContracts;
  const globals = yield* Globals;
  const snapshot = yield* landedStateQueueSnapshot(
    contracts.stateQueue,
    "startup",
  );
  yield* refreshStateQueueGlobalsFromSnapshot(globals, snapshot);
  yield* Effect.logInfo(
    `Startup state-queue snapshot hydrated: tail=${snapshot.tailCommitBase.outRef},snapshot=${snapshot.snapshotId}`,
  );
}).pipe(
  Effect.tapError((e) =>
    Effect.logError(
      `Failed to hydrate the state-queue snapshot on startup: ${formatUnknownError(e)}`,
    ),
  ),
);

export const hydratePendingBlockFinalizationOnStartup = Effect.gen(
  function* () {
    const globals = yield* Globals;
    yield* PendingBlockFinalizationsDB.assertLiveJournalPayloadsComplete;
    const live = yield* PendingBlockFinalizationsDB.retrieveLive();
    if (Option.isNone(live)) {
      yield* Ref.set(globals.UNCONFIRMED_SUBMITTED_BLOCK_TX_HASH, "");
      yield* Ref.set(globals.UNCONFIRMED_SUBMITTED_BLOCK_SINCE_MS, 0);
      return;
    }

    const record = live.value;
    const intendedTxHash =
      record[PendingBlockFinalizationsDB.Columns.INTENDED_TX_HASH];
    yield* setUnresolvedBlockSubmission(globals, record);
    yield* Effect.logInfo(
      `Hydrated the live block journal on startup for header ${record[
        PendingBlockFinalizationsDB.Columns.HEADER_HASH
      ].toString("hex")} (intended_tx=${
        intendedTxHash == null ? "unsigned" : intendedTxHash.toString("hex")
      }).`,
    );
  },
).pipe(
  Effect.tapError((error) =>
    Effect.logError(
      `Failed to hydrate pending block-finalization journal on startup: ${formatUnknownError(error)}`,
    ),
  ),
  Effect.orDie,
);
