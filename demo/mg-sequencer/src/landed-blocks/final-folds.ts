/**
 * What a fold leaves until its merge is final.
 *
 * A fold into `confirmed_ledger` happens once the merged queue root covers
 * the block, before its merge is final, so it is reversible: the unfold
 * restores the ledger rows, the landed row and the event marks the fold
 * stored (`confirmed-merges.ts`). A delete that nothing could restore must
 * not run at the fold. It runs here instead, when the follower's prune
 * boundary reaches the fold's merge slot: no rollback reaches that slot (the
 * follower refuses one below its prune boundary as `rollback_beyond_k`),
 * the fold can never unfold, and its stored delta is deleted in the same
 * transaction (`pruneMerges`).
 *
 * The headers are every block whose fold just became final, own and foreign
 * (a startup-seeded fold is released once processing has recorded its merge
 * point). A block whose fold a rollback unfolds never reaches here.
 *
 * Release the pending-table rows the block marked included (`included_by`).
 * An unfold still needs those bytes if a rollback makes them pending again.
 * The retention sweeper can release cached transaction deltas earlier.
 */
import { Effect } from "effect";

import * as MempoolInclusionsDB from "../database/mempoolInclusions.js";
import type { DatabaseError } from "../database/utils/common.js";
import type { Database } from "../services/database.js";

export const releaseFinalFolds = (
  headerHashes: readonly Buffer[],
): Effect.Effect<void, DatabaseError, Database> =>
  Effect.forEach(headerHashes, MempoolInclusionsDB.deleteIncluded, {
    discard: true,
  });
