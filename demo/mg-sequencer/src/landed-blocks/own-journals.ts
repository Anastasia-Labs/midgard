/**
 * This node's dead block journals under whichever-lands-wins:
 * a journal whose block can no longer land (`deadJournals`) is
 * disposed of by the working-ledger rebase. Nothing is written to the
 * journal: its status is derived, and a dead block that lands after all is
 * landed, and taken in, like any other.
 *
 * Disposal undoes what the journal's block left in the pending tables and
 * its commit attempt held. Each effect is read again from the current rows
 * and is idempotent, so a journal is disposed of while one is pending and
 * never again once none is:
 *
 * - (a) its withdrawals, still classified for it (projected to no header at
 *   the classification it recorded) and in no journal that is not dead,
 *   lose their classification;
 * - (b) the inclusion marks its header holds are cleared;
 * - (c) the state-queue mutation lease it was prepared under is released
 *   while active.
 *
 * Clearing the marks is all that makes a member pending again: its row was
 * kept under the mark. A member with no row is not put back. That is one a
 * rebuild rejected while the block was off the chain, whose rejection a
 * later landing of the block then deleted (`own-blocks.ts`): if that
 * landing is rolled back and the block dies, the transaction is in neither
 * pending table nor `tx_rejections`, and its submitter sends it again.
 *
 * The rebase that runs it recomputes the event statuses, the working ledger
 * and the native MPF on the landed blocks; the commit path then builds a
 * replacement on the landed tip from what is selectable.
 */
import { SqlClient } from "@effect/sql";
import { Effect, Option } from "effect";

import {
  MempoolInclusionsDB,
  PendingBlockFinalizationsDB,
  StateQueueMutationLeasesDB,
} from "../database/index.js";

const Journals = PendingBlockFinalizationsDB;

/** A dead journal the rebase disposes of, and why it is dead. */
export type JournalDisposal = Readonly<{
  headerHash: string;
  cause: string;
}>;

export type OwnJournalDisposition = Readonly<{
  /** The dead journals with an effect still pending. */
  dispose: readonly JournalDisposal[];
  /** Every dead journal's header, for the SQL readers of the same
   * transaction. */
  dead: PendingBlockFinalizationsDB.DeadHeaders;
  /** The signed commits (hex) of every dead journal. */
  deadCommits: ReadonlySet<string>;
}>;

/** The dead journals and those the rebase disposes of. */
export const ownJournalDisposition = Effect.gen(function* () {
  const dead = yield* Journals.deadJournals;
  const headers = Journals.deadHeadersOf(dead);
  if (headers.length === 0)
    return {
      dispose: [],
      dead: headers,
      deadCommits: new Set(),
    } satisfies OwnJournalDisposition;
  const sql = yield* SqlClient.SqlClient;
  const rows = yield* sql<{
    header_hash: Buffer;
    intended_tx_hash: Buffer | null;
    pending: boolean;
  }>`SELECT p.header_hash, p.intended_tx_hash,
      ${Journals.deadEffectPending(sql, headers)} AS pending
    FROM pending_block_finalizations p
    WHERE ${Journals.deadHeader(sql, "p.header_hash", headers)}
    ORDER BY p.created_at, p.header_hash`;
  return {
    dispose: rows
      .filter((row) => row.pending)
      .map((row) => {
        const headerHash = row.header_hash.toString("hex");
        return { headerHash, cause: dead.causes.get(headerHash)! };
      }),
    dead: headers,
    deadCommits: new Set(
      rows.flatMap((row) =>
        row.intended_tx_hash === null
          ? []
          : [row.intended_tx_hash.toString("hex")],
      ),
    ),
  } satisfies OwnJournalDisposition;
});

/**
 * Disposes of `disposals` in the caller's transaction (see above); `dead`
 * is the dead set the disposition was read over. Event statuses and the
 * working ledger are the rebase's to recompute.
 */
export const disposeJournals = (
  disposals: readonly JournalDisposal[],
  dead: PendingBlockFinalizationsDB.DeadHeaders,
) =>
  Effect.forEach(
    disposals,
    (disposal) =>
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        const header = Buffer.from(disposal.headerHash, "hex");
        const record = yield* Journals.retrieveByHeaderHash(header, true);
        if (Option.isNone(record)) return;
        yield* sql`UPDATE withdrawal_utxos d SET status = 'awaiting',
          reopened_from_header_hash = ${header}, validity = NULL,
          validity_detail = '{}'::jsonb, settlement_event_info = NULL,
          classification_revision = d.classification_revision + 1,
          updated_at = NOW()
          FROM pending_block_finalization_withdrawals member
          WHERE member.header_hash = ${header}
            AND d.event_id = member.member_id
            AND d.status = 'projected' AND d.projected_header_hash IS NULL
            AND d.classification_revision = member.classification_revision
            AND NOT EXISTS (SELECT 1
              FROM pending_block_finalization_withdrawals other
              WHERE other.member_id = member.member_id
                AND other.header_hash <> member.header_hash
                AND NOT ${Journals.deadHeader(sql, "other.header_hash", dead)})`;
        yield* MempoolInclusionsDB.clearMarks([header]);
        yield* StateQueueMutationLeasesDB.release(
          record.value[Journals.Columns.STATE_QUEUE_LEASE_TOKEN],
        );
        yield* Effect.logWarning(
          `Disposed of own block ${disposal.headerHash}: ${disposal.cause}. Its members are pending again; if its block lands after all, the rebase takes it in.`,
        );
      }),
    { discard: true },
  );
