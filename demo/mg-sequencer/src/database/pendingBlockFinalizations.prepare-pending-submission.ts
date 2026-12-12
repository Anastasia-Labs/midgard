import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-sdk/core";
import { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";
import { Effect, Option } from "effect";

import { Database } from "../services/database.js";
import {
  requireCandidateView,
  withFollowerWrite,
} from "../services/follower-write-gate.js";
import type { CommitAnchor } from "./commit-anchor.js";
import * as DepositsDB from "./deposits.js";
import * as ForcedTransactionsDB from "./forcedTransactions.js";
import {
  Columns,
  PENDING_BLOCK_FINALIZATION_VERSION,
  PendingBlockFinalizationReplayKind,
  type Row,
  tableName,
} from "./pendingBlockFinalizations.columns.js";
import {
  forcedTransactionMemberEntry,
  withdrawalMemberEntry,
} from "./pendingBlockFinalizations.decode-pending-block-finalization-row.js";
import {
  deadHeadersOf,
  deadJournals,
  LIVE_JOURNAL_REFUSAL,
} from "./pendingBlockFinalizations.derived-status.js";
import { holdMutationLease } from "./pendingBlockFinalizations.hold-mutation-lease.js";
import { withdrawalMemberToAssignment } from "./pendingBlockFinalizations.housekeeping.js";
import {
  insertPendingDepositMembers,
  insertPendingForcedTransactionMembers,
  insertPendingTxMembers,
  insertPendingWithdrawalMembers,
} from "./pendingBlockFinalizations.insert-members.js";
import {
  exactBytes,
  exactDate,
  type PreparedPendingSubmission,
  type PrepareInput,
} from "./pendingBlockFinalizations.parse-ledger-delta.js";
import {
  assertSameIdSet,
  compressJournalBytes,
  depositMemberEntry,
  encodeLedgerDelta,
  parsePendingBlockFinalization,
} from "./pendingBlockFinalizations.parse-pending-block-finalization.js";
import {
  deadHeader,
  notAppliedOrFolded,
} from "./pendingBlockFinalizations.status-sql.js";
import { DatabaseError, sqlErrorToDatabaseError } from "./utils/common.js";
import * as WithdrawalsDB from "./withdrawals.js";

export const preparePendingSubmission = (
  first: PrepareInput,
  options?: {
    readonly continuations?: readonly PrepareInput[];
    /**
     * Runs after the live-journal guard and inside the same SQL transaction
     * as the pending journal insert. Commit submission uses it to assert the
     * user-event sources are complete and the end time within the commit
     * anchor's cap in the same transaction; it returns the anchor the journal
     * stores (`commit-anchor.ts`). A journal written under a runtime permit
     * must have one.
     */
    readonly beforeJournalInsert?: Effect.Effect<
      CommitAnchor | undefined,
      DatabaseError,
      Database
    >;
  },
): Effect.Effect<PreparedPendingSubmission, DatabaseError, Database> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const inputs = [first, ...(options?.continuations ?? [])];
    const refuse = (message: string) =>
      Effect.fail(
        new DatabaseError({
          table: tableName,
          message,
          cause: first.headerHash.toString("hex"),
        }),
      );
    if (inputs.length > MAX_COMMIT_BLOCKS)
      return yield* refuse("Too many headers in one pending submission");
    const seen = inputs.length > 1 ? new Set<string>() : undefined;
    const rows = yield* Effect.forEach(inputs, (input, appendIndex) =>
      Effect.gen(function* () {
        const { metadata, nativeMpfReplay, ledgerDelta, eventLog } =
          yield* Effect.try({
            try: () => {
              const pending = parsePendingBlockFinalization({
                version: PENDING_BLOCK_FINALIZATION_VERSION,
                metadata: input.metadata,
                replay:
                  input.nativeMpfReplay === undefined
                    ? {
                        kind: PendingBlockFinalizationReplayKind.LedgerDelta,
                        ledgerDelta: input.ledgerDelta,
                      }
                    : {
                        kind: PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf,
                        ledgerDelta: input.ledgerDelta,
                        nativeMpfReplay: input.nativeMpfReplay,
                      },
              });
              exactBytes(
                input.headerHash,
                "PendingBlockFinalizationV1 headerHash",
                28,
              );
              exactBytes(
                input.headerCbor,
                "PendingBlockFinalizationV1 headerCbor",
              );
              const blockEndTime = exactDate(
                input.blockEndTime,
                "PendingBlockFinalizationV1 blockEndTime",
              );
              if (
                appendIndex === 0 &&
                blockEndTime.getTime() <=
                  pending.metadata.blockStartTime.getTime()
              ) {
                throw new Error(
                  "PendingBlockFinalizationV1 block window must be increasing",
                );
              }
              const blockTime = exactDate(
                input.blockTime,
                "PendingBlockFinalizationV1 blockTime",
              );
              if (blockTime.getTime() < blockEndTime.getTime()) {
                throw new Error(
                  "PendingBlockFinalizationV1 block time must not precede the block end",
                );
              }
              // Serialize before acquiring the follower write gate.
              const nativeMpfReplay =
                pending.replay.kind ===
                PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf
                  ? pending.replay.nativeMpfReplay
                  : undefined;
              return {
                metadata: pending.metadata,
                nativeMpfReplay,
                ledgerDelta: encodeLedgerDelta(pending.replay.ledgerDelta),
                eventLog:
                  nativeMpfReplay === undefined
                    ? null
                    : compressJournalBytes(nativeMpfReplay.eventLog),
              };
            },
            catch: (cause) =>
              new DatabaseError({
                table: tableName,
                message:
                  "Refusing to prepare a non-canonical PendingBlockFinalizationV1",
                cause,
              }),
          });
        if (appendIndex > 0) {
          const parent = inputs[appendIndex - 1]!;
          const t = first.blockTime.getTime();
          if (
            first.preparedTxHash === undefined ||
            !input.preparedTxHash?.equals(first.preparedTxHash) ||
            metadata.stateQueueLeaseToken !==
              first.metadata.stateQueueLeaseToken ||
            metadata.baseSnapshotId !== first.metadata.baseSnapshotId ||
            metadata.hubOraclePolicyId !== first.metadata.hubOraclePolicyId ||
            !metadata.baseTailHeaderHash.equals(parent.headerHash) ||
            metadata.baseRoots.utxosRoot !==
              parent.metadata.expectedRoots.utxosRoot ||
            parent.blockEndTime.getTime() !== t ||
            metadata.blockStartTime.getTime() !== t ||
            input.blockEndTime.getTime() !== t ||
            input.blockTime.getTime() !== t ||
            input.mempoolTxs.length === 0 ||
            BigInt(input.mempoolTxs.length) !==
              metadata.expectedCounts.l2TransactionCount ||
            metadata.expectedCounts.totalEventCount !==
              metadata.expectedCounts.l2TransactionCount ||
            input.withdrawalEntries.length +
              input.forcedTransactionEntries.length +
              input.depositEntries.length !==
              0
          )
            return yield* refuse(
              "Pending continuation is not an ordinary child of this append",
            );
        }
        yield* assertSameIdSet(
          tableName,
          "deposit",
          input.depositEventIds,
          input.depositEntries.map((entry) => entry[DepositsDB.Columns.ID]),
        );
        yield* assertSameIdSet(
          tableName,
          "forced transaction",
          input.forcedTransactionEventIds,
          input.forcedTransactionEntries.map(
            (entry) => entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
          ),
        );
        yield* assertSameIdSet(
          tableName,
          "withdrawal",
          input.withdrawalEventIds,
          input.withdrawalEntries.map(
            (entry) => entry[WithdrawalsDB.Columns.ID],
          ),
        );
        const depositMembers = input.depositEntries.map((entry, ordinal) =>
          depositMemberEntry(input.headerHash, entry, ordinal),
        );
        const forcedTransactionMembers = yield* Effect.forEach(
          input.forcedTransactionEntries,
          (entry, ordinal) =>
            forcedTransactionMemberEntry(input.headerHash, entry, ordinal),
        );
        const withdrawalMembers = yield* Effect.forEach(
          input.withdrawalEntries,
          (entry, ordinal) =>
            withdrawalMemberEntry(input.headerHash, entry, ordinal),
        );
        const insertTxs = insertPendingTxMembers(
          sql,
          input.headerHash,
          input.mempoolTxs,
          seen,
        );
        return {
          input,
          appendIndex,
          metadata,
          nativeMpfReplay,
          ledgerDelta,
          eventLog,
          depositMembers,
          forcedTransactionMembers,
          withdrawalMembers,
          insertTxs,
        };
      }),
    );
    if (
      seen !== undefined &&
      seen.size !== inputs.reduce((n, child) => n + child.mempoolTxs.length, 0)
    )
      return yield* refuse(
        "A pending append cannot include a transaction twice",
      );
    const headers = (sql as PgClient).array(
      inputs.map((child) => `\\x${child.headerHash.toString("hex")}`),
    );
    return yield* withFollowerWrite(
      Effect.gen(function* () {
        yield* holdMutationLease(
          first.metadata.stateQueueLeaseToken,
          first.headerHash,
        );
        const candidateHistory = yield* requireCandidateView;
        if (
          (Option.isSome(candidateHistory) &&
            first.preparedTxHash === undefined) ||
          (first.preparedTxHash !== undefined &&
            first.preparedTxHash.length !== 32)
        )
          return yield* Effect.fail(
            new DatabaseError({
              table: tableName,
              message:
                "Production pending journal requires the exact prepared transaction body hash",
              cause: first.headerHash.toString("hex"),
            }),
          );
        // One live append at a time: two prepares never both pass this
        // check. In production the follower write gate row, locked FOR
        // UPDATE by `withFollowerWrite`, serialises them; in the fixture
        // mode (no applied view, so the gate row is not locked) the lease
        // row, locked FOR UPDATE by `holdMutationLease`, does. The lease
        // lock also makes a later holder's takeover wait for this write.
        const dead = deadHeadersOf(yield* deadJournals);
        const live = yield* sql<Pick<Row, Columns.HEADER_HASH>>`
          SELECT p.${sql(Columns.HEADER_HASH)} FROM ${sql(tableName)} p
          WHERE p.${sql(Columns.HEADER_HASH)} <> ALL(${headers}::bytea[])
            AND ${notAppliedOrFolded(sql, "p")}
            AND NOT ${deadHeader(sql, `p.${Columns.HEADER_HASH}`, dead)}
          LIMIT 1`;
        if (live[0] !== undefined)
          return yield* Effect.fail(
            new DatabaseError({
              table: tableName,
              message: LIVE_JOURNAL_REFUSAL,
              cause: `live_header_hash=${live[0][Columns.HEADER_HASH].toString(
                "hex",
              )},requested_header_hash=${first.headerHash.toString("hex")}`,
            }),
          );
        const anchor =
          options?.beforeJournalInsert === undefined
            ? undefined
            : yield* options.beforeJournalInsert;
        if (Option.isSome(candidateHistory) && anchor === undefined)
          return yield* Effect.fail(
            new DatabaseError({
              table: tableName,
              message: "Production pending journal requires a commit anchor",
              cause: first.headerHash.toString("hex"),
            }),
          );
        yield* WithdrawalsDB.assertClassificationSnapshots(
          rows[0]!.withdrawalMembers.map(withdrawalMemberToAssignment),
        );
        // Check every collision before writing any member. A signed sibling
        // can still land and holds the whole append.
        const [held] = yield* sql<{
          header_hash: Buffer;
        }>`SELECT header_hash FROM ${sql(tableName)}
          WHERE header_hash = ANY(${headers}::bytea[]) AND intended_tx_hash IS NOT NULL LIMIT 1`;
        if (held !== undefined)
          return { kind: "held" as const, heldHeaderHash: held.header_hash };
        yield* sql`DELETE FROM ${sql(tableName)}
          WHERE header_hash = ANY(${headers}::bytea[]) AND intended_tx_hash IS NULL`;
        for (const {
          input,
          appendIndex,
          metadata,
          nativeMpfReplay,
          ledgerDelta,
          eventLog,
          depositMembers,
          forcedTransactionMembers,
          withdrawalMembers,
          insertTxs,
        } of rows) {
          yield* sql`INSERT INTO ${sql(tableName)} ${sql.insert({
            [Columns.HEADER_HASH]: input.headerHash,
            [Columns.HEADER_CBOR]: input.headerCbor,
            [Columns.FORMAT_VERSION]: PENDING_BLOCK_FINALIZATION_VERSION,
            [Columns.REPLAY_KIND]:
              nativeMpfReplay === undefined
                ? PendingBlockFinalizationReplayKind.LedgerDelta
                : PendingBlockFinalizationReplayKind.LedgerDeltaWithNativeMpf,
            [Columns.HUB_ORACLE_POLICY_ID]: metadata.hubOraclePolicyId,
            [Columns.CONSENSUS_PROFILE_ID]: metadata.consensusProfileId,
            [Columns.APPEND_INDEX]: appendIndex,
            [Columns.PREPARED_TX_HASH]: input.preparedTxHash ?? null,
            [Columns.COMMIT_ANCHOR_HASH]: anchor?.hash ?? null,
            [Columns.COMMIT_ANCHOR_HEIGHT]: anchor?.height ?? null,
            [Columns.COMMIT_ANCHOR_SLOT]: anchor?.slot ?? null,
            [Columns.STATE_QUEUE_LEASE_TOKEN]: metadata.stateQueueLeaseToken,
            [Columns.BASE_SNAPSHOT_ID]: metadata.baseSnapshotId,
            [Columns.BASE_TAIL_OUT_REF]: metadata.baseTailOutRef,
            [Columns.BASE_TAIL_HEADER_HASH]: metadata.baseTailHeaderHash,
            [Columns.BASE_TAIL_DATUM_CBOR]: metadata.baseTailDatumCbor,
            [Columns.BASE_UTXOS_ROOT]: metadata.baseRoots.utxosRoot,
            [Columns.BASE_FORCED_TRANSACTIONS_ROOT]:
              metadata.baseRoots.forcedTransactionsRoot,
            [Columns.BASE_TRANSACTIONS_ROOT]:
              metadata.baseRoots.transactionsRoot,
            [Columns.BASE_DEPOSITS_ROOT]: metadata.baseRoots.depositsRoot,
            [Columns.BASE_WITHDRAWALS_ROOT]: metadata.baseRoots.withdrawalsRoot,
            [Columns.BLOCK_START_TIME]: metadata.blockStartTime,
            [Columns.BLOCK_END_TIME]: input.blockEndTime,
            [Columns.BLOCK_TIME]: input.blockTime,
            [Columns.EXPECTED_UTXOS_ROOT]: metadata.expectedRoots.utxosRoot,
            [Columns.EXPECTED_FORCED_TRANSACTIONS_ROOT]:
              metadata.expectedRoots.forcedTransactionsRoot,
            [Columns.EXPECTED_TRANSACTIONS_ROOT]:
              metadata.expectedRoots.transactionsRoot,
            [Columns.EXPECTED_DEPOSITS_ROOT]:
              metadata.expectedRoots.depositsRoot,
            [Columns.EXPECTED_WITHDRAWALS_ROOT]:
              metadata.expectedRoots.withdrawalsRoot,
            [Columns.EXPECTED_TRANSITION_TRACE_ROOT]:
              metadata.expectedRoots.transitionTraceRoot,
            [Columns.EXPECTED_EVENT_TO_STEP_ROOT]:
              metadata.expectedRoots.eventToStepRoot,
            [Columns.EXPECTED_WITHDRAWAL_COUNT]:
              metadata.expectedCounts.withdrawalCount,
            [Columns.EXPECTED_FORCED_TRANSACTION_COUNT]:
              metadata.expectedCounts.forcedTransactionCount,
            [Columns.EXPECTED_L2_TRANSACTION_COUNT]:
              metadata.expectedCounts.l2TransactionCount,
            [Columns.EXPECTED_DEPOSIT_COUNT]:
              metadata.expectedCounts.depositCount,
            [Columns.EXPECTED_TOTAL_EVENT_COUNT]:
              metadata.expectedCounts.totalEventCount,
            [Columns.EXPECTED_TRANSITION_STEP_COUNT]:
              metadata.expectedCounts.transitionStepCount,
            [Columns.LEDGER_DELTA]: ledgerDelta,
            [Columns.MPF_OWNER_SCHEMA]: nativeMpfReplay?.schema ?? null,
            [Columns.MPF_OWNER_BINARY_SHA256]:
              nativeMpfReplay?.ownerBinarySha256 ?? null,
            [Columns.MPF_REPLAY_BASE_ROOT]: nativeMpfReplay?.baseRoot ?? null,
            [Columns.MPF_REPLAY_CANDIDATE_ROOT]:
              nativeMpfReplay?.candidateRoot ?? null,
            [Columns.MPF_REPLAY_EVENT_LOG]: eventLog,
            [Columns.MPF_REPLAY_EVENT_LOG_DIGEST]:
              nativeMpfReplay?.eventLogDigest ?? null,
            [Columns.MPF_REPLAY_EVENT_ROOTS]:
              nativeMpfReplay?.eventRoots ?? null,
            [Columns.MPF_REPLAY_EVENT_COUNT]:
              nativeMpfReplay?.eventCount ?? null,
          })}`;
          yield* insertPendingDepositMembers(depositMembers, candidateHistory);
          yield* insertPendingForcedTransactionMembers(
            forcedTransactionMembers,
          );
          yield* insertPendingWithdrawalMembers(
            withdrawalMembers,
            candidateHistory,
          );
          yield* insertTxs;
        }
        return { kind: "prepared" as const };
      }),
    );
  }).pipe(
    Effect.withLogSpan(`preparePendingSubmission ${tableName}`),
    sqlErrorToDatabaseError(
      tableName,
      "Failed to prepare pending block finalization",
    ),
  );
