import { Effect, Option } from "effect";

import * as DepositsDB from "../database/deposits.js";
import * as ForcedTransactionsDB from "../database/forcedTransactions.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import {
  type ClassifiedWithdrawal,
  classifyWithdrawalsInOrder,
} from "../workers/utils/mpf/withdrawal-classification.js";
import {
  resolveIncludedDepositEntriesForWindow,
  resolveIncludedForcedTransactionEntriesForWindow,
  resolveIncludedWithdrawalEntriesForWindow,
} from "./event-window.resolve-included-forced-transaction-entries-for-window.js";
import { ledgerPointState } from "./ledger-point-state.js";
import { type ProcessMpfsConfig } from "./process-config.js";

/**
 * The deposits, forced transactions and withdrawals the block must include,
 * with each withdrawal classified against the base ledger. Refuses while
 * ingestion of any of the three is not confirmed up to the block's end time.
 */
export const selectBlockEvents = (
  config: ProcessMpfsConfig,
  effectiveEndTime: Date | undefined,
) =>
  Effect.gen(function* () {
    if (
      effectiveEndTime !== undefined &&
      config.depositVisibilityBarrierTime !== undefined &&
      effectiveEndTime.getTime() > config.depositVisibilityBarrierTime.getTime()
    ) {
      return yield* Effect.fail(
        new DatabaseError({
          table: DepositsDB.tableName,
          message:
            "Refusing to build a block because deposit ingestion is not confirmed up to the selected block end time",
          cause: `effective_end_time=${effectiveEndTime.toISOString()},deposit_visibility_barrier_time=${config.depositVisibilityBarrierTime.toISOString()}`,
        }),
      );
    }

    if (
      effectiveEndTime !== undefined &&
      config.withdrawalVisibilityBarrierTime !== undefined &&
      effectiveEndTime.getTime() >
        config.withdrawalVisibilityBarrierTime.getTime()
    ) {
      return yield* Effect.fail(
        new DatabaseError({
          table: WithdrawalsDB.tableName,
          message:
            "Refusing to build a block because withdrawal ingestion is not confirmed up to the selected block end time",
          cause: `effective_end_time=${effectiveEndTime.toISOString()},withdrawal_visibility_barrier_time=${config.withdrawalVisibilityBarrierTime.toISOString()}`,
        }),
      );
    }

    if (
      effectiveEndTime !== undefined &&
      config.txOrderVisibilityBarrierTime !== undefined &&
      effectiveEndTime.getTime() > config.txOrderVisibilityBarrierTime.getTime()
    ) {
      return yield* Effect.fail(
        new DatabaseError({
          table: ForcedTransactionsDB.tableName,
          message:
            "Refusing to build a block because tx-order ingestion is not confirmed up to the selected block end time",
          cause: `effective_end_time=${effectiveEndTime.toISOString()},tx_order_visibility_barrier_time=${config.txOrderVisibilityBarrierTime.toISOString()}`,
        }),
      );
    }

    let includedDepositEntries: readonly DepositsDB.Entry[] = [];
    let includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[] =
      [];
    let includedWithdrawalEntries: readonly WithdrawalsDB.Entry[] = [];
    if (
      config.currentBlockStartTime !== undefined &&
      effectiveEndTime !== undefined
    ) {
      const windowInput = {
        currentBlockStartTime: config.currentBlockStartTime,
        effectiveEndTime,
      };
      [
        includedDepositEntries,
        includedForcedTransactionEntries,
        includedWithdrawalEntries,
      ] = yield* Effect.all(
        [
          resolveIncludedDepositEntriesForWindow(windowInput),
          resolveIncludedForcedTransactionEntriesForWindow(windowInput),
          resolveIncludedWithdrawalEntriesForWindow(windowInput),
        ],
        { concurrency: "unbounded" },
      );
    }
    const includedDepositEventIds = includedDepositEntries.map((entry) =>
      Buffer.from(entry[DepositsDB.Columns.ID]),
    );
    const depositLedgerEntries = yield* Effect.forEach(
      includedDepositEntries,
      DepositsDB.toLedgerEntry,
    );
    const sameBlockDepositOutputsByOutRef = new Map(
      depositLedgerEntries.map((entry) => [
        entry[Ledger.Columns.OUTREF].toString("hex"),
        Buffer.from(entry[Ledger.Columns.OUTPUT]),
      ]),
    );
    const includedForcedTransactionEventIds =
      includedForcedTransactionEntries.map((entry) =>
        Buffer.from(entry[ForcedTransactionsDB.Columns.TX_ORDER_ID]),
      );
    let classifiedWithdrawals: readonly ClassifiedWithdrawal[] = [];
    if (includedWithdrawalEntries.length > 0) {
      // Two orders may name one L2 outref; each is judged against the ledger
      // the earlier payable ones leave, exactly as replay derives it. The
      // base is read at the outrefs the orders name; an order whose outref
      // does not decode is classified by its own decode failure.
      const withdrawalOutRefs = yield* Effect.forEach(
        includedWithdrawalEntries,
        (entry) => WithdrawalsDB.toLedgerOutRef(entry).pipe(Effect.option),
      );
      classifiedWithdrawals = yield* classifyWithdrawalsInOrder({
        entries: includedWithdrawalEntries,
        baseOutputs: yield* ledgerPointState(
          config.baseLedger,
          WithdrawalsDB.tableName,
        ).read(
          withdrawalOutRefs.flatMap((outRef) =>
            Option.isSome(outRef) ? [outRef.value.toString("hex")] : [],
          ),
        ),
      });

      yield* WithdrawalsDB.setSettlementInfoForEventIds(
        classifiedWithdrawals.map((classified) => ({
          eventId: classified.entry[WithdrawalsDB.Columns.ID],
          expectedClassificationRevision:
            classified.entry[WithdrawalsDB.Columns.CLASSIFICATION_REVISION],
          settlementEventInfo: classified.settlementEventInfo,
          validity: classified.validity,
          validityDetail: classified.validityDetail,
        })),
      );
      yield* WithdrawalsDB.markAwaitingAsProjected(
        classifiedWithdrawals.map((classified) => ({
          eventId: classified.entry[WithdrawalsDB.Columns.ID],
          expectedClassificationRevision:
            classified.entry[WithdrawalsDB.Columns.CLASSIFICATION_REVISION],
        })),
      );

      includedWithdrawalEntries = classifiedWithdrawals.map((classified) => ({
        ...classified.entry,
        [WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO]:
          classified.settlementEventInfo,
        [WithdrawalsDB.Columns.VALIDITY]: classified.validity,
        [WithdrawalsDB.Columns.VALIDITY_DETAIL]: classified.validityDetail,
        [WithdrawalsDB.Columns.STATUS]:
          classified.entry[WithdrawalsDB.Columns.STATUS] ===
          WithdrawalsDB.Status.Awaiting
            ? WithdrawalsDB.Status.Projected
            : classified.entry[WithdrawalsDB.Columns.STATUS],
      }));
    }

    const validWithdrawalClassifications = classifiedWithdrawals.filter(
      (classified) => classified.shouldDeleteLedgerUtxo,
    );
    const withdrawnOutRefHexes = new Set(
      validWithdrawalClassifications.map((classified) =>
        classified.ledgerOutRef.toString("hex"),
      ),
    );
    return {
      includedDepositEntries,
      includedDepositEventIds,
      depositLedgerEntries,
      sameBlockDepositOutputsByOutRef,
      includedForcedTransactionEntries,
      includedForcedTransactionEventIds,
      includedWithdrawalEntries,
      validWithdrawalClassifications,
      withdrawnOutRefHexes,
    };
  });
