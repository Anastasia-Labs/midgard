import { dirname } from "node:path";

import {
  isMidgardConsensusProfile,
  MIDGARD_CONSENSUS_PROFILE,
} from "@al-ft/midgard-core/consensus-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  canonicalCommittedWithdrawalTransitionEffect,
  runPhaseAValidation,
  transitionEffectToLedgerOps,
} from "@al-ft/midgard-validation";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { type Cause, Effect, Fiber, Metric, Option } from "effect";
import * as FS from "fs";

import * as DepositsDB from "../database/deposits.js";
import * as ForcedTransactionsDB from "../database/forcedTransactions.js";
import * as MempoolDB from "../database/mempool.js";
import * as MempoolLedgerDB from "../database/mempoolLedger.js";
import * as MempoolTxDeltasDB from "../database/mempoolTxDeltas.js";
import * as TxRejectionsDB from "../database/txRejections.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as Tx from "../database/utils/tx.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { phaseACacheRulesKey } from "../services/globals.globals.js";
import { Database } from "../services/index.js";
import { type NativeMpfGenerationHandle } from "../services/mpf-native-owner/index.js";
import {
  type ClassifiedWithdrawal,
  classifyWithdrawalsInOrder,
} from "../workers/utils/mpf/withdrawal-classification.js";
import {
  acceptCertifiedNormalPrefix,
  admissionCertRulesKey,
} from "./admission-validation-cert.js";
import {
  attempt,
  causeError,
  confirmTransactionFailure,
  evaluateEvictingUncommittable,
  heldBuildStage,
  holdBuild,
  inBlockDescendants,
  isNodeFault,
  makeCommitStageRejectionBreaker,
  traceUnavailableRejection,
} from "./commit-rejection.evict-uncommittable-normal-txs.js";
import {
  COMMIT_REJECT_CODE_FORCED_TRANSACTION_INPUT,
  COMMIT_REJECT_CODE_SAME_BLOCK_DEPOSIT_INPUT,
  COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT,
  commitStageInputPostState,
  commitTxDeltaCacheHitCounter,
  commitTxDeltaFallbackDecodedCounter,
  resolveTxDeltaForCommit,
} from "./commit-rejection.js";
import { settleCommitStageRejections } from "./commit-rejection.persist-commit-stage-rejected-transactions.js";
import { buildDepositSourceEvents } from "./deposit-source-events.js";
import { MpfError } from "./errors.js";
import { classifyForcedTransactions } from "./event-window.classify-forced-transactions.js";
import type { ClassifiedForcedTransaction } from "./event-window.forced-verdict-for-rejection.js";
import {
  resolveIncludedDepositEntriesForWindow,
  resolveIncludedForcedTransactionEntriesForWindow,
  resolveIncludedWithdrawalEntriesForWindow,
} from "./event-window.resolve-included-forced-transaction-entries-for-window.js";
import {
  collapseLedgerDelta,
  type LedgerDelta,
  ledgerEntryToInsertBatchOp,
  ledgerOutputToInsertBatchOp,
} from "./ledger-delta.js";
import { encodeTransactionRootValue } from "./ledger-hydration.js";
import { ledgerPointState } from "./ledger-point-state.js";
import {
  type DecodedMempoolTxForCommit,
  establishEffectiveEndTimeFromDecodedMempool,
  refuseMalformedMempoolCandidates,
} from "./mempool-order.js";
import { materializeUtxoPayloadEntries } from "./payload-size.js";
import { resolveMpfBlockTime } from "./process.commit-clock.js";
import { evaluateNormalBlockCandidates } from "./process.evaluate-normal-block-candidates.js";
import {
  hexOf,
  logCommitMpfPhaseTiming,
} from "./process.log-commit-mpf-phase-timing.js";
import { type ProcessMpfsConfig } from "./process-config.js";
import {
  type CorpusHexEntry,
  type CorpusLedgerOp,
  type MpfReplayCorpusBlock,
} from "./replay-corpus.js";
import {
  eventKeyCbor,
  forcedTransactionTraceEventKey,
  l2TransactionTraceEventKey,
  type RetainedEventToStepMember,
  type RetainedTransitionTraceMember,
  type TransitionTraceSourceEvent,
  withdrawalTraceEventKey,
} from "./trace-events.js";
import {
  buildTransactionsSourceRoot,
  countedRootFromEncodedEntries,
  type NativeMpfReplayBuild,
  type TransitionTraceBuildResult,
} from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";
import { buildNativeTransitionTraceResult } from "./transition-trace.js";
import { type MpfBatchOp, type MpfInsertBatchOp } from "./types.js";
import {
  buildPlaceholderValidationTraceMembers,
  type RetainedValidationTraceMember,
  validateValidationTraceEventKeySet,
  type ValidationTraceBuildResult,
} from "./validation-trace.js";

export const processMpfs = (
  mempoolTxs: readonly Tx.EntryWithTimeStamp[],
  config: ProcessMpfsConfig,
): Effect.Effect<
  {
    effectiveBlockEndTime: Date | undefined;
    effectiveBlockTime: Date | undefined;
    utxoRoot: string;
    txRoot: string;
    transactionRootValues: ReadonlyMap<string, Buffer>;
    transitionTraceRoot: string;
    eventToStepRoot: string;
    validationTracesRoot: string;
    transitionTraceMembers: readonly RetainedTransitionTraceMember[];
    eventToStepMembers: readonly RetainedEventToStepMember[];
    validationTraceMembers: readonly RetainedValidationTraceMember[];
    transitionStepCount: number;
    validationTraceCount: number;
    totalEventCount: number;
    ledgerDelta: LedgerDelta;
    mempoolTxHashes: Buffer[];
    processedMempoolTxs: readonly Tx.EntryWithTimeStamp[];
    sizeOfProcessedTxs: number;
    rejectedMempoolTxsCount: number;
    rejectedMempoolTxHashes: readonly Buffer[];
    includedDepositEntriesCount: number;
    includedDepositEntries: readonly DepositsDB.Entry[];
    includedDepositEventIds: readonly Buffer[];
    includedForcedTransactionEntriesCount: number;
    includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
    includedForcedTransactionEventIds: readonly Buffer[];
    includedWithdrawalEntriesCount: number;
    includedWithdrawalEntries: readonly WithdrawalsDB.Entry[];
    includedWithdrawalEventIds: readonly Buffer[];
    transitionTraceBuild: TransitionTraceBuildResult;
    nativeMpfReplay: NativeMpfReplayBuild;
    nativeMpfHandle: NativeMpfGenerationHandle;
  },
  MpfError | Effect.Effect.Error<ReturnType<typeof classifyForcedTransactions>>,
  Database
> =>
  Effect.gen(function* () {
    const nativeMpf = config.nativeMpf;
    const processedMempoolTxs: Tx.EntryWithTimeStamp[] = [];
    const rejectedTxHashes: Buffer[] = [];
    const rejectionEntries: TxRejectionsDB.EntryNoTimestamp[] = [];
    const mempoolTxHashes: Buffer[] = [];
    const transactionSourceOps: MpfInsertBatchOp[] = [];
    const decodedMempoolTxs: DecodedMempoolTxForCommit[] = [];
    let txDeltaCacheHitCount = 0;
    let txDeltaFallbackDecodedCount = 0;
    let sizeOfProcessedTxs = 0;
    const txDeltaResolutionStartedAtMs = Date.now();
    const txDeltasByTxHash = yield* MempoolTxDeltasDB.retrieveByTxIds(
      mempoolTxs.map((entry) => entry[Tx.Columns.TX_ID]),
    );
    yield* Effect.logInfo("🔹 Going through mempool txs and finding roots...");
    yield* Effect.forEach(mempoolTxs, (entry: Tx.EntryWithTimeStamp) =>
      Effect.gen(function* () {
        const txHash = entry[Tx.Columns.TX_ID];
        const txCbor = entry[Tx.Columns.TX];
        const txHashHex = txHash.toString("hex");
        const existingDelta = txDeltasByTxHash.get(txHashHex);
        const resolved = yield* resolveTxDeltaForCommit(
          entry,
          existingDelta,
        ).pipe(Effect.withSpan("resolveTxDeltaForCommit"));
        if (resolved._tag === "Rejected") {
          rejectedTxHashes.push(Buffer.from(txHash));
          rejectionEntries.push(resolved.rejection);
          yield* Effect.logWarning(
            `Skipping malformed mempool tx ${txHashHex}: ${resolved.rejection[TxRejectionsDB.Columns.REJECT_DETAIL]}`,
          );
          return;
        }
        if (existingDelta === undefined) {
          txDeltaFallbackDecodedCount += 1;
        } else {
          txDeltaCacheHitCount += 1;
        }
        const { spent, produced } = resolved;
        decodedMempoolTxs.push({
          entry,
          txHash,
          txCbor,
          spent,
          produced,
        });
      }),
    );
    yield* Metric.incrementBy(
      commitTxDeltaCacheHitCounter,
      BigInt(txDeltaCacheHitCount),
    );
    yield* Metric.incrementBy(
      commitTxDeltaFallbackDecodedCounter,
      BigInt(txDeltaFallbackDecodedCount),
    );
    yield* logCommitMpfPhaseTiming(
      "tx_delta_resolution",
      txDeltaResolutionStartedAtMs,
      {
        candidate_tx_count: mempoolTxs.length,
        decoded_tx_count: decodedMempoolTxs.length,
        cache_hit_tx_count: txDeltaCacheHitCount,
        fallback_decoded_tx_count: txDeltaFallbackDecodedCount,
        rejected_tx_count: rejectedTxHashes.length,
      },
    );

    const effectiveEndTime =
      config.fixedBlockEndTime ??
      establishEffectiveEndTimeFromDecodedMempool(
        decodedMempoolTxs,
        config.processedOnlyEndTime,
        config.depositOnlyEndTime,
      );

    const effectiveBlockTime = yield* resolveMpfBlockTime(
      config,
      effectiveEndTime,
      decodedMempoolTxs,
      mempoolTxs.length,
    );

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
    if (
      config.currentBlockStartTime !== undefined &&
      effectiveEndTime !== undefined
    ) {
      includedDepositEntries = yield* resolveIncludedDepositEntriesForWindow({
        currentBlockStartTime: config.currentBlockStartTime,
        effectiveEndTime,
      });
    }
    const includedDepositEntriesCount = includedDepositEntries.length;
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
    const rawInsertedLedgerOutputsByOutRef = new Map(
      sameBlockDepositOutputsByOutRef,
    );

    let includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[] =
      [];
    if (
      config.currentBlockStartTime !== undefined &&
      effectiveEndTime !== undefined
    ) {
      includedForcedTransactionEntries =
        yield* resolveIncludedForcedTransactionEntriesForWindow({
          currentBlockStartTime: config.currentBlockStartTime,
          effectiveEndTime,
        });
    }
    const includedForcedTransactionEntriesCount =
      includedForcedTransactionEntries.length;
    const includedForcedTransactionEventIds =
      includedForcedTransactionEntries.map((entry) =>
        Buffer.from(entry[ForcedTransactionsDB.Columns.TX_ORDER_ID]),
      );
    let includedWithdrawalEntries: readonly WithdrawalsDB.Entry[] = [];
    let classifiedWithdrawals: readonly ClassifiedWithdrawal[] = [];
    if (
      config.currentBlockStartTime !== undefined &&
      effectiveEndTime !== undefined
    ) {
      includedWithdrawalEntries =
        yield* resolveIncludedWithdrawalEntriesForWindow({
          currentBlockStartTime: config.currentBlockStartTime,
          effectiveEndTime,
        });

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
    yield* refuseMalformedMempoolCandidates(decodedMempoolTxs);

    const consensusProfile =
      config.consensusProfile ?? MIDGARD_CONSENSUS_PROFILE;
    if (!isMidgardConsensusProfile(consensusProfile)) {
      return yield* Effect.fail(
        new DatabaseError({
          table: ForcedTransactionsDB.tableName,
          message: "Block construction requires the canonical V1 profile",
          cause: "non-v1 consensus profile",
        }),
      );
    }
    if (
      (includedForcedTransactionEntries.length > 0 ||
        decodedMempoolTxs.length > 0) &&
      (config.forcedValidation === undefined || effectiveEndTime === undefined)
    ) {
      return yield* Effect.fail(
        new DatabaseError({
          table: ForcedTransactionsDB.tableName,
          message:
            "V1 transactions require an exact block-time validation context",
          cause: `forced_count=${includedForcedTransactionEntries.length.toString()},normal_count=${decodedMempoolTxs.length.toString()},effective_end_time=${effectiveEndTime?.toISOString() ?? "missing"}`,
        }),
      );
    }
    const classifiedForcedTransactions: readonly ClassifiedForcedTransaction[] =
      includedForcedTransactionEntries.length === 0
        ? []
        : yield* classifyForcedTransactions({
            entries: includedForcedTransactionEntries,
            ledger: yield* Effect.tryPromise({
              try: () =>
                config.baseLedger.apply(
                  validWithdrawalClassifications.map(({ ledgerOutRef }) => ({
                    type: "delete" as const,
                    outRef: ledgerOutRef,
                  })),
                ),
              catch: (cause) =>
                new DatabaseError({
                  table: ForcedTransactionsDB.tableName,
                  message:
                    "Failed to apply the block's withdrawals to its base ledger",
                  cause,
                }),
            }),
            blockTime: effectiveBlockTime!,
            consensusProfile,
            validation: config!.forcedValidation!,
          });
    includedForcedTransactionEntries = classifiedForcedTransactions.map(
      ({ entry }) => entry,
    );
    for (const classified of classifiedForcedTransactions) {
      for (const operation of classified.rawLedgerOps) {
        if (operation.type === "insert") {
          rawInsertedLedgerOutputsByOutRef.set(
            operation.key.toString("hex"),
            Buffer.from(operation.value),
          );
        }
      }
    }
    if (classifiedForcedTransactions.length > 0) {
      yield* ForcedTransactionsDB.setProofClassifications(
        classifiedForcedTransactions.map(({ entry }) => ({
          txOrderId: entry[ForcedTransactionsDB.Columns.TX_ORDER_ID],
          verdict: ForcedTransactionsDB.operatorVerdictOfEntry(entry),
        })),
      );
    }
    const forcedLedgerOpsByEventId = new Map(
      classifiedForcedTransactions.map(({ entry, ledgerOps }) => [
        entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString("hex"),
        ledgerOps,
      ]),
    );
    const forcedTransitionEffectsByEventId = new Map(
      classifiedForcedTransactions.map(({ entry, transitionEffect }) => [
        entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString("hex"),
        transitionEffect,
      ]),
    );
    const forcedSpentOutRefHexes = new Set(
      [...forcedLedgerOpsByEventId.values()].flatMap((ops) =>
        ops.flatMap((op) =>
          op.type === "delete" ? [op.key.toString("hex")] : [],
        ),
      ),
    );
    const proofNormalLedgerOpsByTxId = new Map<string, readonly MpfBatchOp[]>();

    const validationTraceBuilder =
      config.validationTraceBuilder ?? buildPlaceholderValidationTraceMembers;
    const rejectNormalTx = (
      rejection: TxRejectionsDB.EntryNoTimestamp,
    ): Effect.Effect<void> => {
      rejectedTxHashes.push(
        Buffer.from(rejection[TxRejectionsDB.Columns.TX_ID]),
      );
      rejectionEntries.push(rejection);
      return Effect.logWarning(
        `Rejecting mempool tx ${rejection[TxRejectionsDB.Columns.TX_ID].toString("hex")} at commit: ${rejection[TxRejectionsDB.Columns.REJECT_CODE]}`,
      );
    };
    const commitStageBreaker = makeCommitStageRejectionBreaker((stage) =>
      config.onCommitBuildAlarm === undefined
        ? Effect.void
        : config.onCommitBuildAlarm("breaker", stage),
    );
    // Normal transactions the breaker left pending, by id hex.
    const breakerDeferredTxIds = new Set<string>();
    // Rejects a normal transaction a commit stage failed on, once `rerun`
    // shows the failure is the transaction's own, or defers it past the
    // breaker's limit; any other failure holds the build.
    const rejectOwnFailure = <E, E2>(
      txId: Uint8Array,
      stage: string,
      cause: Cause.Cause<E>,
      rerun: Effect.Effect<unknown, E2>,
    ) =>
      Effect.gen(function* () {
        const reproduced = yield* confirmTransactionFailure(
          stage,
          cause,
          rerun,
        );
        if ((yield* commitStageBreaker(stage, txId)) === "defer") {
          breakerDeferredTxIds.add(Buffer.from(txId).toString("hex"));
          return;
        }
        yield* rejectNormalTx(
          traceUnavailableRejection(txId, stage, causeError(reproduced)),
        );
      });
    const transactionRootValues = new Map<string, Buffer>();

    yield* Effect.forEach(decodedMempoolTxs, (decoded) =>
      Effect.gen(function* () {
        const txHashHex = decoded.txHash.toString("hex");
        const eviction = config.commitEvictions?.get(txHashHex);
        if (eviction !== undefined) {
          return yield* rejectNormalTx({
            [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
            [TxRejectionsDB.Columns.REJECT_CODE]: eviction.code,
            [TxRejectionsDB.Columns.REJECT_DETAIL]: eviction.detail,
          });
        }
        const withdrawnOutRef = decoded.spent.find((outRef) =>
          withdrawnOutRefHexes.has(outRef.toString("hex")),
        );
        if (withdrawnOutRef !== undefined) {
          rejectedTxHashes.push(Buffer.from(decoded.txHash));
          rejectionEntries.push({
            [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
            [TxRejectionsDB.Columns.REJECT_CODE]:
              COMMIT_REJECT_CODE_WITHDRAWN_REFERENCE_INPUT,
            [TxRejectionsDB.Columns.REJECT_DETAIL]:
              `Transaction spends L2 outref ${withdrawnOutRef.toString(
                "hex",
              )}, which is consumed by a valid withdrawal in the same block window`,
          });
          yield* Effect.logWarning(
            `Skipping mempool tx ${txHashHex}: it spends an outref consumed by a due withdrawal event.`,
          );
          return;
        }
        const forcedSpentOutRef = decoded.spent.find((outRef) =>
          forcedSpentOutRefHexes.has(outRef.toString("hex")),
        );
        if (forcedSpentOutRef !== undefined) {
          rejectedTxHashes.push(Buffer.from(decoded.txHash));
          rejectionEntries.push({
            [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
            [TxRejectionsDB.Columns.REJECT_CODE]:
              COMMIT_REJECT_CODE_FORCED_TRANSACTION_INPUT,
            [TxRejectionsDB.Columns.REJECT_DETAIL]:
              `Transaction spends L2 outref ${forcedSpentOutRef.toString(
                "hex",
              )}, which is consumed by a valid forced transaction earlier in the same block`,
          });
          yield* Effect.logWarning(
            `Skipping mempool tx ${txHashHex}: it spends an outref consumed by a valid forced transaction.`,
          );
          return;
        }
        const sameBlockDepositInput = decoded.spent.find((outRef) =>
          sameBlockDepositOutputsByOutRef.has(outRef.toString("hex")),
        );
        if (sameBlockDepositInput !== undefined) {
          rejectedTxHashes.push(Buffer.from(decoded.txHash));
          rejectionEntries.push({
            [TxRejectionsDB.Columns.TX_ID]: Buffer.from(decoded.txHash),
            [TxRejectionsDB.Columns.REJECT_CODE]:
              COMMIT_REJECT_CODE_SAME_BLOCK_DEPOSIT_INPUT,
            [TxRejectionsDB.Columns.REJECT_DETAIL]:
              `Transaction spends L2 outref ${sameBlockDepositInput.toString(
                "hex",
              )}, which is produced by a deposit that executes later in the same block window`,
          });
          yield* Effect.logWarning(
            `Skipping mempool tx ${txHashHex}: it spends an outref produced by a due deposit event that executes after L2 transactions.`,
          );
          return;
        }

        // The block's transaction root value is derived from the
        // transaction alone; one that cannot be derived leaves the block
        // here. Its validation descriptor commits to the transaction's
        // hashes only, so it fails only on a node fault, which holds the
        // build where the block derives it.
        const precomputedRootValue =
          config.precomputedTransactionRootValues?.get(txHashHex);
        if (precomputedRootValue !== undefined) {
          transactionRootValues.set(txHashHex, precomputedRootValue);
        } else {
          const rootValue = () =>
            Effect.try(() =>
              encodeTransactionRootValue(decoded.txCbor, consensusProfile),
            );
          const committable = yield* attempt(rootValue());
          if (!committable.ok) {
            return yield* rejectOwnFailure(
              decoded.txHash,
              "Transaction root derivation",
              committable.cause,
              rootValue(),
            );
          }
          transactionRootValues.set(txHashHex, committable.value);
        }

        mempoolTxHashes.push(decoded.txHash);
        processedMempoolTxs.push(decoded.entry);
        sizeOfProcessedTxs += decoded.txCbor.length;
      }),
    );

    // The block's base ledger, read by key.
    const baseState = ledgerPointState(
      config.baseLedger,
      MempoolLedgerDB.tableName,
    );
    const fastAcceptedSpentOutRefHexes = new Set<string>();
    // A commit-stage rejection's inputs resolve against this block's
    // post-state: its revert restores exactly the inputs the block leaves
    // unspent. A block member the rejection closure reaches leaves the block.
    const commitPostState = (accepted: readonly PhaseAValidatedTx[]) =>
      commitStageInputPostState({
        readBase: (outRefHexes) => baseState.read(outRefHexes),
        insertedOutputs: new Map([
          ...rawInsertedLedgerOutputsByOutRef,
          ...accepted.flatMap(({ graph }) =>
            graph.produced.map(
              (row) =>
                [
                  hexOf(row[Ledger.Columns.OUTREF]),
                  Buffer.from(row[Ledger.Columns.OUTPUT]),
                ] as const,
            ),
          ),
        ]),
        spentOutRefHexes: new Set([
          ...withdrawnOutRefHexes,
          ...forcedSpentOutRefHexes,
          ...fastAcceptedSpentOutRefHexes,
          ...accepted.flatMap(({ graph }) => graph.spentOutRefHexes),
        ]),
      });
    let commitStageRejectionsSettled = false;
    const decodedByTxHash = new Map(
      decodedMempoolTxs.map((decoded) => [
        decoded.txHash.toString("hex"),
        decoded,
      ]),
    );
    if (processedMempoolTxs.length > 0) {
      const validation = config!.forcedValidation!;
      const blockSlot = validation.slotForUnixTime(
        effectiveBlockTime!.getTime(),
      );
      // The normal phase's ledger: the base after the block's withdrawals
      // and forced transactions.
      const normalState = ledgerPointState(
        config.baseLedger,
        MempoolDB.tableName,
      );
      for (const outRefHex of withdrawnOutRefHexes)
        normalState.delete(outRefHex);
      for (const classified of classifiedForcedTransactions) {
        for (const op of classified.rawLedgerOps) {
          if (op.type === "delete") normalState.delete(op.key.toString("hex"));
          else normalState.insert(op.key.toString("hex"), op.value);
        }
      }

      const fastAccepted = yield* acceptCertifiedNormalPrefix({
        entries: processedMempoolTxs,
        decodedByTxHash,
        certs: config.admittedValidationCerts,
        rulesKey: admissionCertRulesKey(
          phaseACacheRulesKey({
            expectedNetworkId: validation.expectedNetworkId,
            minFeeA: validation.minFeeA,
            minFeeB: validation.minFeeB,
            consensusProfile,
          }),
          validation.l1SlotConfig,
        ),
        blockSlot,
        normalState,
      });
      for (const { cert, decoded } of fastAccepted) {
        for (const outRefHex of cert.spentOutRefHexes) {
          fastAcceptedSpentOutRefHexes.add(outRefHex);
        }
        for (const produced of decoded.produced) {
          rawInsertedLedgerOutputsByOutRef.set(
            hexOf(produced[Ledger.Columns.OUTREF]),
            produced[Ledger.Columns.OUTPUT],
          );
        }
      }

      const phaseAInputs =
        fastAccepted.length === 0
          ? processedMempoolTxs
          : processedMempoolTxs.slice(fastAccepted.length);
      let phaseBAccepted: readonly PhaseAValidatedTx[] = [];
      if (phaseAInputs.length > 0) {
        // Phase A checks every carried Flat program on the canonical transaction.
        // Phase B below resolves script sources against the evolving pre-state
        // and evaluates those exact stored bytes, as foreign replay does.
        // A node capability failure must hold the build, never reject its tx.
        const phaseAConfig = {
          expectedNetworkId: validation.expectedNetworkId,
          minFeeA: validation.minFeeA,
          minFeeB: validation.minFeeB,
          concurrency: validation.bucketConcurrency,
          consensusProfile,
        };
        const queuedPhaseA = phaseAInputs.map((entry, index) => ({
          txId: entry[Tx.Columns.TX_ID],
          txCbor: entry[Tx.Columns.TX],
          arrivalSeq: BigInt(index),
          createdAt: entry[Tx.Columns.TIMESTAMPTZ],
        }));
        const proofPhaseA: {
          accepted: PhaseAValidatedTx[];
          rejected: { txId: Uint8Array; code: string; detail: string | null }[];
        } = { accepted: [], rejected: [] };
        const batchPhaseA = yield* attempt(
          runPhaseAValidation(queuedPhaseA, phaseAConfig),
        );
        if (batchPhaseA.ok) {
          proofPhaseA.accepted.push(...batchPhaseA.value.accepted);
          proofPhaseA.rejected.push(...batchPhaseA.value.rejected);
        } else {
          if (isNodeFault(batchPhaseA.cause)) {
            return yield* holdBuild("Phase A", batchPhaseA.cause);
          }
          let isolatedFailure = false;
          const singlePhaseAConfig = { ...phaseAConfig, concurrency: 1 };
          for (const candidate of queuedPhaseA) {
            const validate = () =>
              runPhaseAValidation([candidate], singlePhaseAConfig);
            const validated = yield* attempt(validate());
            if (!validated.ok) {
              isolatedFailure = true;
              yield* rejectOwnFailure(
                candidate.txId,
                "Phase A",
                validated.cause,
                validate(),
              );
              continue;
            }
            proofPhaseA.accepted.push(...validated.value.accepted);
            proofPhaseA.rejected.push(...validated.value.rejected);
          }
          if (!isolatedFailure) {
            return yield* holdBuild("Phase A", batchPhaseA.cause);
          }
        }
        for (const rejected of proofPhaseA.rejected) {
          rejectedTxHashes.push(Buffer.from(rejected.txId));
          rejectionEntries.push({
            [TxRejectionsDB.Columns.TX_ID]: Buffer.from(rejected.txId),
            [TxRejectionsDB.Columns.REJECT_CODE]: rejected.code,
            [TxRejectionsDB.Columns.REJECT_DETAIL]: rejected.detail,
          });
        }
        // A transaction the breaker left pending takes its in-block
        // descendants with it.
        const leftPending = inBlockDescendants(
          decodedMempoolTxs.flatMap((decoded) =>
            breakerDeferredTxIds.has(decoded.txHash.toString("hex"))
              ? decoded.produced.map((row) => hexOf(row[Ledger.Columns.OUTREF]))
              : [],
          ),
          proofPhaseA.accepted,
        );
        if (breakerDeferredTxIds.size > 0)
          yield* Effect.logWarning(
            `Leaving ${(breakerDeferredTxIds.size + leftPending.size).toString()} normal transaction(s) pending for a later block: past the commit-stage rejection limit.`,
          );
        // Phase B resolves exactly the candidates' spent and reference inputs.
        const proofPreState = yield* normalState.read(
          proofPhaseA.accepted.flatMap(({ graph }) => [
            ...graph.spentOutRefHexes,
            ...graph.referenceOutRefHexes,
          ]),
        );
        const proofPhaseB = yield* settleCommitStageRejections({
          candidates: proofPhaseA.accepted.filter(
            (accepted) => !leftPending.has(accepted),
          ),
          evaluate: (candidates) =>
            evaluateEvictingUncommittable({
              candidates,
              stage: "Phase B",
              breaker: commitStageBreaker,
              evaluate: (evaluated) =>
                evaluateNormalBlockCandidates({
                  candidates: evaluated,
                  state: proofPreState,
                  blockSlot,
                  l1SlotConfig: validation.l1SlotConfig,
                  bucketConcurrency: validation.bucketConcurrency,
                  consensusProfile,
                }),
            }),
          rejectionEntries,
          resolveInputPostState: commitPostState,
          onLedgerReverted: config.onMempoolLedgerReverted,
        });
        commitStageRejectionsSettled = true;
        for (const entry of proofPhaseB.rejectionEntries) {
          rejectedTxHashes.push(entry[TxRejectionsDB.Columns.TX_ID]);
          rejectionEntries.push(entry);
        }
        phaseBAccepted = proofPhaseB.accepted;
      }

      processedMempoolTxs.length = 0;
      mempoolTxHashes.length = 0;
      transactionSourceOps.length = 0;
      sizeOfProcessedTxs = 0;
      const emitAcceptedNormalTx = (
        txIdHex: string,
        decoded: DecodedMempoolTxForCommit,
        spentOutRefHexes: readonly string[],
        produced: readonly Ledger.MinimalEntry[],
        recordInsertedOutputs: boolean,
      ) => {
        const ledgerOps: readonly MpfBatchOp[] = [
          ...spentOutRefHexes.map((outRef) => ({
            type: "delete" as const,
            key: Buffer.from(outRef, "hex"),
          })),
          ...produced.map((row) =>
            ledgerOutputToInsertBatchOp({
              outRef: row[Ledger.Columns.OUTREF],
              outputCbor: row[Ledger.Columns.OUTPUT],
            }),
          ),
        ];
        proofNormalLedgerOpsByTxId.set(txIdHex, ledgerOps);
        if (recordInsertedOutputs) {
          for (const row of produced) {
            rawInsertedLedgerOutputsByOutRef.set(
              row[Ledger.Columns.OUTREF].toString("hex"),
              row[Ledger.Columns.OUTPUT],
            );
          }
        }
        processedMempoolTxs.push(decoded.entry);
        mempoolTxHashes.push(decoded.txHash);
        sizeOfProcessedTxs += decoded.txCbor.length;
        transactionSourceOps.push({
          type: "insert",
          key: decoded.txHash,
          value: transactionRootValues.get(txIdHex)!,
        });
      };
      for (const { txIdHex, cert, decoded } of fastAccepted) {
        emitAcceptedNormalTx(
          txIdHex,
          decoded,
          cert.spentOutRefHexes,
          decoded.produced,
          false,
        );
      }
      // The block commits its normal transactions in exactly the order Phase B
      // applied them: every input resolves against the state before its own
      // transaction, as on Cardano.
      for (const accepted of phaseBAccepted) {
        const txIdHex = accepted.ledgerTx.txId.toString("hex");
        const decoded = decodedByTxHash.get(txIdHex);
        if (decoded === undefined) {
          return yield* Effect.fail(
            new DatabaseError({
              table: MempoolDB.tableName,
              message:
                "Phase B accepted a transaction that is not a block candidate",
              cause: `tx_id=${txIdHex}`,
            }),
          );
        }
        emitAcceptedNormalTx(
          txIdHex,
          decoded,
          accepted.graph.spentOutRefHexes,
          accepted.graph.produced,
          true,
        );
      }
    }

    if (depositLedgerEntries.length > 0) {
      yield* Effect.logInfo(
        `🔹 Including ${depositLedgerEntries.length} projected deposit UTxO(s) in the deposit phase.`,
      );
    }

    if (validWithdrawalClassifications.length > 0) {
      yield* Effect.logInfo(
        `🔹 Including ${validWithdrawalClassifications.length} valid withdrawal event(s) in the withdrawal phase.`,
      );
    }

    if (!commitStageRejectionsSettled)
      yield* settleCommitStageRejections({
        rejectionEntries,
        resolveInputPostState: commitPostState,
        onLedgerReverted: config.onMempoolLedgerReverted,
      });

    const withdrawalSourceEvents = yield* Effect.forEach(
      includedWithdrawalEntries,
      (entry) =>
        Effect.gen(function* () {
          const eventKey = yield* withdrawalTraceEventKey(entry);
          const valid = entry[WithdrawalsDB.Columns.VALIDITY];
          const effect = canonicalCommittedWithdrawalTransitionEffect({
            committedValid: valid === WithdrawalsDB.Validity.WithdrawalIsValid,
            outRefCbor: yield* WithdrawalsDB.toLedgerOutRef(entry),
          });
          return {
            eventKey,
            phase: "Withdrawal" as const,
            ledgerOps: transitionEffectToLedgerOps(effect),
          } satisfies TransitionTraceSourceEvent;
        }),
    );
    const forcedTransactionSourceEvents = yield* Effect.forEach(
      includedForcedTransactionEntries,
      (entry) =>
        Effect.gen(function* () {
          const ledgerOps = forcedLedgerOpsByEventId.get(
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString("hex"),
          );
          const effect = forcedTransitionEffectsByEventId.get(
            entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString("hex"),
          );
          if (
            ForcedTransactionsDB.operatorValidityOfEntry(entry) ===
              "TxIsValid" &&
            ledgerOps === undefined
          ) {
            return yield* Effect.fail(
              new DatabaseError({
                table: ForcedTransactionsDB.tableName,
                message:
                  "Refusing to build a transition trace for an effectful forced transaction before forced transaction ledger deltas are available",
                cause: `tx_order_id=${entry[
                  ForcedTransactionsDB.Columns.TX_ORDER_ID
                ].toString("hex")}`,
              }),
            );
          }
          return {
            eventKey: yield* forcedTransactionTraceEventKey(entry),
            phase: "ForcedTransaction" as const,
            ledgerOps:
              effect === undefined
                ? (ledgerOps ?? [])
                : transitionEffectToLedgerOps(effect),
          } satisfies TransitionTraceSourceEvent;
        }),
    );
    const l2TransactionSourceEvents = yield* Effect.forEach(
      processedMempoolTxs,
      (entry, index) =>
        Effect.gen(function* () {
          const txHash = entry[Tx.Columns.TX_ID];
          const decoded = decodedByTxHash.get(txHash.toString("hex"));
          if (decoded === undefined) {
            return yield* Effect.fail(
              new DatabaseError({
                table: MempoolDB.tableName,
                message:
                  "Refusing to build a transition trace because an included transaction is missing decoded ledger deltas",
                cause: `source_index=${index.toString()},tx_id=${txHash.toString(
                  "hex",
                )}`,
              }),
            );
          }
          const proofLedgerOps = proofNormalLedgerOpsByTxId.get(
            txHash.toString("hex"),
          );
          if (proofLedgerOps === undefined) {
            return yield* Effect.fail(
              new DatabaseError({
                table: MempoolDB.tableName,
                message:
                  "Refusing to build a V1 transition trace because an included transaction is missing its sequentially validated ledger delta",
                cause: `source_index=${index.toString()},tx_id=${txHash.toString(
                  "hex",
                )}`,
              }),
            );
          }
          return {
            eventKey: l2TransactionTraceEventKey(decoded.txHash),
            phase: "L2Transaction" as const,
            ledgerOps: proofLedgerOps,
          } satisfies TransitionTraceSourceEvent;
        }),
    );
    const depositSourceEvents = yield* buildDepositSourceEvents(
      includedDepositEntries,
    );
    const sourceEvents = [
      ...withdrawalSourceEvents,
      ...forcedTransactionSourceEvents,
      ...l2TransactionSourceEvents,
      ...depositSourceEvents,
    ];
    const transitionLedgerOps = sourceEvents.flatMap(
      (event) => event.ledgerOps,
    );
    const txRootFiber = yield* buildTransactionsSourceRoot(
      transactionSourceOps,
      SDK.ROOT_DOMAINS.transactionsV1,
      nativeMpf.client,
    ).pipe(Effect.fork);
    const validationTraceBuildFiber = yield* Effect.gen(function* () {
      const expectedValidationTraceCount =
        includedForcedTransactionEntries.length + processedMempoolTxs.length;
      if (expectedValidationTraceCount === 0) {
        return {
          expectedEventKeys:
            [] as readonly TransitionTraceSourceEvent["eventKey"][],
          result: {
            validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
            validationTraceMembers: [],
            validationTraceCount: 0,
          } satisfies ValidationTraceBuildResult,
        };
      }
      const forcedByOrderId = new Map(
        classifiedForcedTransactions.map((classified) => [
          classified.entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString(
            "hex",
          ),
          classified,
        ]),
      );
      const forcedValidationInputs = yield* Effect.forEach(
        includedForcedTransactionEntries,
        (entry) =>
          Effect.gen(function* () {
            const eventKey = yield* forcedTransactionTraceEventKey(entry);
            const classified = forcedByOrderId.get(
              entry[ForcedTransactionsDB.Columns.TX_ORDER_ID].toString("hex"),
            );
            const canonicalTransactionCbor =
              entry[ForcedTransactionsDB.Columns.NATIVE_TX_CBOR];
            if (classified === undefined || canonicalTransactionCbor == null) {
              return yield* Effect.fail(
                new DatabaseError({
                  table: ForcedTransactionsDB.tableName,
                  message:
                    "V1 forced transaction is missing validation-trace source material",
                  cause: `tx_order_id=${entry[
                    ForcedTransactionsDB.Columns.TX_ORDER_ID
                  ].toString("hex")}`,
                }),
              );
            }
            return {
              eventKey,
              canonicalTransactionCbor: Buffer.from(canonicalTransactionCbor),
              sourceKind: "forced" as const,
              verdict:
                classified.rejectionCode === null
                  ? ("accepted" as const)
                  : ("rejected" as const),
              rejectionReason: classified.rejectionReason,
            };
          }),
      );
      const normalValidationInputs = processedMempoolTxs.map((entry) => ({
        eventKey: l2TransactionTraceEventKey(entry[Tx.Columns.TX_ID]),
        canonicalTransactionCbor: Buffer.from(entry[Tx.Columns.TX]),
        sourceKind: "normal" as const,
        verdict: "accepted" as const,
        rejectionReason: null,
      }));
      const validationInputs = [
        ...forcedValidationInputs,
        ...normalValidationInputs,
      ];
      const validationTraceMembers = yield* validationTraceBuilder({
        transactions: validationInputs,
      });
      const validationTracesRoot =
        validationTraceMembers.length === 0
          ? SDK.EMPTY_MERKLE_TREE_ROOT
          : yield* countedRootFromEncodedEntries(
              SDK.ROOT_DOMAINS.validationTraces,
              validationTraceMembers.map((member) => ({
                key: member.keyCbor,
                value: member.valueCbor,
              })),
              nativeMpf.client,
            );
      return {
        expectedEventKeys: validationInputs.map((t) => t.eventKey),
        result: {
          validationTracesRoot,
          validationTraceMembers,
          validationTraceCount: validationTraceMembers.length,
        } satisfies ValidationTraceBuildResult,
      };
    }).pipe(Effect.fork);
    const transitionTraceStartedAtMs = Date.now();
    const transitionTraceBuild = yield* buildNativeTransitionTraceResult({
      nativeMpf,
      sourceEvents,
      withdrawalCount: includedWithdrawalEntries.length,
      forcedTransactionCount: includedForcedTransactionEntries.length,
      l2TransactionCount: processedMempoolTxs.length,
      depositCount: includedDepositEntries.length,
    });
    const hydration = transitionTraceBuild.pathHydration;
    yield* logCommitMpfPhaseTiming(
      "transition_trace_build",
      transitionTraceStartedAtMs,
      {
        source_event_count: sourceEvents.length,
        ledger_op_count: transitionLedgerOps.length,
        ...(hydration === undefined
          ? {}
          : {
              prefetch_ms: hydration.prefetchMs,
              prefetch_unique_paths: hydration.uniquePaths,
              prefetch_nodes_requested: hydration.nodesRequested,
              prefetch_hydration_hits: hydration.hydrationHits,
              prefetch_hydration_misses: hydration.hydrationMisses,
              prefetch_max_in_flight: hydration.maxInFlight,
              prefetch_max_batch_keys: hydration.maxBatchKeys,
              prefetch_retained_bytes_estimate: hydration.retainedBytesEstimate,
              hydration_chunk_count: hydration.chunkCount,
              arena_checkpoint_ms: hydration.checkpointMs,
              arena_authentication_ms: hydration.authenticationMs,
              arena_materialize_ms: hydration.materializeMs,
              arena_collapse_ms: hydration.collapseMs,
              arena_checkpoint_serialized_nodes:
                hydration.checkpointSerializedNodes,
              arena_checkpoint_serialized_bytes:
                hydration.checkpointSerializedBytes,
              arena_verified_upper_nodes: hydration.verifiedUpperNodes,
              arena_retained_upper_nodes: hydration.retainedUpperNodes,
              arena_collapsed_nodes: hydration.collapsedNodes,
              arena_peak_decoded_nodes: hydration.peakDecodedNodes,
            }),
      },
    );
    const [txRoot, validationTraceOutput] = yield* Effect.all(
      [Fiber.join(txRootFiber), Fiber.join(validationTraceBuildFiber)],
      { concurrency: "unbounded" },
    );
    const utxoRoot = nativeMpf.candidateRoot!;
    if (transitionTraceBuild.finalUtxosRoot !== utxoRoot) {
      return yield* Effect.fail(
        new DatabaseError({
          table: MempoolLedgerDB.tableName,
          message:
            "Refusing to build a block because the transition trace final UTxO root does not match the computed ledger MPF root",
          cause: `trace_final_utxos_root=${transitionTraceBuild.finalUtxosRoot},computed_utxos_root=${utxoRoot}`,
        }),
      );
    }
    const validationTraceBuild = validationTraceOutput.result;
    if (validationTraceOutput.expectedEventKeys.length > 0) {
      yield* validateValidationTraceEventKeySet({
        expectedEventKeys: validationTraceOutput.expectedEventKeys,
        transitionEventKeyCbors: new Set(
          transitionTraceBuild.eventToStepMembers.map((member) =>
            member.keyCbor.toString("hex"),
          ),
        ),
        members: validationTraceBuild.validationTraceMembers,
      });
    }

    yield* Effect.logInfo(`🔹 New transaction source root found: ${txRoot}`);
    yield* Effect.logInfo(`🔹 New UTxO root found: ${utxoRoot}`);
    yield* Effect.logInfo(
      `🔹 New transition trace root found: ${transitionTraceBuild.transitionTraceRoot}`,
    );
    yield* Effect.logInfo(
      `🔹 New event-to-step root found: ${transitionTraceBuild.eventToStepRoot}`,
    );
    yield* Effect.logInfo(
      `🔹 New validation traces root found: ${validationTraceBuild.validationTracesRoot}`,
    );

    const recordCorpusPath = config.recordCorpusPath?.trim() ?? "";
    if (recordCorpusPath.length > 0) {
      // The corpus records the whole base ledger by its purpose, in out-ref
      // order.
      const initialLedgerEntries: Ledger.MinimalEntry[] = [];
      yield* Effect.tryPromise({
        try: async () => {
          for await (const { outRef, output } of config.baseLedger.entries())
            initialLedgerEntries.push({
              [Ledger.Columns.OUTREF]: outRef,
              [Ledger.Columns.OUTPUT]: output,
            });
        },
        catch: (cause) =>
          new DatabaseError({
            table: MempoolLedgerDB.tableName,
            message: "Failed to read the base ledger for the replay corpus",
            cause,
          }),
      });
      initialLedgerEntries.sort((left, right) =>
        Buffer.compare(
          left[Ledger.Columns.OUTREF],
          right[Ledger.Columns.OUTREF],
        ),
      );
      const finalUtxoEntries = materializeUtxoPayloadEntries(
        initialLedgerEntries,
        transitionLedgerOps,
        rawInsertedLedgerOutputsByOutRef,
      );
      const deposits = includedDepositEntries.map((entry) => ({
        key: Buffer.from(entry[DepositsDB.Columns.ID]),
        value: Buffer.from(entry[DepositsDB.Columns.INFO]),
      }));
      const forcedTransactions = includedForcedTransactionEntries.map(
        (entry) => ({
          key: Buffer.from(entry[ForcedTransactionsDB.Columns.TX_ORDER_ID]),
          value: Buffer.from(
            entry[ForcedTransactionsDB.Columns.FORCED_INCLUSION_VALUE],
          ),
        }),
      );
      const withdrawals = includedWithdrawalEntries.flatMap((entry) => {
        const value = entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
        return value === null
          ? []
          : [
              {
                key: Buffer.from(entry[WithdrawalsDB.Columns.ID]),
                value: Buffer.from(value),
              },
            ];
      });
      const [depositsRoot, withdrawalsRoot, forcedTransactionsRoot] =
        yield* Effect.all(
          [
            countedRootFromEncodedEntries(SDK.ROOT_DOMAINS.deposits, deposits),
            countedRootFromEncodedEntries(
              SDK.ROOT_DOMAINS.withdrawals,
              withdrawals,
            ),
            countedRootFromEncodedEntries(
              SDK.ROOT_DOMAINS.forcedTransactionsV1,
              forcedTransactions,
            ),
          ],
          { concurrency: 1 },
        );
      const encodeEntry = (entry: {
        readonly key: Buffer;
        readonly value: Buffer;
      }): CorpusHexEntry => ({
        key: entry.key.toString("hex"),
        value: entry.value.toString("hex"),
      });
      const encodeOp = (op: MpfBatchOp): CorpusLedgerOp =>
        op.type === "insert"
          ? {
              type: "insert",
              key: op.key.toString("hex"),
              value: op.value.toString("hex"),
            }
          : { type: "delete", key: op.key.toString("hex") };
      const block: MpfReplayCorpusBlock = {
        version: 1,
        label: `commit-${Date.now().toString()}`,
        initialLedgerEntries: initialLedgerEntries.map((entry) =>
          encodeEntry(ledgerEntryToInsertBatchOp(entry)),
        ),
        sourceEvents: yield* Effect.forEach(sourceEvents, (event) =>
          eventKeyCbor(event.eventKey).pipe(
            Effect.map((encoded) => ({
              phase: event.phase,
              eventKeyCbor: encoded.toString("hex"),
              ledgerOps: event.ledgerOps.map(encodeOp),
            })),
          ),
        ),
        transactionOps: transactionSourceOps.map(encodeEntry),
        deposits: deposits.map(encodeEntry),
        withdrawals: withdrawals.map(encodeEntry),
        forcedTransactions: forcedTransactions.map(encodeEntry),
        finalUtxoEntries: finalUtxoEntries.map((entry) =>
          encodeEntry(
            ledgerOutputToInsertBatchOp({
              outRef: entry.outref,
              outputCbor: entry.output,
            }),
          ),
        ),
        expected: {
          utxoRoot,
          txRoot,
          transitionTraceRoot: transitionTraceBuild.transitionTraceRoot,
          eventToStepRoot: transitionTraceBuild.eventToStepRoot,
          depositsRoot,
          withdrawalsRoot,
          forcedTransactionsRoot,
          transitionRoots: transitionTraceBuild.transitionTraceMembers.map(
            (member) => ({
              pre: member.value.pre_utxos_root,
              post: member.value.post_utxos_root,
            }),
          ),
        },
      };
      yield* Effect.try({
        try: () => {
          FS.mkdirSync(dirname(recordCorpusPath), { recursive: true });
          FS.appendFileSync(recordCorpusPath, `${JSON.stringify(block)}\n`);
        },
        catch: (cause) =>
          MpfError.rootBuild("MPF replay corpus record tap", cause),
      });
    }

    const includedWithdrawalEntriesCount = includedWithdrawalEntries.length;
    const includedWithdrawalEventIds = includedWithdrawalEntries.map((entry) =>
      Buffer.from(entry[WithdrawalsDB.Columns.ID]),
    );
    const nativeMpfReplay: NativeMpfReplayBuild = {
      schema: 1,
      ownerBinarySha256: Buffer.from(nativeMpf.ownerBinarySha256, "hex"),
      baseRoot: Buffer.from(nativeMpf.handle.baseRoot, "hex"),
      candidateRoot: Buffer.from(nativeMpf.candidateRoot!, "hex"),
      eventLog: Buffer.from(nativeMpf.eventLog!),
      eventLogDigest: Buffer.from(nativeMpf.eventLogDigest!, "hex"),
      eventRoots: Buffer.from(nativeMpf.eventRoots!.join(""), "hex"),
      eventCount: nativeMpf.eventRoots!.length,
    };

    return {
      effectiveBlockEndTime: effectiveEndTime,
      effectiveBlockTime,
      utxoRoot,
      txRoot,
      transactionRootValues,
      transitionTraceRoot: transitionTraceBuild.transitionTraceRoot,
      eventToStepRoot: transitionTraceBuild.eventToStepRoot,
      validationTracesRoot: validationTraceBuild.validationTracesRoot,
      transitionTraceMembers: transitionTraceBuild.transitionTraceMembers,
      eventToStepMembers: transitionTraceBuild.eventToStepMembers,
      validationTraceMembers: validationTraceBuild.validationTraceMembers,
      transitionStepCount: transitionTraceBuild.transitionStepCount,
      validationTraceCount: validationTraceBuild.validationTraceCount,
      totalEventCount: transitionTraceBuild.totalEventCount,
      ledgerDelta: collapseLedgerDelta(
        transitionLedgerOps,
        rawInsertedLedgerOutputsByOutRef,
      ),
      mempoolTxHashes,
      processedMempoolTxs,
      sizeOfProcessedTxs,
      rejectedMempoolTxsCount: rejectedTxHashes.length,
      rejectedMempoolTxHashes: rejectedTxHashes,
      includedDepositEntriesCount,
      includedDepositEntries,
      includedDepositEventIds,
      includedForcedTransactionEntriesCount,
      includedForcedTransactionEntries,
      includedForcedTransactionEventIds,
      includedWithdrawalEntriesCount,
      includedWithdrawalEntries,
      includedWithdrawalEventIds,
      transitionTraceBuild,
      nativeMpfReplay,
      nativeMpfHandle: nativeMpf.handle,
    };
  }).pipe(
    Effect.tapError((error) => {
      const stage = heldBuildStage(error);
      return stage === undefined || config.onCommitBuildAlarm === undefined
        ? Effect.void
        : config.onCommitBuildAlarm("held", stage);
    }),
  );
