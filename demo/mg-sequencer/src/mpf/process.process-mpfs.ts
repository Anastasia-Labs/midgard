import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  canonicalCommittedWithdrawalTransitionEffect,
  runPhaseAValidation,
  transitionEffectToLedgerOps,
} from "@al-ft/midgard-validation";
import type {
  PhaseAResult,
  PhaseAValidatedTx,
  QueuedTx,
  RejectedTx,
} from "@al-ft/midgard-validation/types";
import { type Cause, Effect, Fiber } from "effect";

import * as DepositsDB from "../database/deposits.js";
import * as ForcedTransactionsDB from "../database/forcedTransactions.js";
import * as MempoolDB from "../database/mempool.js";
import * as MempoolLedgerDB from "../database/mempoolLedger.js";
import * as TxRejectionsDB from "../database/txRejections.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import * as Tx from "../database/utils/tx.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { Database } from "../services/index.js";
import { type NativeMpfGenerationHandle } from "../services/mpf-native-owner/index.js";
import {
  admissionCertRulesKey,
  admissionRulesKey,
} from "./admission-rules-key.js";
import {
  acceptCertifiedNormalPrefix,
  type CertifiedNormalTxMatch,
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
import { commitStageInputPostState } from "./commit-rejection.js";
import { settleCommitStageRejections } from "./commit-rejection.persist-commit-stage-rejected-transactions.js";
import { buildDepositSourceEvents } from "./deposit-source-events.js";
import { MpfError } from "./errors.js";
import { classifyForcedTransactions } from "./event-window.classify-forced-transactions.js";
import type { ClassifiedForcedTransaction } from "./event-window.forced-verdict-for-rejection.js";
import { fitNormalDa, ledgerPrefixLength } from "./fit-normal-transactions.js";
import {
  collapseLedgerDelta,
  type LedgerDelta,
  ledgerOutputToInsertBatchOp,
} from "./ledger-delta.js";
import { ledgerPointState } from "./ledger-point-state.js";
import {
  establishEffectiveEndTimeFromDecodedMempool,
  refuseMalformedMempoolCandidates,
} from "./mempool-order.js";
import { resolveMpfBlockTime } from "./process.commit-clock.js";
import { evaluateNormalBlockCandidates } from "./process.evaluate-normal-block-candidates.js";
import {
  hexOf,
  logCommitMpfPhaseTiming,
} from "./process.log-commit-mpf-phase-timing.js";
import { recordReplayCorpusBlock } from "./process.record-replay-corpus-block.js";
import { resolveMempoolCandidates } from "./process.resolve-mempool-candidates.js";
import {
  type NormalCandidate,
  screenNormalCandidates,
} from "./process.screen-normal-candidates.js";
import { selectBlockEvents } from "./process.select-block-events.js";
import {
  COMMIT_STREAM_BATCH,
  type ProcessMpfsConfig,
} from "./process-config.js";
import {
  forcedTransactionTraceEventKey,
  l2TransactionTraceEventKey,
  type RetainedEventToStepMember,
  type RetainedTransitionTraceMember,
  type TransitionTraceSourceEvent,
  withdrawalTraceEventKey,
} from "./trace-events.js";
import {
  buildTransactionsSourceRoot,
  type NativeMpfReplayBuild,
  type TransitionTraceBuildResult,
} from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";
import { buildNativeTransitionTraceResult } from "./transition-trace.js";
import { type MpfBatchOp, type MpfInsertBatchOp } from "./types.js";

export const processMpfs = (
  mempoolTxs: readonly Tx.EntryWithTimeStamp[],
  config: ProcessMpfsConfig,
): Effect.Effect<
  {
    effectiveBlockEndTime: Date | undefined;
    effectiveBlockTime: Date | undefined;
    utxoRoot: string;
    txRoot: string;
    transitionTraceRoot: string;
    eventToStepRoot: string;
    transitionTraceMembers: readonly RetainedTransitionTraceMember[];
    eventToStepMembers: readonly RetainedEventToStepMember[];
    totalFees: bigint;
    ledgerDelta: LedgerDelta;
    processedMempoolTxs: readonly Tx.EntryWithTimeStamp[];
    sizeOfProcessedTxs: number;
    normalDaSavings: number;
    rejectedMempoolTxHashes: readonly Buffer[];
    includedDepositEntries: readonly DepositsDB.Entry[];
    includedDepositEventIds: readonly Buffer[];
    includedForcedTransactionEntries: readonly ForcedTransactionsDB.Entry[];
    includedForcedTransactionEventIds: readonly Buffer[];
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
    const transactionSourceOps: MpfInsertBatchOp[] = [];
    const { material: materialByTxHash } = config.txDeltas;
    let sizeOfProcessedTxs = 0;
    const { decodedMempoolTxs, rejectedTxHashes, rejectionEntries } =
      yield* resolveMempoolCandidates(mempoolTxs, config);

    const effectiveEndTime =
      config.fixedBlockEndTime ??
      establishEffectiveEndTimeFromDecodedMempool(
        decodedMempoolTxs,
        config.depositOnlyEndTime,
      );

    const effectiveBlockTime = yield* resolveMpfBlockTime(
      config,
      effectiveEndTime,
      decodedMempoolTxs,
      mempoolTxs.length,
    );

    const blockEvents = yield* selectBlockEvents(config, effectiveEndTime);
    const {
      includedDepositEntries,
      includedDepositEventIds,
      depositLedgerEntries,
      sameBlockDepositOutputsByOutRef,
      includedForcedTransactionEventIds,
      includedWithdrawalEntries,
      validWithdrawalClassifications,
      withdrawnOutRefHexes,
    } = blockEvents;
    let { includedForcedTransactionEntries } = blockEvents;
    const rawInsertedLedgerOutputsByOutRef = new Map(
      sameBlockDepositOutputsByOutRef,
    );
    yield* refuseMalformedMempoolCandidates(decodedMempoolTxs);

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
            ledger: config.baseLedger,
            deletedOutRefHexes: withdrawnOutRefHexes,
            includeMutationTrace: false,
            blockTime: effectiveBlockTime!,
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
    const forcedSpentOutRefHexes = new Set(
      classifiedForcedTransactions.flatMap(({ ledgerOps }) =>
        ledgerOps.flatMap((op) =>
          op.type === "delete" ? [op.key.toString("hex")] : [],
        ),
      ),
    );
    const l2TransactionSourceEvents: TransitionTraceSourceEvent[] = [];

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
    const { decodedByTxHash, processedMempoolTxs } =
      yield* screenNormalCandidates({
        decodedMempoolTxs,
        config,
        withdrawnOutRefHexes,
        forcedSpentOutRefHexes,
        sameBlockDepositOutputsByOutRef,
        rejectNormalTx,
        rejectOwnFailure,
      });

    // The block's base ledger, read by key.
    const baseState = ledgerPointState(
      config.baseLedger,
      MempoolLedgerDB.tableName,
      nativeMpf.parent?.changes,
    );
    let fastAccepted: readonly CertifiedNormalTxMatch<NormalCandidate>[] = [];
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
          ...fastAccepted.flatMap(({ cert }) => cert.spentOutRefHexes),
          ...accepted.flatMap(({ graph }) => graph.spentOutRefHexes),
        ]),
      });
    let commitStageRejectionsSettled = false;
    let offered = 0;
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
        nativeMpf.parent?.changes,
      );
      for (const outRefHex of withdrawnOutRefHexes)
        normalState.delete(outRefHex);
      for (const classified of classifiedForcedTransactions) {
        for (const op of classified.rawLedgerOps) {
          if (op.type === "delete") normalState.delete(op.key.toString("hex"));
          else normalState.insert(op.key.toString("hex"), op.value);
        }
      }

      // A forced copy can supply a rejected parent's outputs. Let Phase B
      // settle all such children against the rejection closure before offering.
      if (rejectionEntries.length === 0) {
        fastAccepted = yield* acceptCertifiedNormalPrefix({
          entries: processedMempoolTxs,
          decodedByTxHash,
          certs: materialByTxHash,
          rulesKey: admissionCertRulesKey(
            admissionRulesKey(validation),
            validation.l1SlotConfig,
          ),
          blockSlot,
          normalState,
        });
      }
      // The certified prefix is final before the remaining candidates
      // enter Phase A/B. Stream it while the uncached tail is validated.
      if (config.stream !== undefined) {
        while (offered < fastAccepted.length) {
          const end = Math.min(
            fastAccepted.length,
            offered + COMMIT_STREAM_BATCH,
          );
          config.stream.selected(
            processedMempoolTxs.slice(offered, end),
            false,
          );
          offered = end;
        }
      }
      for (const { decoded } of fastAccepted) {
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
        };
        // A missing or stale certificate ends the prefix. Validate the suffix
        // from the selected bytes under this block's rules and slot.
        const queuedPhaseA: QueuedTx[] = phaseAInputs.map((entry, index) => ({
          txId: entry[Tx.Columns.TX_ID],
          txCbor: entry[Tx.Columns.TX],
          arrivalSeq: BigInt(index),
          createdAt: entry[Tx.Columns.TIMESTAMPTZ],
        }));
        const batchPhaseA = yield* attempt(
          runPhaseAValidation(queuedPhaseA, phaseAConfig),
        );
        let proofPhaseA: PhaseAResult;
        if (batchPhaseA.ok) {
          proofPhaseA = batchPhaseA.value;
        } else {
          if (isNodeFault(batchPhaseA.cause)) {
            return yield* holdBuild("Phase A", batchPhaseA.cause);
          }
          const accepted: PhaseAValidatedTx[] = [];
          const rejected: RejectedTx[] = [];
          let isolatedFailure = false;
          for (const candidate of queuedPhaseA) {
            const validate = () =>
              runPhaseAValidation([candidate], phaseAConfig);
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
            accepted.push(...validated.value.accepted);
            rejected.push(...validated.value.rejected);
          }
          if (!isolatedFailure) {
            return yield* holdBuild("Phase A", batchPhaseA.cause);
          }
          proofPhaseA = { accepted, rejected };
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
      const emitAcceptedNormalTx = (
        txIdHex: string,
        decoded: NormalCandidate,
        spent: readonly Buffer[],
        produced: readonly Ledger.MinimalEntry[],
        fee: bigint,
        recordInsertedOutputs: boolean,
      ) => {
        // Stored leaves are the produced outputs' leaf values by output index.
        const storedLeaves = materialByTxHash.get(txIdHex)?.leaves;
        const ledgerOps: readonly MpfBatchOp[] = [
          ...spent.map((key) => ({
            type: "delete" as const,
            key,
          })),
          ...produced.map((row, index) =>
            storedLeaves === undefined
              ? ledgerOutputToInsertBatchOp({
                  outRef: row[Ledger.Columns.OUTREF],
                  outputCbor: row[Ledger.Columns.OUTPUT],
                })
              : {
                  type: "insert" as const,
                  key: row[Ledger.Columns.OUTREF],
                  value: storedLeaves[index]!,
                },
          ),
        ];
        l2TransactionSourceEvents.push({
          eventKey: l2TransactionTraceEventKey(decoded.txHash),
          phase: "L2Transaction",
          ledgerOps,
          fee,
        });
        if (recordInsertedOutputs) {
          for (const row of produced) {
            rawInsertedLedgerOutputsByOutRef.set(
              row[Ledger.Columns.OUTREF].toString("hex"),
              row[Ledger.Columns.OUTPUT],
            );
          }
        }
        processedMempoolTxs.push(decoded.entry);
        if (processedMempoolTxs.length - offered === COMMIT_STREAM_BATCH) {
          config.stream?.selected(processedMempoolTxs.slice(offered), false);
          offered = processedMempoolTxs.length;
        }
        sizeOfProcessedTxs += decoded.txCbor.length;
        transactionSourceOps.push({
          type: "insert",
          key: decoded.txHash,
          value: decoded.rootValue,
        });
      };
      for (const { txIdHex, cert, decoded } of fastAccepted) {
        emitAcceptedNormalTx(
          txIdHex,
          decoded,
          decoded.spent,
          decoded.produced,
          cert.fee,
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
          accepted.graph.spentOutRefHexes.map((ref) => Buffer.from(ref, "hex")),
          accepted.graph.produced,
          accepted.ledgerTx.fee,
          true,
        );
      }
    }

    config.stream?.selected(processedMempoolTxs.slice(offered), true);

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
            fee: 0n,
          } satisfies TransitionTraceSourceEvent;
        }),
    );
    const forcedTransactionSourceEvents = yield* Effect.forEach(
      classifiedForcedTransactions,
      (classified) =>
        Effect.gen(function* () {
          return {
            eventKey: yield* forcedTransactionTraceEventKey(classified.entry),
            phase: "ForcedTransaction" as const,
            ledgerOps: classified.ledgerOps,
            fee: classified.fee,
          } satisfies TransitionTraceSourceEvent;
        }),
    );
    const depositSourceEvents = yield* buildDepositSourceEvents(
      includedDepositEntries,
    );
    const ledgerCount = ledgerPrefixLength(
      l2TransactionSourceEvents,
      [
        withdrawalSourceEvents,
        forcedTransactionSourceEvents,
        depositSourceEvents,
      ],
      config.maxLedgerOps ?? MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount,
      config.maxTransitionSteps ?? MIDGARD_CONSENSUS_LIMITS.maxTotalEventCount,
    );
    const fit =
      config.normalDaBudget === undefined
        ? { count: ledgerCount, saved: 0 }
        : fitNormalDa(
            ledgerCount === processedMempoolTxs.length
              ? processedMempoolTxs
              : processedMempoolTxs.slice(0, ledgerCount),
            config.normalDaBudget,
            config.stream?.transactionCuts === undefined
              ? []
              : yield* Effect.promise(config.stream.transactionCuts),
          );
    // Only the execution prefix enters the four roots and the journal.
    // Leave the unselected tail in the mempool for a later commit.
    if (fit.count < processedMempoolTxs.length) {
      for (let i = fit.count; i < processedMempoolTxs.length; i++)
        sizeOfProcessedTxs -= processedMempoolTxs[i]![Tx.Columns.TX].length;
      processedMempoolTxs.length = fit.count;
      transactionSourceOps.length = fit.count;
      l2TransactionSourceEvents.length = fit.count;
    }
    // Rejections may have evicted descendants from the unread tail.
    if (
      config.onMempoolPrefix &&
      rejectedTxHashes.length === 0 &&
      processedMempoolTxs.length > 0
    )
      yield* config.onMempoolPrefix(processedMempoolTxs);
    const sourceEvents = [
      ...withdrawalSourceEvents,
      ...forcedTransactionSourceEvents,
      ...l2TransactionSourceEvents,
      ...depositSourceEvents,
    ];
    const transitionLedgerOps = sourceEvents.flatMap(
      (event) => event.ledgerOps,
    );
    // The selection is final. Build the transaction root and collapse the
    // same operations into the journal delta while the native owner applies them.
    const txRootFiber = yield* buildTransactionsSourceRoot(
      transactionSourceOps,
      SDK.ROOT_DOMAINS.transactionsV1,
      nativeMpf.client,
    ).pipe(Effect.fork);
    const ledgerDeltaFiber = yield* Effect.fork(
      Effect.sync(() =>
        collapseLedgerDelta(
          transitionLedgerOps,
          rawInsertedLedgerOutputsByOutRef,
        ),
      ),
    );
    const transitionTraceStartedAtMs = Date.now();
    const transitionTraceBuild = yield* buildNativeTransitionTraceResult({
      stream: config.stream,
      nativeMpf,
      sourceEvents,
      withdrawalCount: includedWithdrawalEntries.length,
      forcedTransactionCount: includedForcedTransactionEntries.length,
      l2TransactionCount: processedMempoolTxs.length,
      depositCount: includedDepositEntries.length,
    });
    yield* logCommitMpfPhaseTiming(
      "transition_trace_build",
      transitionTraceStartedAtMs,
      {
        source_event_count: sourceEvents.length,
        ledger_op_count: transitionLedgerOps.length,
      },
    );
    const txRoot = yield* Fiber.join(txRootFiber);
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

    yield* Effect.logInfo(`🔹 New transaction source root found: ${txRoot}`);
    yield* Effect.logInfo(`🔹 New UTxO root found: ${utxoRoot}`);
    yield* Effect.logInfo(
      `🔹 New transition trace root found: ${transitionTraceBuild.transitionTraceRoot}`,
    );
    yield* Effect.logInfo(
      `🔹 New event-to-step root found: ${transitionTraceBuild.eventToStepRoot}`,
    );

    const recordCorpusPath = config.recordCorpusPath?.trim() ?? "";
    if (recordCorpusPath.length > 0) {
      yield* recordReplayCorpusBlock({
        recordCorpusPath,
        baseLedger: config.baseLedger,
        transitionLedgerOps,
        rawInsertedLedgerOutputsByOutRef,
        includedDepositEntries,
        includedForcedTransactionEntries,
        includedWithdrawalEntries,
        sourceEvents,
        transactionSourceOps,
        transitionTraceBuild,
        utxoRoot,
        txRoot,
      });
    }

    const includedWithdrawalEventIds = includedWithdrawalEntries.map((entry) =>
      Buffer.from(entry[WithdrawalsDB.Columns.ID]),
    );
    const nativeMpfReplay: NativeMpfReplayBuild = {
      schema: 1,
      ownerBinarySha256: Buffer.from(nativeMpf.ownerBinarySha256, "hex"),
      baseRoot: Buffer.from(
        nativeMpf.parent?.root ?? nativeMpf.handle.baseRoot,
        "hex",
      ),
      candidateRoot: Buffer.from(nativeMpf.candidateRoot!, "hex"),
      eventLog: nativeMpf.eventLog!,
      eventLogDigest: Buffer.from(nativeMpf.eventLogDigest!, "hex"),
      eventRoots: Buffer.from(nativeMpf.eventRoots!.join(""), "hex"),
      eventCount: nativeMpf.eventRoots!.length,
    };

    return {
      effectiveBlockEndTime: effectiveEndTime,
      effectiveBlockTime,
      utxoRoot,
      txRoot,
      transitionTraceRoot: transitionTraceBuild.transitionTraceRoot,
      eventToStepRoot: transitionTraceBuild.eventToStepRoot,
      transitionTraceMembers: transitionTraceBuild.transitionTraceMembers,
      eventToStepMembers: transitionTraceBuild.eventToStepMembers,
      totalFees: transitionTraceBuild.totalFees,
      ledgerDelta: yield* Fiber.join(ledgerDeltaFiber),
      processedMempoolTxs,
      sizeOfProcessedTxs,
      normalDaSavings: fit.saved,
      rejectedMempoolTxHashes: rejectedTxHashes,
      includedDepositEntries,
      includedDepositEventIds,
      includedForcedTransactionEntries,
      includedForcedTransactionEventIds,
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
