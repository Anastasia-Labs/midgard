import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { evaluateMidgardCekVerdictAsync } from "@al-ft/midgard-validation/phase-b";
import { RejectCodes } from "@al-ft/midgard-validation/types";
import { processedTxFromValidatedTx } from "@al-ft/midgard-validation/validation-candidate";
import { SqlClient } from "@effect/sql/SqlClient";
import {
  Duration,
  Effect,
  Exit,
  Metric,
  MutableRef,
  Ref,
  SubscriptionRef,
} from "effect";

import {
  MempoolAcceptDB,
  TxRejectionsDB,
  WithdrawalsDB,
} from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import { l1SlotNow } from "../l1-heads.js";
import { canonicalSlotConfigForLucid } from "../lucid-time.js";
import {
  admissionCertRulesKey,
  admissionRulesKey,
  buildAdmittedTxValidationCerts,
  putAdmittedValidationCerts,
} from "../mpf/admission-validation-cert.js";
import { candidateOfEncodedMaterial } from "../mpf/commit-material.js";
import { runAtFollowerView } from "../services/follower-write-gate.js";
import { Globals } from "../services/globals.globals.js";
import { NodeConfig } from "../services/index.js";
import { Lucid } from "../services/lucid.js";
import { MempoolLedgerCache } from "../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import {
  PendingPool,
  pendingPoolBytesGauge,
  type PendingTx,
} from "../services/pending-pool.js";
import { WriteBehind } from "../services/write-behind.summarize-write-behind-telemetry.js";
import {
  decideAdmissionBatch,
  summarizeRejections,
  validationAcceptCounter,
  validationBatchDurationSummary,
  validationBatchDurationTimer,
  validationBatchSizeGauge,
  validationClaimDurationTimer,
  validationMempoolInsertDurationTimer,
  validationOldestQueuedTxAgeGauge,
  validationPhaseBDurationTimer,
  validationPhaseBLatencyGauge,
  validationQueueDepthGauge,
  validationQueueWaitDurationTimer,
  validationQueueWaitMaxGauge,
  validationRejectCounter,
  validationRejectionInsertDurationTimer,
  validationWorkerUtilizationGauge,
} from "./tx-queue-processor.classify-plutus-evaluation-failure.js";
import {
  sampleValidationQueueWaits,
  selectValidationBatchSize,
  type TxQueueProcessorActionResult,
} from "./tx-queue-processor.run-phase-afor-batch.js";

/** The verdicts that only say "not yet" for a peer-forwarded transaction. */
const PEER_RETRYABLE_CODES: ReadonlySet<string> = new Set([
  RejectCodes.InputNotFound,
  RejectCodes.DependsOnRejectedTx,
]);

const readPendingWithdrawalOutRefHexes = (globals: Globals) =>
  Effect.gen(function* () {
    const withdrawalsVersion = WithdrawalsDB.getPendingWithdrawalsVersion();
    const gateEpoch = (yield* Ref.get(globals.FOLLOWER_WRITE_GATE)).epoch;
    const cached = MutableRef.get(globals.PENDING_WITHDRAWAL_OUTREFS);
    if (
      cached !== undefined &&
      cached.withdrawalsVersion === withdrawalsVersion &&
      cached.gateEpoch === gateEpoch
    ) {
      return cached.outRefs;
    }
    const outRefs = yield* WithdrawalsDB.retrievePendingLedgerOutRefHexes;
    MutableRef.set(globals.PENDING_WITHDRAWAL_OUTREFS, {
      withdrawalsVersion,
      gateEpoch,
      outRefs,
    });
    return outRefs;
  });

const hex = (txId: Uint8Array) => Buffer.from(txId).toString("hex");

/**
 * Takes one batch from the pending pool and judges it. Every tx of the
 * batch ends the action settled (its verdict stored), forgotten (a peer's
 * "not yet") or given back to the pool for another attempt.
 */
export const txQueueProcessorAction: Effect.Effect<
  TxQueueProcessorActionResult,
  DatabaseError | Error,
  | SqlClient
  | NodeConfig
  | Globals
  | Lucid
  | WriteBehind
  | MempoolLedgerCache
  | PendingPool
> = Effect.gen(function* () {
  const globals = yield* Globals;
  const { api: lucid } = yield* Lucid;
  const ledgerCache = yield* MempoolLedgerCache;
  const pool = yield* PendingPool;
  yield* Ref.set(globals.HEARTBEAT_TX_QUEUE_PROCESSOR, Date.now());
  const nodeConfig = yield* NodeConfig;

  const { txs: pendingTxs, bytes: pendingBytes, queued } = pool.size();
  yield* validationQueueDepthGauge(Effect.succeed(BigInt(pendingTxs)));
  yield* pendingPoolBytesGauge(Effect.succeed(BigInt(pendingBytes)));
  yield* validationOldestQueuedTxAgeGauge(
    Effect.succeed(pool.oldestQueuedAgeMs(Date.now())),
  );
  if (queued === 0) {
    yield* validationBatchSizeGauge(Effect.succeed(0n));
    yield* validationWorkerUtilizationGauge(Effect.succeed(0));
    return { processed: false, claimedCount: 0, batchSize: 0 };
  }
  const batchSize = selectValidationBatchSize(
    nodeConfig.VALIDATION_BATCH_SIZE,
    queued,
    nodeConfig.VALIDATION_BATCH_HARD_CAP,
    nodeConfig.VALIDATION_MIN_BATCH,
  );

  // Validity intervals are judged at the L1 `slotNow`, read before any tx
  // is taken: while no L1 tip has been read the tick takes nothing and the
  // next tick retries.
  const nowSlot = yield* Effect.either(l1SlotNow(lucid));
  if (nowSlot._tag === "Left") {
    yield* Effect.logWarning(
      `tx-queue processor waiting for the L1 slot: ${nowSlot.left.message}`,
    );
    return { processed: false, claimedCount: 0, batchSize: 0 };
  }
  // Script contexts carry the validity range in this mapping; startup has
  // already matched it against the deployment manifest, so a Lucid without
  // one is a defect, never a state to wait out.
  const l1SlotConfig = yield* Effect.try(() =>
    canonicalSlotConfigForLucid(lucid),
  ).pipe(Effect.orDie);
  const takeStartedAt = Date.now();
  return yield* Effect.acquireUseRelease(
    // Batches are validated against the ledger in the order they are taken:
    // the take and the Phase B sequence number are one step.
    ledgerCache.withClaimLock(
      Effect.gen(function* () {
        const taken = pool.take(batchSize, takeStartedAt);
        const phaseBSequence =
          taken.length === 0
            ? undefined
            : yield* ledgerCache.registerPhaseBSequence.pipe(
                Effect.onError(() =>
                  Effect.sync(() => pool.giveBack(taken, Date.now())),
                ),
              );
        return { taken, phaseBSequence };
      }),
    ),
    ({ taken, phaseBSequence }) =>
      Effect.gen(function* () {
        yield* validationClaimDurationTimer(
          Effect.succeed(Duration.millis(Date.now() - takeStartedAt)),
        );

        if (phaseBSequence === undefined) {
          yield* validationBatchSizeGauge(Effect.succeed(0n));
          yield* validationWorkerUtilizationGauge(Effect.succeed(0));
          return { processed: false, claimedCount: 0, batchSize };
        }

        const queueWaits = taken.map((tx) =>
          Math.max(0, takeStartedAt - tx.admittedAtMs),
        );
        for (const waitMs of sampleValidationQueueWaits(queueWaits)) {
          yield* validationQueueWaitDurationTimer(
            Effect.succeed(Duration.millis(waitMs)),
          );
        }
        const maxQueueWaitMs =
          queueWaits.length === 0 ? 0 : Math.max(...queueWaits);
        yield* validationQueueWaitMaxGauge(Effect.succeed(maxQueueWaitMs));
        yield* validationBatchSizeGauge(Effect.succeed(BigInt(taken.length)));
        yield* validationWorkerUtilizationGauge(
          Effect.succeed(taken.length / batchSize),
        );

        const batchStart = Date.now();
        // The pool remembers only its recent verdicts. A tx rejected
        // before that, or before a restart, keeps its rejection: it is
        // not validated again.
        const alreadyRejected = new Set(
          (yield* TxRejectionsDB.rejectedAmong(taken.map((tx) => tx.txId))).map(
            hex,
          ),
        );
        if (alreadyRejected.size > 0)
          pool.settle(
            taken.filter((tx) => alreadyRejected.has(tx.txIdHex)),
            "rejected",
          );
        const batch =
          alreadyRejected.size === 0
            ? taken
            : taken.filter((tx) => !alreadyRejected.has(tx.txIdHex));
        const batchById = new Map(batch.map((tx) => [tx.txIdHex, tx]));
        const pendingOf = (txId: Uint8Array): PendingTx[] => {
          const tx = batchById.get(hex(txId));
          return tx === undefined ? [] : [tx];
        };

        // Phase A ran when each tx was checked; its candidate came with it.
        const candidates = batch.map((tx) =>
          candidateOfEncodedMaterial(tx.material, {
            txCbor: tx.txCbor,
            arrivalSeq: BigInt(tx.seq),
            createdAt: new Date(tx.admittedAtMs),
          }),
        );

        const pendingWithdrawalOutRefHexes =
          yield* readPendingWithdrawalOutRefHexes(globals);
        const certRulesKey = admissionCertRulesKey(
          admissionRulesKey({
            expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
            minFeeA: nodeConfig.MIN_FEE_A,
            minFeeB: nodeConfig.MIN_FEE_B,
          }),
          l1SlotConfig,
        );
        const { phaseB, allRejected, admissionCerts } =
          yield* phaseBSequence.runDecision(
            Effect.gen(function* () {
              const cachedState = yield* ledgerCache.currentState;
              const phaseBStart = Date.now();
              const { phaseB, allRejected } = yield* decideAdmissionBatch({
                candidates,
                pendingWithdrawalOutRefHexes,
                ledgerState: cachedState,
                phaseBConfig: {
                  nowCardanoSlotNo: BigInt(nowSlot.right),
                  l1SlotConfig,
                  bucketConcurrency:
                    nodeConfig.VALIDATION_G4_BUCKET_CONCURRENCY,
                  enforceScriptBudget: true,
                  evaluateCekVerdict: evaluateMidgardCekVerdictAsync,
                },
              });
              yield* validationPhaseBLatencyGauge(
                Effect.succeed(Date.now() - phaseBStart),
              );
              yield* validationPhaseBDurationTimer(
                Effect.succeed(Duration.millis(Date.now() - phaseBStart)),
              );

              const admissionCerts = buildAdmittedTxValidationCerts(
                phaseB.accepted,
                certRulesKey,
              );
              yield* ledgerCache.applySpeculativePatch(
                phaseBSequence.sequence,
                phaseB.statePatch,
              );
              return {
                phaseB,
                allRejected,
                admissionCerts,
              };
            }),
          );

        yield* phaseBSequence.runPersistence(
          Effect.gen(function* () {
            // A peer-forwarded tx whose verdict only says "not yet" is
            // forgotten, not rejected: the sender offers it again later.
            const forgotten = allRejected.flatMap(({ txId, code }) =>
              PEER_RETRYABLE_CODES.has(code)
                ? pendingOf(txId).filter(
                    ({ submitSource }) => submitSource === "peer",
                  )
                : [],
            );
            if (forgotten.length > 0) {
              pool.forget(forgotten);
              yield* Effect.logInfo(
                `Forgot ${forgotten.length.toString()} peer-forwarded L2 txs this node cannot validate yet; the peer-admission log names who sent them`,
              ).pipe(
                Effect.annotateLogs({
                  txIds: forgotten.map(({ txIdHex }) => txIdHex),
                }),
              );
            }
            const forgottenIds = new Set(
              forgotten.map(({ txIdHex }) => txIdHex),
            );
            const rejected = allRejected.filter(
              ({ txId }) => !forgottenIds.has(hex(txId)),
            );
            if (rejected.length > 0) {
              const rejectionInsertStart = Date.now();
              const heldAccepted = new Set(
                (yield* TxRejectionsDB.insertUnlessAccepted(
                  rejected.map(({ txId, code, detail }) => ({
                    [TxRejectionsDB.Columns.TX_ID]: txId,
                    [TxRejectionsDB.Columns.REJECT_CODE]: code,
                    [TxRejectionsDB.Columns.REJECT_DETAIL]: detail,
                  })),
                )).map(hex),
              );
              const rejectedTxs = rejected.flatMap(({ txId }) =>
                pendingOf(txId),
              );
              pool.settle(
                rejectedTxs.filter(({ txIdHex }) => heldAccepted.has(txIdHex)),
                "accepted",
              );
              pool.settle(
                rejectedTxs.filter(({ txIdHex }) => !heldAccepted.has(txIdHex)),
                "rejected",
              );
              yield* validationRejectionInsertDurationTimer(
                Effect.succeed(
                  Duration.millis(Date.now() - rejectionInsertStart),
                ),
              );
              yield* Metric.incrementBy(
                validationRejectCounter,
                BigInt(rejected.length - heldAccepted.size),
              );
            }

            if (phaseB.accepted.length > 0) {
              const mempoolInsertStart = Date.now();
              const accepted = phaseB.accepted.flatMap((validated) =>
                pendingOf(validated.ledgerTx.txId).map((pending) => ({
                  pending,
                  tx: processedTxFromValidatedTx(validated),
                })),
              );
              yield* MempoolAcceptDB.acceptTxs(
                accepted.map(({ pending, tx }) => ({
                  tx,
                  submitSource: pending.submitSource,
                  material: pending.material,
                })),
              );
              putAdmittedValidationCerts(
                globals.ADMISSION_VALIDATION_CERTS,
                admissionCerts,
              );
              pool.settle(
                accepted.map(({ pending }) => pending),
                "accepted",
              );
              const softFeed = yield* Ref.get(globals.SOFT_FEED_PUBLISHER);
              const landedHeaderHash = yield* Ref.get(
                globals.LATEST_LANDED_HEADER_HASH,
              );
              if (softFeed !== undefined && landedHeaderHash !== undefined) {
                for (const { tx } of accepted) {
                  softFeed.enqueue(landedHeaderHash, {
                    txId: tx.txId,
                    txCbor: tx.txCbor,
                    spentOutRefs: tx.spent,
                    producedOutputs: tx.produced.map((entry) => ({
                      outRef: entry.outref,
                      outputCbor: entry.output,
                    })),
                  });
                }
              }
              yield* SubscriptionRef.update(
                globals.L2_PEER_FORWARD_GENERATION,
                (generation) => generation + 1,
              );
              yield* validationMempoolInsertDurationTimer(
                Effect.succeed(
                  Duration.millis(Date.now() - mempoolInsertStart),
                ),
              );
              yield* Metric.incrementBy(
                validationAcceptCounter,
                BigInt(phaseB.accepted.length),
              );
            }
          }),
        );

        yield* Effect.logInfo(
          `tx-queue validation batch done: queued=${taken.length}, accepted=${phaseB.accepted.length}, rejected=${allRejected.length + alreadyRejected.size}, queue_wait_max_ms=${maxQueueWaitMs.toString()}, rejected_by_code=[${summarizeRejections(allRejected)}]`,
        );
        const batchDurationMs = Date.now() - batchStart;
        yield* validationBatchDurationTimer(
          Effect.succeed(Duration.millis(batchDurationMs)),
        );
        yield* validationBatchDurationSummary(Effect.succeed(batchDurationMs));
        return {
          processed: true,
          claimedCount: taken.length,
          batchSize,
        };
      }),
    ({ taken, phaseBSequence }, exit) => {
      if (phaseBSequence === undefined) return Effect.void;
      // Whatever the batch left unjudged goes back to the pool: a failed
      // batch whole, a judged one not at all.
      const giveBack = Effect.sync(() => pool.giveBack(taken, Date.now()));
      const finish = phaseBSequence.cancel.pipe(Effect.ensuring(giveBack));
      return Exit.isSuccess(exit)
        ? finish
        : finish.pipe(
            Effect.ensuring(
              ledgerCache.recoverPoisonedEpoch.pipe(
                Effect.catchAllCause(Effect.logError),
              ),
            ),
          );
    },
  );
}).pipe(runAtFollowerView);
