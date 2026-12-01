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

import { TxAdmissionsDB, WithdrawalsDB } from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import { l1SlotNow } from "../l1-heads.js";
import { canonicalSlotConfigForLucid } from "../lucid-time.js";
import {
  admissionCertRulesKey,
  buildAdmittedTxValidationCerts,
  putAdmittedValidationCerts,
} from "../mpf/admission-validation-cert.js";
import { runAtFollowerView } from "../services/follower-write-gate.js";
import { Globals, phaseACacheRulesKey } from "../services/globals.globals.js";
import { NodeConfig } from "../services/index.js";
import { Lucid } from "../services/lucid.js";
import { MempoolLedgerCache } from "../services/mempool-ledger-cache.mempool-ledger-cache-service.js";
import { ValidationPool } from "../services/validation-pool.bundled-worker-exec-argv.js";
import { WriteBehind } from "../services/write-behind.summarize-write-behind-telemetry.js";
import {
  decideAdmissionBatch,
  summarizeRejections,
  validationAcceptCounter,
  validationBatchDurationSummary,
  validationBatchDurationTimer,
  validationBatchSizeGauge,
  validationClaimDurationTimer,
  validationClaimPayloadLoadDurationTimer,
  validationMempoolInsertDurationTimer,
  validationOldestQueuedTxAgeGauge,
  validationPhaseAConcurrencyGauge,
  validationPhaseADurationTimer,
  validationPhaseALatencyGauge,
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
  admissionToQueuedTx,
  runPhaseAForBatch,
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

export const txQueueProcessorAction = (
  recoverySweep: boolean,
): Effect.Effect<
  TxQueueProcessorActionResult,
  DatabaseError | Error,
  | SqlClient
  | NodeConfig
  | Globals
  | Lucid
  | WriteBehind
  | ValidationPool
  | MempoolLedgerCache
> =>
  Effect.gen(function* () {
    const globals = yield* Globals;
    const { api: lucid } = yield* Lucid;
    const validationPool = yield* ValidationPool;
    const ledgerCache = yield* MempoolLedgerCache;
    yield* Ref.set(globals.HEARTBEAT_TX_QUEUE_PROCESSOR, Date.now());
    const nodeConfig = yield* NodeConfig;

    const expiredLeaseCount = recoverySweep
      ? yield* TxAdmissionsDB.requeueExpiredLeases
      : 0;
    const durableBacklog = recoverySweep
      ? yield* TxAdmissionsDB.countBacklog
      : BigInt(
          Math.min(
            nodeConfig.VALIDATION_BATCH_SIZE,
            nodeConfig.VALIDATION_BATCH_HARD_CAP,
          ) + 1,
        );
    const totalQueueDepth = Number(durableBacklog);
    if (recoverySweep) {
      yield* validationQueueDepthGauge(Effect.succeed(durableBacklog));
    }

    if (durableBacklog === 0n) {
      yield* validationBatchSizeGauge(Effect.succeed(0n));
      yield* validationWorkerUtilizationGauge(Effect.succeed(0));
      yield* validationOldestQueuedTxAgeGauge(Effect.succeed(0));
      return { processed: false, claimedCount: 0, batchSize: 0 };
    }

    if (recoverySweep) {
      const oldestAgeMillis = yield* TxAdmissionsDB.oldestQueuedAgeMs;
      yield* validationOldestQueuedTxAgeGauge(
        Effect.succeed(Math.max(0, oldestAgeMillis)),
      );
    }
    const batchSize = selectValidationBatchSize(
      nodeConfig.VALIDATION_BATCH_SIZE,
      totalQueueDepth,
      nodeConfig.VALIDATION_BATCH_HARD_CAP,
      nodeConfig.VALIDATION_MIN_BATCH,
    );

    // Validity intervals are judged at the L1 `slotNow`, read
    // before any row is claimed: while no L1 tip has been read the tick claims
    // nothing and the next tick retries.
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
    const leaseOwner = `tx-queue-processor:${process.pid}:${Date.now()}:${Math.random().toString(16).slice(2)}`;
    const claimStartedAt = Date.now();
    return yield* Effect.acquireUseRelease(
      ledgerCache.withClaimLock(
        Effect.gen(function* () {
          // Keep the globally ordered claim/sequence section small.  Fetching
          // multi-megabyte CBOR batches is lease-bound but does not mutate
          // cache state, so it intentionally runs after this lock releases.
          const claimedLeases = yield* TxAdmissionsDB.claimBatchLease({
            limit: batchSize,
            leaseOwner,
            leaseDurationMs: nodeConfig.VALIDATION_LEASE_MS,
          });
          const phaseBSequence =
            claimedLeases.length === 0
              ? undefined
              : yield* ledgerCache.registerPhaseBSequence;
          return { claimedLeases, phaseBSequence };
        }),
      ),
      ({ claimedLeases, phaseBSequence }) =>
        Effect.gen(function* () {
          yield* validationClaimDurationTimer(
            Effect.succeed(Duration.millis(Date.now() - claimStartedAt)),
          );

          if (claimedLeases.length === 0 || phaseBSequence === undefined) {
            yield* validationBatchSizeGauge(Effect.succeed(0n));
            yield* validationWorkerUtilizationGauge(Effect.succeed(0));
            return { processed: false, claimedCount: 0, batchSize };
          }

          // This rechecks both the lease and payload presence after the
          // ordered claim commits. Any mismatch fails the tick, which releases
          // the entire lease in the acquire/release finalizer below; it is
          // never converted into an ordinary transaction rejection.
          const payloadLoadStartedAt = Date.now();
          const admittedRows = yield* TxAdmissionsDB.loadClaimedPayloads({
            claimed: claimedLeases,
            leaseOwner,
          });
          yield* validationClaimPayloadLoadDurationTimer(
            Effect.succeed(Duration.millis(Date.now() - payloadLoadStartedAt)),
          );

          const queueWaits = admittedRows.map((row) =>
            Math.max(
              0,
              (row.validation_started_at ?? new Date()).getTime() -
                row.first_seen_at.getTime(),
            ),
          );
          for (const waitMs of sampleValidationQueueWaits(queueWaits)) {
            yield* validationQueueWaitDurationTimer(
              Effect.succeed(Duration.millis(waitMs)),
            );
          }
          const maxQueueWaitMs =
            queueWaits.length === 0 ? 0 : Math.max(...queueWaits);
          yield* validationQueueWaitMaxGauge(Effect.succeed(maxQueueWaitMs));

          yield* validationBatchSizeGauge(
            Effect.succeed(BigInt(admittedRows.length)),
          );
          const utilization = admittedRows.length / batchSize;
          yield* validationWorkerUtilizationGauge(Effect.succeed(utilization));

          yield* Effect.gen(function* () {
            const batchStart = Date.now();
            const queuedTxs = admittedRows.map(admissionToQueuedTx);

            const phaseAStart = Date.now();
            const [{ phaseA, phaseADurationMs }, pendingWithdrawalOutRefHexes] =
              yield* Effect.all(
                [
                  runPhaseAForBatch(
                    queuedTxs,
                    nodeConfig,
                    validationPool,
                    globals.PHASE_A_CACHE,
                  ).pipe(
                    Effect.map((phaseA) => ({
                      phaseA,
                      phaseADurationMs: Date.now() - phaseAStart,
                    })),
                  ),
                  readPendingWithdrawalOutRefHexes(globals),
                ],
                { concurrency: 2 },
              );
            const phaseAConcurrency =
              validationPool.poolSize > 0 &&
              queuedTxs.length >= nodeConfig.VALIDATION_WORKER_INLINE_THRESHOLD
                ? validationPool.poolSize
                : nodeConfig.VALIDATION_PHASE_A_CONCURRENCY;
            yield* validationPhaseAConcurrencyGauge(
              Effect.succeed(BigInt(phaseAConcurrency)),
            );
            yield* validationPhaseALatencyGauge(
              Effect.succeed(phaseADurationMs),
            );
            yield* validationPhaseADurationTimer(
              Effect.succeed(Duration.millis(phaseADurationMs)),
            );

            const certRulesKey = admissionCertRulesKey(
              phaseACacheRulesKey({
                expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
                minFeeA: nodeConfig.MIN_FEE_A,
                minFeeB: nodeConfig.MIN_FEE_B,
                consensusProfile: validationPool.consensusProfile,
              }),
              l1SlotConfig,
            );
            const { phaseB, allRejected, admissionCerts } =
              yield* phaseBSequence.runDecision(
                Effect.gen(function* () {
                  const cachedState = yield* ledgerCache.currentState;
                  const phaseBStart = Date.now();
                  const { phaseB, allRejected } = yield* decideAdmissionBatch({
                    phaseA,
                    pendingWithdrawalOutRefHexes,
                    ledgerState: cachedState,
                    phaseBConfig: {
                      nowCardanoSlotNo: BigInt(nowSlot.right),
                      l1SlotConfig,
                      bucketConcurrency:
                        nodeConfig.VALIDATION_G4_BUCKET_CONCURRENCY,
                      enforceScriptBudget: true,
                      evaluateCekVerdict: evaluateMidgardCekVerdictAsync,
                      maxScriptExecutionSteps:
                        validationPool.consensusProfile.limits
                          .maxValidationMachineStepCount,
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
                    cachedState,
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
                // A peer-forwarded row whose verdict only says "not yet" is
                // forgotten, not rejected: the sender offers it again later.
                const forgotten = new Set(
                  (yield* TxAdmissionsDB.forgetLeasedPeerRows({
                    txIds: allRejected
                      .filter(({ code }) => PEER_RETRYABLE_CODES.has(code))
                      .map(({ txId }) => txId),
                    leaseOwner,
                  })).map((txId) => txId.toString("hex")),
                );
                // A tx's input claims go once its row can no
                // longer be pending; the Phase B patch already moved its
                // inputs and outputs into or out of the ledger view.
                const releaseClaims = (txIdHexes: Iterable<string>) =>
                  Effect.sync(() => {
                    for (const txIdHex of txIdHexes)
                      globals.ADMISSION_INPUT_CLAIMS.release(txIdHex);
                  });
                yield* releaseClaims(forgotten);
                if (forgotten.size > 0)
                  yield* Effect.logInfo(
                    `Forgot ${forgotten.size.toString()} peer-forwarded L2 txs this node cannot validate yet; the peer-admission log names who sent them`,
                  ).pipe(Effect.annotateLogs({ txIds: [...forgotten] }));
                const rejected = allRejected.filter(
                  ({ txId }) => !forgotten.has(txId.toString("hex")),
                );
                if (rejected.length > 0) {
                  const rejectionInsertStart = Date.now();
                  yield* TxAdmissionsDB.markRejected({
                    rows: admittedRows,
                    leaseOwner,
                    rejectedTxs: rejected,
                  });
                  yield* releaseClaims(
                    rejected.map(({ txId }) => txId.toString("hex")),
                  );
                  yield* validationRejectionInsertDurationTimer(
                    Effect.succeed(
                      Duration.millis(Date.now() - rejectionInsertStart),
                    ),
                  );
                  yield* Metric.incrementBy(
                    validationRejectCounter,
                    BigInt(rejected.length),
                  );
                }

                if (phaseB.accepted.length > 0) {
                  const mempoolInsertStart = Date.now();
                  const processedTxs = phaseB.accepted.map(
                    processedTxFromValidatedTx,
                  );
                  yield* TxAdmissionsDB.markAccepted({
                    rows: admittedRows,
                    leaseOwner,
                    processedTxs,
                  });
                  putAdmittedValidationCerts(
                    globals.ADMISSION_VALIDATION_CERTS,
                    admissionCerts,
                  );
                  yield* releaseClaims(
                    phaseB.accepted.map(({ ledgerTx }) =>
                      Buffer.from(ledgerTx.txId).toString("hex"),
                    ),
                  );
                  const softFeed = yield* Ref.get(globals.SOFT_FEED_PUBLISHER);
                  const landedHeaderHash = yield* Ref.get(
                    globals.LATEST_LANDED_HEADER_HASH,
                  );
                  if (
                    softFeed !== undefined &&
                    landedHeaderHash !== undefined
                  ) {
                    for (const processed of processedTxs) {
                      softFeed.enqueue(landedHeaderHash, {
                        txId: processed.txId,
                        txCbor: processed.txCbor,
                        spentOutRefs: processed.spent,
                        producedOutputs: processed.produced.map((entry) => ({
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
              `tx-queue validation batch done: queued=${admittedRows.length}, accepted=${phaseB.accepted.length}, rejected=${allRejected.length}, expired_leases_requeued=${expiredLeaseCount}, queue_wait_max_ms=${maxQueueWaitMs.toString()}, rejected_by_code=[${summarizeRejections(allRejected)}]`,
            );
            const batchDurationMs = Date.now() - batchStart;
            yield* validationBatchDurationTimer(
              Effect.succeed(Duration.millis(batchDurationMs)),
            );
            yield* validationBatchDurationSummary(
              Effect.succeed(batchDurationMs),
            );
          });
          return {
            processed: true,
            claimedCount: admittedRows.length,
            batchSize,
          };
        }),
      ({ claimedLeases, phaseBSequence }, exit) => {
        if (phaseBSequence === undefined) return Effect.void;
        if (Exit.isSuccess(exit)) return phaseBSequence.cancel;
        return phaseBSequence.cancel.pipe(
          Effect.zipRight(
            TxAdmissionsDB.releaseForRetry({
              txIds: claimedLeases.map((row) => row.tx_id),
              leaseOwner,
              baseDelayMs: nodeConfig.VALIDATION_RETRY_BACKOFF_BASE_MS,
              maxDelayMs: nodeConfig.VALIDATION_RETRY_BACKOFF_MAX_MS,
            }).pipe(Effect.catchAllCause(Effect.logWarning)),
          ),
          Effect.ensuring(
            ledgerCache.recoverPoisonedEpoch.pipe(
              Effect.catchAllCause(Effect.logError),
            ),
          ),
        );
      },
    );
  }).pipe(runAtFollowerView);
