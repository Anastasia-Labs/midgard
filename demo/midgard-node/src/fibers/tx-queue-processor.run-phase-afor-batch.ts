import { runPhaseAValidation } from "@al-ft/midgard-validation/phase-a";
import {
  type PhaseAResult,
  type PhaseAValidatedTx,
  QueuedTx,
} from "@al-ft/midgard-validation/types";
import { deserializePhaseACandidate } from "@al-ft/midgard-validation/wire";
import { Cause, Chunk, Effect, Ref, Schedule } from "effect";

import { TxAdmissionsDB } from "../database/index.js";
import { isFollowerWriteHeld } from "../services/follower-write-gate.js";
import {
  type PhaseACache,
  phaseACacheRulesKey,
} from "../services/globals.globals.js";
import {
  type NodeConfigDep,
  type ValidationPoolService,
} from "../services/index.js";

/** True when every failure in `cause` is a write the follower write gate
 * held, with no defect: the concurrent drains of one iteration fail (and
 * interrupt each other) together while the driver recomputes. */
export const isFollowerWriteHeldCause = (cause: Cause.Cause<unknown>) => {
  const failures = Chunk.toReadonlyArray(Cause.failures(cause));
  return (
    failures.length > 0 &&
    Chunk.isEmpty(Cause.defects(cause)) &&
    failures.every(isFollowerWriteHeld)
  );
};

export const FOLLOWER_WRITE_HELD_MESSAGE =
  "Transaction queue paused while the follower-change driver recomputes; admission resumes when its gate reopens.";

/**
 * Repeats a scheduled background action while logging and swallowing per-iteration
 * failures so the loop survives transient outages. A follower write gate held
 * for a driver recompute is expected: it is logged once per closure at info,
 * without a stack, and then at debug until an iteration succeeds. Every other
 * failure keeps its full cause at WARN.
 */
export const repeatScheduledWithCauseLogging = <R>(
  action: Effect.Effect<void, unknown, R>,
  schedule: Schedule.Schedule<number>,
): Effect.Effect<void, never, R> =>
  Effect.gen(function* () {
    const gateClosedReported = yield* Ref.make(false);
    yield* Effect.repeat(
      action.pipe(
        Effect.zipRight(Ref.set(gateClosedReported, false)),
        Effect.catchAllCause((cause) =>
          isFollowerWriteHeldCause(cause)
            ? Ref.getAndSet(gateClosedReported, true).pipe(
                Effect.flatMap((reported) =>
                  reported
                    ? Effect.logDebug(FOLLOWER_WRITE_HELD_MESSAGE)
                    : Effect.logInfo(FOLLOWER_WRITE_HELD_MESSAGE),
                ),
              )
            : Effect.logWarning(cause),
        ),
      ),
      schedule,
    );
  });

/**
 * Normalizes one queued payload into either a validated queue entry or an
 * immediate rejection describing malformed binary fields.
 */
export const admissionToQueuedTx = (
  admission: TxAdmissionsDB.ClaimedEntry,
): QueuedTx => ({
  txId: admission.tx_id,
  txCbor: admission.tx_canonical_cbor,
  arrivalSeq: admission.arrival_seq,
  createdAt: admission.first_seen_at,
});

/**
 * Clamps a numeric value into an inclusive range.
 */
const clamp = (value: number, min: number, max: number): number =>
  Math.min(max, Math.max(min, value));

/**
 * Chooses an effective validation batch size based on configured limits and
 * current queue depth.
 */
export const selectValidationBatchSize = (
  configuredBatchSize: number,
  queueDepth: number,
  hardCap: number,
  configuredMinimum: number,
): number => {
  const maxBatchSize = clamp(configuredBatchSize, 1, hardCap);
  const minBatchSize = Math.min(maxBatchSize, configuredMinimum);
  if (queueDepth <= 0) {
    return maxBatchSize;
  }
  if (queueDepth <= minBatchSize) {
    return minBatchSize;
  }
  if (queueDepth <= maxBatchSize) {
    return clamp(Math.ceil(queueDepth / 2), minBatchSize, maxBatchSize);
  }
  return maxBatchSize;
};

export const sampleValidationQueueWaits = (
  waits: readonly number[],
  limit = 64,
): readonly number[] => {
  const sampleLimit = Math.max(1, Math.floor(limit));
  if (waits.length <= sampleLimit) {
    return waits;
  }
  if (sampleLimit === 1) {
    return [Math.max(...waits)];
  }

  const indices = new Set<number>();
  for (let sample = 0; sample < sampleLimit; sample += 1) {
    indices.add(Math.floor((sample * (waits.length - 1)) / (sampleLimit - 1)));
  }
  let maxIndex = 0;
  for (let index = 1; index < waits.length; index += 1) {
    if (waits[index]! > waits[maxIndex]!) maxIndex = index;
  }
  indices.add(maxIndex);
  if (indices.size > sampleLimit) {
    const protectedIndices = new Set([0, waits.length - 1, maxIndex]);
    for (const index of [...indices].sort((left, right) => right - left)) {
      if (!protectedIndices.has(index)) {
        indices.delete(index);
        break;
      }
    }
  }
  return [...indices]
    .sort((left, right) => left - right)
    .map((index) => waits[index]!);
};

const runPhaseAForMisses = (
  queuedTxs: readonly QueuedTx[],
  nodeConfig: NodeConfigDep,
  pool: ValidationPoolService,
): Effect.Effect<PhaseAResult, Error> => {
  const phaseAConfig = {
    expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
    minFeeA: nodeConfig.MIN_FEE_A,
    minFeeB: nodeConfig.MIN_FEE_B,
    concurrency: nodeConfig.VALIDATION_PHASE_A_CONCURRENCY,
    consensusProfile: pool.consensusProfile,
  };
  if (
    pool.poolSize === 0 ||
    queuedTxs.length < nodeConfig.VALIDATION_WORKER_INLINE_THRESHOLD
  ) {
    return runPhaseAValidation(queuedTxs, phaseAConfig);
  }

  const chunks: QueuedTx[][] = [];
  for (
    let offset = 0;
    offset < queuedTxs.length;
    offset += nodeConfig.VALIDATION_WORKER_CHUNK_SIZE
  ) {
    chunks.push(
      queuedTxs.slice(offset, offset + nodeConfig.VALIDATION_WORKER_CHUNK_SIZE),
    );
  }
  return Effect.forEach(chunks, pool.runPhaseAChunk, {
    concurrency: pool.poolSize,
  }).pipe(
    Effect.map((results) => ({
      accepted: results.flatMap((result) => result.accepted),
      rejected: results.flatMap((result) => result.rejected),
    })),
  );
};

export const runPhaseAForBatch = (
  queuedTxs: readonly QueuedTx[],
  nodeConfig: NodeConfigDep,
  pool: ValidationPoolService,
  phaseACache?: PhaseACache,
): Effect.Effect<PhaseAResult, Error> =>
  Effect.suspend(() => {
    if (phaseACache === undefined || phaseACache.size === 0) {
      return runPhaseAForMisses(queuedTxs, nodeConfig, pool);
    }
    const expectedRulesKey = phaseACacheRulesKey({
      expectedNetworkId: nodeConfig.NETWORK === "Mainnet" ? 1n : 0n,
      minFeeA: nodeConfig.MIN_FEE_A,
      minFeeB: nodeConfig.MIN_FEE_B,
      consensusProfile: pool.consensusProfile,
    });
    const hits = new Map<number, PhaseAValidatedTx>();
    const misses: QueuedTx[] = [];
    for (let index = 0; index < queuedTxs.length; index += 1) {
      const queuedTx = queuedTxs[index]!;
      if (queuedTx.sourceKind !== "forced") {
        const txIdHex = queuedTx.txId.toString("hex");
        const cached = phaseACache.get(txIdHex);
        if (
          cached !== undefined &&
          cached.rulesKey === expectedRulesKey &&
          Buffer.compare(
            cached.wireCandidate.submission.txCbor,
            queuedTx.txCbor,
          ) === 0
        ) {
          phaseACache.delete(txIdHex);
          const candidate = deserializePhaseACandidate(cached.wireCandidate);
          hits.set(index, {
            ...candidate,
            submission: {
              ...candidate.submission,
              arrivalSeq: queuedTx.arrivalSeq,
              createdAt: new Date(queuedTx.createdAt.getTime()),
            },
          });
          continue;
        }
      }
      misses.push(queuedTx);
    }
    if (hits.size === 0) {
      return runPhaseAForMisses(queuedTxs, nodeConfig, pool);
    }
    if (misses.length === 0) {
      return Effect.succeed({ accepted: [...hits.values()], rejected: [] });
    }
    return runPhaseAForMisses(misses, nodeConfig, pool).pipe(
      Effect.map((missResult) => {
        const accepted: PhaseAValidatedTx[] = [];
        let nextMissAccepted = 0;
        for (let index = 0; index < queuedTxs.length; index += 1) {
          const hit = hits.get(index);
          if (hit !== undefined) {
            accepted.push(hit);
            continue;
          }
          const candidate = missResult.accepted[nextMissAccepted];
          const queuedTx = queuedTxs[index]!;
          if (
            candidate !== undefined &&
            candidate.ledgerTx.txId.equals(queuedTx.txId) &&
            candidate.submission.arrivalSeq === queuedTx.arrivalSeq
          ) {
            accepted.push(candidate);
            nextMissAccepted += 1;
          }
        }
        while (nextMissAccepted < missResult.accepted.length) {
          accepted.push(missResult.accepted[nextMissAccepted++]!);
        }
        return { accepted, rejected: missResult.rejected };
      }),
    );
  });

/**
 * Runs one queue-processing tick, draining queued payloads and validating an
 * effective batch against the current mempool-ledger pre-state.
 */
export type TxQueueProcessorActionResult = {
  readonly processed: boolean;
  readonly claimedCount: number;
  readonly batchSize: number;
};
