import {
  runPhaseBValidationWithPatch,
  type UTxOLookup,
} from "@al-ft/midgard-validation/phase-b";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";
import { Effect, Metric } from "effect";

import { reservedOutRefs } from "../database/withdrawals.js";
import type { PendingWithdrawalOrders } from "../database/withdrawals.reservations.js";

/**
 * Background validation loop for queued L2 transactions.
 *
 * The processor batches checked txs from the pending pool, judges their
 * Phase A candidates against the ledger (Phase B), applies accepted state
 * patches to the mempool ledger, and records rejections for later inspection.
 */
export const validationPhaseBLatencyGauge = Metric.gauge(
  "validation_phase_b_latency_ms",
  {
    description: "Phase-B validation latency in milliseconds",
  },
);

export const validationBatchSizeGauge = Metric.gauge("validation_batch_size", {
  description: "Number of queued txs fetched for a validation batch",
  bigint: true,
});

export const validationAcceptCounter = Metric.counter(
  "validation_accept_count",
  {
    description: "Total number of txs accepted by phase-1 validation",
    bigint: true,
    incremental: true,
  },
);

export const validationRejectCounter = Metric.counter(
  "validation_reject_count",
  {
    description: "Total number of txs rejected by phase-1 validation",
    bigint: true,
    incremental: true,
  },
);

export const validationQueueDepthGauge = Metric.gauge(
  "validation_queue_depth",
  {
    description: "Current number of queued transactions awaiting validation",
    bigint: true,
  },
);

export const validationBatchDurationTimer = Metric.timer(
  "validation_batch_duration",
  "End-to-end validation batch duration in milliseconds",
);

export const validationPhaseBDurationTimer = Metric.timer(
  "validation_phase_b_duration",
  "Phase-B validation duration in milliseconds",
);

export const ADMISSION_REJECT_CODE_PENDING_WITHDRAWAL_INPUT =
  "E_ADMISSION_PENDING_WITHDRAWAL_INPUT";

/** A tx an admission batch rejected, as `tx_rejections` stores it. */
export type AdmissionRejection = {
  readonly txId: Buffer;
  readonly code: string;
  readonly detail: string | null;
};

/**
 * The outputs the candidates spend that a pending withdrawal names, from the
 * ledger or from this batch. This runs for every batch, so it costs one map
 * lookup per input and nothing while no withdrawal is pending. An outref found
 * in neither place is left to Phase B, which reports the missing input.
 */
const namedSpentOutputs = (
  candidates: readonly PhaseAValidatedTx[],
  pending: { readonly size: number; readonly has: (hex: string) => boolean },
  ledgerState: UTxOLookup,
): ReadonlyMap<string, Buffer> => {
  const outputs = new Map<string, Buffer>();
  if (pending.size === 0) return outputs;
  let produced: ReadonlyMap<string, Buffer> | undefined;
  for (const candidate of candidates)
    for (const outRef of candidate.graph.spentOutRefHexes) {
      if (!pending.has(outRef)) continue;
      let output = ledgerState.get(outRef);
      if (output === undefined) {
        produced ??= new Map(
          candidates.flatMap(({ graph }) =>
            graph.produced.map(
              (entry) => [entry.outref.toString("hex"), entry.output] as const,
            ),
          ),
        );
        output = produced.get(outRef);
      }
      if (output !== undefined) outputs.set(outRef, output);
    }
  return outputs;
};

/** The outrefs the candidates spend that a pending withdrawal will take. */
export const reservedSpentOutRefs = (
  candidates: readonly PhaseAValidatedTx[],
  pending: PendingWithdrawalOrders,
  ledgerState: UTxOLookup,
) =>
  reservedOutRefs(pending, namedSpentOutputs(candidates, pending, ledgerState));

/**
 * Refuses Phase-A survivors that spend an outref a pending withdrawal will
 * take. The commit stage rejects such a spend, and by then its effects
 * would already be in mempool_ledger.
 */
export const refusePendingWithdrawalInputs = (
  candidates: readonly PhaseAValidatedTx[],
  reservedOutRefHexes: ReadonlySet<string>,
): {
  readonly accepted: readonly PhaseAValidatedTx[];
  readonly rejected: readonly AdmissionRejection[];
} => {
  if (reservedOutRefHexes.size === 0)
    return { accepted: candidates, rejected: [] };
  const accepted: PhaseAValidatedTx[] = [];
  const rejected: AdmissionRejection[] = [];
  for (const candidate of candidates) {
    const outRef = candidate.graph.spentOutRefHexes.find((spent) =>
      reservedOutRefHexes.has(spent),
    );
    if (outRef === undefined) accepted.push(candidate);
    else
      rejected.push({
        txId: Buffer.from(candidate.ledgerTx.txId),
        code: ADMISSION_REJECT_CODE_PENDING_WITHDRAWAL_INPUT,
        detail: `Transaction spends L2 outref ${outRef}, which a pending withdrawal will take`,
      });
  }
  return { accepted, rejected };
};

/**
 * Decides one admission batch against the ledger state: Phase-A survivors
 * that spend an outref a pending withdrawal will take are refused, and the rest
 * run Phase B. Returns Phase B's result and every rejection of the batch.
 */
export const decideAdmissionBatch = ({
  candidates,
  reservedOutRefHexes,
  ledgerState,
  phaseBConfig,
}: {
  readonly candidates: readonly PhaseAValidatedTx[];
  readonly reservedOutRefHexes: ReadonlySet<string>;
  readonly ledgerState: Parameters<typeof runPhaseBValidationWithPatch>[1];
  readonly phaseBConfig: Parameters<typeof runPhaseBValidationWithPatch>[2];
}) =>
  Effect.gen(function* () {
    const admissible = refusePendingWithdrawalInputs(
      candidates,
      reservedOutRefHexes,
    );
    const phaseB = yield* runPhaseBValidationWithPatch(
      admissible.accepted,
      ledgerState,
      phaseBConfig,
    );
    const allRejected: readonly AdmissionRejection[] = [
      ...admissible.rejected,
      ...phaseB.rejected,
    ];
    return { phaseB, allRejected };
  });

/**
 * Summarizes a rejection batch into a compact per-code counter string for
 * logs.
 */
export const summarizeRejections = (
  rejected: readonly AdmissionRejection[],
): string => {
  if (rejected.length === 0) {
    return "none";
  }

  const perCode = rejected.reduce((acc, r) => {
    const count = acc.get(r.code) ?? 0;
    acc.set(r.code, count + 1);
    return acc;
  }, new Map<string, number>());

  return Array.from(perCode.entries())
    .map(([code, count]) => `${code}:${count}`)
    .join(", ");
};
