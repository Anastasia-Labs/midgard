import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { encodeTransitionEventKeyCbor } from "@al-ft/midgard-fault-proofs/block-replay";
import { Effect } from "effect";

import { MpfError } from "./errors.js";
import type { TransitionTraceSourceEvent } from "./trace-events.js";
import { assertCanonicalTransitionPhaseOrder } from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";

export const validateTransitionTraceSourceEvents = ({
  sourceEvents,
  withdrawalCount,
  forcedTransactionCount,
  l2TransactionCount,
  depositCount,
  expectedTotalEventCount,
}: {
  readonly sourceEvents: readonly TransitionTraceSourceEvent[];
  readonly withdrawalCount: number;
  readonly forcedTransactionCount: number;
  readonly l2TransactionCount: number;
  readonly depositCount: number;
  readonly expectedTotalEventCount?: number;
}): Effect.Effect<
  {
    readonly totalEventCount: number;
    readonly eventKeyCbors: readonly Buffer[];
  },
  MpfError
> =>
  Effect.gen(function* () {
    const sourceCountBounds = [
      [
        "withdrawal",
        withdrawalCount,
        MIDGARD_CONSENSUS_LIMITS.maxWithdrawalCount,
      ],
      [
        "forced transaction",
        forcedTransactionCount,
        MIDGARD_CONSENSUS_LIMITS.maxForcedTransactionCount,
      ],
      [
        "L2 transaction",
        l2TransactionCount,
        MIDGARD_CONSENSUS_LIMITS.maxL2TransactionCount,
      ],
      ["deposit", depositCount, MIDGARD_CONSENSUS_LIMITS.maxDepositCount],
    ] as const;
    for (const [label, count, maximum] of sourceCountBounds) {
      if (!Number.isSafeInteger(count) || count < 0 || count > maximum) {
        return yield* Effect.fail(
          MpfError.rootBuild(
            "transition trace",
            new Error(
              `${label} count must be a safe integer between 0 and ${maximum.toString()}: ${count.toString()}`,
            ),
          ),
        );
      }
    }
    const totalEventCount =
      withdrawalCount +
      forcedTransactionCount +
      l2TransactionCount +
      depositCount;
    if (
      totalEventCount > MIDGARD_CONSENSUS_LIMITS.maxTotalEventCount ||
      totalEventCount > MIDGARD_CONSENSUS_LIMITS.maxTransitionStepCount
    ) {
      return yield* Effect.fail(
        MpfError.rootBuild(
          "transition trace",
          new Error(
            `Transition source count ${totalEventCount.toString()} exceeds the launch event/step bound`,
          ),
        ),
      );
    }
    const ledgerOperationCount = sourceEvents.reduce(
      (total, sourceEvent) => total + sourceEvent.ledgerOps.length,
      0,
    );
    if (
      ledgerOperationCount > MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount
    ) {
      return yield* Effect.fail(
        MpfError.rootBuild(
          "transition trace",
          new Error(
            `Ledger operation count ${ledgerOperationCount.toString()} exceeds the V1 consensus maximum ${MIDGARD_CONSENSUS_LIMITS.maxLedgerOperationCount.toString()}`,
          ),
        ),
      );
    }
    if (
      expectedTotalEventCount !== undefined &&
      totalEventCount !== expectedTotalEventCount
    ) {
      return yield* Effect.fail(
        MpfError.rootBuild(
          "transition trace",
          new Error(
            `Transition source count mismatch: expected=${expectedTotalEventCount.toString()},actual=${totalEventCount.toString()}`,
          ),
        ),
      );
    }
    if (sourceEvents.length !== totalEventCount) {
      return yield* Effect.fail(
        MpfError.rootBuild(
          "transition trace",
          new Error(
            `Transition source event array length does not match source counts: source_events=${sourceEvents.length.toString()},source_count_sum=${totalEventCount.toString()}`,
          ),
        ),
      );
    }
    const eventKeyCbors = yield* Effect.try({
      try: () => {
        const seen = new Set<string>();
        return sourceEvents.map(({ eventKey }, index) => {
          const key = encodeTransitionEventKeyCbor(eventKey);
          const fingerprint = key.toString("hex");
          if (seen.has(fingerprint))
            throw new Error(
              `Duplicate source event key at source index ${index.toString()}: ${fingerprint}`,
            );
          seen.add(fingerprint);
          return key;
        });
      },
      catch: (cause) => MpfError.rootBuild("transition trace", cause),
    });
    yield* assertCanonicalTransitionPhaseOrder(sourceEvents);
    return { totalEventCount, eventKeyCbors };
  });
