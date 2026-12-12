/**
 * The operator status report behind `operator-status` and
 * `GET /operator/status`. Directory membership comes from the SDK's pure
 * status query; the inactivity block comes from the same takeover planner the
 * watchdog uses, over the same evidence (the earliest undelivered user
 * event), so what the report predicts is what the watchdog will do.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { OperatorWatchdogRecord } from "../../fibers/operator-watchdog-policy.js";
import { resolveL1NowMsOrRefuse } from "../register-active-operator/clock.js";
import { resolveOperatorDirectorySnapshotProgram } from "./exit.resolve-operator-script-refs-program.js";

export type OperatorStatusReport = {
  readonly operatorKeyHash: string;
  readonly state: SDKOperators.OperatorState;
  readonly duplicate: boolean;
  readonly memberships: readonly SDKOperators.OperatorDirectoryOccupancyKind[];
  readonly bondLovelace: string | null;
  readonly inactivityStrikes: number | null;
  readonly maxInactivityStrikes: number;
  readonly bondUnlockTime: string | null;
  readonly bondRecoverable: boolean;
  /** Earliest validity lower bound a bond-recovery transaction may carry. */
  readonly bondRecoverableFrom: string | null;
  readonly registeredActivationTime: string | null;
  readonly activationTimeReached: boolean;
  readonly scheduler: {
    readonly currentOperator: string | null;
    readonly shiftStartTime: string | null;
    readonly holdsShift: boolean;
    readonly shiftAgeMs: number | null;
  };
  /** `null` when the scheduler names nobody. */
  readonly inactivity: {
    /**
     * The undelivered user event a strike would cite; `null` when there is
     * none, and then nobody can be struck.
     */
    readonly neglectedEvent: {
      readonly kind: SDKOperators.NeglectedUserEventKind;
      readonly inclusionTime: string;
    } | null;
    readonly thresholdTime: string | null;
    readonly thresholdSource: string | null;
    /** How long the shift has been strikable; `0` before the threshold. */
    readonly missedAgeMs: number;
    /** Earliest validity lower bound the successor's strike may carry. */
    readonly nextTakeoverTime: string | null;
    /** When every other active node's watchdog, at the local patience, acts. */
    readonly nextPatienceTakeoverTime: string | null;
    readonly strikesExhausted: boolean;
    /** Why no strike can be built right now, when that is the case. */
    readonly blocked: string | null;
  } | null;
  /** The local node's watchdog; never describes another node. */
  readonly watchdog: {
    readonly enabled: boolean;
    readonly patienceMs: number;
    readonly lastTakeoverTxHash: string | null;
    readonly lastTakeoverAt: string | null;
    readonly lastTakeoverKind: "strike" | "force_retire" | null;
    readonly lastSkipReason: string | null;
    readonly lastSkipAt: string | null;
  };
  readonly asOf: string;
};

export type OperatorStatusInput = {
  readonly operatorKeyHash: string;
  readonly watchdog: {
    readonly enabled: boolean;
    readonly patienceMs: number;
    /** This node's watchdog record (`Globals.OPERATOR_WATCHDOG`). */
    readonly record: OperatorWatchdogRecord;
  };
  readonly nowMs?: bigint;
  readonly snapshot?: SDKOperators.OperatorDirectorySnapshot;
  /** Pre-resolved state-queue tail (avoids any L1 state-queue lookup). */
  readonly stateQueueTail?: SDKOperators.StateQueueTail;
  /** The cited event, read from the provider when omitted. */
  readonly neglectedEvent?: SDKOperators.NeglectedUserEventClaim | null;
};

const isoOf = (ms: number | null): string | null =>
  ms === null ? null : new Date(ms).toISOString();

const inactivityBlock = (
  plan: SDKOperators.InactivityTakeoverPlan,
  neglectedEvent: SDKOperators.NeglectedUserEventClaim | null,
  nowMs: bigint,
  status: SDKOperators.OperatorStatus,
  patienceMs: number,
): OperatorStatusReport["inactivity"] => {
  if (plan.kind === "no-shift") {
    return null;
  }
  const cited =
    neglectedEvent === null
      ? null
      : {
          kind: neglectedEvent.kind,
          inclusionTime: neglectedEvent.inclusionTimeMs.toString(),
        };
  if (plan.kind === "no-neglected-event") {
    return {
      neglectedEvent: null,
      thresholdTime: null,
      thresholdSource: null,
      missedAgeMs: 0,
      nextTakeoverTime: null,
      nextPatienceTakeoverTime: null,
      strikesExhausted: false,
      blocked: null,
    };
  }
  if (plan.kind === "blocked") {
    return {
      neglectedEvent: cited,
      thresholdTime: null,
      thresholdSource: null,
      missedAgeMs: 0,
      nextTakeoverTime: null,
      nextPatienceTakeoverTime: null,
      strikesExhausted: status.forcedRetirementEligible,
      blocked: `${plan.reason}: ${plan.detail}`,
    };
  }
  if (plan.kind === "strikes-exhausted") {
    // Forced retirement has no threshold and no designated successor: every
    // node waits the patience window from the shift's start, as the watchdog.
    return {
      neglectedEvent: cited,
      thresholdTime: null,
      thresholdSource: null,
      missedAgeMs: 0,
      nextTakeoverTime: null,
      nextPatienceTakeoverTime: (
        plan.shiftStartMs +
        1n +
        BigInt(patienceMs)
      ).toString(),
      strikesExhausted: true,
      blocked: null,
    };
  }
  const thresholdMs = plan.thresholdMs;
  const missed = nowMs > thresholdMs ? Number(nowMs - thresholdMs) : 0;
  return {
    neglectedEvent: cited,
    thresholdTime: thresholdMs.toString(),
    thresholdSource: plan.thresholdSource,
    missedAgeMs: missed,
    nextTakeoverTime: (thresholdMs + 1n).toString(),
    nextPatienceTakeoverTime: (
      thresholdMs +
      1n +
      BigInt(patienceMs)
    ).toString(),
    strikesExhausted: false,
    blocked: null,
  };
};

/** Builds the report from a directory snapshot. */
export const deriveOperatorStatusReport = (
  snapshot: SDKOperators.OperatorDirectorySnapshot,
  input: Omit<OperatorStatusInput, "snapshot" | "nowMs" | "neglectedEvent"> & {
    readonly nowMs: bigint;
    readonly neglectedEvent: SDKOperators.NeglectedUserEventClaim | null;
  },
): OperatorStatusReport => {
  const { operatorKeyHash, nowMs, neglectedEvent } = input;
  const status = SDKOperators.deriveOperatorStatus(
    snapshot,
    operatorKeyHash,
    nowMs,
    {
      maxInactivityStrikes: SDK.MAX_INACTIVITY_STRIKES,
    },
  );
  const plan = SDKOperators.planInactivityTakeover({
    snapshot,
    nowMs,
    neglectedEvent,
    params: {
      ...SDKOperators.DEFAULT_INACTIVITY_TIMING_PARAMETERS,
      maxInactivityStrikes: SDK.MAX_INACTIVITY_STRIKES,
    },
  });
  const scheduled = SDKOperators.schedulerCurrentOperator(snapshot.scheduler);
  const { record } = input.watchdog;
  return {
    operatorKeyHash,
    state: status.state,
    duplicate: status.duplicate,
    memberships: status.occupancies,
    bondLovelace: status.bondLovelace?.toString() ?? null,
    inactivityStrikes:
      status.inactivityStrikes === null
        ? null
        : Number(status.inactivityStrikes),
    maxInactivityStrikes: Number(SDK.MAX_INACTIVITY_STRIKES),
    bondUnlockTime: status.bondUnlockTime?.toString() ?? null,
    bondRecoverable: status.bondRecoveryAllowedNow,
    bondRecoverableFrom: status.bondRecoveryAllowedFrom?.toString() ?? null,
    registeredActivationTime:
      status.registeredActivationTime?.toString() ?? null,
    activationTimeReached: status.activationTimeReached,
    scheduler: {
      currentOperator: scheduled?.operator ?? null,
      shiftStartTime: scheduled?.startTime.toString() ?? null,
      holdsShift: status.holdsShift,
      shiftAgeMs: status.shiftAgeMs === null ? null : Number(status.shiftAgeMs),
    },
    inactivity: inactivityBlock(
      plan,
      neglectedEvent,
      nowMs,
      status,
      input.watchdog.patienceMs,
    ),
    watchdog: {
      enabled: input.watchdog.enabled,
      patienceMs: input.watchdog.patienceMs,
      lastTakeoverTxHash: record.lastTakeoverTxHash,
      lastTakeoverAt: isoOf(record.lastTakeoverAt),
      lastTakeoverKind: record.lastTakeoverKind,
      lastSkipReason: record.lastSkipReason,
      lastSkipAt: isoOf(record.lastSkipAt),
    },
    asOf: new Date(Number(nowMs)).toISOString(),
  };
};

export const operatorStatusProgram = (
  lucid: LucidEvolution,
  contracts: SDKOperators.OperatorDirectoryValidators &
    Pick<SDK.MidgardValidators, "eventHistory" | "txOrder">,
  input: OperatorStatusInput,
): Effect.Effect<
  OperatorStatusReport,
  | SDKOperators.OperatorDirectorySnapshotError
  | SDKStateQueue.StateQueueError
  | SDK.LucidError
> =>
  Effect.gen(function* () {
    const snapshot =
      input.snapshot ??
      (yield* resolveOperatorDirectorySnapshotProgram(
        lucid,
        contracts,
        input.stateQueueTail,
      ));
    const nowMs =
      input.nowMs ?? (yield* resolveL1NowMsOrRefuse(lucid, "status"));
    const neglectedEvent =
      input.neglectedEvent !== undefined
        ? input.neglectedEvent
        : SDKOperators.schedulerCurrentOperator(snapshot.scheduler) === null
          ? null
          : yield* SDKOperators.fetchNeglectedUserEventProgram(
              lucid,
              contracts,
              snapshot.stateQueueTail.endTime,
            );
    return deriveOperatorStatusReport(snapshot, {
      ...input,
      nowMs,
      neglectedEvent,
    });
  });
