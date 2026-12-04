/**
 * Pure decision logic for the operator watchdog. The fiber feeds it a takeover
 * plan derived from the on-chain snapshot plus local facts (our key, the
 * clock, configuration) and it answers what to do this tick. Keeping it pure
 * lets the two tiers and the patience window be tested with a fake clock.
 */
import type { StateQueueStrikeFacts } from "../l1-operator-set/strike-facts.js";

/**
 * The part of a takeover plan the policy needs. The SDK planner produces a
 * richer object; the fiber projects it onto this shape.
 */
export type WatchdogTakeoverPlan =
  | { readonly kind: "no-shift" }
  /** The shift has no undelivered user event, so nobody can be struck. */
  | { readonly kind: "no-neglected-event"; readonly currentOperator: string }
  | {
      readonly kind: "not-yet";
      readonly currentOperator: string;
      readonly thresholdMs: number;
    }
  | {
      readonly kind: "ready";
      readonly currentOperator: string;
      readonly newOperatorKey: string;
      readonly thresholdMs: number;
    }
  /**
   * The operator is at the strike cap. Forced retirement checks nothing else,
   * so the patience window runs from the shift's start, event or not.
   */
  | {
      readonly kind: "strikes-exhausted";
      readonly currentOperator: string;
      readonly shiftStartMs: number;
    };

export type WatchdogTier = "successor" | "any_active";

export type WatchdogDecision =
  | { readonly action: "idle"; readonly reason: string }
  | {
      readonly action: "wait";
      readonly reason: string;
      /** Earliest wall-clock ms at which this node would act. */
      readonly untilMs: number;
    }
  | {
      readonly action: "strike";
      readonly tier: WatchdogTier;
      readonly skippedOperator: string;
      readonly newOperatorKey: string;
    }
  | {
      readonly action: "force_retire";
      readonly tier: WatchdogTier;
      readonly skippedOperator: string;
    };

export type WatchdogPolicyInput = {
  readonly enabled: boolean;
  readonly nowMs: number;
  readonly patienceMs: number;
  /** This node's operator key hash. */
  readonly ownOperatorKey: string;
  /** Whether this node's operator is currently in the active set. */
  readonly ownOperatorIsActive: boolean;
  readonly plan: WatchdogTakeoverPlan;
  /** The landed state queue's strike facts. */
  readonly stateQueue: StateQueueStrikeFacts;
  /**
   * How long after the tail's commit the shift holder counts as making
   * progress: the new-shift inactivity grace period, the slice cadence an
   * honest operator catching up keeps.
   */
  readonly progressWindowMs: number;
  /**
   * The least span from planning a commit to its TTL: within this of the
   * append fence closing, a commit can no longer be planned to land before
   * it, so the queue already counts as unappendable.
   */
  readonly commitTtlMs: number;
};

/**
 * Chooses the tier this node acts in for a ready plan. The successor acts at
 * the threshold; every other active node waits the patience window.
 */
const resolveTier = (
  input: WatchdogPolicyInput,
  thresholdMs: number,
  successorKey: string | null,
): { readonly tier: WatchdogTier; readonly actAtMs: number } => {
  if (successorKey !== null && successorKey === input.ownOperatorKey) {
    return { tier: "successor", actAtMs: thresholdMs + 1 };
  }
  return { tier: "any_active", actAtMs: thresholdMs + 1 + input.patienceMs };
};

/**
 * Never strike progress. Nobody is struck while no append can land: a
 * new shift holder could not commit either. That starts one commit TTL
 * before the append fence closes, since a commit planned later cannot land
 * in time. The shift holder is not struck
 * while the tail it extends is recent: a holder committing a slice every
 * progress window is catching up, however old the events it has yet to
 * cover. The strike validator checks neither; a takeover held here is
 * planned again when the hold ends.
 */
const progressHold = (
  input: WatchdogPolicyInput,
): WatchdogDecision | undefined => {
  const { appendFenceClosesAtMs, tailBlockTimeMs } = input.stateQueue;
  if (
    appendFenceClosesAtMs !== null &&
    BigInt(input.nowMs) >= appendFenceClosesAtMs - BigInt(input.commitTtlMs)
  )
    return { action: "idle", reason: "state_queue_unappendable" };
  if (tailBlockTimeMs === null) return undefined;
  const untilMs = Number(tailBlockTimeMs) + input.progressWindowMs + 1;
  return input.nowMs < untilMs
    ? { action: "wait", reason: "shift_holder_making_progress", untilMs }
    : undefined;
};

export const decideOperatorWatchdogAction = (
  input: WatchdogPolicyInput,
): WatchdogDecision => {
  if (!input.enabled) {
    return { action: "idle", reason: "watchdog_disabled" };
  }
  if (!input.ownOperatorIsActive) {
    return { action: "idle", reason: "own_operator_not_active" };
  }
  const { plan } = input;
  switch (plan.kind) {
    case "no-shift":
      return { action: "idle", reason: "scheduler_has_no_active_operator" };
    case "no-neglected-event":
      return { action: "idle", reason: "no_neglected_user_event" };
    case "not-yet":
      if (plan.currentOperator === input.ownOperatorKey) {
        return { action: "idle", reason: "own_shift" };
      }
      return {
        action: "wait",
        reason: "before_inactivity_threshold",
        untilMs: plan.thresholdMs + 1,
      };
    case "ready": {
      if (plan.currentOperator === input.ownOperatorKey) {
        return { action: "idle", reason: "own_shift" };
      }
      const { tier, actAtMs } = resolveTier(
        input,
        plan.thresholdMs,
        plan.newOperatorKey,
      );
      if (input.nowMs < actAtMs) {
        return {
          action: "wait",
          reason:
            tier === "successor"
              ? "before_inactivity_threshold"
              : "within_patience_window",
          untilMs: actAtMs,
        };
      }
      const held = progressHold(input);
      if (held !== undefined) return held;
      return {
        action: "strike",
        tier,
        skippedOperator: plan.currentOperator,
        newOperatorKey: plan.newOperatorKey,
      };
    }
    case "strikes-exhausted": {
      if (plan.currentOperator === input.ownOperatorKey) {
        return { action: "idle", reason: "own_shift" };
      }
      // Nobody is the designated successor of a forced retirement, so every
      // active node acts on the any-active tier. A retirement is idempotent
      // on-chain (the second submitter simply fails on a spent input).
      const { tier, actAtMs } = resolveTier(input, plan.shiftStartMs, null);
      if (input.nowMs < actAtMs) {
        return {
          action: "wait",
          reason: "within_patience_window",
          untilMs: actAtMs,
        };
      }
      const held = progressHold(input);
      if (held !== undefined) return held;
      return {
        action: "force_retire",
        tier,
        skippedOperator: plan.currentOperator,
      };
    }
  }
};

/**
 * The last takeover this node submitted and the last tick it skipped,
 * reported by the status surface.
 */
export type OperatorWatchdogRecord = {
  readonly lastTakeoverTxHash: string | null;
  readonly lastTakeoverAt: number | null;
  readonly lastTakeoverKind: "strike" | "force_retire" | null;
  readonly lastSkipReason: string | null;
  readonly lastSkipAt: number | null;
};

/**
 * The watchdog's state on one node (`Globals.OPERATOR_WATCHDOG`): its record,
 * the scheduler UTxO its last takeover spent (the operator set shows it live
 * until the follower sees the takeover land; planning against it would
 * rebuild and resubmit the same takeover on a spent input), and the
 * citations strikes failed on against the current scheduler UTxO.
 */
export type OperatorWatchdogState = {
  readonly record: OperatorWatchdogRecord;
  readonly lastSpentSchedulerRef: string | null;
  readonly citationFailures: CitationFailures;
};

export const initialOperatorWatchdogRecord: OperatorWatchdogRecord = {
  lastTakeoverTxHash: null,
  lastTakeoverAt: null,
  lastTakeoverKind: null,
  lastSkipReason: null,
  lastSkipAt: null,
};

/**
 * How many failed strikes may cite one event before the watchdog passes over
 * it, when the failure is not a script refusal (which passes over it at
 * once). Bounds the retries a plausibly transient failure gets.
 */
export const MAX_STRIKE_ATTEMPTS_PER_CITATION = 3;

/** How many passed-over citations one scheduler state remembers. */
export const MAX_EXCLUDED_CITATIONS = 32;

/**
 * The citations strikes failed on, against one scheduler UTxO. A strike that
 * lands, or any other change of shift, spends that UTxO, and the record starts
 * over: a citation refused in one state may be good in the next.
 */
export type CitationFailures = Readonly<{
  schedulerRef: string | null;
  attempts: ReadonlyMap<string, number>;
  /** Passed over, oldest first. */
  excluded: ReadonlySet<string>;
  /** The passed-over citations a script refused; the rest ran out of
   * attempts and may be cited again when nothing else is citable. */
  refused: ReadonlySet<string>;
}>;

export const emptyCitationFailures: CitationFailures = {
  schedulerRef: null,
  attempts: new Map(),
  excluded: new Set(),
  refused: new Set(),
};

export const initialOperatorWatchdogState: OperatorWatchdogState = {
  record: initialOperatorWatchdogRecord,
  lastSpentSchedulerRef: null,
  citationFailures: emptyCitationFailures,
};

/** The record for `schedulerRef`, emptied when the scheduler moved on. */
export const citationFailuresAt = (
  failures: CitationFailures,
  schedulerRef: string,
): CitationFailures =>
  failures.schedulerRef === schedulerRef
    ? failures
    : { ...emptyCitationFailures, schedulerRef };

export type CitationFailureReason =
  | "neglected_event_refused"
  | "neglected_event_attempts_exhausted"
  | "submission_failed";

/**
 * Records one failed strike citing `citationId`. A script refusal passes over
 * the citation at once; any other failure does after
 * `MAX_STRIKE_ATTEMPTS_PER_CITATION` attempts. The next plan then cites the
 * next citable event, so one bad candidate never wedges the watchdog. At most
 * `MAX_EXCLUDED_CITATIONS` are remembered; the oldest gives way. A citation
 * passed over for its attempts alone is remembered apart from a refused one,
 * so it can be cited again when no other event is citable.
 */
export const recordCitationFailure = (
  failures: CitationFailures,
  input: Readonly<{
    schedulerRef: string;
    citationId: string;
    refused: boolean;
  }>,
): Readonly<{ failures: CitationFailures; reason: CitationFailureReason }> => {
  const current = citationFailuresAt(failures, input.schedulerRef);
  const attempts = (current.attempts.get(input.citationId) ?? 0) + 1;
  const passOver =
    input.refused || attempts >= MAX_STRIKE_ATTEMPTS_PER_CITATION;
  const nextAttempts = new Map(current.attempts);
  if (passOver) nextAttempts.delete(input.citationId);
  else nextAttempts.set(input.citationId, attempts);
  const excluded = new Set(current.excluded);
  const refused = new Set(current.refused);
  if (passOver) {
    excluded.delete(input.citationId);
    excluded.add(input.citationId);
    if (input.refused) refused.add(input.citationId);
    while (excluded.size > MAX_EXCLUDED_CITATIONS) {
      const oldest = excluded.values().next().value!;
      excluded.delete(oldest);
      refused.delete(oldest);
    }
  }
  return {
    failures: { ...current, attempts: nextAttempts, excluded, refused },
    reason: !passOver
      ? "submission_failed"
      : input.refused
        ? "neglected_event_refused"
        : "neglected_event_attempts_exhausted",
  };
};

const SCRIPT_REFUSAL = /failed script execution/iu;

/**
 * Whether a failed build or submission is the validators refusing the
 * transaction: Lucid's local evaluation reports a script that failed. It is
 * deterministic for the same transaction, so retrying the same citation
 * cannot clear it. Follows `cause` a few levels down.
 */
export const isScriptRefusal = (error: unknown): boolean => {
  let current: unknown = error;
  for (let depth = 0; depth < 6 && current != null; depth += 1) {
    if (typeof current === "string") return SCRIPT_REFUSAL.test(current);
    if (typeof current !== "object") return false;
    const { message, stack, cause } = current as {
      readonly message?: unknown;
      readonly stack?: unknown;
      readonly cause?: unknown;
    };
    for (const text of [message, stack])
      if (typeof text === "string" && SCRIPT_REFUSAL.test(text)) return true;
    current = cause;
  }
  return false;
};
