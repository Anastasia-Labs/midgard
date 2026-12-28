import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { EMPTY_MERKLE_TREE_ROOT } from "@al-ft/midgard-sdk/core";
import {
  adaptiveScriptConcurrency,
  resolveReplayConcurrency,
} from "@al-ft/midgard-validation/phase-b";
import type { ValidationMachineReplayInput } from "@al-ft/midgard-validation/validation-machine";
import { Effect } from "effect";

import { ledgerBeforeStep } from "../event-ledger.ledger.js";
import { EventLedgerReplayRefusal } from "../event-ledger.steps.js";
import { replayFees } from "../evidence/canonical-block-evidence.js";
import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import {
  interruptedExecution,
  transactionVerified,
} from "../transaction-diagnosis.js";
import {
  commitPlutusFailureTrace,
  type CommittedL2Event,
  eventRunsPlutus,
  type PlutusExecutionReplay,
  plutusReplayInput,
  replayPlutusVerdict,
} from "../validation-trace-dispute/replay.js";
import {
  createValidationTraceReplayHolds,
  ValidationTraceReplayHeldError,
  type ValidationTraceReplayHold,
  type ValidationTraceReplayHolds,
} from "../validation-trace-dispute/replay-hold.js";
import { type CanonicalViolationDetection } from "./classification.js";
import {
  completeCanonicalReplayPredecessorStoreLedger,
  EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID,
  PREDECESSOR_CONTEXT_UNAVAILABLE_VIOLATION_ID,
} from "./complete-replay.admit-complete-canonical-replay-predecessor.js";
import type { CompleteCanonicalReplayContext } from "./complete-replay.replay-context-identity.js";
import {
  detectionEventOrder,
  sourceEventSubject,
} from "./detection-subject.js";

export const VALIDATION_TRACE_VIOLATION_ID = "validation-trace" as const;
/** The verdict replay saw a failed script run that the trace replay did not
 * reproduce; no claim is built on it. Unregistered, so it classifies as a gap. */
export const VALIDATION_TRACE_REPLAY_DISAGREEMENT_VIOLATION_ID =
  "validation-trace-replay-disagreement" as const;

/** The block's Plutus-running L2 transactions with their positions among its
 * L2 transactions, ordered by their committed steps; an event without a step
 * opening sorts first. */
const plutusEventsInStepOrder = (evidence: CanonicalBlockEvidence) => {
  const steps = evidence.reconstruction.eventToStepByFingerprint;
  const stepOf = (event: CommittedL2Event): bigint =>
    steps.get(event.fingerprint)?.value.step_index ?? -1n;
  const events: { event: CommittedL2Event; position: number }[] = [];
  let position = -1;
  for (const event of evidence.reconstruction.sourceEvents) {
    if (event.phase !== "L2Transaction") continue;
    position += 1;
    if (transactionVerified(evidence.reconstruction, event.entry.txId))
      continue;
    if (eventRunsPlutus(event)) events.push({ event, position });
  }
  return events.sort((left, right) => {
    const [a, b] = [stepOf(left.event), stepOf(right.event)];
    return a < b ? -1 : a > b ? 1 : left.position - right.position;
  });
};

type RunnableEvent = {
  readonly kind: "runnable";
  readonly event: CommittedL2Event;
  readonly position: number;
  readonly holdKey: string;
  readonly ledger: Ledger;
};

type PreparedEvent =
  | {
      readonly kind: "waiting";
      readonly event: CommittedL2Event;
      readonly waiting: ValidationTraceReplayHold;
    }
  | {
      readonly kind: "finding";
      readonly event: CommittedL2Event;
      readonly position: number;
      readonly holdKey: string;
      readonly decided: boolean;
      readonly violationId: string;
      readonly detail: string;
    }
  | {
      readonly kind: "hold";
      readonly event: CommittedL2Event;
      readonly position: number;
      readonly holdKey: string;
      readonly cause: unknown;
    }
  | RunnableEvent;

type VerdictOutcome =
  | { readonly ok: true; readonly failed: false }
  | {
      readonly ok: true;
      readonly failed: true;
      readonly input: ValidationMachineReplayInput;
    }
  | { readonly ok: false; readonly cause: unknown };

/**
 * Accepted normal transactions with redeemers (rule R-DESC) whose honest
 * re-execution from DA replay ends Terminal Rejected with
 * `PlutusExecutionFailed`. Each detection names the event and the honest
 * trace's step count. Forced transactions are excluded, as R-DESC excludes
 * them on chain.
 *
 * A re-execution that throws holds only its own event (`holds`): the other
 * events still replay, and a finding strictly before every held event decides
 * the block. The replay is one pass of `holds`, so it re-executes a bounded
 * number of held events.
 * With no such finding while an event is held, the replay throws
 * `ValidationTraceReplayHeldError`, carrying its findings, rather than
 * deciding.
 */
export const detectPlutusExecutionFailures = async ({
  evidence,
  context,
  l1SlotConfig,
  holds = createValidationTraceReplayHolds(),
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly context: CompleteCanonicalReplayContext | undefined;
  readonly l1SlotConfig: L1SlotConfig;
  readonly holds?: ValidationTraceReplayHolds;
}): Promise<readonly CanonicalViolationDetection[]> => {
  const predecessor = completeCanonicalReplayPredecessorStoreLedger({
    evidence,
    context,
  });
  const detections: CanonicalViolationDetection[] = [];
  const held: ValidationTraceReplayHold[] = [];
  let heldFromOrder = Number.POSITIVE_INFINITY;
  const heldAt = (event: CommittedL2Event): void => {
    heldFromOrder = Math.min(
      heldFromOrder,
      detectionEventOrder(evidence.reconstruction, {
        ...sourceEventSubject(event),
        detectionId: event.fingerprint,
      }),
    );
  };

  // Phase 1: walk events in exact step order so the shared pre-state ledger
  // walk and `holds.pass()` retry grant observe identical step order.
  const pass = holds.pass();
  const prepared: PreparedEvent[] = [];
  for (const { event, position } of plutusEventsInStepOrder(evidence)) {
    const holdKey = `${evidence.headerHash}\u0000${event.fingerprint}`;
    const waiting = pass.waiting(holdKey, {
      headerHash: evidence.headerHash,
      position,
      txId: event.entry.txId,
    });
    if (waiting !== undefined) {
      prepared.push({ kind: "waiting", event, waiting });
      continue;
    }
    if (
      predecessor === undefined &&
      evidence.header.prevUtxosRoot !== EMPTY_MERKLE_TREE_ROOT
    ) {
      prepared.push({
        kind: "finding",
        event,
        position,
        holdKey,
        decided: false,
        violationId: PREDECESSOR_CONTEXT_UNAVAILABLE_VIOLATION_ID,
        detail:
          "script re-execution requires the authenticated predecessor ledger",
      });
      continue;
    }
    const opening = evidence.reconstruction.eventToStepByFingerprint.get(
      event.fingerprint,
    );
    if (opening === undefined || opening.value.phase !== event.phase) {
      prepared.push({
        kind: "finding",
        event,
        position,
        holdKey,
        decided: false,
        violationId: EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID,
        detail:
          "script re-execution requires the exact committed event-to-step opening",
      });
      continue;
    }
    try {
      const ledger = await ledgerBeforeStep({
        block: evidence,
        eventKey: event.eventKey,
        stepIndex: opening.value.step_index,
        predecessor,
      });
      prepared.push({ kind: "runnable", event, position, holdKey, ledger });
    } catch (cause) {
      if (cause instanceof EventLedgerReplayRefusal) {
        prepared.push({
          kind: "finding",
          event,
          position,
          holdKey,
          decided: true,
          violationId: EVENT_PRE_STATE_UNAVAILABLE_VIOLATION_ID,
          detail: `script re-execution event-pre-state hold: ${cause.reason}`,
        });
      } else {
        prepared.push({ kind: "hold", event, position, holdKey, cause });
      }
    }
  }

  // Phase 2: run read-only Plutus verdict replays concurrently across the
  // block on the native UPLC pool; passing verdicts drop their replay input
  // immediately so honest blocks retain O(1) memory, while failing verdicts
  // defer single-threaded proof-mode trace commitment to Phase 3.
  const runnable = prepared.filter(
    (entry): entry is RunnableEvent => entry.kind === "runnable",
  );
  const verdictByEvent = new Map<RunnableEvent, VerdictOutcome>();
  if (runnable.length > 0) {
    const replayConcurrency = resolveReplayConcurrency();
    const intraTxConcurrency = adaptiveScriptConcurrency(
      replayConcurrency,
      runnable.length,
    );
    const outcomes = await Effect.runPromise(
      Effect.forEach(
        runnable,
        (entry) =>
          Effect.promise(
            async (): Promise<readonly [RunnableEvent, VerdictOutcome]> => {
              try {
                const input = await plutusReplayInput({
                  header: evidence.header,
                  protocolFees: replayFees(evidence),
                  event: entry.event,
                  ledger: entry.ledger,
                  l1SlotConfig,
                  verdict: { verdict: "rejected" },
                });
                const verdict = await replayPlutusVerdict(input, {
                  unavailable: interruptedExecution(
                    evidence.reconstruction,
                    entry.holdKey,
                  ),
                  bucketConcurrency: intraTxConcurrency,
                });
                const failed =
                  verdict.verdict === "rejected" &&
                  verdict.rejection?.subject?.arm === "PlutusExecutionFailed";
                return [
                  entry,
                  failed
                    ? { ok: true, failed: true, input }
                    : { ok: true, failed: false },
                ];
              } catch (cause) {
                return [entry, { ok: false, cause }];
              }
            },
          ),
        { concurrency: replayConcurrency },
      ),
    );
    for (const [entry, outcome] of outcomes) {
      verdictByEvent.set(entry, outcome);
    }
  }

  // Phase 3: fold outcomes in exact step order so `holds` insertion order,
  // `heldFromOrder`, and `detections` order stay identical to sequential replay.
  for (const entry of prepared) {
    if (entry.kind === "waiting") {
      held.push(entry.waiting);
      heldAt(entry.event);
      continue;
    }
    const { event, position, holdKey } = entry;
    const hold = (cause: unknown): void => {
      heldAt(event);
      held.push(
        holds.failed(holdKey, {
          headerHash: evidence.headerHash,
          position,
          txId: event.entry.txId,
          detail: cause instanceof Error ? cause.message : String(cause),
        }),
      );
    };
    const found = (violationId: string, detail: string): void => {
      detections.push({
        ...sourceEventSubject(event),
        detectionId: `${violationId}:${position.toString()}:${event.entry.txId}`,
        headerHash: evidence.headerHash,
        violationId,
        position: BigInt(position),
        diagnostic: detail,
      });
    };
    if (entry.kind === "finding") {
      if (entry.decided) holds.decided(holdKey);
      found(entry.violationId, entry.detail);
      continue;
    }
    if (entry.kind === "hold") {
      hold(entry.cause);
      continue;
    }
    const outcome = verdictByEvent.get(entry);
    if (outcome === undefined || !outcome.ok) {
      hold(outcome?.cause ?? new Error("missing verdict replay outcome"));
      continue;
    }
    let replay: PlutusExecutionReplay;
    if (!outcome.failed) {
      replay = { kind: "no_failure" };
    } else {
      try {
        replay = await commitPlutusFailureTrace(outcome.input);
      } catch (cause) {
        hold(cause);
        continue;
      }
    }
    holds.decided(holdKey);
    if (replay.kind === "fails")
      found(
        VALIDATION_TRACE_VIOLATION_ID,
        `accepted transaction ${event.entry.txId} fails Plutus execution; its honest trace has ${replay.stepCount.toString()} steps`,
      );
    else if (replay.kind === "trace_disagrees")
      found(
        VALIDATION_TRACE_REPLAY_DISAGREEMENT_VIOLATION_ID,
        `accepted transaction ${event.entry.txId}: ${replay.detail}`,
      );
  }
  // A held event can only add findings at or after its own order, so the
  // pass decides only on a finding strictly before every held event.
  if (
    held.length > 0 &&
    !detections.some(
      (detection) =>
        detectionEventOrder(evidence.reconstruction, detection) < heldFromOrder,
    )
  )
    throw new ValidationTraceReplayHeldError(
      evidence.headerHash,
      held,
      heldFromOrder,
      detections,
    );
  return detections;
};
