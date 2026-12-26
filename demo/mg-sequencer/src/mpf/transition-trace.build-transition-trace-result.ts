import { MIDGARD_TRANSITION_STEP_SCHEMA_VERSION } from "@al-ft/midgard-core/consensus-profile";
import {
  encodeEventToStepValueCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import { MpfError } from "./errors.js";
import { MidgardMpf } from "./store.js";
import {
  type RetainedEventToStepMember,
  type RetainedTransitionTraceMember,
  type TransitionTraceSourceEvent,
} from "./trace-events.js";
import {
  applyTraceLedgerOpsToMpf,
  countedRootFromEncodedEntries,
  type TransitionTraceBuildResult,
} from "./transition-trace.apply-trace-ledger-ops-to-mpf.js";
import { validateTransitionTraceSourceEvents } from "./transition-trace.validate-transition-trace-source-events.js";

export const buildTransitionTraceResult = ({
  ledgerMpf,
  sourceEvents,
  withdrawalCount,
  forcedTransactionCount,
  l2TransactionCount,
  depositCount,
  expectedTotalEventCount,
}: {
  readonly ledgerMpf: MidgardMpf;
  readonly sourceEvents: readonly TransitionTraceSourceEvent[];
  readonly withdrawalCount: number;
  readonly forcedTransactionCount: number;
  readonly l2TransactionCount: number;
  readonly depositCount: number;
  readonly expectedTotalEventCount?: number;
}): Effect.Effect<TransitionTraceBuildResult, MpfError> =>
  Effect.gen(function* () {
    const { totalEventCount, eventKeyCbors } =
      yield* validateTransitionTraceSourceEvents({
        sourceEvents,
        withdrawalCount,
        forcedTransactionCount,
        l2TransactionCount,
        depositCount,
        expectedTotalEventCount,
      });

    const transitionTraceMembers: RetainedTransitionTraceMember[] = [];
    let runningUtxosRoot = yield* ledgerMpf.rootHex();
    let runningFees = 0n;

    for (const [index, sourceEvent] of sourceEvents.entries()) {
      const preUtxosRoot = runningUtxosRoot;
      const preFees = runningFees;
      const eventKeyDescription = eventKeyCbors[index]!.toString("hex");
      yield* applyTraceLedgerOpsToMpf(
        ledgerMpf,
        sourceEvent.ledgerOps,
        eventKeyDescription,
      );
      runningUtxosRoot = yield* ledgerMpf.rootHex();
      runningFees = preFees + sourceEvent.fee;
      const value: SDK.TransitionStep = {
        schema_version: BigInt(MIDGARD_TRANSITION_STEP_SCHEMA_VERSION),
        step_index: BigInt(index),
        event_key: sourceEvent.eventKey,
        phase: sourceEvent.phase,
        pre_utxos_root: preUtxosRoot,
        post_utxos_root: runningUtxosRoot,
        pre_fees_collected: preFees,
        post_fees_collected: runningFees,
      };
      transitionTraceMembers.push({
        stepIndex: value.step_index,
        keyCbor: encodeTransitionIntegerCbor(value.step_index),
        valueCbor: encodeTransitionStepCbor(value),
        value,
      });
    }

    const eventToStepMembers: RetainedEventToStepMember[] = [];
    for (const [index, traceMember] of transitionTraceMembers.entries()) {
      const value: SDK.EventToStepValue = {
        step_index: traceMember.value.step_index,
        phase: traceMember.value.phase,
      };
      eventToStepMembers.push({
        eventKey: traceMember.value.event_key,
        keyCbor: eventKeyCbors[index]!,
        valueCbor: encodeEventToStepValueCbor(value),
        value,
      });
    }
    const [transitionTraceRoot, eventToStepRoot] = yield* Effect.all(
      [
        countedRootFromEncodedEntries(
          SDK.ROOT_DOMAINS.transitionTrace,
          transitionTraceMembers.map((member) => ({
            key: member.keyCbor,
            value: member.valueCbor,
          })),
        ),
        countedRootFromEncodedEntries(
          SDK.ROOT_DOMAINS.eventToStep,
          eventToStepMembers.map((member) => ({
            key: member.keyCbor,
            value: member.valueCbor,
          })),
        ),
      ],
      { concurrency: "unbounded" },
    );

    return {
      finalUtxosRoot: runningUtxosRoot,
      transitionTraceRoot,
      eventToStepRoot,
      transitionTraceMembers,
      eventToStepMembers,
      withdrawalCount,
      forcedTransactionCount,
      l2TransactionCount,
      depositCount,
      totalEventCount,
      transitionStepCount: transitionTraceMembers.length,
      totalFees: runningFees,
    };
  });
