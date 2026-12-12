import type { SubmitSlotSnapshot } from "@al-ft/midgard-core/ogmios-slot";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { type LucidEvolution, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { getOperatorKeyHash } from "../../transactions/register-active-operator.fetch-hub-oracle-ref-input.js";
import type {
  CommitSchedulerDiscoveryStage,
  CommitSchedulerState,
  CommitSchedulerStateQueueEvidence,
  CurrentOperatorSchedulerWindow,
  EarliestCommitSchedulerPlan,
} from "./commit-block-planner.commit-scheduler-evidence-key.js";
import { planEarliestCommitSchedulerDueWork } from "./commit-block-planner.plan-earliest-commit-scheduler-due-work.js";
import {
  getSchedulerDatumFromUTxO,
  requireExistingSchedulerWitnessUtxo,
} from "./scheduler-refresh.fetch-fresh-active-operator-input-for-commit.js";
import { resolveSchedulerRefreshValidityWindow } from "./scheduler-refresh.resolve-scheduler-refresh-witness-selection.js";
import {
  type ActiveSchedulerState,
  activeSchedulerState,
  latestSchedulerShiftHeaderEndTime,
  SCHEDULER_MAX_PRE_SUBMIT_WAIT_MS,
  schedulerSlotSnapshotFromSubmitSlot,
} from "./scheduler-refresh.scheduler-refresh-due-work-from-no-inline-submit-defer.js";

const activeSchedulerStateForEarliestCommitPlan = ({
  lucid,
  active,
  submitSlot,
}: {
  readonly lucid: LucidEvolution;
  readonly active: ActiveSchedulerState | undefined;
  readonly submitSlot?: SubmitSlotSnapshot;
}):
  | CommitSchedulerState
  | Extract<EarliestCommitSchedulerPlan, { status: "ambiguous" }> => {
  if (active === undefined) {
    return { status: "no_active_operators" };
  }
  const startTimeMs = Number(active.startTime);
  if (!Number.isSafeInteger(startTimeMs)) {
    return {
      status: "ambiguous",
      reason: "scheduler_active_start_time_unsafe",
    };
  }
  if (submitSlot === undefined) {
    return {
      status: "active",
      operatorKeyHash: active.operator,
      startTimeMs,
    };
  }
  const schedulerSlotSnapshot = schedulerSlotSnapshotFromSubmitSlot(
    lucid,
    submitSlot,
  );
  const { validFrom, validTo } = resolveSchedulerRefreshValidityWindow(
    lucid,
    active.startTime,
    schedulerSlotSnapshot,
  );
  const invalidBeforeSlot = Number(lucid.unixTimeToSlot(Number(validFrom)));
  const invalidHereafterSlot = Number(lucid.unixTimeToSlot(Number(validTo)));
  if (
    !Number.isSafeInteger(invalidBeforeSlot) ||
    !Number.isSafeInteger(invalidHereafterSlot)
  ) {
    return {
      status: "ambiguous",
      reason: "scheduler_transition_slot_unsafe",
    };
  }
  return {
    status: "active",
    operatorKeyHash: active.operator,
    startTimeMs,
    transitionInvalidBeforeSlot: invalidBeforeSlot,
    transitionInvalidHereafterSlot: invalidHereafterSlot,
  };
};

export const resolveEarliestCommitSchedulerDueWorkPlan = ({
  lucid,
  contracts,
  submitSlotSnapshot,
  stateQueueEvidence,
  callerLabel,
  discoveryStage,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: SDK.MidgardValidators;
  readonly submitSlotSnapshot: () => Effect.Effect<SubmitSlotSnapshot, unknown>;
  readonly stateQueueEvidence: CommitSchedulerStateQueueEvidence;
  readonly callerLabel: string;
  readonly discoveryStage: CommitSchedulerDiscoveryStage;
}): Effect.Effect<EarliestCommitSchedulerPlan, SDKStateQueue.StateQueueError> =>
  Effect.gen(function* () {
    const operatorKeyHash = yield* getOperatorKeyHash(lucid);
    const schedulerWitnessUnit = toUnit(
      contracts.scheduler.policyId,
      SDK.SCHEDULER_ASSET_NAME,
    );
    const schedulerUtxos = (yield* SDK.utxosAtByNFTPolicyId(
      lucid,
      contracts.scheduler.spendingScriptAddress,
      contracts.scheduler.policyId,
    ).pipe(
      Effect.mapError(
        (cause) =>
          new SDKStateQueue.StateQueueError({
            message:
              "Failed to fetch scheduler UTxOs for earliest commit scheduler due-work planning",
            cause,
          }),
      ),
    )).map((beacon) => beacon.utxo);
    const schedulerRefInput = yield* requireExistingSchedulerWitnessUtxo(
      schedulerUtxos,
      schedulerWitnessUnit,
    );
    const schedulerDatum = yield* getSchedulerDatumFromUTxO(schedulerRefInput);
    const active = activeSchedulerState(schedulerDatum);
    const schedulerOutRef = outRefLabel(schedulerRefInput);
    let currentOperatorWindow: CurrentOperatorSchedulerWindow | undefined;
    if (active?.operator === operatorKeyHash) {
      const startTimeMs = Number(active.startTime);
      const endTimeMs = Number(latestSchedulerShiftHeaderEndTime(active));
      if (
        Number.isSafeInteger(startTimeMs) &&
        Number.isSafeInteger(endTimeMs)
      ) {
        currentOperatorWindow = {
          schedulerOutRef,
          operatorKeyHash,
          startTimeMs,
          endTimeMs,
        };
      }
    }
    const submitSlotEvidence = yield* Effect.either(submitSlotSnapshot());
    const schedulerState = activeSchedulerStateForEarliestCommitPlan({
      lucid,
      active,
      submitSlot:
        submitSlotEvidence._tag === "Right"
          ? submitSlotEvidence.right
          : undefined,
    });
    if (schedulerState.status === "ambiguous") {
      return { ...schedulerState, currentOperatorWindow };
    }
    return {
      ...planEarliestCommitSchedulerDueWork({
        callerLabel,
        discoveryStage,
        schedulerOutRef,
        schedulerState,
        currentOperatorKeyHash: operatorKeyHash,
        submitSlotSnapshot:
          submitSlotEvidence._tag === "Right"
            ? submitSlotEvidence.right
            : undefined,
        submitSlotSnapshotError:
          submitSlotEvidence._tag === "Left"
            ? submitSlotEvidence.left
            : undefined,
        stateQueueEvidence,
        maxInlineWaitMs: SCHEDULER_MAX_PRE_SUBMIT_WAIT_MS,
      }),
      currentOperatorWindow,
    };
  });
