import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { JourneySuccessorStage } from "./honest-successor.js";
import {
  readKupoMatches,
  type readOperatorShiftsOnFault,
} from "./honest-successor.observables.js";

/**
 * The scheduler appointment a removal transaction itself made, and the slot
 * a later appointment spent it at.
 */
export type RemovalAppointment = Readonly<{
  operator: string;
  startTime: number;
  spentAtSlot: number | null;
}>;

/**
 * The scheduler output `removalTxHash` made at `removalSlot`. Null when the
 * removal left the scheduler as it was, or left it with no operator.
 */
export const readRemovalAppointment = async (
  input: Readonly<{
    kupoUrl: string;
    schedulerPolicyId: string;
    removalTxHash: string;
    removalSlot: number;
  }>,
  fetchImpl: typeof fetch = fetch,
): Promise<RemovalAppointment | null> => {
  const made = (
    await readKupoMatches(
      input.kupoUrl,
      `/matches/${input.schedulerPolicyId}.${SDK.SCHEDULER_ASSET_NAME}?resolve_hashes&created_after=${Math.max(input.removalSlot - 1, 0).toString()}`,
      fetchImpl,
    )
  ).find(({ transaction_id }) => transaction_id === input.removalTxHash);
  if (made === undefined) return null;
  if (made.datum_type !== "inline" || typeof made.datum !== "string")
    throw new Error(
      `Scheduler output ${made.transaction_id}#${made.output_index.toString()} has no inline datum in Kupo`,
    );
  const datum = Data.from(made.datum, SDK.SchedulerDatum);
  return datum === "NoActiveOperators"
    ? null
    : {
        operator: datum.ActiveOperator.operator,
        startTime: Number(datum.ActiveOperator.start_time),
        spentAtSlot: made.spent_at?.slot_no ?? null,
      };
};

/**
 * A fault removed while its operator was scheduled hands the queue to our
 * operator only when L1 shows all of it: the watcher's removal inside
 * operator-2's shift, that transaction's own scheduler output appointing our
 * operator, and our node's successor landed under that appointment before
 * operator-2's shift would have ended, so that it waited for no shift's end.
 * Otherwise names what L1 does not show.
 */
export const appointedByFaultRemoval = (
  faultTail: Pick<
    Awaited<ReturnType<typeof readOperatorShiftsOnFault>>,
    "removal" | "faultOperatorShift"
  >,
  input: Readonly<{
    removalTxHash: string;
    removalAppointment: RemovalAppointment | null;
    honestOperatorKeyHash: string;
    successor: Readonly<{ slot: number; atMs: number }>;
  }>,
): JourneySuccessorStage | string => {
  const { removal, faultOperatorShift } = faultTail;
  const { removalAppointment } = input;
  if (removal === null)
    return `Kupo shows no output of the fault spent by the watcher's removal ${input.removalTxHash}`;
  if (faultOperatorShift === null)
    return "L1 shows no shift of operator-2's that the fault's commit landed in";
  if (removal.atMs >= faultOperatorShift.endTime)
    return `the removal at ${removal.atMs.toString()} ms is not inside operator-2's shift, which ended at ${faultOperatorShift.endTime.toString()} ms`;
  if (removalAppointment === null)
    return "the removal made no scheduler appointment";
  if (removalAppointment.operator !== input.honestOperatorKeyHash)
    return `the removal appoints ${removalAppointment.operator}, not our operator`;
  if (
    removalAppointment.spentAtSlot !== null &&
    removalAppointment.spentAtSlot <= input.successor.slot
  )
    return `the removal's appointment was spent at slot ${removalAppointment.spentAtSlot.toString()}, before our node's successor landed at slot ${input.successor.slot.toString()}`;
  if (input.successor.atMs >= faultOperatorShift.endTime)
    return `our node's successor landed at ${input.successor.atMs.toString()} ms, not before operator-2's shift would have ended at ${faultOperatorShift.endTime.toString()} ms: it waited for the shift's end`;
  return {
    successorStage: "appointed-by-fault-removal",
    successorStageEvidence: {
      removal: {
        txHash: removal.txHash,
        slot: removal.slot,
        atMs: removal.atMs,
      },
      appointment: {
        operator: removalAppointment.operator,
        startTime: removalAppointment.startTime,
      },
      operator2ShiftEndMs: faultOperatorShift.endTime,
      successorCommittedMs: input.successor.atMs,
    },
  };
};
