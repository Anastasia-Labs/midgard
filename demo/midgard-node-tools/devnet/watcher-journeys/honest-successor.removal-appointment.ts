import type { JourneySuccessorStage } from "./honest-successor.js";
import type { readOperatorShiftsOnFault } from "./honest-successor.observables.js";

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
    "removal" | "faultOperatorShift" | "removalAppointment"
  >,
  input: Readonly<{
    removalTxHash: string;
    honestOperatorKeyHash: string;
    successor: Readonly<{ slot: number; atMs: number }>;
  }>,
): JourneySuccessorStage | string => {
  const { removal, faultOperatorShift, removalAppointment } = faultTail;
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
