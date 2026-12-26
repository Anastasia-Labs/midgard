import type { FactStore } from "@al-ft/midgard-l1-follower";
import { SCHEDULER_ASSET_NAME, SchedulerDatum } from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

export type ActiveOperatorSchedule = Readonly<{
  /** Currently scheduled active operator's key hash (hex), or `null` when none. */
  operatorKeyHash: string | null;
  /** Current shift start POSIX time (ms), or `null` when no operator is active. */
  shiftStartTimeMs: bigint | null;
  /** L1 slot of the follower view this schedule was read at. */
  slot: number;
}>;

const SCHEDULER_ASSET_NAME_BYTES = Buffer.from(SCHEDULER_ASSET_NAME, "hex");

/**
 * Reads the currently scheduled active operator directly from the L1 follower's
 * live scheduler UTxO (`SchedulerDatum`). Used by `mg-node` for active-operator
 * `/submit` routing and soft-confirmation feed signature authorization.
 */
export const readActiveOperatorSchedule = async (
  store: Pick<FactStore, "liveUtxos" | "cursor">,
  schedulerPolicyId: string,
): Promise<ActiveOperatorSchedule | null> => {
  const cursor = await store.cursor();
  if (cursor === null) return null;
  const read = await store.liveUtxos(
    {
      by: "unit",
      policyId: Buffer.from(schedulerPolicyId, "hex"),
      assetName: SCHEDULER_ASSET_NAME_BYTES,
    },
    cursor.point,
  );
  if (read.kind !== "ok" || read.utxos.length !== 1) return null;
  const datumBytes = read.utxos[0]!.output.datum;
  if (datumBytes === null) return null;
  const datum = Data.from(datumBytes.toString("hex"), SchedulerDatum);
  if (datum === "NoActiveOperators") {
    return Object.freeze({
      operatorKeyHash: null,
      shiftStartTimeMs: null,
      slot: cursor.point.slot,
    });
  }
  return Object.freeze({
    operatorKeyHash: datum.ActiveOperator.operator,
    shiftStartTimeMs: datum.ActiveOperator.start_time,
    slot: cursor.point.slot,
  });
};
