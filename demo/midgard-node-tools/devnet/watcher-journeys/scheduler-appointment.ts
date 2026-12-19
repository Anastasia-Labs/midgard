import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

/**
 * The appointment a scheduler output Kupo indexed holds; null when it
 * appoints nobody.
 */
export const schedulerAppointmentOf = (
  match: Readonly<{
    transaction_id: string;
    output_index: number;
    datum?: string | null;
    datum_type?: string | null;
  }>,
): Readonly<{ operator: string; startTime: number }> | null => {
  if (match.datum_type !== "inline" || typeof match.datum !== "string")
    throw new Error(
      `Scheduler output ${match.transaction_id}#${match.output_index.toString()} has no inline datum in Kupo`,
    );
  const datum = Data.from(match.datum, SDK.SchedulerDatum);
  return datum === "NoActiveOperators"
    ? null
    : {
        operator: datum.ActiveOperator.operator,
        startTime: Number(datum.ActiveOperator.start_time),
      };
};
