import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { ValueSchema } from "./common.js";

/**
 * Value CBOR-byte threshold above which a single over-packed multi-asset
 * reserve UTxO may be split `1 -> 2` via `ConsolidateReserve`.
 * Mirrors `overpacked_split_threshold_bytes` in `validators/reserve.ak`.
 */
export const RESERVE_OVERPACKED_SPLIT_THRESHOLD_BYTES = 2_400;

export const ReserveObserverRedeemerSchema = Data.Enum([
  Data.Object({
    DirectWithdrawal: Data.Object({
      hub_ref_input_index: Data.Integer(),
      authorized_deficit: ValueSchema,
      reserve_output_indices: Data.Array(Data.Integer()),
    }),
  }),
  Data.Object({
    ConsolidateReserve: Data.Object({
      hub_ref_input_index: Data.Integer(),
      reserve_output_indices: Data.Array(Data.Integer()),
    }),
  }),
  Data.Object({
    ClaimL2Fees: Data.Object({
      hub_ref_input_index: Data.Integer(),
      fee_account_input_index: Data.Integer(),
      fee_account_redeemer_index: Data.Integer(),
      authorized_fee_lovelace: Data.Integer(),
      reserve_output_indices: Data.Array(Data.Integer()),
    }),
  }),
]);
export type ReserveObserverRedeemer = Data.Static<
  typeof ReserveObserverRedeemerSchema
>;
export const ReserveObserverRedeemer = asDataType<ReserveObserverRedeemer>(
  ReserveObserverRedeemerSchema,
);
