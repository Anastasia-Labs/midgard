/**
 * Spend-side `withdrawn-input` fault-proof wire twin.
 *
 * A block is faulty when one of its committed native transactions spends an
 * out-ref that a valid withdrawal leaf in the same header also consumes.  This
 * module intentionally does not register a catalogue category; registration is
 * a separate deployment wave.  It only mirrors the three Aiken step datums and
 * redeemers field-for-field.
 */
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import { type WithdrawalInfo } from "../ledger-state.js";
import { WithdrawalSourceMembershipProofSchema } from "../transition-trace.js";
import { FieldOpeningSchema } from "./field-opening.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  type MidgardTxInput,
  MidgardTxInputSchema,
  NativeTxInclusionCarriageSchema,
} from "./native.js";

export const WITHDRAWN_INPUT_VIOLATION_ID = "withdrawn-input" as const;

export const WithdrawnInputStep01ArgsSchema = NativeTxInclusionCarriageSchema;

export const WithdrawnInputStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnInputStep01ArgsSchema);
export type WithdrawnInputStep01SpendRedeemer = Data.Static<
  typeof WithdrawnInputStep01SpendRedeemerSchema
>;
export const WithdrawnInputStep01SpendRedeemer =
  asDataType<WithdrawnInputStep01SpendRedeemer>(
    WithdrawnInputStep01SpendRedeemerSchema,
  );

// Step 02: open literal body field 0 and select the accused spend input.
export const WithdrawnInputStep02StateSchema = Data.Object({
  bad_tx_id: H32Schema,
  blocks_withdrawals_root: H32Schema,
  blocks_withdrawal_count: Data.Integer(),
});

export const WithdrawnInputStep02DatumSchema = faultProofStepDatumSchema(
  WithdrawnInputStep02StateSchema,
);
export type WithdrawnInputStep02Datum = Data.Static<
  typeof WithdrawnInputStep02DatumSchema
>;
export const WithdrawnInputStep02Datum = asDataType<WithdrawnInputStep02Datum>(
  WithdrawnInputStep02DatumSchema,
);

export const WithdrawnInputStep02ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  spend_inputs_opening: FieldOpeningSchema,
  bad_input_index: Data.Integer(),
});

export const WithdrawnInputStep02SpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnInputStep02ArgsSchema);
export type WithdrawnInputStep02SpendRedeemer = Data.Static<
  typeof WithdrawnInputStep02SpendRedeemerSchema
>;
export const WithdrawnInputStep02SpendRedeemer =
  asDataType<WithdrawnInputStep02SpendRedeemer>(
    WithdrawnInputStep02SpendRedeemerSchema,
  );

// Step 03: prove a valid withdrawal of that same out-ref under the same header.
export const WithdrawnInputStep03StateSchema = Data.Object({
  withdrawn_input: MidgardTxInputSchema,
  blocks_withdrawals_root: H32Schema,
  blocks_withdrawal_count: Data.Integer(),
});
export type WithdrawnInputStep03State = Data.Static<
  typeof WithdrawnInputStep03StateSchema
>;
export const WithdrawnInputStep03State = asDataType<WithdrawnInputStep03State>(
  WithdrawnInputStep03StateSchema,
);

export const WithdrawnInputStep03DatumSchema = faultProofStepDatumSchema(
  WithdrawnInputStep03StateSchema,
);
export type WithdrawnInputStep03Datum = Data.Static<
  typeof WithdrawnInputStep03DatumSchema
>;
export const WithdrawnInputStep03Datum = asDataType<WithdrawnInputStep03Datum>(
  WithdrawnInputStep03DatumSchema,
);

export const WithdrawnInputStep03ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  withdrawal_membership: WithdrawalSourceMembershipProofSchema,
});

export const WithdrawnInputStep03SpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnInputStep03ArgsSchema);
export type WithdrawnInputStep03SpendRedeemer = Data.Static<
  typeof WithdrawnInputStep03SpendRedeemerSchema
>;
export const WithdrawnInputStep03SpendRedeemer =
  asDataType<WithdrawnInputStep03SpendRedeemer>(
    WithdrawnInputStep03SpendRedeemerSchema,
  );

/**
 * `StructuredDataCarriage` envelope accepted by `withdrawn_input/step_03`
 * alongside legacy bare `RootMembershipProof`: `InlineEvidence` (`Constr 0`)
 * or `StructuredEvidence` (`Constr 1 [tree]`) resolved from reference inputs.
 */
export const WithdrawnInputWithdrawalMembershipCarriageSchema = Data.Enum([
  Data.Object({
    InlineEvidence: Data.Object({
      value: WithdrawalSourceMembershipProofSchema,
    }),
  }),
  Data.Object({
    StructuredEvidence: Data.Object({ tree: Data.Any() }),
  }),
]);
export type WithdrawnInputWithdrawalMembershipCarriage = Data.Static<
  typeof WithdrawnInputWithdrawalMembershipCarriageSchema
>;
export const WithdrawnInputWithdrawalMembershipCarriage =
  asDataType<WithdrawnInputWithdrawalMembershipCarriage>(
    WithdrawnInputWithdrawalMembershipCarriageSchema,
  );

export const WithdrawnInputStep03CarriedArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  withdrawal_membership: WithdrawnInputWithdrawalMembershipCarriageSchema,
});
export type WithdrawnInputStep03CarriedArgs = Data.Static<
  typeof WithdrawnInputStep03CarriedArgsSchema
>;
export const WithdrawnInputStep03CarriedArgs =
  asDataType<WithdrawnInputStep03CarriedArgs>(
    WithdrawnInputStep03CarriedArgsSchema,
  );

export const WithdrawnInputStep03CarriedSpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnInputStep03CarriedArgsSchema);
export type WithdrawnInputStep03CarriedSpendRedeemer = Data.Static<
  typeof WithdrawnInputStep03CarriedSpendRedeemerSchema
>;
export const WithdrawnInputStep03CarriedSpendRedeemer =
  asDataType<WithdrawnInputStep03CarriedSpendRedeemer>(
    WithdrawnInputStep03CarriedSpendRedeemerSchema,
  );

export const withdrawnInputStep03State = ({
  input,
  withdrawalsRoot,
  withdrawalCount,
}: {
  readonly input: MidgardTxInput;
  readonly withdrawalsRoot: string;
  readonly withdrawalCount: bigint;
}): WithdrawnInputStep03State => ({
  withdrawn_input: input,
  blocks_withdrawals_root: withdrawalsRoot,
  blocks_withdrawal_count: withdrawalCount,
});

/** Pure predicate twin of step-03's semantic checks (membership is separate). */
export const isWithdrawnInputViolation = ({
  input,
  withdrawal,
}: {
  readonly input: MidgardTxInput;
  readonly withdrawal: WithdrawalInfo;
}): boolean =>
  withdrawal.validity === "WithdrawalIsValid" &&
  withdrawal.body.l2_outref.transactionId === input.tx_id &&
  withdrawal.body.l2_outref.outputIndex === input.output_index;
