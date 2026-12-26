import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  BoundedBlobFrontierPeakSchema,
  EventKeySchema,
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  MidgardTxInputSchema,
  ProofSchema,
} from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import { TransactionOutputScanControlSchema } from "../transaction-output-non-canonical/schemas.js";
import {
  ClaimedAssetSchema,
  ClaimedImbalanceDirectionSchema,
  ValueNotPreservedStep01ArgsSchema,
} from "./schemas.js";

export const ConservationClaimSchema = Data.Enum([
  Data.Object({
    AcceptedImbalance: Data.Object({
      asset: ClaimedAssetSchema,
      direction: ClaimedImbalanceDirectionSchema,
    }),
  }),
  Data.Literal("ForcedConservation"),
  Data.Object({
    ForcedAcceptedImbalance: Data.Object({
      asset: ClaimedAssetSchema,
      direction: ClaimedImbalanceDirectionSchema,
    }),
  }),
]);

export type ConservationClaim = Data.Static<typeof ConservationClaimSchema>;

export type ConservationAcceptedClaim = Extract<
  ConservationClaim,
  { AcceptedImbalance: unknown }
>;

export type ConservationForcedClaim =
  | "ForcedConservation"
  | Extract<ConservationClaim, { ForcedAcceptedImbalance: unknown }>;

export const isForcedConservationClaim = (
  claim: ConservationClaim,
): claim is ConservationForcedClaim =>
  claim === "ForcedConservation" || "ForcedAcceptedImbalance" in claim;

export const conservationImbalanceClaim = (
  claim: ConservationClaim,
): ConservationAcceptedClaim["AcceptedImbalance"] | null =>
  claim === "ForcedConservation"
    ? null
    : "AcceptedImbalance" in claim
      ? claim.AcceptedImbalance
      : claim.ForcedAcceptedImbalance;

export const ConservationClaim = asDataType<ConservationClaim>(
  ConservationClaimSchema,
);

export const ConservationBalanceSchema = Data.Object({
  transaction_id: Data.Bytes(),
  claim: ConservationClaimSchema,
  pre_utxos_root: Data.Bytes(),
  lovelace_delta: Data.Integer(),
  asset_delta_root: Data.Bytes(),
});

export type ConservationBalance = Data.Static<typeof ConservationBalanceSchema>;

export const ConservationBalance = asDataType<ConservationBalance>(
  ConservationBalanceSchema,
);

export const ConservationFoldSchema = Data.Object({
  balance: ConservationBalanceSchema,
  continuation: Data.Any(),
});

export type ConservationFold = Data.Static<typeof ConservationFoldSchema>;

export const ConservationFold = asDataType<ConservationFold>(
  ConservationFoldSchema,
);

export const ConservationSourceSchema = Data.Object({
  transaction_id: Data.Bytes(),
  claim: ConservationClaimSchema,
  fee: Data.Integer(),
  event_key: EventKeySchema,
  event_root: Data.Bytes(),
  event_count: Data.Integer(),
  trace_root: Data.Bytes(),
  trace_count: Data.Integer(),
});

export type ConservationSource = Data.Static<typeof ConservationSourceSchema>;

export const ConservationSource = asDataType<ConservationSource>(
  ConservationSourceSchema,
);

export const ConservationEventSchema = Data.Object({
  transaction_id: Data.Bytes(),
  claim: ConservationClaimSchema,
  fee: Data.Integer(),
  event_key: EventKeySchema,
  trace_root: Data.Bytes(),
  trace_count: Data.Integer(),
  step_index: Data.Integer(),
});

export type ConservationEvent = Data.Static<typeof ConservationEventSchema>;

export const ConservationEvent = asDataType<ConservationEvent>(
  ConservationEventSchema,
);

export const ConservationInputsSchema = Data.Object({ cursor: Data.Integer() });

export type ConservationInputs = Data.Static<typeof ConservationInputsSchema>;

export const ConservationInputs = asDataType<ConservationInputs>(
  ConservationInputsSchema,
);

export const ConservationSelectedInputSchema = Data.Object({
  input: MidgardTxInputSchema,
  cursor: Data.Integer(),
  selector_hash: Data.Bytes(),
});

export type ConservationSelectedInput = Data.Static<
  typeof ConservationSelectedInputSchema
>;

export const ConservationSelectedInput = asDataType<ConservationSelectedInput>(
  ConservationSelectedInputSchema,
);

export const ConservationAssetCursorSchema = Data.Object({
  count: Data.Integer(),
  frontier_commitment: Data.Bytes(),
  cursor: Data.Integer(),
  quantity_sign: Data.Integer(),
  next_script_hash: Data.Bytes(),
  next_continuation: Data.Any(),
});

export type ConservationAssetCursor = Data.Static<
  typeof ConservationAssetCursorSchema
>;

export const ConservationAssetCursor = asDataType<ConservationAssetCursor>(
  ConservationAssetCursorSchema,
);

export const ConservationFieldGrammarSchema = Data.Object({
  field_index: Data.Integer(),
  checkpoint_hash: Data.Nullable(Data.Bytes()),
});

export type ConservationFieldGrammar = Data.Static<
  typeof ConservationFieldGrammarSchema
>;

export const ConservationFieldGrammar = asDataType<ConservationFieldGrammar>(
  ConservationFieldGrammarSchema,
);

export const ConservationFieldCursorSchema = Data.Object({
  field_index: Data.Integer(),
  checkpoint_hash: Data.Bytes(),
  grammar_script_hash: Data.Bytes(),
});

export type ConservationFieldCursor = Data.Static<
  typeof ConservationFieldCursorSchema
>;

export const ConservationFieldCursor = asDataType<ConservationFieldCursor>(
  ConservationFieldCursorSchema,
);

export const ConservationOutputItemSchema = Data.Object({
  field_total_length: Data.Integer(),
  field_chunk_hashes: Data.Array(Data.Bytes()),
  index: Data.Integer(),
  offset: Data.Integer(),
  length: Data.Integer(),
  checkpoint_hash: Data.Bytes(),
  next_checkpoint_hash: Data.Bytes(),
  selector_hash: Data.Bytes(),
  grammar_script_hash: Data.Bytes(),
});

export type ConservationOutputItem = Data.Static<
  typeof ConservationOutputItemSchema
>;

export const ConservationOutputItem = asDataType<ConservationOutputItem>(
  ConservationOutputItemSchema,
);

export const ConservationOutputScanSchema = Data.Object({
  item: ConservationOutputItemSchema,
  control: TransactionOutputScanControlSchema,
});

export type ConservationOutputScan = Data.Static<
  typeof ConservationOutputScanSchema
>;

export const ConservationOutputScan = asDataType<ConservationOutputScan>(
  ConservationOutputScanSchema,
);

export const ConservationMintPolicySchema = Data.Object({
  offset: Data.Integer(),
  length: Data.Integer(),
  next_checkpoint_hash: Data.Bytes(),
  policy_id: Data.Bytes(),
  cursor: Data.Integer(),
  remaining: Data.Integer(),
  previous_asset: Data.Nullable(Data.Bytes()),
});

export type ConservationMintPolicy = Data.Static<
  typeof ConservationMintPolicySchema
>;

export const ConservationMintPolicy = asDataType<ConservationMintPolicy>(
  ConservationMintPolicySchema,
);

export const ConservationMintCursorSchema = Data.Object({
  field: ConservationFieldCursorSchema,
  previous_policy: Data.Nullable(Data.Bytes()),
  active: Data.Nullable(ConservationMintPolicySchema),
});

export type ConservationMintCursor = Data.Static<
  typeof ConservationMintCursorSchema
>;

export const ConservationMintCursor = asDataType<ConservationMintCursor>(
  ConservationMintCursorSchema,
);

export const ConservationPendingSchema = Data.Object({
  unit: Data.Bytes(),
  quantity: Data.Integer(),
  return_script_hash: Data.Bytes(),
  next_continuation: Data.Any(),
});

export type ConservationPending = Data.Static<typeof ConservationPendingSchema>;

export const ConservationPending = asDataType<ConservationPending>(
  ConservationPendingSchema,
);

export const ConservationDeltaWitnessSchema = Data.Object({
  delta: Data.Integer(),
  proof: ProofSchema,
});

export type ConservationDeltaWitness = Data.Static<
  typeof ConservationDeltaWitnessSchema
>;

export const ConservationDeltaWitness = asDataType<ConservationDeltaWitness>(
  ConservationDeltaWitnessSchema,
);

export const ConservationClaimDatumSchema = faultProofStepDatumSchema(
  ConservationClaimSchema,
);

export type ConservationClaimDatum = Data.Static<
  typeof ConservationClaimDatumSchema
>;

export const ConservationClaimDatum = asDataType<ConservationClaimDatum>(
  ConservationClaimDatumSchema,
);

export const ConservationBalanceDatumSchema = faultProofStepDatumSchema(
  ConservationBalanceSchema,
);

export type ConservationBalanceDatum = Data.Static<
  typeof ConservationBalanceDatumSchema
>;

export const ConservationBalanceDatum = asDataType<ConservationBalanceDatum>(
  ConservationBalanceDatumSchema,
);

export const ConservationFoldDatumSchema = faultProofStepDatumSchema(
  ConservationFoldSchema,
);

export type ConservationFoldDatum = Data.Static<
  typeof ConservationFoldDatumSchema
>;

export const ConservationFoldDatum = asDataType<ConservationFoldDatum>(
  ConservationFoldDatumSchema,
);

export const ConservationSourceDatumSchema = faultProofStepDatumSchema(
  ConservationSourceSchema,
);

export type ConservationSourceDatum = Data.Static<
  typeof ConservationSourceDatumSchema
>;

export const ConservationSourceDatum = asDataType<ConservationSourceDatum>(
  ConservationSourceDatumSchema,
);

export const ConservationEventDatumSchema = faultProofStepDatumSchema(
  ConservationEventSchema,
);

export type ConservationEventDatum = Data.Static<
  typeof ConservationEventDatumSchema
>;

export const ConservationEventDatum = asDataType<ConservationEventDatum>(
  ConservationEventDatumSchema,
);

export const ConservationLaunchArgsSchema = Data.Enum([
  Data.Object({ Args: ValueNotPreservedStep01ArgsSchema }),
  Data.Object({
    LaunchUnion: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      claim: ConservationClaimSchema,
    }),
  }),
]);

export type ConservationLaunchArgs = Data.Static<
  typeof ConservationLaunchArgsSchema
>;

export const ConservationLaunchArgs = asDataType<ConservationLaunchArgs>(
  ConservationLaunchArgsSchema,
);

export const ConservationLaunchRedeemerSchema = faultProofStepRedeemerSchema(
  ConservationLaunchArgsSchema,
);

export type ConservationLaunchRedeemer = Data.Static<
  typeof ConservationLaunchRedeemerSchema
>;

export const ConservationLaunchRedeemer =
  asDataType<ConservationLaunchRedeemer>(ConservationLaunchRedeemerSchema);

export const ConservationAssetActionSchema = Data.Enum([
  Data.Object({
    Select: Data.Object({
      policy_id: Data.Bytes(),
      asset_name: Data.Bytes(),
      quantity: Data.Integer(),
      peaks: Data.Array(BoundedBlobFrontierPeakSchema),
      siblings: Data.Array(Data.Bytes()),
    }),
  }),
  Data.Literal("Finish"),
]);

export type ConservationAssetAction = Data.Static<
  typeof ConservationAssetActionSchema
>;

export const ConservationAssetAction = asDataType<ConservationAssetAction>(
  ConservationAssetActionSchema,
);
