import {
  BoundedItemChunkProofSchema,
  EventToStepMembershipProofSchema,
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  HeaderSchema,
  MembershipCarriageSchema,
  OutputReferenceSchema,
  StreamFrameSchema,
  TransitionTraceMembershipProofSchema,
} from "@al-ft/midgard-sdk/core";
import { FrontierPeakSchema } from "@al-ft/midgard-sdk/da";
import {
  EventToStepCarriedMembershipSchema,
  FieldOpeningSchema,
  ProofThreadSubjectSourceSchema,
  TransitionCarriedMembershipSchema,
  VerdictSubjectSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

export const ResolvedOutputPendingInputSchema = Data.Object({
  subject: VerdictSubjectSchema,
  source_kind: Data.Integer(),
  input_index: Data.Integer(),
});
export const ResolvedOutputStagedEventSchema = Data.Object({
  subject: VerdictSubjectSchema,
  source_kind: Data.Integer(),
  input_index: Data.Integer(),
  step_index: Data.Integer(),
});
export const ResolvedOutputStep01PreStateStateSchema = Data.Enum([
  Data.Object({ PendingInput: ResolvedOutputPendingInputSchema }),
  Data.Object({ StagedEvent: ResolvedOutputStagedEventSchema }),
]);
export const ResolvedOutputBoundInputSchema = Data.Object({
  subject: VerdictSubjectSchema,
  source_kind: Data.Integer(),
  input_index: Data.Integer(),
  prior_root: Data.Bytes(),
});
export const ResolvedOutputAuthenticatedOutRefSchema = Data.Object({
  subject: VerdictSubjectSchema,
  prior_root: Data.Bytes(),
  out_ref: OutputReferenceSchema,
});
export const ResolvedOutputCanonicalVerdictSchema = Data.Object({
  subject: VerdictSubjectSchema,
  output_is_non_canonical: Data.Boolean(),
});
export const ResolvedOutputScanControlSchema = Data.Object({
  version: Data.Integer(),
  stage: Data.Integer(),
  cursor: Data.Integer(),
  map_entry_count: Data.Integer(),
  optional_field_count: Data.Integer(),
  address: Data.Bytes(),
  lovelace: Data.Integer(),
  cardano_value_size: Data.Integer(),
  policy_remaining: Data.Integer(),
  asset_remaining: Data.Integer(),
  policy_asset_cursor: Data.Integer(),
  previous_policy: Data.Bytes(),
  current_policy: Data.Bytes(),
  previous_asset_name: Data.Bytes(),
  asset_count: Data.Integer(),
  asset_peaks: Data.Array(FrontierPeakSchema),
  datum_offset: Data.Integer(),
  datum_length: Data.Integer(),
  payload_remaining: Data.Integer(),
  reference_script_language: Data.Integer(),
  reference_script_item_offset: Data.Integer(),
  reference_script_offset: Data.Integer(),
  reference_script_length: Data.Integer(),
});
export const ResolvedOutputReconstructionSchema = Data.Object({
  subject: VerdictSubjectSchema,
  descriptor_cbor: Data.Bytes(),
  control: ResolvedOutputScanControlSchema,
});
export const ResolvedOutputStep01ArgsSchema = Data.Object({
  source: ProofThreadSubjectSourceSchema,
  source_kind: Data.Integer(),
  input_index: Data.Integer(),
});
export const ResolvedOutputStep01RedeemerSchema = faultProofStepRedeemerSchema(
  ResolvedOutputStep01ArgsSchema,
);
export const ResolvedOutputStep01PreStateDatumSchema =
  faultProofStepDatumSchema(ResolvedOutputPendingInputSchema);
/** Accepts both `PendingInput` (`Constr 0`) and `StagedEvent` (`Constr 1`) at `step_01_pre_state`. */
export const ResolvedOutputStep01PreStateEitherDatumSchema =
  faultProofStepDatumSchema(ResolvedOutputStep01PreStateStateSchema);
/** `header` is the challenged header; the memberships open the subject's own
 * event and its transition step under that header's roots. */
export const ResolvedOutputStep01PreStateArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  header: HeaderSchema,
  event_membership: EventToStepMembershipProofSchema,
  step_membership: TransitionTraceMembershipProofSchema,
});
export const ResolvedOutputStep01PreStateRedeemerSchema =
  faultProofStepRedeemerSchema(ResolvedOutputStep01PreStateArgsSchema);
/**
 * Full three-arm `step_01_pre_state` redeemer matching Plutarch
 * `ResolvedOutputNonCanonical.resolvedOutputNonCanonicalStep01PreState`:
 * Arm 0 `BindInline`, Arm 1 `StageEvent` (self-loop to `StagedEvent`),
 * Arm 2 `FinishStep` (carried transition step to `step_02`).
 */
export const ResolvedOutputStep01PreStateStagedArgsSchema = Data.Enum([
  Data.Object({ BindInline: ResolvedOutputStep01PreStateArgsSchema }),
  Data.Object({
    StageEvent: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      event_membership: EventToStepCarriedMembershipSchema,
    }),
  }),
  Data.Object({
    FinishStep: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      step_membership: TransitionCarriedMembershipSchema,
    }),
  }),
]);
export const ResolvedOutputStep01PreStateStagedRedeemerSchema =
  faultProofStepRedeemerSchema(ResolvedOutputStep01PreStateStagedArgsSchema);
export const ResolvedOutputStep02DatumSchema = faultProofStepDatumSchema(
  ResolvedOutputBoundInputSchema,
);
export const ResolvedOutputStep02ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  /** `None` exactly when the bound coordinate names no readable input. */
  opening: Data.Nullable(FieldOpeningSchema),
});
export const ResolvedOutputStep02RedeemerSchema = faultProofStepRedeemerSchema(
  ResolvedOutputStep02ArgsSchema,
);
export const ResolvedOutputStep03DatumSchema = faultProofStepDatumSchema(
  ResolvedOutputAuthenticatedOutRefSchema,
);
export const ResolvedOutputStep03ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  descriptor_cbor: Data.Bytes(),
  membership: MembershipCarriageSchema,
});
export const ResolvedOutputStep03RedeemerSchema = faultProofStepRedeemerSchema(
  ResolvedOutputStep03ArgsSchema,
);
export const ResolvedOutputStep04DatumSchema = faultProofStepDatumSchema(
  ResolvedOutputReconstructionSchema,
);
export const ResolvedOutputStep04ActionSchema = Data.Enum([
  Data.Object({
    Advance: Data.Object({
      chunk_proof: BoundedItemChunkProofSchema,
      next_chunk_proof: Data.Nullable(BoundedItemChunkProofSchema),
    }),
  }),
  Data.Literal("FinalizeCanonical"),
]);
export const ResolvedOutputStep04ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  action: ResolvedOutputStep04ActionSchema,
});
export const ResolvedOutputStep04RedeemerSchema = faultProofStepRedeemerSchema(
  ResolvedOutputStep04ArgsSchema,
);
export const ResolvedOutputDatumVerdictStateSchema = Data.Object({
  subject: VerdictSubjectSchema,
  item_commitment: Data.Bytes(),
  datum_start: Data.Integer(),
  datum_end: Data.Integer(),
  cursor: Data.Integer(),
  stack_root: Data.Bytes(),
});
export const ResolvedOutputStep04DatumDatumSchema = faultProofStepDatumSchema(
  ResolvedOutputDatumVerdictStateSchema,
);
export const ResolvedOutputStep04DatumArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  chunk_proof: BoundedItemChunkProofSchema,
  next_chunk_proof: Data.Nullable(BoundedItemChunkProofSchema),
  revealed: Data.Array(StreamFrameSchema),
  tail_root: Data.Bytes(),
  node_budget: Data.Integer(),
});
export const ResolvedOutputStep04DatumRedeemerSchema =
  faultProofStepRedeemerSchema(ResolvedOutputStep04DatumArgsSchema);
export const ResolvedOutputStep05DatumSchema = faultProofStepDatumSchema(
  ResolvedOutputCanonicalVerdictSchema,
);
export const ResolvedOutputStep05ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
});
export const ResolvedOutputStep05RedeemerSchema = faultProofStepRedeemerSchema(
  ResolvedOutputStep05ArgsSchema,
);
