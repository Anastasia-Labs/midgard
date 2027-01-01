import {
  EventKeySchema,
  EventToStepValueSchema,
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  HeaderSchema,
  MembershipCarriageSchema,
  rootMembershipProofSchema,
  TransitionStepSchema,
} from "@al-ft/midgard-sdk/core";
import {
  EventToStepCarriedMembershipSchema,
  FieldOpeningSchema,
  ProofThreadSubjectSourceSchema,
  TransitionCarriedMembershipSchema,
  VerdictSubjectSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

/** Twin of `rule.PendingSpendInputV1`: step 01's output. */
export const SpendInputSignerPendingSchema = Data.Object({
  subject: VerdictSubjectSchema,
  input_index: Data.Integer(),
  witness_set_hash: Data.Bytes(),
});
export const SpendInputSignerBoundSchema = Data.Object({
  subject: VerdictSubjectSchema,
  input_index: Data.Integer(),
  prior_root: Data.Bytes(),
  witness_set_hash: Data.Bytes(),
});
export const SpendInputSignerStep01RedeemerSchema =
  faultProofStepRedeemerSchema(
    Data.Object({
      source: ProofThreadSubjectSourceSchema,
      input_index: Data.Integer(),
    }),
  );
export const SpendInputSignerStep01PreStateDatumSchema =
  faultProofStepDatumSchema(SpendInputSignerPendingSchema);
/** Twin of `step_01_pre_state.Args`. */
export const SpendInputSignerStep01PreStateRedeemerSchema =
  faultProofStepRedeemerSchema(
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      event_membership: rootMembershipProofSchema(
        EventKeySchema,
        EventToStepValueSchema,
      ),
      step_membership: rootMembershipProofSchema(
        Data.Integer(),
        TransitionStepSchema,
      ),
    }),
  );
export const SpendInputSignerStep02DatumSchema = faultProofStepDatumSchema(
  SpendInputSignerBoundSchema,
);
export const SpendInputSignerStep02RedeemerSchema =
  faultProofStepRedeemerSchema(
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      spend_inputs_opening: FieldOpeningSchema,
      descriptor_cbor: Data.Bytes(),
      membership: MembershipCarriageSchema,
    }),
  );

/**
 * Staged step-01-pre-state self-loop state (`StagedEventV1 = Constr 1`).
 * Kept beside the 1-constructor `SpendInputSignerStep01PreStateDatumSchema`
 * while the tracked CIP-57 blueprint still declares only `Pending`.
 */
export const SpendInputSignerStagedEventSchema = Data.Object({
  subject: VerdictSubjectSchema,
  input_index: Data.Integer(),
  witness_set_hash: Data.Bytes(),
  step_index: Data.Integer(),
});
export const SpendInputSignerPreStateStagedStateSchema = Data.Enum([
  Data.Object({ Pending: SpendInputSignerPendingSchema }),
  Data.Object({ StagedEvent: SpendInputSignerStagedEventSchema }),
]);
export const SpendInputSignerStep01PreStateStagedDatumSchema =
  faultProofStepDatumSchema(SpendInputSignerPreStateStagedStateSchema);

/**
 * Multi-arm `step_01_pre_state` redeemer (Arm 0 inline fast path, Arm 1
 * `StageEvent`, Arm 2 `FinishStep` via carried counted membership).
 */
export const SpendInputSignerStep01PreStateStagedRedeemerSchema =
  faultProofStepRedeemerSchema(
    Data.Enum([
      Data.Object({
        InlinePreState: Data.Object({
          input_index: Data.Integer(),
          output_index: Data.Integer(),
          header: HeaderSchema,
          event_membership: rootMembershipProofSchema(
            EventKeySchema,
            EventToStepValueSchema,
          ),
          step_membership: rootMembershipProofSchema(
            Data.Integer(),
            TransitionStepSchema,
          ),
        }),
      }),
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
    ]),
  );
