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
  FieldOpeningSchema,
  ProofThreadSubjectSourceSchema,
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
