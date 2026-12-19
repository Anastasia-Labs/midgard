import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { HeaderSchema } from "../ledger-state.js";
import { ForcedLeafMembershipV1Schema } from "../transition-trace.js";
import { CommittedFieldClaimSchema } from "./canonical-decodability.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  NativeTxInclusionCarriageSchema,
} from "./native.js";
import { VerdictSubjectSchema } from "./proof-thread-substrate.js";

export const FieldPreimageLengthVerdictSubjectSchema = VerdictSubjectSchema;

/** `step_01.Args`: dispatches accepted and forced subjects to distinct scripts. */
export const FieldPreimageLengthStep01ArgsSchema = Data.Enum([
  Data.Object({
    BindAccepted: Data.Object({
      inclusion: NativeTxInclusionCarriageSchema,
      claim: CommittedFieldClaimSchema,
    }),
  }),
  Data.Object({
    RecordForced: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
    }),
  }),
]);
export const FieldPreimageLengthStep01DatumSchema = faultProofStepDatumSchema(
  Data.Any(),
);
export const FieldPreimageLengthStep01RedeemerSchema =
  faultProofStepRedeemerSchema(FieldPreimageLengthStep01ArgsSchema);

/** `step_02.State`, shared by the two physical authentication scripts. */
export const FieldPreimageLengthStep02StateSchema = Data.Enum([
  Data.Object({
    BoundSource: Data.Object({
      subject: FieldPreimageLengthVerdictSubjectSchema,
      source_cbor: Data.Bytes(),
    }),
  }),
  Data.Literal("PendingForced"),
]);
export const FieldPreimageLengthStep02DatumSchema = faultProofStepDatumSchema(
  FieldPreimageLengthStep02StateSchema,
);

export const FieldPreimageLengthForcedMembershipSchema =
  ForcedLeafMembershipV1Schema;
export const FieldPreimageLengthStep02ArgsSchema = Data.Enum([
  Data.Object({
    AuthenticateAccepted: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      claim: CommittedFieldClaimSchema,
    }),
  }),
  Data.Object({
    AuthenticateForced: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      membership: FieldPreimageLengthForcedMembershipSchema,
      claim: CommittedFieldClaimSchema,
    }),
  }),
  Data.Object({
    AuthenticateForcedOutOfDomain: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      membership: FieldPreimageLengthForcedMembershipSchema,
    }),
  }),
]);
export const FieldPreimageLengthStep02RedeemerSchema =
  faultProofStepRedeemerSchema(FieldPreimageLengthStep02ArgsSchema);

/** `step_03.State`, the constant-size terminal input. */
export const FieldPreimageLengthStateSchema = Data.Object({
  subject: FieldPreimageLengthVerdictSubjectSchema,
  field_index: Data.Integer(),
  declared_length: Data.Integer(),
  actual_length: Data.Integer(),
});

export type FieldPreimageLengthState = Data.Static<
  typeof FieldPreimageLengthStateSchema
>;
export const FieldPreimageLengthState = asDataType<FieldPreimageLengthState>(
  FieldPreimageLengthStateSchema,
);
export const FieldPreimageLengthStep03DatumSchema = faultProofStepDatumSchema(
  FieldPreimageLengthStateSchema,
);
export const FieldPreimageLengthStep03ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
});
export const FieldPreimageLengthStep03RedeemerSchema =
  faultProofStepRedeemerSchema(FieldPreimageLengthStep03ArgsSchema);
