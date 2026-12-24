import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import { HeaderSchema } from "../ledger-state.js";
import { ForcedLeafMembershipV1Schema } from "../transition-trace.js";
import { CommittedFieldClaimSchema } from "./canonical-decodability.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  NativeTxInclusionCarriageSchema,
} from "./native.js";
import { VerdictSubjectSchema } from "./proof-thread-substrate.js";

const indexedConstructorObject = <T extends ReturnType<typeof Data.Object>>(
  index: number,
  schema: T,
): T =>
  ({
    ...schema,
    anyOf: [
      { ...(schema.anyOf as readonly Record<string, unknown>[])[0], index },
    ],
  }) as unknown as T;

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
export const FieldPreimageLengthStep02OversizedBlake2bStateSchema = Data.Object(
  {
    subject: FieldPreimageLengthVerdictSubjectSchema,
    field_index: Data.Integer(),
    declared_length: Data.Integer(),
    expected_commitment: H32Schema,
    chaining_value: Data.Bytes({ minLength: 64, maxLength: 64 }),
    cursor: Data.Integer(),
    total_length: Data.Integer(),
  },
);
export type FieldPreimageLengthStep02OversizedBlake2bState = Data.Static<
  typeof FieldPreimageLengthStep02OversizedBlake2bStateSchema
>;

export const FieldPreimageLengthStep02StateSchema = Data.Enum([
  Data.Object({
    BoundSource: Data.Object({
      subject: FieldPreimageLengthVerdictSubjectSchema,
      source_cbor: Data.Bytes(),
    }),
  }),
  Data.Literal("PendingForced"),
  Data.Object({
    OversizedBlake2bState: FieldPreimageLengthStep02OversizedBlake2bStateSchema,
  }),
]);
export type FieldPreimageLengthStep02State = Data.Static<
  typeof FieldPreimageLengthStep02StateSchema
>;
export const FieldPreimageLengthStep02DatumSchema = faultProofStepDatumSchema(
  FieldPreimageLengthStep02StateSchema,
);
export type FieldPreimageLengthStep02Datum = Data.Static<
  typeof FieldPreimageLengthStep02DatumSchema
>;
export const FieldPreimageLengthStep02Datum =
  asDataType<FieldPreimageLengthStep02Datum>(
    FieldPreimageLengthStep02DatumSchema,
  );

/** Mirrors `midgard/fraud_proofs/field_preimage_length_mismatch/step_02_accepted/Args`. */
export const FieldPreimageLengthStep02AcceptedArgsSchema = Data.Enum([
  Data.Object({
    AuthenticateAccepted: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      claim: CommittedFieldClaimSchema,
    }),
  }),
  Data.Object({
    ProveOversizedAccepted: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      field_index: Data.Integer(),
      total_length: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  }),
]);
export type FieldPreimageLengthStep02AcceptedArgs = Data.Static<
  typeof FieldPreimageLengthStep02AcceptedArgsSchema
>;
export const FieldPreimageLengthStep02AcceptedRedeemerSchema =
  faultProofStepRedeemerSchema(FieldPreimageLengthStep02AcceptedArgsSchema);

/** Mirrors `midgard/fraud_proofs/field_preimage_length_mismatch/step_02_accepted/ProveOversizedAcceptedStep` (Constr 1, 3 fields). */
export const FieldPreimageLengthStep02AcceptedOversizedStepArgsSchema =
  indexedConstructorObject(
    1,
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  );
export type FieldPreimageLengthStep02AcceptedOversizedStepArgs = Data.Static<
  typeof FieldPreimageLengthStep02AcceptedOversizedStepArgsSchema
>;
export const FieldPreimageLengthStep02AcceptedOversizedStepRedeemerSchema =
  faultProofStepRedeemerSchema(
    FieldPreimageLengthStep02AcceptedOversizedStepArgsSchema,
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

/**
 * Mirrors `field_preimage_length_mismatch/step_02_forced` Arm 3
 * (`ProveOversizedForced` Start from `PendingForced`, `Constr 3`, 7 fields).
 */
export const FieldPreimageLengthStep02ForcedOversizedStartArgsSchema =
  indexedConstructorObject(
    3,
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      membership: FieldPreimageLengthForcedMembershipSchema,
      field_index: Data.Integer(),
      total_length: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  );
export type FieldPreimageLengthStep02ForcedOversizedStartArgs = Data.Static<
  typeof FieldPreimageLengthStep02ForcedOversizedStartArgsSchema
>;
export const FieldPreimageLengthStep02ForcedOversizedStartRedeemerSchema =
  faultProofStepRedeemerSchema(
    FieldPreimageLengthStep02ForcedOversizedStartArgsSchema,
  );

/**
 * Mirrors `field_preimage_length_mismatch/step_02_forced` Arm 3
 * (`ProveOversizedForced` Step from `OversizedBlake2bState`, `Constr 3`, 3 fields).
 */
export const FieldPreimageLengthStep02ForcedOversizedStepArgsSchema =
  indexedConstructorObject(
    3,
    Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      batch_bytes: Data.Bytes(),
    }),
  );
export type FieldPreimageLengthStep02ForcedOversizedStepArgs = Data.Static<
  typeof FieldPreimageLengthStep02ForcedOversizedStepArgsSchema
>;
export const FieldPreimageLengthStep02ForcedOversizedStepRedeemerSchema =
  faultProofStepRedeemerSchema(
    FieldPreimageLengthStep02ForcedOversizedStepArgsSchema,
  );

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
