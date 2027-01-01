/**
 * Input-set-uniqueness fault-proof family (pre-registration): schema twins of
 * `midgard/fraud_proofs/input_set_uniqueness/step_01` / `step_02`.
 *
 * The family convicts an operator-ACCEPTED committed transaction whose
 * intra-transaction input sets violate uniqueness/disjointness — the
 * single-party conversion of the validation machine's InputSets rule
 * (`DuplicateInput`). Step-01 binds the leaf through the counted
 * `transactions_root` and refuses any leaf whose embedded validity scalar is
 * not `TxIsValid`; step-02 opens §2.5 fields 0/1 through the §8.8 door against
 * the carried anchor and concludes on byte equality of two door-authenticated
 * §5.3 items.
 *
 * Deliberately absent from `catalogue.ts` / the category order: like
 * native-script-decoding, this family predates its catalogue registration.
 */
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Constr, Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import { FieldCarriageSchema } from "../native-tx-field-access.js";
import { FieldOpeningSchema } from "./field-opening.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";
import { ProofThreadSubjectSourceSchema } from "./proof-thread-source.js";
import { VerdictSubjectSchema } from "./proof-thread-substrate.js";

export const InputSetUniquenessStep01SourceSchema =
  ProofThreadSubjectSourceSchema;
export const InputSetUniquenessStep01ArgsSchema = Data.Object({
  source: InputSetUniquenessStep01SourceSchema,
});
export const InputSetUniquenessStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(InputSetUniquenessStep01ArgsSchema);
export type InputSetUniquenessStep01SpendRedeemer = Data.Static<
  typeof InputSetUniquenessStep01SpendRedeemerSchema
>;
export const InputSetUniquenessStep01SpendRedeemer =
  asDataType<InputSetUniquenessStep01SpendRedeemer>(
    InputSetUniquenessStep01SpendRedeemerSchema,
  );

/**
 * Mirrors `midgard/fraud_proofs/input_set_uniqueness/step_02.State`: the
 * thread carries the disputed transaction's §2.5 anchor and nothing else.
 */
export const InputSetUniquenessStep02StateSchema = Data.Object({
  bad_tx_id: H32Schema,
});
export type InputSetUniquenessStep02State = Data.Static<
  typeof InputSetUniquenessStep02StateSchema
>;
export const InputSetUniquenessStep02State =
  asDataType<InputSetUniquenessStep02State>(
    InputSetUniquenessStep02StateSchema,
  );

export const InputSetUniquenessStep02DatumSchema = faultProofStepDatumSchema(
  InputSetUniquenessStep02StateSchema,
);
export type InputSetUniquenessStep02Datum = Data.Static<
  typeof InputSetUniquenessStep02DatumSchema
>;
export const InputSetUniquenessStep02Datum =
  asDataType<InputSetUniquenessStep02Datum>(
    InputSetUniquenessStep02DatumSchema,
  );

/**
 * Two-field step-02 state written by `ForcedSource` on `ForcedTxValid`
 * (Direction A on a forced transaction): `[bad_tx_id, source_kind]` with
 * `source_kind = 1`. Legacy one-field `[bad_tx_id]` continues to decode as
 * `source_kind = 0`.
 */
export const InputSetUniquenessForcedStep02StateSchema = Data.Object({
  bad_tx_id: H32Schema,
  source_kind: Data.Integer(),
});
export type InputSetUniquenessForcedStep02State = Data.Static<
  typeof InputSetUniquenessForcedStep02StateSchema
>;
export const InputSetUniquenessForcedStep02State =
  asDataType<InputSetUniquenessForcedStep02State>(
    InputSetUniquenessForcedStep02StateSchema,
  );

export const InputSetUniquenessForcedStep02DatumSchema =
  faultProofStepDatumSchema(InputSetUniquenessForcedStep02StateSchema);
export type InputSetUniquenessForcedStep02Datum = Data.Static<
  typeof InputSetUniquenessForcedStep02DatumSchema
>;
export const InputSetUniquenessForcedStep02Datum =
  asDataType<InputSetUniquenessForcedStep02Datum>(
    InputSetUniquenessForcedStep02DatumSchema,
  );

export type DecodedInputSetUniquenessStep02State = Readonly<{
  bad_tx_id: string;
  source_kind: 0n | 1n;
}>;

/**
 * Decodes either the legacy 1-field accepted step-02 datum (`[bad_tx_id]`,
 * `source_kind = 0`) or the 2-field forced step-02 datum (`[bad_tx_id,
 * source_kind]`), matching `InputSetUniqueness.hs` (`step_02`).
 */
export const decodeInputSetUniquenessStep02Datum = (
  datumCbor: string,
): Readonly<{
  fraud_prover: string;
  data: DecodedInputSetUniquenessStep02State | null;
}> => {
  const raw = Data.from(datumCbor);
  if (!(raw instanceof Constr) || raw.index !== 0 || raw.fields.length !== 2) {
    throw new Error("input-set-uniqueness step-02 datum is malformed");
  }
  const optState = raw.fields[1];
  if (
    optState instanceof Constr &&
    optState.index === 1 &&
    optState.fields.length === 0
  ) {
    const empty = Data.from(datumCbor, InputSetUniquenessStep02Datum);
    return { fraud_prover: empty.fraud_prover, data: null };
  }
  if (
    !(optState instanceof Constr) ||
    optState.index !== 0 ||
    optState.fields.length !== 1
  ) {
    throw new Error("input-set-uniqueness step-02 state option is malformed");
  }
  const inner = optState.fields[0];
  if (!(inner instanceof Constr) || inner.index !== 0) {
    throw new Error(
      "input-set-uniqueness step-02 state constructor is invalid",
    );
  }
  if (inner.fields.length === 1) {
    const decoded = Data.from(datumCbor, InputSetUniquenessStep02Datum);
    if (decoded.data === null) {
      throw new Error("input-set-uniqueness step-02 state unexpectedly absent");
    }
    return {
      fraud_prover: decoded.fraud_prover,
      data: { bad_tx_id: decoded.data.bad_tx_id, source_kind: 0n },
    };
  }
  if (inner.fields.length === 2) {
    const decoded = Data.from(datumCbor, InputSetUniquenessForcedStep02Datum);
    if (decoded.data === null) {
      throw new Error("input-set-uniqueness step-02 state unexpectedly absent");
    }
    if (decoded.data.source_kind !== 0n && decoded.data.source_kind !== 1n) {
      throw new Error(
        `input-set-uniqueness step-02 source_kind must be 0 or 1; got ${decoded.data.source_kind.toString()}`,
      );
    }
    return {
      fraud_prover: decoded.fraud_prover,
      data: {
        bad_tx_id: decoded.data.bad_tx_id,
        source_kind: decoded.data.source_kind,
      },
    };
  }
  throw new Error(
    `input-set-uniqueness step-02 state expects 1 or 2 fields; got ${inner.fields.length.toString()}`,
  );
};

/**
 * Mirrors `midgard/fraud_proofs/input_set_uniqueness/step_02.Args`.
 * Constructor order is wire format: `DuplicateSpendInputs` 0,
 * `DuplicateReferenceInputs` 1, `SpendReferenceOverlap` 2.
 *
 * All indices name §5.3 **items**, never byte offsets: the door derives item
 * positions arithmetically from the fixed stride and refuses anything outside
 * `0 <= index < count`.
 */
export const InputSetUniquenessStep02ArgsSchema = Data.Enum([
  Data.Object({
    DuplicateSpendInputs: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      first_index: Data.Integer(),
      second_index: Data.Integer(),
      spend_inputs_opening: FieldOpeningSchema,
    }),
  }),
  Data.Object({
    DuplicateReferenceInputs: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      first_index: Data.Integer(),
      second_index: Data.Integer(),
      reference_inputs_opening: FieldOpeningSchema,
    }),
  }),
  Data.Object({
    SpendReferenceOverlap: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      spend_index: Data.Integer(),
      reference_index: Data.Integer(),
      native_tx_compact_cbor: Data.Bytes(),
      spend_inputs_carriage: FieldCarriageSchema,
      reference_inputs_carriage: FieldCarriageSchema,
    }),
  }),
]);
export type InputSetUniquenessStep02Args = Data.Static<
  typeof InputSetUniquenessStep02ArgsSchema
>;
export const InputSetUniquenessStep02Args =
  asDataType<InputSetUniquenessStep02Args>(InputSetUniquenessStep02ArgsSchema);

export const InputSetUniquenessStep02SpendRedeemerSchema =
  faultProofStepRedeemerSchema(InputSetUniquenessStep02ArgsSchema);
export type InputSetUniquenessStep02SpendRedeemer = Data.Static<
  typeof InputSetUniquenessStep02SpendRedeemerSchema
>;
export const InputSetUniquenessStep02SpendRedeemer =
  asDataType<InputSetUniquenessStep02SpendRedeemer>(
    InputSetUniquenessStep02SpendRedeemerSchema,
  );

export const InputSetUniquenessVerdictSubjectSchema = VerdictSubjectSchema;

export const InputSetUniquenessBoundDuplicateInputSchema = Data.Object({
  subject: InputSetUniquenessVerdictSubjectSchema,
  first_field_index: Data.Integer(),
  first_item_index: Data.Integer(),
  second_field_index: Data.Integer(),
  second_item_index: Data.Integer(),
});

export const InputSetUniquenessStep03StateSchema = Data.Object({
  bound: InputSetUniquenessBoundDuplicateInputSchema,
});
export type InputSetUniquenessStep03State = Data.Static<
  typeof InputSetUniquenessStep03StateSchema
>;
export const InputSetUniquenessStep03DatumSchema = faultProofStepDatumSchema(
  InputSetUniquenessStep03StateSchema,
);
export const InputSetUniquenessStep03ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  native_tx_compact_cbor: Data.Bytes(),
  spend_inputs_carriage: FieldCarriageSchema,
  reference_inputs_carriage: FieldCarriageSchema,
});
export const InputSetUniquenessStep03SpendRedeemerSchema =
  faultProofStepRedeemerSchema(InputSetUniquenessStep03ArgsSchema);

export const InputSetUniquenessUniqueScanStateSchema = Data.Object({
  bound: InputSetUniquenessBoundDuplicateInputSchema,
  spend_count: Data.Integer(),
  reference_count: Data.Integer(),
  spend_cursor: Data.Integer(),
  reference_cursor: Data.Integer(),
  previous_item: Data.Bytes(),
  next_expected_script_hash: Data.Bytes({ minLength: 28, maxLength: 28 }),
  checkpoint_hash: H32Schema,
});
export const InputSetUniquenessStep04DatumSchema = faultProofStepDatumSchema(
  InputSetUniquenessUniqueScanStateSchema,
);
export const InputSetUniquenessStep04ArgsSchema = Data.Enum([
  Data.Object({
    Advance: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      native_tx_compact_cbor: Data.Bytes(),
      spend_inputs_carriage: FieldCarriageSchema,
      reference_inputs_carriage: FieldCarriageSchema,
    }),
  }),
  Data.Object({
    Finalize: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
    }),
  }),
]);
export const InputSetUniquenessStep04SpendRedeemerSchema =
  faultProofStepRedeemerSchema(InputSetUniquenessStep04ArgsSchema);

/**
 * Arm 2 of `input_set_uniqueness/step_04` (`ItemDistinct`): proves in O(1)
 * that the two in-range coordinates accused by a forced `DuplicateInput`
 * rejection hold byte-unequal out-ref items, without scanning the input union.
 *
 * Kept alongside the 2-arm `InputSetUniquenessStep04ArgsSchema` while the
 * tracked CIP-57 `blueprint-schema.json` declares 2 arms.
 */
export const InputSetUniquenessStep04ItemDistinctArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  native_tx_compact_cbor: Data.Bytes(),
  field1_carriage: FieldCarriageSchema,
  field2_carriage: FieldCarriageSchema,
});
export type InputSetUniquenessStep04ItemDistinctArgs = Data.Static<
  typeof InputSetUniquenessStep04ItemDistinctArgsSchema
>;

export const InputSetUniquenessStep04FullArgsSchema = Data.Enum([
  Data.Object({
    Advance: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      native_tx_compact_cbor: Data.Bytes(),
      spend_inputs_carriage: FieldCarriageSchema,
      reference_inputs_carriage: FieldCarriageSchema,
    }),
  }),
  Data.Object({
    Finalize: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
    }),
  }),
  Data.Object({
    ItemDistinct: InputSetUniquenessStep04ItemDistinctArgsSchema,
  }),
]);
export type InputSetUniquenessStep04FullArgs = Data.Static<
  typeof InputSetUniquenessStep04FullArgsSchema
>;
export const InputSetUniquenessStep04FullArgs =
  asDataType<InputSetUniquenessStep04FullArgs>(
    InputSetUniquenessStep04FullArgsSchema,
  );

export const InputSetUniquenessStep04FullSpendRedeemerSchema =
  faultProofStepRedeemerSchema(InputSetUniquenessStep04FullArgsSchema);
export type InputSetUniquenessStep04FullSpendRedeemer = Data.Static<
  typeof InputSetUniquenessStep04FullSpendRedeemerSchema
>;
export const InputSetUniquenessStep04FullSpendRedeemer =
  asDataType<InputSetUniquenessStep04FullSpendRedeemer>(
    InputSetUniquenessStep04FullSpendRedeemerSchema,
  );
