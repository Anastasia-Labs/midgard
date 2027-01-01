/**
 * `withdrawn-reference-input` family — off-chain schema twins.
 *
 * Proves a committed transaction references an input that the same block's
 * counted withdrawals root commits a **valid** L2 withdrawal for (the
 * spec's WITHDRAWN-REFERENCE-INPUT violation). Three steps: native-tx binding, §8.8 field-1
 * opening, then a counted-root withdrawal membership check against the
 * header's own `withdrawals_root`.
 *
 * Violation: `withdrawn-reference-input`.
 * Catalogue category: `withdrawnReferenceInput` (`00000010`, registered in
 * `fraud-proof/catalogue.ts`).
 *
 * Every schema below mirrors an Aiken type in
 * `onchain/aiken/lib/midgard/fraud-proofs/withdrawn-reference-input/
 * step-0{1,2,3}.ak` field for field and constructor index for constructor
 * index.
 */
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import { WithdrawalSourceMembershipProofSchema } from "../transition-trace.js";
import { FieldOpeningSchema } from "./field-opening.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
  MidgardTxInputSchema,
  NativeTxInclusionArgsSchema,
  NativeTxInclusionCarriageSchema,
} from "./native.js";

/** Normative violation identifier. */
export const WITHDRAWN_REFERENCE_INPUT_VIOLATION_ID =
  "withdrawn-reference-input" as const;

// ## Step 01 — verify inclusion of the bad transaction
//
// The step-01 UTxO is the initialized fraud proof (its `data` is `None`), so
// it is read with the generic computation-thread step datum. The Continue arm
// carries `NativeTxInclusionCarriage` (`RedeemerCarriedInclusion` or
// `PublishedChunkInclusion`), matching `WithdrawnInput.hs` (`nativeTxStep`).

// Legacy blueprint-parity step-01 redeemer (bare `NativeTxInclusionArgs`),
// retained alongside the carried companion schema while the tracked CIP-57
// `blueprint-schema.json` declares bare `NativeTxInclusionArgs`.
export const WithdrawnReferenceInputStep01ArgsSchema =
  NativeTxInclusionArgsSchema;
export const WithdrawnReferenceInputTxInclusionArgsSchema =
  NativeTxInclusionArgsSchema;

export const WithdrawnReferenceInputStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnReferenceInputStep01ArgsSchema);
export type WithdrawnReferenceInputStep01SpendRedeemer = Data.Static<
  typeof WithdrawnReferenceInputStep01SpendRedeemerSchema
>;
export const WithdrawnReferenceInputStep01SpendRedeemer =
  asDataType<WithdrawnReferenceInputStep01SpendRedeemer>(
    WithdrawnReferenceInputStep01SpendRedeemerSchema,
  );

// Carried step-01 redeemer matching Wave-1 Plutarch `WithdrawnInput.hs`
// (`nativeTxStep` over `NativeTxInclusionCarriage`).
export const WithdrawnReferenceInputStep01CarriedArgsSchema =
  NativeTxInclusionCarriageSchema;
export const WithdrawnReferenceInputStep01CarriedSpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnReferenceInputStep01CarriedArgsSchema);
export type WithdrawnReferenceInputStep01CarriedSpendRedeemer = Data.Static<
  typeof WithdrawnReferenceInputStep01CarriedSpendRedeemerSchema
>;
export const WithdrawnReferenceInputStep01CarriedSpendRedeemer =
  asDataType<WithdrawnReferenceInputStep01CarriedSpendRedeemer>(
    WithdrawnReferenceInputStep01CarriedSpendRedeemerSchema,
  );

// ## Step 02 — open the reference-inputs preimage and select the bad input

/**
 * Mirrors `midgard/fraud_proofs/withdrawn_reference_input/step_02.State`:
 * the §2.5 anchor plus the header's counted withdrawals commitment (root and
 * count travel together so step-03 can unwrap the counted root).
 */
export const WithdrawnReferenceInputStep02StateSchema = Data.Object({
  bad_tx_id: H32Schema,
  blocks_withdrawals_root: H32Schema,
  blocks_withdrawal_count: Data.Integer(),
});
export type WithdrawnReferenceInputStep02State = Data.Static<
  typeof WithdrawnReferenceInputStep02StateSchema
>;
export const WithdrawnReferenceInputStep02State =
  asDataType<WithdrawnReferenceInputStep02State>(
    WithdrawnReferenceInputStep02StateSchema,
  );

export const WithdrawnReferenceInputStep02DatumSchema =
  faultProofStepDatumSchema(WithdrawnReferenceInputStep02StateSchema);
export type WithdrawnReferenceInputStep02Datum = Data.Static<
  typeof WithdrawnReferenceInputStep02DatumSchema
>;
export const WithdrawnReferenceInputStep02Datum =
  asDataType<WithdrawnReferenceInputStep02Datum>(
    WithdrawnReferenceInputStep02DatumSchema,
  );

/**
 * Mirrors `midgard/fraud_proofs/withdrawn_reference_input/step_02.Args`.
 * Field 1, not field 0 — the index is a literal at the on-chain call site,
 * and the same fixed-stride reader serves both input fields.
 */
export const WithdrawnReferenceInputStep02ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  reference_inputs_opening: FieldOpeningSchema,
  bad_reference_input_index: Data.Integer(),
});

export const WithdrawnReferenceInputStep02SpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnReferenceInputStep02ArgsSchema);
export type WithdrawnReferenceInputStep02SpendRedeemer = Data.Static<
  typeof WithdrawnReferenceInputStep02SpendRedeemerSchema
>;
export const WithdrawnReferenceInputStep02SpendRedeemer =
  asDataType<WithdrawnReferenceInputStep02SpendRedeemer>(
    WithdrawnReferenceInputStep02SpendRedeemerSchema,
  );

// ## Step 03 — prove a valid committed withdrawal spent the referenced input
//
// The redeemer carries a full `RootMembershipProof<WithdrawalId,
// WithdrawalInfo>` (the SDK's `WithdrawalSourceMembershipProofSchema`). The
// validator hashes `cbor.serialise(key)`/`cbor.serialise(value)`, so any MPF
// leaf offchain MUST be built with `committedWithdrawalKeyBytesV1` /
// `committedWithdrawalValueBytesV1` (aiken-canonical bytes) — node-canonical
// CBOR of the same Plutus data builds roots the validator can never verify.

export const WithdrawnReferenceInputStep03StateSchema = Data.Object({
  missing_reference_input: MidgardTxInputSchema,
  blocks_withdrawals_root: H32Schema,
  blocks_withdrawal_count: Data.Integer(),
});
export type WithdrawnReferenceInputStep03State = Data.Static<
  typeof WithdrawnReferenceInputStep03StateSchema
>;
export const WithdrawnReferenceInputStep03State =
  asDataType<WithdrawnReferenceInputStep03State>(
    WithdrawnReferenceInputStep03StateSchema,
  );

export const WithdrawnReferenceInputStep03DatumSchema =
  faultProofStepDatumSchema(WithdrawnReferenceInputStep03StateSchema);
export type WithdrawnReferenceInputStep03Datum = Data.Static<
  typeof WithdrawnReferenceInputStep03DatumSchema
>;
export const WithdrawnReferenceInputStep03Datum =
  asDataType<WithdrawnReferenceInputStep03Datum>(
    WithdrawnReferenceInputStep03DatumSchema,
  );

export const WithdrawnReferenceInputStep03ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  withdrawal_membership: WithdrawalSourceMembershipProofSchema,
});
export type WithdrawnReferenceInputStep03Args = Data.Static<
  typeof WithdrawnReferenceInputStep03ArgsSchema
>;
export const WithdrawnReferenceInputStep03Args =
  asDataType<WithdrawnReferenceInputStep03Args>(
    WithdrawnReferenceInputStep03ArgsSchema,
  );

export const WithdrawnReferenceInputStep03SpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnReferenceInputStep03ArgsSchema);
export type WithdrawnReferenceInputStep03SpendRedeemer = Data.Static<
  typeof WithdrawnReferenceInputStep03SpendRedeemerSchema
>;
export const WithdrawnReferenceInputStep03SpendRedeemer =
  asDataType<WithdrawnReferenceInputStep03SpendRedeemer>(
    WithdrawnReferenceInputStep03SpendRedeemerSchema,
  );

/**
 * `StructuredDataCarriage` envelope accepted by
 * `withdrawn_reference_input/step_03` alongside legacy bare
 * `RootMembershipProof`: `InlineEvidence` (`Constr 0`) or
 * `StructuredEvidence` (`Constr 1 [tree]`) resolved from reference inputs.
 */
export const WithdrawnReferenceInputWithdrawalMembershipCarriageSchema =
  Data.Enum([
    Data.Object({
      InlineEvidence: Data.Object({
        value: WithdrawalSourceMembershipProofSchema,
      }),
    }),
    Data.Object({
      StructuredEvidence: Data.Object({ tree: Data.Any() }),
    }),
  ]);
export type WithdrawnReferenceInputWithdrawalMembershipCarriage = Data.Static<
  typeof WithdrawnReferenceInputWithdrawalMembershipCarriageSchema
>;
export const WithdrawnReferenceInputWithdrawalMembershipCarriage =
  asDataType<WithdrawnReferenceInputWithdrawalMembershipCarriage>(
    WithdrawnReferenceInputWithdrawalMembershipCarriageSchema,
  );

export const WithdrawnReferenceInputStep03CarriedArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  withdrawal_membership:
    WithdrawnReferenceInputWithdrawalMembershipCarriageSchema,
});
export type WithdrawnReferenceInputStep03CarriedArgs = Data.Static<
  typeof WithdrawnReferenceInputStep03CarriedArgsSchema
>;
export const WithdrawnReferenceInputStep03CarriedArgs =
  asDataType<WithdrawnReferenceInputStep03CarriedArgs>(
    WithdrawnReferenceInputStep03CarriedArgsSchema,
  );

export const WithdrawnReferenceInputStep03CarriedSpendRedeemerSchema =
  faultProofStepRedeemerSchema(WithdrawnReferenceInputStep03CarriedArgsSchema);
export type WithdrawnReferenceInputStep03CarriedSpendRedeemer = Data.Static<
  typeof WithdrawnReferenceInputStep03CarriedSpendRedeemerSchema
>;
export const WithdrawnReferenceInputStep03CarriedSpendRedeemer =
  asDataType<WithdrawnReferenceInputStep03CarriedSpendRedeemer>(
    WithdrawnReferenceInputStep03CarriedSpendRedeemerSchema,
  );
