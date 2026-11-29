/**
 * Thread state carries the §2.5 anchor rather than a per-field collection
 * commitment, and a step redeemer carries a `FieldOpeningV1` rather than a
 * reproduced `..._preimage: List<…>`; see
 * `docs/fault-proofs/decisions/0001-reference-input-field-evidence.md`.
 */
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import {
  InputExistenceLedgerStateSchema,
  InputExistencePreStateArgsSchema,
  InputExistenceSelectArgsSchema,
  InputExistenceSelectedStateSchema,
  InputExistenceSourceStateSchema,
  InputExistenceTerminalArgsSchema,
} from "./input-existence.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";
import {
  ProofThreadForcedSourcePayloadSchema,
  ProofThreadSubjectSourceSchema,
} from "./proof-thread-source.js";

// ## Step 01 — verify inclusion of the bad transaction
//
// The step-01 UTxO is the initialized fraud proof (its `data` is `None`), so it
// is read with the generic computation-thread step datum. Spending it requires
// only the native-tx inclusion redeemer; the produced UTxO carries step-02.

export const NoReferenceInputStep01SourceSchema =
  ProofThreadSubjectSourceSchema;
export const NoReferenceInputForcedSourcePayloadSchema =
  ProofThreadForcedSourcePayloadSchema;

export const NoReferenceInputStep01ArgsSchema = Data.Object({
  source: NoReferenceInputStep01SourceSchema,
});

export const NoReferenceInputStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep01ArgsSchema);
export type NoReferenceInputStep01SpendRedeemer = Data.Static<
  typeof NoReferenceInputStep01SpendRedeemerSchema
>;
export const NoReferenceInputStep01SpendRedeemer =
  asDataType<NoReferenceInputStep01SpendRedeemer>(
    NoReferenceInputStep01SpendRedeemerSchema,
  );

// ## Step 02 — provide the reference-inputs preimage and select the bad input

/**
 * Mirrors `midgard/fraud_proofs/no_reference_input/step_02.Args`. Field 1, not
 * field 0 — the index is a literal at the on-chain call site, and §4 has no
 * domain separation that would make the two distinguishable by hash alone.
 */
export const NoReferenceInputStep02ArgsSchema = InputExistenceSelectArgsSchema;

export const NoReferenceInputStep02SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep02ArgsSchema);

// ## Step 03 — prove the missing reference input is absent from the block's
// prev ledger
//
// `missing_reference_input` is committed as a `MidgardTxInput`
// (Constr 0 [tx_id, index]), which is byte-identical to the aiken
// `OutputReference` the validator threads through. The on-chain non-membership
// key, however, is the node's `CML.TransactionInput` CBOR, produced by
// `encode_midgard_tx_input` — not this datum encoding.

export const NoReferenceInputStep03ArgsSchema =
  InputExistencePreStateArgsSchema;

export const NoReferenceInputStep03SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep03ArgsSchema);

// ## Step 04 — prove the missing reference input was not produced within the
// block

export const NoReferenceInputStep04ArgsSchema =
  InputExistenceTerminalArgsSchema;

export const NoReferenceInputStep04SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep04ArgsSchema);

export const NoReferenceInputStep02ThreadStateSchema =
  InputExistenceSourceStateSchema;

export const NoReferenceInputStep02ThreadDatumSchema =
  faultProofStepDatumSchema(NoReferenceInputStep02ThreadStateSchema);
export type NoReferenceInputStep02ThreadDatum = Data.Static<
  typeof NoReferenceInputStep02ThreadDatumSchema
>;
export const NoReferenceInputStep02ThreadDatum =
  asDataType<NoReferenceInputStep02ThreadDatum>(
    NoReferenceInputStep02ThreadDatumSchema,
  );

export const NoReferenceInputStep02ThreadArgsSchema =
  InputExistenceSelectArgsSchema;

export const NoReferenceInputStep02ThreadSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep02ThreadArgsSchema);
export type NoReferenceInputStep02ThreadSpendRedeemer = Data.Static<
  typeof NoReferenceInputStep02ThreadSpendRedeemerSchema
>;
export const NoReferenceInputStep02ThreadSpendRedeemer =
  asDataType<NoReferenceInputStep02ThreadSpendRedeemer>(
    NoReferenceInputStep02ThreadSpendRedeemerSchema,
  );

export const NoReferenceInputStep03ThreadStateSchema =
  InputExistenceSelectedStateSchema;

export const NoReferenceInputStep03ThreadDatumSchema =
  faultProofStepDatumSchema(NoReferenceInputStep03ThreadStateSchema);
export type NoReferenceInputStep03ThreadDatum = Data.Static<
  typeof NoReferenceInputStep03ThreadDatumSchema
>;
export const NoReferenceInputStep03ThreadDatum =
  asDataType<NoReferenceInputStep03ThreadDatum>(
    NoReferenceInputStep03ThreadDatumSchema,
  );

export const NoReferenceInputStep03ThreadArgsSchema =
  InputExistencePreStateArgsSchema;

export const NoReferenceInputStep03ThreadSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep03ThreadArgsSchema);
export type NoReferenceInputStep03ThreadSpendRedeemer = Data.Static<
  typeof NoReferenceInputStep03ThreadSpendRedeemerSchema
>;
export const NoReferenceInputStep03ThreadSpendRedeemer =
  asDataType<NoReferenceInputStep03ThreadSpendRedeemer>(
    NoReferenceInputStep03ThreadSpendRedeemerSchema,
  );

export const NoReferenceInputStep04ThreadStateSchema =
  InputExistenceLedgerStateSchema;

export const NoReferenceInputStep04ThreadDatumSchema =
  faultProofStepDatumSchema(NoReferenceInputStep04ThreadStateSchema);
export type NoReferenceInputStep04ThreadDatum = Data.Static<
  typeof NoReferenceInputStep04ThreadDatumSchema
>;
export const NoReferenceInputStep04ThreadDatum =
  asDataType<NoReferenceInputStep04ThreadDatum>(
    NoReferenceInputStep04ThreadDatumSchema,
  );

export const NoReferenceInputStep04ThreadArgsSchema =
  InputExistenceTerminalArgsSchema;

export const NoReferenceInputStep04ThreadSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NoReferenceInputStep04ThreadArgsSchema);
export type NoReferenceInputStep04ThreadSpendRedeemer = Data.Static<
  typeof NoReferenceInputStep04ThreadSpendRedeemerSchema
>;
export const NoReferenceInputStep04ThreadSpendRedeemer =
  asDataType<NoReferenceInputStep04ThreadSpendRedeemer>(
    NoReferenceInputStep04ThreadSpendRedeemerSchema,
  );
