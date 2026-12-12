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

export const NonExistentInputStep01SourceSchema =
  ProofThreadSubjectSourceSchema;
export const NonExistentInputForcedSourcePayloadSchema =
  ProofThreadForcedSourcePayloadSchema;

export const NonExistentInputStep01ArgsSchema = Data.Object({
  source: NonExistentInputStep01SourceSchema,
});

export const NonExistentInputStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NonExistentInputStep01ArgsSchema);
export type NonExistentInputStep01SpendRedeemer = Data.Static<
  typeof NonExistentInputStep01SpendRedeemerSchema
>;
export const NonExistentInputStep01SpendRedeemer =
  asDataType<NonExistentInputStep01SpendRedeemer>(
    NonExistentInputStep01SpendRedeemerSchema,
  );

// ## Steps 02-04 — select the bad input, then prove it is absent from the
// block's prev ledger and was not produced within the block
//
// `missing_input` is committed as a `MidgardTxInput` (Constr 0 [tx_id, index]),
// which is byte-identical to the aiken `OutputReference` the validator threads
// through. The on-chain non-membership key, however, is the node's
// `CML.TransactionInput` CBOR, produced by `encode_midgard_tx_input` — not this
// datum encoding.

export const NonExistentInputStep02ThreadStateSchema =
  InputExistenceSourceStateSchema;

export const NonExistentInputStep02ThreadDatumSchema =
  faultProofStepDatumSchema(NonExistentInputStep02ThreadStateSchema);
export type NonExistentInputStep02ThreadDatum = Data.Static<
  typeof NonExistentInputStep02ThreadDatumSchema
>;
export const NonExistentInputStep02ThreadDatum =
  asDataType<NonExistentInputStep02ThreadDatum>(
    NonExistentInputStep02ThreadDatumSchema,
  );

export const NonExistentInputStep02ThreadArgsSchema =
  InputExistenceSelectArgsSchema;

export const NonExistentInputStep02ThreadSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NonExistentInputStep02ThreadArgsSchema);
export type NonExistentInputStep02ThreadSpendRedeemer = Data.Static<
  typeof NonExistentInputStep02ThreadSpendRedeemerSchema
>;
export const NonExistentInputStep02ThreadSpendRedeemer =
  asDataType<NonExistentInputStep02ThreadSpendRedeemer>(
    NonExistentInputStep02ThreadSpendRedeemerSchema,
  );

export const NonExistentInputStep03ThreadStateSchema =
  InputExistenceSelectedStateSchema;

export const NonExistentInputStep03ThreadDatumSchema =
  faultProofStepDatumSchema(NonExistentInputStep03ThreadStateSchema);
export type NonExistentInputStep03ThreadDatum = Data.Static<
  typeof NonExistentInputStep03ThreadDatumSchema
>;
export const NonExistentInputStep03ThreadDatum =
  asDataType<NonExistentInputStep03ThreadDatum>(
    NonExistentInputStep03ThreadDatumSchema,
  );

export const NonExistentInputStep03ThreadArgsSchema =
  InputExistencePreStateArgsSchema;

export const NonExistentInputStep03ThreadSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NonExistentInputStep03ThreadArgsSchema);
export type NonExistentInputStep03ThreadSpendRedeemer = Data.Static<
  typeof NonExistentInputStep03ThreadSpendRedeemerSchema
>;
export const NonExistentInputStep03ThreadSpendRedeemer =
  asDataType<NonExistentInputStep03ThreadSpendRedeemer>(
    NonExistentInputStep03ThreadSpendRedeemerSchema,
  );

export const NonExistentInputStep04ThreadStateSchema =
  InputExistenceLedgerStateSchema;

export const NonExistentInputStep04ThreadDatumSchema =
  faultProofStepDatumSchema(NonExistentInputStep04ThreadStateSchema);
export type NonExistentInputStep04ThreadDatum = Data.Static<
  typeof NonExistentInputStep04ThreadDatumSchema
>;
export const NonExistentInputStep04ThreadDatum =
  asDataType<NonExistentInputStep04ThreadDatum>(
    NonExistentInputStep04ThreadDatumSchema,
  );

export const NonExistentInputStep04ThreadArgsSchema =
  InputExistenceTerminalArgsSchema;

export const NonExistentInputStep04ThreadSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NonExistentInputStep04ThreadArgsSchema);
export type NonExistentInputStep04ThreadSpendRedeemer = Data.Static<
  typeof NonExistentInputStep04ThreadSpendRedeemerSchema
>;
export const NonExistentInputStep04ThreadSpendRedeemer =
  asDataType<NonExistentInputStep04ThreadSpendRedeemer>(
    NonExistentInputStep04ThreadSpendRedeemerSchema,
  );
