import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema, PubKeyHashSchema } from "../common.js";

const ScriptHashSchema = Data.Bytes({ minLength: 28, maxLength: 28 });

/**
 * `ThreadExpiryHeaderV1`: field 2 of every post-Defend validation-trace
 * 3-field `StepDatum`, carried unchanged across every game, resolution,
 * staging, and CEK hop so `thread_expiry_v1` can refund the defender past
 * `started_at + D_case` from any holder (including `data = None`).
 */
export const ThreadExpiryHeaderSchema = Data.Object({
  started_at: Data.Integer(),
  defender_vkh: PubKeyHashSchema,
  thread_expiry_v1: ScriptHashSchema,
});

export type ThreadExpiryHeader = Data.Static<typeof ThreadExpiryHeaderSchema>;

export const ThreadExpiryHeader = asDataType<ThreadExpiryHeader>(
  ThreadExpiryHeaderSchema,
);

export const ValidationMachinePhaseSchema = Data.Enum([
  Data.Literal("CanonicalDecode"),
  Data.Literal("CompactBinding"),
  Data.Literal("StaticLedgerRules"),
  Data.Literal("InputSets"),
  Data.Literal("Signatures"),
  Data.Literal("PhaseANativeScripts"),
  Data.Literal("PhaseAScriptPreconditions"),
  Data.Literal("ResolveInputs"),
  Data.Literal("ScriptSources"),
  Data.Literal("NativeScripts"),
  Data.Literal("ScriptIntegrity"),
  Data.Literal("Cek"),
  Data.Literal("ValueAndMint"),
  Data.Literal("Terminal"),
]);

export const ValidationMachineVerdictSchema = Data.Enum([
  Data.Literal("Pending"),
  Data.Literal("Accepted"),
  Data.Literal("Rejected"),
]);

export const ValidationMachineSourceKindSchema = Data.Enum([
  Data.Literal("Normal"),
  Data.Literal("Forced"),
]);

export const ValidationMachineStateSchema = Data.Object({
  machine_version: Data.Integer(),
  event_key_hash: H32Schema,
  transaction_id: H32Schema,
  transaction_commitment: H32Schema,
  validation_context_hash: H32Schema,
  source_kind: ValidationMachineSourceKindSchema,
  prior_ledger_root: H32Schema,
  phase: ValidationMachinePhaseSchema,
  program_counter: Data.Integer(),
  work_root: H32Schema,
  execution_cpu: Data.Integer(),
  execution_memory: Data.Integer(),
  verdict: ValidationMachineVerdictSchema,
  rejection_code_hash: H32Schema,
});

export type ValidationMachineState = Data.Static<
  typeof ValidationMachineStateSchema
>;

export const ValidationMachineState = asDataType<ValidationMachineState>(
  ValidationMachineStateSchema,
);

export const ValidationTraceProofSchema = Data.Object({
  state_index: Data.Integer(),
  state_hash: H32Schema,
  siblings: Data.Array(H32Schema),
});

export type ValidationTraceProof = Data.Static<
  typeof ValidationTraceProofSchema
>;

export const ValidationTraceProof = asDataType<ValidationTraceProof>(
  ValidationTraceProofSchema,
);

export const ValidationDisputeTurnSchema = Data.Enum([
  Data.Object({
    AwaitingOperator: Data.Object({ midpoint: Data.Integer() }),
  }),
  Data.Object({
    AwaitingChallenger: Data.Object({
      midpoint: Data.Integer(),
      operator_midpoint_hash: H32Schema,
    }),
  }),
  Data.Literal("ReadyForOneStep"),
]);

export const ValidationResolutionStateSchema = Data.Object({
  version: Data.Integer(),
  pre_state: ValidationMachineStateSchema,
  operator_successor_hash: H32Schema,
  challenger_successor_hash: H32Schema,
});

export type ValidationResolutionState = Data.Static<
  typeof ValidationResolutionStateSchema
>;

export const ValidationResolutionState = asDataType<ValidationResolutionState>(
  ValidationResolutionStateSchema,
);

export const ValidationResolutionDatumSchema = Data.Object({
  fraud_prover: PubKeyHashSchema,
  data: Data.Nullable(ValidationResolutionStateSchema),
  expiry_header: ThreadExpiryHeaderSchema,
});

export type ValidationResolutionDatum = Data.Static<
  typeof ValidationResolutionDatumSchema
>;

export const ValidationResolutionDatum = asDataType<ValidationResolutionDatum>(
  ValidationResolutionDatumSchema,
);

export const PreparedValidationResolutionStateSchema = Data.Object({
  version: Data.Integer(),
  resolution: ValidationResolutionStateSchema,
  evidence_hash: H32Schema,
});

export const PreparedValidationResolutionDatumSchema = Data.Object({
  fraud_prover: PubKeyHashSchema,
  data: Data.Nullable(PreparedValidationResolutionStateSchema),
  expiry_header: ThreadExpiryHeaderSchema,
});

export type PreparedValidationResolutionDatum = Data.Static<
  typeof PreparedValidationResolutionDatumSchema
>;

export const PreparedValidationResolutionDatum =
  asDataType<PreparedValidationResolutionDatum>(
    PreparedValidationResolutionDatumSchema,
  );

export const WinningValidationResolutionStateSchema = Data.Object({
  version: Data.Integer(),
});

export const WinningValidationResolutionDatumSchema = Data.Object({
  fraud_prover: PubKeyHashSchema,
  data: Data.Nullable(WinningValidationResolutionStateSchema),
  expiry_header: ThreadExpiryHeaderSchema,
});

export type WinningValidationResolutionDatum = Data.Static<
  typeof WinningValidationResolutionDatumSchema
>;

export const WinningValidationResolutionDatum =
  asDataType<WinningValidationResolutionDatum>(
    WinningValidationResolutionDatumSchema,
  );

export const ValidationOneStepWitnessSchema = Data.Object({
  work_witness_cbor: Data.Bytes(),
  claimed_successor: ValidationMachineStateSchema,
});

export type ValidationOneStepWitness = Data.Static<
  typeof ValidationOneStepWitnessSchema
>;

export const ValidationOneStepWitness = asDataType<ValidationOneStepWitness>(
  ValidationOneStepWitnessSchema,
);
