import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import {
  type FaultProofStepCancel,
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";
import {
  type TransitionFaultProof,
  TransitionFaultProofSchema,
} from "./transition-trace.transition-fault-schema.js";
import {
  TransitionTraceDataSummarySchema,
  TransitionTraceOutputSummariesSchema,
  type TransitionTraceRouteArgs,
  TransitionTraceRouteArgsSchema,
} from "./transition-trace.transition-trace-final-state-schema.js";

/**
 * `StructuredDataCarriage` wire envelope (`Midgard.Lib.StructuredDataCarriage`):
 * - `Constr 0 [data]`: `InlineEvidence`
 * - `Constr 1 [tree]`: `StructuredEvidence` (recursive tree over reference-input inline datums)
 */
export const TransitionTraceStructuredEvidenceSchema = Data.Enum([
  Data.Object({
    InlineEvidence: Data.Object({
      data: Data.Any(),
    }),
  }),
  Data.Object({
    StructuredEvidence: Data.Object({
      tree: Data.Any(),
    }),
  }),
]);

export type TransitionTraceStructuredEvidence = Data.Static<
  typeof TransitionTraceStructuredEvidenceSchema
>;

export const TransitionTraceStructuredEvidence =
  asDataType<TransitionTraceStructuredEvidence>(
    TransitionTraceStructuredEvidenceSchema,
  );

/**
 * Yield final `proof_commitment`:
 * - `Constr 0 [B cborHash]`: legacy CBOR-chunk carriage (`pcarriageOpen`)
 * - `Constr 1 [B structCommit32]`: Wave-1 `StructuredDataCarriage` (`pyieldStructuredCommitment`)
 */
export const TransitionTraceProofCommitmentSchema = Data.Enum([
  Data.Object({
    CborChunksCommitment: Data.Object({
      hash: Data.Bytes(),
    }),
  }),
  Data.Object({
    StructuredCommitment: Data.Object({
      hash: Data.Bytes(),
    }),
  }),
]);

export type TransitionTraceProofCommitment = Data.Static<
  typeof TransitionTraceProofCommitmentSchema
>;

export const TransitionTraceProofCommitment =
  asDataType<TransitionTraceProofCommitment>(
    TransitionTraceProofCommitmentSchema,
  );

/** Extracts the 32-byte commitment digest from legacy `{ hash }` or enum `TransitionTraceProofCommitment`. */
export const transitionTraceProofCommitmentHash = (
  commitment: { readonly hash: string } | TransitionTraceProofCommitment,
): string =>
  "hash" in commitment
    ? commitment.hash
    : "CborChunksCommitment" in commitment
      ? commitment.CborChunksCommitment.hash
      : commitment.StructuredCommitment.hash;

/** Whether a `TransitionTraceProofCommitment` uses Wave-1 `StructuredDataCarriage` (`Constr 1`). */
export const isStructuredTransitionTraceProofCommitment = (
  commitment: TransitionTraceProofCommitment,
): commitment is Extract<
  TransitionTraceProofCommitment,
  { StructuredCommitment: unknown }
> => "StructuredCommitment" in commitment;

/** `route_v1` Arm 1 (`Constr 1 [input_index, output_index, evidence]`). */
export const TransitionTraceRouteStructuredArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  evidence: TransitionTraceStructuredEvidenceSchema,
});

export type TransitionTraceRouteStructuredArgs = Data.Static<
  typeof TransitionTraceRouteStructuredArgsSchema
>;

export const TransitionTraceRouteStructuredArgs =
  asDataType<TransitionTraceRouteStructuredArgs>(
    TransitionTraceRouteStructuredArgsSchema,
  );

/** Two-arm `route_v1` Continue payload: Arm 0 legacy OR Arm 1 `StructuredCarriage`. */
export const TransitionTraceRouteActionSchema = Data.Enum([
  Data.Object({
    LegacyRoute: TransitionTraceRouteArgsSchema,
  }),
  Data.Object({
    StructuredCarriage: TransitionTraceRouteStructuredArgsSchema,
  }),
]);

export type TransitionTraceRouteAction =
  | { readonly LegacyRoute: TransitionTraceRouteArgs }
  | { readonly StructuredCarriage: TransitionTraceRouteStructuredArgs };

export const TransitionTraceRouteCarriedSpendRedeemerSchema =
  faultProofStepRedeemerSchema(TransitionTraceRouteActionSchema);

export type TransitionTraceRouteCarriedSpendRedeemer =
  | { readonly Cancel: FaultProofStepCancel }
  | { readonly Continue: readonly [TransitionTraceRouteAction] };

export const TransitionTraceRouteCarriedSpendRedeemer =
  asDataType<TransitionTraceRouteCarriedSpendRedeemer>(
    TransitionTraceRouteCarriedSpendRedeemerSchema,
  );

/**
 * Direct final (`0, 1, 2, 3, 7`) thread state:
 * - `Constr 0 [hash, header, fault]`: legacy inline `TransitionFaultProof`
 * - `Constr 1 [B headerHash28]`: compact carried state routed by `route_v1` Arm 1
 */
export const TransitionTraceCompactDirectStateSchema = Data.Enum([
  Data.Object({
    InlineProof: TransitionFaultProofSchema,
  }),
  Data.Object({
    CarriedHeaderHash: Data.Object({
      challenged_header_hash: Data.Bytes({ minLength: 28, maxLength: 28 }),
    }),
  }),
]);

export type TransitionTraceCompactDirectState =
  | { readonly InlineProof: TransitionFaultProof }
  | { readonly CarriedHeaderHash: { readonly challenged_header_hash: string } };

export const TransitionTraceCompactDirectState =
  asDataType<TransitionTraceCompactDirectState>(
    TransitionTraceCompactDirectStateSchema,
  );

export const TransitionTraceCarriedDirectStepDatumSchema =
  faultProofStepDatumSchema(TransitionTraceCompactDirectStateSchema);

export type TransitionTraceCarriedDirectStepDatum = {
  readonly fraud_prover: string;
  readonly data: TransitionTraceCompactDirectState | null;
};

export const TransitionTraceCarriedDirectStepDatum =
  asDataType<TransitionTraceCarriedDirectStepDatum>(
    TransitionTraceCarriedDirectStepDatumSchema,
  );

/**
 * L1-event final (`6`) thread state:
 * - `Constr 0 [hash, header, fault]`: legacy inline `TransitionFaultProof`
 * - `Constr 1 [B headerHash28, I witnessTag]`: compact carried state routed by `route_v1` Arm 1
 */
export const TransitionTraceCompactL1EventStateSchema = Data.Enum([
  Data.Object({
    InlineL1EventProof: TransitionFaultProofSchema,
  }),
  Data.Object({
    CarriedL1Event: Data.Object({
      challenged_header_hash: Data.Bytes({ minLength: 28, maxLength: 28 }),
      witness_tag: Data.Integer(),
    }),
  }),
]);

export type TransitionTraceCompactL1EventState =
  | { readonly InlineL1EventProof: TransitionFaultProof }
  | {
      readonly CarriedL1Event: {
        readonly challenged_header_hash: string;
        readonly witness_tag: bigint;
      };
    };

export const TransitionTraceCompactL1EventState =
  asDataType<TransitionTraceCompactL1EventState>(
    TransitionTraceCompactL1EventStateSchema,
  );

export const TransitionTraceCarriedL1EventStepDatumSchema =
  faultProofStepDatumSchema(TransitionTraceCompactL1EventStateSchema);

export type TransitionTraceCarriedL1EventStepDatum = {
  readonly fraud_prover: string;
  readonly data: TransitionTraceCompactL1EventState | null;
};

export const TransitionTraceCarriedL1EventStepDatum =
  asDataType<TransitionTraceCarriedL1EventStepDatum>(
    TransitionTraceCarriedL1EventStepDatumSchema,
  );

/**
 * 21-field yield final state (`accepted_transaction_v1` / `deposit_v1`) accepting both
 * `Constr 0` (`CborChunksCommitment`) and `Constr 1` (`StructuredCommitment`).
 */
export const TransitionTraceStructuredFinalStateSchema = Data.Object({
  kind: Data.Integer(),
  phase: Data.Integer(),
  proof_commitment: TransitionTraceProofCommitmentSchema,
  tx_id: Data.Bytes(),
  inputs_walk: Data.Bytes(),
  outputs_walk: Data.Bytes(),
  output_count: Data.Integer(),
  output_hash: Data.Bytes(),
  output_index: Data.Integer(),
  current_root: Data.Bytes(),
  summaries: TransitionTraceOutputSummariesSchema,
  scan_cbor: Data.Bytes(),
  value_cbor: Data.Bytes(),
  value_start: Data.Integer(),
  value_end: Data.Integer(),
  value_summary: Data.Nullable(TransitionTraceDataSummarySchema),
  descriptor_cbor: Data.Bytes(),
  deposit_index: Data.Integer(),
  deposit_source_cbor: Data.Bytes(),
  deposit_asset_count: Data.Integer(),
  datum_walk: Data.Nullable(Data.Any()),
});

export type TransitionTraceStructuredFinalState = Data.Static<
  typeof TransitionTraceStructuredFinalStateSchema
>;

export const TransitionTraceStructuredProofCommitmentDatumSchema =
  faultProofStepDatumSchema(TransitionTraceStructuredFinalStateSchema);

export type TransitionTraceStructuredProofCommitmentDatum = Data.Static<
  typeof TransitionTraceStructuredProofCommitmentDatumSchema
>;

export const TransitionTraceStructuredProofCommitmentDatum =
  asDataType<TransitionTraceStructuredProofCommitmentDatum>(
    TransitionTraceStructuredProofCommitmentDatumSchema,
  );

/**
 * Direct final (`0, 1, 2, 3, 7`) Continue args when thread state is `Constr 1 [B headerHash28]`:
 * `evidence` sits at field 4 (`finish.arguments[3]` after stripping `input_index`).
 */
export const TransitionTraceCarriedFinalArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  hub_ref_input_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  evidence: TransitionTraceStructuredEvidenceSchema,
});

export type TransitionTraceCarriedFinalArgs = Data.Static<
  typeof TransitionTraceCarriedFinalArgsSchema
>;

export const TransitionTraceCarriedFinalArgs =
  asDataType<TransitionTraceCarriedFinalArgs>(
    TransitionTraceCarriedFinalArgsSchema,
  );

export const TransitionTraceCarriedFinalSpendRedeemerSchema =
  faultProofStepRedeemerSchema(TransitionTraceCarriedFinalArgsSchema);

export type TransitionTraceCarriedFinalSpendRedeemer =
  | { readonly Cancel: FaultProofStepCancel }
  | { readonly Continue: readonly [TransitionTraceCarriedFinalArgs] };

export const TransitionTraceCarriedFinalSpendRedeemer =
  asDataType<TransitionTraceCarriedFinalSpendRedeemer>(
    TransitionTraceCarriedFinalSpendRedeemerSchema,
  );

/**
 * L1-event final (`6`) Continue args when thread state is `Constr 1 [B headerHash28, I wTag]`:
 * `evidence` sits at field 7 (`pat 7 (pconstrFields argsD)`).
 */
export const TransitionTraceCarriedL1EventFinalArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  hub_ref_input_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  event_reference: Data.Object({
    order_index: Data.Integer(),
    external_data_index: Data.Nullable(Data.Integer()),
  }),
  completed_fraud_witness: Data.Any(),
  yield_ref_input_index: Data.Integer(),
  evidence: TransitionTraceStructuredEvidenceSchema,
});

export type TransitionTraceCarriedL1EventFinalArgs = Data.Static<
  typeof TransitionTraceCarriedL1EventFinalArgsSchema
>;

export const TransitionTraceCarriedL1EventFinalArgs =
  asDataType<TransitionTraceCarriedL1EventFinalArgs>(
    TransitionTraceCarriedL1EventFinalArgsSchema,
  );

export const TransitionTraceCarriedL1EventFinalSpendRedeemerSchema =
  faultProofStepRedeemerSchema(TransitionTraceCarriedL1EventFinalArgsSchema);

export type TransitionTraceCarriedL1EventFinalSpendRedeemer =
  | { readonly Cancel: FaultProofStepCancel }
  | { readonly Continue: readonly [TransitionTraceCarriedL1EventFinalArgs] };

export const TransitionTraceCarriedL1EventFinalSpendRedeemer =
  asDataType<TransitionTraceCarriedL1EventFinalSpendRedeemer>(
    TransitionTraceCarriedL1EventFinalSpendRedeemerSchema,
  );

/**
 * Yield final (`4, 5`) Continue args supporting both legacy `List<Int>` and Wave-1
 * `StructuredDataCarriage` (`Constr 0 [data]` | `Constr 1 [tree]`) at field 5 (`proof_carrier`).
 */
export const TransitionTraceCarriedYieldFinalArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  hub_ref_input_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
  yield_ref_input_indices: Data.Array(Data.Integer()),
  proof_carrier: Data.Any(),
  output_ref_indices: Data.Array(Data.Integer()),
  deposit_event_ref_index: Data.Integer(),
  deposit_external_ref_index: Data.Nullable(Data.Integer()),
  deposit_opening: Data.Nullable(Data.Any()),
  completed_fraud_witness: Data.Nullable(Data.Any()),
});

export const TransitionTraceCarriedYieldFinalSpendRedeemerSchema =
  faultProofStepRedeemerSchema(TransitionTraceCarriedYieldFinalArgsSchema);

export type TransitionTraceCarriedYieldFinalSpendRedeemer = Data.Static<
  typeof TransitionTraceCarriedYieldFinalSpendRedeemerSchema
>;

export const TransitionTraceCarriedYieldFinalSpendRedeemer =
  asDataType<TransitionTraceCarriedYieldFinalSpendRedeemer>(
    TransitionTraceCarriedYieldFinalSpendRedeemerSchema,
  );
