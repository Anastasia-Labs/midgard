import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";

import {
  H32Schema,
  OutputReferenceSchema,
  PubKeyHashSchema,
} from "../common.js";
import {
  EventKeySchema,
  EventToStepValueSchema,
  ForcedInclusionTxV1Schema,
  HeaderSchema,
  L2TransactionSourceSchema,
  TransitionStepSchema,
} from "../ledger-state.js";
import { rootMembershipProofSchema } from "../transition-trace.js";
import { ValidationAuxiliaryWitnessSchema } from "./validation-auxiliary-witness.js";
import {
  ValidationMachineStateSchema,
  ValidationOneStepWitnessSchema,
  ValidationTraceProofSchema,
} from "./validation-dispute.validation-machine-phase-schema.js";

export const ValidationOneStepEvidenceSchema = Data.Object({
  transition: ValidationOneStepWitnessSchema,
  auxiliary: ValidationAuxiliaryWitnessSchema,
});

export type ValidationOneStepEvidence = Data.Static<
  typeof ValidationOneStepEvidenceSchema
>;

export const ValidationOneStepEvidence = asDataType<ValidationOneStepEvidence>(
  ValidationOneStepEvidenceSchema,
);

const ValidationTransitionStepMembershipSchema = rootMembershipProofSchema(
  Data.Integer(),
  TransitionStepSchema,
);

const ValidationEventToStepMembershipSchema = rootMembershipProofSchema(
  EventKeySchema,
  EventToStepValueSchema,
);

const ForcedValidationSourceMembershipSchema = rootMembershipProofSchema(
  OutputReferenceSchema,
  ForcedInclusionTxV1Schema,
);

const NormalValidationSourceMembershipSchema = rootMembershipProofSchema(
  H32Schema,
  L2TransactionSourceSchema,
);

export const ValidationSourceMembershipSchema = Data.Enum([
  Data.Object({
    ForcedValidationSource: Data.Object({
      membership: ForcedValidationSourceMembershipSchema,
    }),
  }),
  Data.Object({
    NormalValidationSource: Data.Object({
      membership: NormalValidationSourceMembershipSchema,
    }),
  }),
]);

export const ValidationClaimWitnessSchema = Data.Object({
  version: Data.Integer(),
  transition_step_membership: ValidationTransitionStepMembershipSchema,
  event_to_step_membership: ValidationEventToStepMembershipSchema,
  source_membership: ValidationSourceMembershipSchema,
});

export type ValidationClaimWitness = Data.Static<
  typeof ValidationClaimWitnessSchema
>;

export const ValidationClaimWitness = asDataType<ValidationClaimWitness>(
  ValidationClaimWitnessSchema,
);

export const PendingValidationClaimSchema = Data.Object({
  challenged_header_hash: Data.Bytes({ minLength: 28, maxLength: 28 }),
  challenged_header: HeaderSchema,
  claim: ValidationClaimWitnessSchema,
  // The challenger's trace root over states `0..step_count`.
  challenger_root: H32Schema,
  // S: the challenger's step count.
  step_count: Data.Integer(),
  // The challenged block's state-queue `block_time`, read at Open.
  // VerifySource's open guard runs from it.
  block_end: Data.Integer(),
});

export const PendingValidationClaimDatumSchema = Data.Object({
  fraud_prover: PubKeyHashSchema,
  data: Data.Nullable(PendingValidationClaimSchema),
});

export type PendingValidationClaimDatum = Data.Static<
  typeof PendingValidationClaimDatumSchema
>;

export const PendingValidationClaimDatum =
  asDataType<PendingValidationClaimDatum>(PendingValidationClaimDatumSchema);

export const cancelActionSchema = Data.Object({
  Cancel: Data.Object({
    input_index: Data.Integer(),
    computation_thread_mint_redeemer_index: Data.Integer(),
  }),
});

// These action types each have one Aiken constructor. Lucid unwraps a
// one-member Data.Enum, so model the constructor fields as a record; Data.Object
// still emits the required constructor-0 wire shape.
export const ValidationDisputeOpenActionSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  hub_ref_input_index: Data.Integer(),
  state_queue_node_ref_input_index: Data.Integer(),
  claim: ValidationClaimWitnessSchema,
  challenger_root: H32Schema,
  step_count: Data.Integer(),
});

export const ValidationDisputeOpenSpendRedeemerSchema = Data.Enum([
  cancelActionSchema,
  Data.Object({
    Continue: Data.Tuple([ValidationDisputeOpenActionSchema]),
  }),
]);

export type ValidationDisputeOpenSpendRedeemer = Data.Static<
  typeof ValidationDisputeOpenSpendRedeemerSchema
>;

export const ValidationDisputeOpenSpendRedeemer =
  asDataType<ValidationDisputeOpenSpendRedeemer>(
    ValidationDisputeOpenSpendRedeemerSchema,
  );

export const ValidationSourceActionSchema = Data.Object({
  input_index: Data.Integer(),
  // The case output.
  output_index: Data.Integer(),
  // The challenger's claimed state at its step count S, and its leaf under
  // the challenger's trace root.
  challenger_terminal: ValidationMachineStateSchema,
  challenger_terminal_proof: ValidationTraceProofSchema,
});

export const ValidationSourceSpendRedeemerSchema = Data.Enum([
  cancelActionSchema,
  Data.Object({ Continue: Data.Tuple([ValidationSourceActionSchema]) }),
]);

export type ValidationSourceSpendRedeemer = Data.Static<
  typeof ValidationSourceSpendRedeemerSchema
>;

export const ValidationSourceSpendRedeemer =
  asDataType<ValidationSourceSpendRedeemer>(
    ValidationSourceSpendRedeemerSchema,
  );

export const ValidationGameActionSchema = Data.Enum([
  Data.Object({
    RevealOperator: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      proof: ValidationTraceProofSchema,
    }),
  }),
  Data.Object({
    RevealChallenger: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      proof: ValidationTraceProofSchema,
    }),
  }),
  Data.Object({
    EnterResolution: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
    }),
  }),
  Data.Object({
    EnterChallengerTimeout: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
    }),
  }),
]);

export const ValidationGameSpendRedeemerSchema = Data.Enum([
  cancelActionSchema,
  Data.Object({ Continue: Data.Tuple([ValidationGameActionSchema]) }),
]);

export type ValidationGameSpendRedeemer = Data.Static<
  typeof ValidationGameSpendRedeemerSchema
>;

export const ValidationGameSpendRedeemer =
  asDataType<ValidationGameSpendRedeemer>(ValidationGameSpendRedeemerSchema);

// Gap A: the successor hashes come from the dispute datum, so the evidence is
// the agreed pre-state alone.
export const ValidationBoundaryEvidenceSchema = Data.Object({
  pre_state: ValidationMachineStateSchema,
});

export const ValidationBoundaryActionSchema = Data.Enum([
  Data.Object({
    PrepareResolution: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      resolver_index: Data.Integer(),
      evidence: ValidationBoundaryEvidenceSchema,
    }),
  }),
  Data.Object({
    AwardTerminalPadding: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      terminal_state: ValidationMachineStateSchema,
    }),
  }),
]);

export const ValidationBoundarySpendRedeemerSchema = Data.Enum([
  cancelActionSchema,
  Data.Object({ Continue: Data.Tuple([ValidationBoundaryActionSchema]) }),
]);
