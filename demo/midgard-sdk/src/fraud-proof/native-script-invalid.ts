/** `native-script-invalid` non-interactive wire types. */
import { buildMidgardBoundedItem } from "@al-ft/midgard-core";
import { Data } from "@lucid-evolution/lucid";

import { H32Schema } from "../common.js";
import { BoundedItemChunkProofSchema } from "../ledger-state.js";
import { FieldOpeningSchema } from "./field-opening.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";
import {
  ProofThreadForcedSourcePayloadSchema,
  ProofThreadSubjectSourceSchema,
} from "./proof-thread-source.js";
import { VerdictSubjectSchema } from "./proof-thread-substrate.js";
import {
  FrontierPeakSchema,
  NativeScriptFrameSchema,
  SignerSetProofSchema,
} from "./validation-auxiliary-witness.js";

export const NATIVE_SCRIPT_INVALID_VIOLATION_ID =
  "native-script-invalid" as const;

/** Exact twin of Plutarch `BoundedItem.pfromBytes # 6 # scriptIdx # item`. */
export const nativeScriptItemCommitment = (
  item: Uint8Array,
  scriptIndex: bigint | number,
): string =>
  buildMidgardBoundedItem({
    fieldIndex: 6,
    itemIndex: Number(scriptIndex),
    bytes: item,
  }).commitment.toString("hex");

export const NativeScriptInvalidVerdictSubjectSchema = VerdictSubjectSchema;
export const NativeScriptInvalidStep01SourceSchema =
  ProofThreadSubjectSourceSchema;
export const NativeScriptInvalidForcedSourcePayloadSchema =
  ProofThreadForcedSourcePayloadSchema;
export const NativeScriptInvalidStep01ArgsSchema = Data.Object({
  source: NativeScriptInvalidStep01SourceSchema,
});
export const NativeScriptInvalidStep01SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptInvalidStep01ArgsSchema);

export const NativeScriptInvalidStep02StateSchema = Data.Object({
  subject: NativeScriptInvalidVerdictSubjectSchema,
  bad_tx_id: H32Schema,
  bad_tx_witness_set_hash: H32Schema,
  validity_interval_start: Data.Integer(),
  validity_interval_end: Data.Integer(),
  grammar_checkpoint_hash: Data.Bytes(),
  grammar_complete: Data.Boolean(),
  script_checkpoint_hash: Data.Bytes(),
});
export const NativeScriptInvalidStep02DatumSchema = faultProofStepDatumSchema(
  NativeScriptInvalidStep02StateSchema,
);
export const NativeScriptInvalidStep02ArgsSchema = Data.Enum([
  Data.Object({
    Args: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      script_index: Data.Integer(),
      script_tx_wits_opening: FieldOpeningSchema,
    }),
  }),
  Data.Object({
    CertifyScriptField: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      script_tx_wits_opening: FieldOpeningSchema,
      checkpoint_bytes: Data.Bytes(),
      item_budget: Data.Integer(),
    }),
  }),
  Data.Object({
    SelectCertifiedScript: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      script_index: Data.Integer(),
      script_tx_wits_opening: FieldOpeningSchema,
      grammar_checkpoint_bytes: Data.Bytes(),
      walk_checkpoint_bytes: Data.Bytes(),
      item_budget: Data.Integer(),
    }),
  }),
  Data.Object({
    SelectAbsentScript: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      script_index: Data.Integer(),
      script_tx_wits_opening: FieldOpeningSchema,
      grammar_checkpoint_bytes: Data.Bytes(),
    }),
  }),
]);
export const NativeScriptInvalidStep02SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptInvalidStep02ArgsSchema);

export const NativeScriptInvalidStep03StateSchema = Data.Object({
  subject: NativeScriptInvalidVerdictSubjectSchema,
  bad_tx_id: H32Schema,
  bad_tx_witness_set_hash: H32Schema,
  /** The selected script's `BoundedItem` commitment, or empty when absent. */
  item_commitment: Data.Bytes({ maxLength: 32 }),
  script_index: Data.Integer(),
  payload_length: Data.Integer(),
  validity_interval_start: Data.Integer(),
  validity_interval_end: Data.Integer(),
});
export const NativeScriptInvalidStep03DatumSchema = faultProofStepDatumSchema(
  NativeScriptInvalidStep03StateSchema,
);
export const NativeScriptInvalidStep03ArgsSchema = Data.Enum([
  Data.Object({
    DirectFinalize: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      script_item_cbor: Data.Bytes(),
      addr_tx_wits_opening: FieldOpeningSchema,
    }),
  }),
  Data.Object({
    StartSignerScan: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      addr_tx_wits_opening: FieldOpeningSchema,
      item_budget: Data.Integer(),
    }),
  }),
  Data.Object({
    AbsentFinalize: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
    }),
  }),
]);
export const NativeScriptInvalidStep03SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptInvalidStep03ArgsSchema);

export const NativeScriptInvalidStep04StateSchema = Data.Object({
  subject: NativeScriptInvalidVerdictSubjectSchema,
  bad_tx_id: H32Schema,
  bad_tx_witness_set_hash: H32Schema,
  item_commitment: H32Schema,
  validity_interval_start: Data.Integer(),
  validity_interval_end: Data.Integer(),
  signer_checkpoint_hash: H32Schema,
  previous_signer_hash: Data.Bytes(),
  signer_count: Data.Integer(),
  signer_peaks: Data.Array(FrontierPeakSchema),
});
export const NativeScriptInvalidStep04DatumSchema = faultProofStepDatumSchema(
  NativeScriptInvalidStep04StateSchema,
);
export const NativeScriptInvalidStep04ArgsSchema = Data.Enum([
  Data.Object({
    ResumeSignerScan: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      addr_tx_wits_opening: FieldOpeningSchema,
      checkpoint_bytes: Data.Bytes(),
      item_budget: Data.Integer(),
    }),
  }),
  Data.Object({
    FinalizeSignerScan: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      addr_tx_wits_opening: FieldOpeningSchema,
      checkpoint_bytes: Data.Bytes(),
      item_budget: Data.Integer(),
    }),
  }),
]);
export const NativeScriptInvalidStep04SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptInvalidStep04ArgsSchema);

export const NativeScriptInvalidStep05StateSchema = Data.Object({
  subject: NativeScriptInvalidVerdictSubjectSchema,
  bad_tx_id: H32Schema,
  item_commitment: H32Schema,
  validity_interval_start: Data.Integer(),
  validity_interval_end: Data.Integer(),
  signer_count: Data.Integer(),
  signer_peaks: Data.Array(FrontierPeakSchema),
  total_length: Data.Integer(),
  cursor: Data.Integer(),
  stack_root: Data.Bytes(),
  stack_depth: Data.Integer(),
  pending: Data.Nullable(Data.Boolean()),
});
export const NativeScriptInvalidStep05DatumSchema = faultProofStepDatumSchema(
  NativeScriptInvalidStep05StateSchema,
);
const NativeScriptInvalidStep05EvalPageFields = {
  chunks: Data.Array(BoundedItemChunkProofSchema),
  frames: Data.Array(NativeScriptFrameSchema),
  signers: Data.Array(SignerSetProofSchema),
  budget: Data.Integer(),
};
export const NativeScriptInvalidStep05ArgsSchema = Data.Enum([
  Data.Object({
    EvaluateStep: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      ...NativeScriptInvalidStep05EvalPageFields,
    }),
  }),
  Data.Object({
    Finalize: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      fraud_proof_mint_redeemer_index: Data.Integer(),
      ...NativeScriptInvalidStep05EvalPageFields,
    }),
  }),
]);
export const NativeScriptInvalidStep05SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptInvalidStep05ArgsSchema);
