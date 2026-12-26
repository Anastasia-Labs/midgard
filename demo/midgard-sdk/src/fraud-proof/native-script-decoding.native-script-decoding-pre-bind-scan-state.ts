import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { hashHexWithBlake2b, type HashingError } from "../common.js";
import { faultProofStepRedeemerSchema } from "./native.js";
import {
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
  NATIVE_SCRIPT_DECODING_LANGUAGE_UNBOUND,
  type NativeScriptDecodingScanThreadState,
  NativeScriptDecodingStep03AdvanceOrCloseSpendRedeemerSchema,
  NativeScriptDecodingStep03DatumSchema,
} from "./native-script-decoding.native-script-decoding-scan-thread-state-schema.js";
import type { NativeScriptDecodingAnyScanThreadState } from "./native-script-decoding.staged-and-compound.js";

export type NativeScriptDecodingStep03AdvanceOrCloseSpendRedeemer = Data.Static<
  typeof NativeScriptDecodingStep03AdvanceOrCloseSpendRedeemerSchema
>;

export const NativeScriptDecodingStep03AdvanceOrCloseSpendRedeemer =
  asDataType<NativeScriptDecodingStep03AdvanceOrCloseSpendRedeemer>(
    NativeScriptDecodingStep03AdvanceOrCloseSpendRedeemerSchema,
  );

// ## Step 04 — finalize

export const NativeScriptDecodingStep04DatumSchema =
  NativeScriptDecodingStep03DatumSchema;

export type NativeScriptDecodingStep04Datum = Data.Static<
  typeof NativeScriptDecodingStep04DatumSchema
>;

export const NativeScriptDecodingStep04Datum =
  asDataType<NativeScriptDecodingStep04Datum>(
    NativeScriptDecodingStep04DatumSchema,
  );

/** Twin of `step_04.Args`. */
export const NativeScriptDecodingStep04ArgsSchema = Data.Object({
  input_index: Data.Integer(),
  output_index: Data.Integer(),
  fraud_proof_mint_redeemer_index: Data.Integer(),
});

export type NativeScriptDecodingStep04Args = Data.Static<
  typeof NativeScriptDecodingStep04ArgsSchema
>;

export const NativeScriptDecodingStep04Args =
  asDataType<NativeScriptDecodingStep04Args>(
    NativeScriptDecodingStep04ArgsSchema,
  );

export const NativeScriptDecodingStep04SpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptDecodingStep04ArgsSchema);

export type NativeScriptDecodingStep04SpendRedeemer = Data.Static<
  typeof NativeScriptDecodingStep04SpendRedeemerSchema
>;

export const NativeScriptDecodingStep04SpendRedeemer =
  asDataType<NativeScriptDecodingStep04SpendRedeemer>(
    NativeScriptDecodingStep04SpendRedeemerSchema,
  );

// ## Handoffs (twins of the split engine state constructors)

/**
 * The state step-02 emits: verdict subject and accusation bound, the
 * descriptor and machine fields still at their sentinels.
 */
export const nativeScriptDecodingPreBindScanState = ({
  direction,
  sourceKind,
  verifiedTxId,
  txOrderId,
  scanReasonClass,
  priorLedgerRoot,
  outpointSourceKind,
  outpointCursor,
}: {
  readonly direction: bigint;
  readonly sourceKind: bigint;
  readonly verifiedTxId: string;
  readonly txOrderId: string;
  readonly scanReasonClass: bigint;
  readonly priorLedgerRoot: string;
  readonly outpointSourceKind: bigint;
  readonly outpointCursor: bigint;
}): NativeScriptDecodingScanThreadState => ({
  direction,
  source_kind: sourceKind,
  verified_tx_id: verifiedTxId,
  tx_order_id: txOrderId,
  scan_reason_class: scanReasonClass,
  prior_ledger_root: priorLedgerRoot,
  outpoint_source_kind: outpointSourceKind,
  outpoint_cursor: outpointCursor,
  outpoint_key_hash: "",
  reference_script_language: NATIVE_SCRIPT_DECODING_LANGUAGE_UNBOUND,
  output_index: -1n,
  total_length: -1n,
  item_commitment: "",
  machine_state_hash: "",
  refusal_class: NATIVE_SCRIPT_DECODING_CLASS_PENDING,
});

/**
 * `OpenSubject` freezes the accused outpoint's exact trie-key hash and output
 * index while preserving any trailing compound fields.
 */
export const nativeScriptDecodingOpenedSubjectState = <
  S extends NativeScriptDecodingAnyScanThreadState,
>({
  state,
  outpointKeyBytes,
  outputIndex,
}: {
  readonly state: S;
  /** The accused outpoint's canonical trie-key bytes, as hex. */
  readonly outpointKeyBytes: string;
  readonly outputIndex: bigint;
}): Effect.Effect<S, HashingError> =>
  Effect.map(hashHexWithBlake2b(outpointKeyBytes, 32), (outpoint_key_hash) => ({
    ...state,
    outpoint_key_hash,
    output_index: outputIndex,
  }));

/** `BindDescriptor` freezes the authenticated reference-script item anchor. */
export const nativeScriptDecodingBoundDescriptorState = <
  S extends NativeScriptDecodingAnyScanThreadState,
>({
  state,
  referenceScriptLanguage,
  referenceScriptTotalLength,
  referenceScriptItemCommitment,
}: {
  readonly state: S;
  readonly referenceScriptLanguage: bigint;
  readonly referenceScriptTotalLength: bigint;
  readonly referenceScriptItemCommitment: string;
}): S => ({
  ...state,
  reference_script_language: referenceScriptLanguage,
  total_length: referenceScriptTotalLength,
  item_commitment: referenceScriptItemCommitment,
});
