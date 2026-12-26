import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { Constr, Data } from "@lucid-evolution/lucid";

import { MerkleRootSchema } from "../common.js";
import { HeaderSchema } from "../ledger-state.js";
import {
  EventToStepCarriedMembershipSchema,
  TransitionCarriedMembershipSchema,
} from "./counted-membership-carriage.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";
import {
  NATIVE_SCRIPT_DECODING_CLASS_PENDING,
  NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
  NATIVE_SCRIPT_DECODING_LANGUAGE_UNBOUND,
  NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED,
  NativeScriptDecodingEventToStepMembershipSchema,
  NativeScriptDecodingForcedMembershipSchema,
  type NativeScriptDecodingScanThreadState,
  NativeScriptDecodingStep03OpenSubjectDatum,
  NativeScriptDecodingTransitionStepMembershipSchema,
} from "./native-script-decoding.native-script-decoding-scan-thread-state-schema.js";
import {
  type VerdictSubject,
  VerdictSubjectSchema,
} from "./proof-thread-substrate.js";

/**
 * Full 4-tag step-02 bind state (including the Wave-1 self-loop states
 * `OpenedForced` = tag 2 and `StagedEvent` = tag 3).
 *
 * Kept beside the 2-tag `NativeScriptDecodingBindStateSchema` while the
 * tracked CIP-57 blueprint still declares only tags 0..1.
 */
export const NativeScriptDecodingStagedBindStateSchema = Data.Enum([
  Data.Object({
    BoundAccepted: Data.Object({ subject: VerdictSubjectSchema }),
  }),
  Data.Literal("PendingForced"),
  Data.Object({
    OpenedForced: Data.Object({
      subject: VerdictSubjectSchema,
      body_network_mismatch: Data.Boolean(),
    }),
  }),
  Data.Object({
    StagedEvent: Data.Object({
      subject: VerdictSubjectSchema,
      step_index: Data.Integer(),
      body_network_mismatch: Data.Boolean(),
    }),
  }),
]);

export type NativeScriptDecodingStagedBindState = Data.Static<
  typeof NativeScriptDecodingStagedBindStateSchema
>;

export const NativeScriptDecodingStagedBindState =
  asDataType<NativeScriptDecodingStagedBindState>(
    NativeScriptDecodingStagedBindStateSchema,
  );

export const NativeScriptDecodingStep02StagedDatumSchema =
  faultProofStepDatumSchema(NativeScriptDecodingStagedBindStateSchema);

export type NativeScriptDecodingStep02StagedDatum = Data.Static<
  typeof NativeScriptDecodingStep02StagedDatumSchema
>;

export const NativeScriptDecodingStep02StagedDatum =
  asDataType<NativeScriptDecodingStep02StagedDatum>(
    NativeScriptDecodingStep02StagedDatumSchema,
  );

/**
 * Full 4-arm `step_02` redeemer payload:
 * - Arm 0 (`InlineBind`): 1-hop fast path (identical wire bytes to
 *   `NativeScriptDecodingStep02ArgsSchema`)
 * - Arm 1 (`OpenForced`): `PendingForced -> OpenedForced`
 * - Arm 2 (`StageEvent`): `BoundAccepted | OpenedForced -> StagedEvent` via
 *   carried counted membership (`phas` or `mpf_chunked_verify`)
 * - Arm 3 (`FinishStep`): `StagedEvent -> step_03_open_subject` via carried
 *   counted membership (`phas` or `mpf_chunked_verify`)
 */
export const NativeScriptDecodingStep02StagedArgsSchema = Data.Enum([
  Data.Object({
    InlineBind: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      event_to_step_membership: NativeScriptDecodingEventToStepMembershipSchema,
      transition_step_membership:
        NativeScriptDecodingTransitionStepMembershipSchema,
      forced_membership: Data.Nullable(
        NativeScriptDecodingForcedMembershipSchema,
      ),
      chosen_outpoint_source_kind: Data.Integer(),
      chosen_outpoint_cursor: Data.Integer(),
    }),
  }),
  Data.Object({
    OpenForced: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      forced_membership: NativeScriptDecodingForcedMembershipSchema,
    }),
  }),
  Data.Object({
    StageEvent: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      event_to_step_membership: EventToStepCarriedMembershipSchema,
    }),
  }),
  Data.Object({
    FinishStep: Data.Object({
      input_index: Data.Integer(),
      output_index: Data.Integer(),
      header: HeaderSchema,
      transition_step_membership: TransitionCarriedMembershipSchema,
      chosen_outpoint_source_kind: Data.Integer(),
      chosen_outpoint_cursor: Data.Integer(),
    }),
  }),
]);

export type NativeScriptDecodingStep02StagedArgs = Data.Static<
  typeof NativeScriptDecodingStep02StagedArgsSchema
>;

export const NativeScriptDecodingStep02StagedArgs =
  asDataType<NativeScriptDecodingStep02StagedArgs>(
    NativeScriptDecodingStep02StagedArgsSchema,
  );

export const NativeScriptDecodingStep02StagedSpendRedeemerSchema =
  faultProofStepRedeemerSchema(NativeScriptDecodingStep02StagedArgsSchema);

export type NativeScriptDecodingStep02StagedSpendRedeemer = Data.Static<
  typeof NativeScriptDecodingStep02StagedSpendRedeemerSchema
>;

export const NativeScriptDecodingStep02StagedSpendRedeemer =
  asDataType<NativeScriptDecodingStep02StagedSpendRedeemer>(
    NativeScriptDecodingStep02StagedSpendRedeemerSchema,
  );

/**
 * 17-field `Constr 0` scan thread state emitted by `step_02` for Phase-7
 * compound faults (`direction = 1`, `source_kind = 1`, `scan_reason_class = -1`)
 * on Phase 8..12 forced rejections: the 15 canonical fields followed by
 * `[subject, body_network_mismatch]`, preserved verbatim across `step_03_*`
 * and verified at `step_04`.
 */
export const NativeScriptDecodingCompoundScanThreadStateSchema = Data.Object({
  direction: Data.Integer(),
  source_kind: Data.Integer(),
  verified_tx_id: Data.Bytes(),
  tx_order_id: Data.Bytes(),
  scan_reason_class: Data.Integer(),
  prior_ledger_root: MerkleRootSchema,
  outpoint_source_kind: Data.Integer(),
  outpoint_cursor: Data.Integer(),
  outpoint_key_hash: Data.Bytes(),
  reference_script_language: Data.Integer(),
  output_index: Data.Integer(),
  total_length: Data.Integer(),
  item_commitment: Data.Bytes(),
  machine_state_hash: Data.Bytes(),
  refusal_class: Data.Integer(),
  subject: VerdictSubjectSchema,
  body_network_mismatch: Data.Boolean(),
});

export type NativeScriptDecodingCompoundScanThreadState = Data.Static<
  typeof NativeScriptDecodingCompoundScanThreadStateSchema
>;

export const NativeScriptDecodingCompoundScanThreadState =
  asDataType<NativeScriptDecodingCompoundScanThreadState>(
    NativeScriptDecodingCompoundScanThreadStateSchema,
  );

export const NativeScriptDecodingCompoundStepDatumSchema =
  faultProofStepDatumSchema(NativeScriptDecodingCompoundScanThreadStateSchema);

export type NativeScriptDecodingCompoundStepDatum = Data.Static<
  typeof NativeScriptDecodingCompoundStepDatumSchema
>;

export const NativeScriptDecodingCompoundStepDatum =
  asDataType<NativeScriptDecodingCompoundStepDatum>(
    NativeScriptDecodingCompoundStepDatumSchema,
  );

/** Either the canonical 15-field state or the 17-field Phase-7 compound state. */
export type NativeScriptDecodingAnyScanThreadState =
  | NativeScriptDecodingScanThreadState
  | NativeScriptDecodingCompoundScanThreadState;

export const isNativeScriptDecodingCompoundScanState = (
  state: NativeScriptDecodingAnyScanThreadState,
): state is NativeScriptDecodingCompoundScanThreadState =>
  "subject" in state && state.subject !== undefined;

/** Builds the 17-field `Constr 0` pre-bind state for a Phase-7 compound fault. */
export const nativeScriptDecodingCompoundPreBindScanState = ({
  verifiedTxId,
  txOrderId,
  priorLedgerRoot,
  outpointSourceKind,
  outpointCursor,
  subject,
  bodyNetworkMismatch,
}: {
  readonly verifiedTxId: string;
  readonly txOrderId: string;
  readonly priorLedgerRoot: string;
  readonly outpointSourceKind: bigint;
  readonly outpointCursor: bigint;
  readonly subject: VerdictSubject;
  readonly bodyNetworkMismatch: boolean;
}): NativeScriptDecodingCompoundScanThreadState => ({
  direction: NATIVE_SCRIPT_DECODING_DIRECTION_WRONGFUL_REJECTION,
  source_kind: NATIVE_SCRIPT_DECODING_SOURCE_KIND_FORCED,
  verified_tx_id: verifiedTxId,
  tx_order_id: txOrderId,
  scan_reason_class: NATIVE_SCRIPT_DECODING_CLASS_PENDING,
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
  subject,
  body_network_mismatch: bodyNetworkMismatch,
});

/** Encodes either a 15-field or 17-field `step_03_*` / `step_04` datum. */
export const encodeNativeScriptDecodingScanStepDatum = ({
  fraud_prover,
  data,
}: {
  readonly fraud_prover: string;
  readonly data: NativeScriptDecodingAnyScanThreadState | null;
}): string => {
  if (data !== null && isNativeScriptDecodingCompoundScanState(data)) {
    return Data.to(
      { fraud_prover, data },
      NativeScriptDecodingCompoundStepDatum,
    );
  }
  return Data.to(
    { fraud_prover, data },
    NativeScriptDecodingStep03OpenSubjectDatum,
  );
};

/** Decodes either a 15-field or 17-field `step_03_*` / `step_04` datum. */
export const decodeNativeScriptDecodingScanStepDatum = (
  datumCbor: string,
): {
  readonly fraud_prover: string;
  readonly data: NativeScriptDecodingAnyScanThreadState | null;
} => {
  const raw = Data.from(datumCbor);
  if (
    raw instanceof Constr &&
    raw.index === 0 &&
    raw.fields.length === 2 &&
    raw.fields[1] instanceof Constr &&
    raw.fields[1].index === 0 &&
    raw.fields[1].fields.length === 1
  ) {
    const inner = raw.fields[1].fields[0];
    if (
      inner instanceof Constr &&
      inner.index === 0 &&
      inner.fields.length === 17
    ) {
      return Data.from(datumCbor, NativeScriptDecodingCompoundStepDatum);
    }
  }
  return Data.from(datumCbor, NativeScriptDecodingStep03OpenSubjectDatum);
};
