import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { Constr, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  hashHexWithBlake2b,
  type HashingError,
  OutputReference,
  OutputReferenceSchema,
  POSIXTimeSchema,
} from "../common.js";
import {
  WithdrawalBody,
  WithdrawalBodySchema,
  WithdrawalInfo,
  type WithdrawalSignature,
  WithdrawalSignatureSchema,
} from "../ledger-state.js";
import { CompletedFraudWitnessSchema } from "../state-queue.js";
import { WithdrawalOrderDatum } from "../user-events/withdrawal.js";
import {
  FABRICATED_WITHDRAWAL_MAX_EVENT_LEAF_BYTES,
  FabricatedWithdrawalChallengedHeaderHashSchema,
  FabricatedWithdrawalEvidenceVerdict,
  FabricatedWithdrawalFault,
  FabricatedWithdrawalFaultSchema,
  FabricatedWithdrawalStep02State,
  FabricatedWithdrawalStep03State,
} from "./fabricated-withdrawal.fabricated-withdrawal-fault-schema.js";
import {
  faultProofStepDatumSchema,
  faultProofStepRedeemerSchema,
} from "./native.js";

export const FabricatedWithdrawalStep04StateSchema = Data.Object({
  state_queue_policy: Data.Bytes({ minLength: 28, maxLength: 28 }),
  /** 28-byte hash of the challenged block header. */
  challenged_header_hash: FabricatedWithdrawalChallengedHeaderHashSchema,
  /** Challenged header's `start_time`. */
  header_start_time: POSIXTimeSchema,
  /** Challenged header's `end_time`. */
  header_end_time: POSIXTimeSchema,
  /** The committed withdrawal identity — an L1 output reference. */
  committed_withdrawal_id: OutputReferenceSchema,
  /** The classified fault. */
  fault: FabricatedWithdrawalFaultSchema,
});

export type FabricatedWithdrawalStep04State = Data.Static<
  typeof FabricatedWithdrawalStep04StateSchema
>;

export const FabricatedWithdrawalStep04State =
  asDataType<FabricatedWithdrawalStep04State>(
    FabricatedWithdrawalStep04StateSchema,
  );

export const FabricatedWithdrawalStep04DatumSchema = faultProofStepDatumSchema(
  FabricatedWithdrawalStep04StateSchema,
);

export type FabricatedWithdrawalStep04Datum = Data.Static<
  typeof FabricatedWithdrawalStep04DatumSchema
>;

export const FabricatedWithdrawalStep04Datum =
  asDataType<FabricatedWithdrawalStep04Datum>(
    FabricatedWithdrawalStep04DatumSchema,
  );

export const FabricatedWithdrawalStep04ArgsSchema = Data.Object({
  /** Own input index. */
  input_index: Data.Integer(),
  /** Produced output index. */
  output_index: Data.Integer(),
  /** Index of the fraud-proof mint redeemer. */
  fraud_proof_mint_redeemer_index: Data.Integer(),
  completed_fraud_witness: CompletedFraudWitnessSchema,
});

export const FabricatedWithdrawalStep04SpendRedeemerSchema =
  faultProofStepRedeemerSchema(FabricatedWithdrawalStep04ArgsSchema);

export type FabricatedWithdrawalStep04SpendRedeemer = Data.Static<
  typeof FabricatedWithdrawalStep04SpendRedeemerSchema
>;

export const FabricatedWithdrawalStep04SpendRedeemer =
  asDataType<FabricatedWithdrawalStep04SpendRedeemer>(
    FabricatedWithdrawalStep04SpendRedeemerSchema,
  );

// ## Commitments
//
// Every one of these normalises Lucid's typed output to `serialiseData` form
// before it hashes or returns it — see this module's header note on indefinite
// versus definite Plutus maps.

/** The canonical bytes of a committed withdrawal leaf's MPF key. */
export const committedWithdrawalKeyBytes = (
  withdrawalId: OutputReference,
): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(withdrawalId, OutputReference),
  );

/** The canonical bytes of a committed withdrawal leaf's MPF value. */
export const committedWithdrawalValueBytes = (info: WithdrawalInfo): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(info, WithdrawalInfo),
  );

/** The canonical bytes of a withdrawal event's datum. */
export const withdrawalEventDatumBytes = (
  datum: WithdrawalOrderDatum,
): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(datum, WithdrawalOrderDatum),
  );

/**
 * The part of a committed withdrawal leaf the authentic L1 order fixes: its
 * `body` and its `signature`. Twin of `step_01.WithdrawalContentV1`; `validity`
 * is absent because the operator owns it (decision 0007).
 */
export const WithdrawalContentSchema = Data.Object({
  body: WithdrawalBodySchema,
  signature: WithdrawalSignatureSchema,
});

export type WithdrawalContent = Data.Static<typeof WithdrawalContentSchema>;

export const WithdrawalContent = asDataType<WithdrawalContent>(
  WithdrawalContentSchema,
);

/** The `(body, signature)` content of a `WithdrawalInfo`. */
export const withdrawalContentOf = (
  info: WithdrawalInfo,
): WithdrawalContent => ({
  body: info.body as WithdrawalBody,
  signature: info.signature as WithdrawalSignature,
});

/** The canonical bytes a withdrawal's `(body, signature)` content commits to. */
export const withdrawalContentBytes = (info: WithdrawalInfo): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(withdrawalContentOf(info), WithdrawalContent),
  );

/**
 * Blake2b-256 of a withdrawal's `(body, signature)` canonical bytes — the
 * commitment the thread carries in place of the content itself, so no step's L1
 * footprint depends on the withdrawer-chosen size of `l2_value` or `l1_datum`.
 *
 * Twin of `step_01.withdrawal_content_hash_v1`. One inequality between two of
 * these settles body and signature fidelity at once; the committed `validity`
 * verdict is excluded, because the operator owns it and a verdict the chain
 * contradicts is `withdrawalMistag`'s fault (decision 0007).
 */
export const withdrawalContentCommitment = (
  info: WithdrawalInfo,
): Effect.Effect<string, HashingError> =>
  withdrawalContentCommitmentCbor(Data.to(info, WithdrawalInfo));

/** The raw body/signature pair, excluding the operator-owned validity field. */
export const withdrawalContentBytesCbor = (infoCbor: string): string => {
  Data.from(infoCbor, WithdrawalInfo);
  const content = replacePlutusConstrFieldCbor(
    "d8799f0000ff",
    [0],
    plutusConstrFieldCbor(infoCbor, [0]),
  );
  return aikenSerialisedPlutusDataCborPreservingMapOrder(
    replacePlutusConstrFieldCbor(
      content,
      [1],
      plutusConstrFieldCbor(infoCbor, [1]),
    ),
  );
};

export const withdrawalContentCommitmentCbor = (
  infoCbor: string,
): Effect.Effect<string, HashingError> =>
  hashHexWithBlake2b(withdrawalContentBytesCbor(infoCbor), 32);

/**
 * Twin of `FabricatedEvents.pisCanonicalWithdrawalValidity`:
 * requires `Constr vTag vFs` with `0 <= vTag <= 7`; when `vTag === 2`
 * (`SpentWithdrawalUtxo`), `vFs` must hold exact 1 field `[B txId32]`
 * (32-byte bytestring); otherwise `vFs` must be empty.
 */
export const isCanonicalWithdrawalValidityData = (data: Data): boolean => {
  if (!(data instanceof Constr)) return false;
  if (data.index < 0 || data.index > 7) return false;
  if (data.index === 2) {
    return (
      data.fields.length === 1 &&
      typeof data.fields[0] === "string" &&
      /^(?:[0-9a-fA-F]{2}){32}$/u.test(data.fields[0])
    );
  }
  return data.fields.length === 0;
};

/**
 * Twin of `FabricatedEvents.pwithdrawalContentHashTotal` shape predicate:
 * requires exact `Constr 0 [body, sig, valD]` with canonical `WithdrawalValidity`.
 */
export const isCanonicalWithdrawalInfoDataShape = (data: Data): boolean =>
  data instanceof Constr &&
  data.index === 0 &&
  data.fields.length === 3 &&
  isCanonicalWithdrawalValidityData(data.fields[2]!);

const withdrawalContentHashFromCanonicalCbor = (
  canonicalInfoCbor: string,
): Effect.Effect<string, HashingError> => {
  const decoded = Data.from(canonicalInfoCbor);
  if (!isCanonicalWithdrawalInfoDataShape(decoded)) {
    return Effect.succeed("");
  }
  const content = replacePlutusConstrFieldCbor(
    "d8799f0000ff",
    [0],
    plutusConstrFieldCbor(canonicalInfoCbor, [0]),
  );
  const canonicalContent = aikenSerialisedPlutusDataCborPreservingMapOrder(
    replacePlutusConstrFieldCbor(
      content,
      [1],
      plutusConstrFieldCbor(canonicalInfoCbor, [1]),
    ),
  );
  return hashHexWithBlake2b(canonicalContent, 32);
};

/**
 * Total committed withdrawal content hash for Arm 1 `InlineValueBytes` / `RefChunkValueBytes`.
 * Twin of `FabricatedEvents.withdrawalFamily.infoHashOfValueBytes`:
 * returns `""` sentinel when bytes exceed 16,384 B, fail CBOR deserialisation,
 * are not in canonical `serialiseData` form, or fail `isCanonicalWithdrawalInfoDataShape`
 * (including tampered `WithdrawalValidity` tag/arity/txId length).
 */
export const withdrawalCommittedContentHashTotalCbor = (
  rawValueHex: string,
): Effect.Effect<string, HashingError> => {
  const normalized = rawValueHex.toLowerCase();
  if (normalized.length / 2 > FABRICATED_WITHDRAWAL_MAX_EVENT_LEAF_BYTES) {
    return Effect.succeed("");
  }
  try {
    const canonical =
      aikenSerialisedPlutusDataCborPreservingMapOrder(normalized);
    if (canonical !== normalized) {
      return Effect.succeed("");
    }
    return withdrawalContentHashFromCanonicalCbor(canonical);
  } catch {
    return Effect.succeed("");
  }
};

/**
 * Total committed withdrawal content hash for Arm 1 `RefInlineData`.
 * Twin of `FabricatedEvents.withdrawalFamily.infoHashOfValue`:
 * evaluates `pwithdrawalContentHashTotal` directly on the Plutus Data inline datum.
 */
export const withdrawalCommittedContentHashFromInlineDataCbor = (
  inlineDatumCbor: string,
): Effect.Effect<string, HashingError> => {
  const canonical = aikenSerialisedPlutusDataCborPreservingMapOrder(
    inlineDatumCbor.toLowerCase(),
  );
  return withdrawalContentHashFromCanonicalCbor(canonical);
};

/**
 * Blake2b-256 of a withdrawal event datum's canonical bytes — step-02's retained
 * commitment, whose preimage step-03 re-opens after the event NFT is burned.
 */
export const withdrawalEventDatumCommitment = (
  datum: WithdrawalOrderDatum,
): Effect.Effect<string, HashingError> =>
  hashHexWithBlake2b(withdrawalEventDatumBytes(datum), 32);

/**
 * The withdrawal event NFT asset name for a committed identity: Blake2b-256 of
 * the `WithdrawalId`'s canonical bytes. Twin of `user_events.out_ref_to_nonce`,
 * with the existing user event ID preserved.
 */
export const withdrawalEventNonce = (
  withdrawalId: OutputReference,
): Effect.Effect<string, HashingError> =>
  hashHexWithBlake2b(committedWithdrawalKeyBytes(withdrawalId), 32);

// ## Handoffs

/** The step-02 → step-03 handoff: the same facts plus the authenticated verdict. */
export const fabricatedWithdrawalStep03State = (
  state: FabricatedWithdrawalStep02State,
  verdict: FabricatedWithdrawalEvidenceVerdict,
): FabricatedWithdrawalStep03State => ({
  state_queue_policy: state.state_queue_policy,
  challenged_header_hash: state.challenged_header_hash,
  header_start_time: state.header_start_time,
  header_end_time: state.header_end_time,
  header_block_time: state.header_block_time,
  committed_withdrawal_id: state.committed_withdrawal_id,
  committed_withdrawal_content_hash: state.committed_withdrawal_content_hash,
  verdict,
});

/** The step-03 → step-04 handoff: the classified fault replaces the verdict. */
export const fabricatedWithdrawalStep04State = (
  state: FabricatedWithdrawalStep03State,
  fault: FabricatedWithdrawalFault,
): FabricatedWithdrawalStep04State => ({
  state_queue_policy: state.state_queue_policy,
  challenged_header_hash: state.challenged_header_hash,
  header_start_time: state.header_start_time,
  header_end_time: state.header_end_time,
  committed_withdrawal_id: state.committed_withdrawal_id,
  fault,
});

// ## The rule

/**
 * Twin of `step_04.fabricated_withdrawal_fault_is_established_v1`: a carried fault
 * is a fabricated-withdrawal fault when either the identity was absent, or the two
 * content commitments differ *and* the authentic event was due for the challenged
 * block (`start_time < inclusion_time <= end_time`).
 */
export const isFabricatedWithdrawalFault = (
  state: FabricatedWithdrawalStep04State,
): boolean => {
  const { fault } = state;
  if (fault === "NonexistentWithdrawalIdentity") {
    return true;
  }
  if ("IneligibleWithdrawalEvent" in fault) {
    const time = fault.IneligibleWithdrawalEvent.event_inclusion_time;
    return !(state.header_start_time < time && time <= state.header_end_time);
  }
  const {
    committed_withdrawal_content_hash,
    authentic_withdrawal_content_hash,
    event_inclusion_time,
  } = fault.MismatchedWithdrawalContent;
  return (
    committed_withdrawal_content_hash !== authentic_withdrawal_content_hash &&
    state.header_start_time < event_inclusion_time &&
    event_inclusion_time <= state.header_end_time
  );
};
