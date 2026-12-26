import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  hashHexWithBlake2b,
  type HashingError,
  OutputReference,
} from "../common.js";
import { DepositInfo } from "../ledger-state.js";
import { CompletedFraudWitnessSchema } from "../state-queue.js";
import { DepositDatum } from "../user-events/deposit.js";
import {
  FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES,
  FabricatedDepositEvidenceVerdict,
  FabricatedDepositFault,
  FabricatedDepositStep02State,
  FabricatedDepositStep03State,
  FabricatedDepositStep04State,
} from "./fabricated-deposit.fabricated-deposit-fault-schema.js";
import { faultProofStepRedeemerSchema } from "./native.js";

export const FabricatedDepositStep04ArgsSchema = Data.Object({
  /** Own input index. */
  input_index: Data.Integer(),
  /** Produced output index. */
  output_index: Data.Integer(),
  /** Index of the fraud-proof mint redeemer. */
  fraud_proof_mint_redeemer_index: Data.Integer(),
  completed_fraud_witness: CompletedFraudWitnessSchema,
});

export const FabricatedDepositStep04SpendRedeemerSchema =
  faultProofStepRedeemerSchema(FabricatedDepositStep04ArgsSchema);

export type FabricatedDepositStep04SpendRedeemer = Data.Static<
  typeof FabricatedDepositStep04SpendRedeemerSchema
>;

export const FabricatedDepositStep04SpendRedeemer =
  asDataType<FabricatedDepositStep04SpendRedeemer>(
    FabricatedDepositStep04SpendRedeemerSchema,
  );

// ## Commitments

/**
 * Blake2b-256 of a `DepositInfo`'s canonical bytes — the commitment the thread
 * carries in place of the `DepositInfo` itself, so no step's L1 footprint
 * depends on the depositor-chosen size of `l2_datum`.
 *
 * Twin of `step_01.committed_deposit_info_hash_v1` /
 * `utils.serialise_and_hash_32`.
 */
export const depositInfoCommitment = (
  info: DepositInfo,
): Effect.Effect<string, HashingError> =>
  depositInfoCommitmentCbor(Data.to(info, DepositInfo));

/** Hash authenticated raw info without collapsing opaque datum map pairs. */
export const depositInfoCommitmentCbor = (
  infoCbor: string,
): Effect.Effect<string, HashingError> => {
  Data.from(infoCbor, DepositInfo);
  return hashHexWithBlake2b(
    aikenSerialisedPlutusDataCborPreservingMapOrder(infoCbor),
    32,
  );
};

/**
 * Total committed deposit info hash for Arm 1 `InlineValueBytes` / `RefChunkValueBytes`.
 * Twin of `FabricatedEvents.depositFamily.infoHashOfValueBytes`:
 * leaves exceeding `FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES` (16,384 B) map to
 * the empty `""` sentinel without CBOR deserialisation; all smaller raw bytes
 * map directly to `blake2b_256(bytes)`.
 */
export const depositCommittedInfoHashTotalCbor = (
  rawValueHex: string,
): Effect.Effect<string, HashingError> => {
  const normalized = rawValueHex.toLowerCase();
  if (normalized.length / 2 > FABRICATED_DEPOSIT_MAX_EVENT_LEAF_BYTES) {
    return Effect.succeed("");
  }
  return hashHexWithBlake2b(normalized, 32);
};

/**
 * Committed deposit info hash for Arm 1 `RefInlineData`.
 * Twin of `FabricatedEvents.depositFamily.infoHashOfValue`:
 * serialises the Plutus Data inline datum via `serialiseData` and hashes with `blake2b_256`.
 */
export const depositCommittedInfoHashFromInlineDataCbor = (
  inlineDatumCbor: string,
): Effect.Effect<string, HashingError> =>
  hashHexWithBlake2b(
    aikenSerialisedPlutusDataCborPreservingMapOrder(
      inlineDatumCbor.toLowerCase(),
    ),
    32,
  );

/**
 * Blake2b-256 of a deposit event datum's canonical bytes — step-02's retained
 * commitment, whose preimage step-03 re-opens.
 */
export const depositEventDatumCommitment = (
  datum: DepositDatum,
): Effect.Effect<string, HashingError> =>
  hashHexWithBlake2b(Data.to(datum, DepositDatum), 32);

/**
 * The deposit event NFT asset name for a committed identity: Blake2b-256 of the
 * `DepositId`'s canonical bytes. Twin of `user_events.out_ref_to_nonce`, with the existing user event ID preserved.
 */
export const depositEventNonce = (
  depositId: OutputReference,
): Effect.Effect<string, HashingError> =>
  hashHexWithBlake2b(Data.to(depositId, OutputReference), 32);

/** The canonical bytes of a committed deposit leaf's MPF key. */
export const committedDepositKeyBytes = (depositId: OutputReference): string =>
  Data.to(depositId, OutputReference);

/** The canonical bytes of a committed deposit leaf's MPF value. */
export const committedDepositValueBytes = (info: DepositInfo): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(Data.to(info, DepositInfo));

// ## Handoffs

/** The step-02 → step-03 handoff: the same facts plus the authenticated verdict. */
export const fabricatedDepositStep03State = (
  state: FabricatedDepositStep02State,
  verdict: FabricatedDepositEvidenceVerdict,
): FabricatedDepositStep03State => ({
  state_queue_policy: state.state_queue_policy,
  challenged_header_hash: state.challenged_header_hash,
  header_start_time: state.header_start_time,
  header_end_time: state.header_end_time,
  header_block_time: state.header_block_time,
  committed_deposit_id: state.committed_deposit_id,
  committed_deposit_info_hash: state.committed_deposit_info_hash,
  verdict,
});

/** The step-03 → step-04 handoff: the classified fault replaces the verdict. */
export const fabricatedDepositStep04State = (
  state: FabricatedDepositStep03State,
  fault: FabricatedDepositFault,
): FabricatedDepositStep04State => ({
  state_queue_policy: state.state_queue_policy,
  challenged_header_hash: state.challenged_header_hash,
  header_start_time: state.header_start_time,
  header_end_time: state.header_end_time,
  committed_deposit_id: state.committed_deposit_id,
  fault,
});

// ## The rule

/**
 * Twin of `step_04.fabricated_deposit_fault_is_established_v1`: a carried fault
 * is a fabricated-deposit fault when either the identity was absent, or the two
 * content commitments differ *and* the authentic event was due for the
 * challenged block (`start_time < inclusion_time <= end_time`).
 */
export const isFabricatedDepositFault = (
  state: FabricatedDepositStep04State,
): boolean => {
  const { fault } = state;
  if (fault === "NonexistentDepositIdentity") {
    return true;
  }
  if ("IneligibleDepositEvent" in fault) {
    const time = fault.IneligibleDepositEvent.event_inclusion_time;
    return !(state.header_start_time < time && time <= state.header_end_time);
  }
  const {
    committed_deposit_info_hash,
    authentic_deposit_info_hash,
    event_inclusion_time,
  } = fault.MismatchedDepositContent;
  return (
    committed_deposit_info_hash !== authentic_deposit_info_hash &&
    state.header_start_time < event_inclusion_time &&
    event_inclusion_time <= state.header_end_time
  );
};
