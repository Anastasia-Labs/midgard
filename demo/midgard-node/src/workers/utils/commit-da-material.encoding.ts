import {
  computeMidgardNativeTxId,
  deriveMidgardForcedTxProofSource,
  type MidgardForcedTxFull,
} from "@al-ft/midgard-core/codec";
import { type MidgardConsensusProfile } from "@al-ft/midgard-core/consensus-profile";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  encodeEventToStepValueCbor,
  encodeTransitionEventKeyCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data as LucidData } from "@lucid-evolution/lucid";

import { encodeTransactionRootValue } from "../../mpf/ledger-hydration.js";
import {
  DA_PAYLOAD_UPPER_BOUND_HEADER,
  DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
} from "./commit-block-planner.select-commit-tx-candidates.js";

const UINT64_MAX = 0xffff_ffff_ffff_ffffn;
const HASH32 = "ff".repeat(32);

const cborArgSize = (value: number): number =>
  value < 24
    ? 1
    : value <= 0xff
      ? 2
      : value <= 0xffff
        ? 3
        : value <= 0xffff_ffff
          ? 5
          : 9;

const plutusBytesSize = (length: number): number => {
  if (length <= 64) return cborArgSize(length) + length;
  const fullChunks = Math.floor(length / 64);
  const remainder = length % 64;
  return (
    2 +
    fullChunks * (2 + 64) +
    (remainder === 0 ? 0 : cborArgSize(remainder) + remainder)
  );
};

export const daEntryTupleBytes = (key: Uint8Array, value: Uint8Array): bigint =>
  BigInt(2 + plutusBytesSize(key.length) + plutusBytesSize(value.length));

const ADDITIVE_DA_FIXED_BYTES = BigInt(
  SDKDa.daPayloadEncodedSize({
    version: SDKDa.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: DA_PAYLOAD_UPPER_BOUND_HEADER_HASH,
      header: DA_PAYLOAD_UPPER_BOUND_HEADER,
      withdrawals: [],
      forced_transactions: [],
      transactions: [],
      transaction_preimages: [],
      forced_transaction_preimages: [],
      deposits: [],
      transition_trace: [],
      event_to_step: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts: {
        withdrawalCount: UINT64_MAX,
        forcedTransactionCount: UINT64_MAX,
        l2TransactionCount: UINT64_MAX,
        depositCount: UINT64_MAX,
        totalEventCount: UINT64_MAX,
        transitionStepCount: UINT64_MAX,
        validationTraceCount: UINT64_MAX,
      },
    },
  }) + 9,
);

const MAX_STEP_INDEX_KEY_CBOR = encodeTransitionIntegerCbor(UINT64_MAX);
const MAX_VALIDATION_TRACE_DESCRIPTOR_BYTES = Buffer.from(
  LucidData.to(
    {
      schema_version: 1n,
      machine_version: 1n,
      trace_root: HASH32,
      step_count: UINT64_MAX,
      initial_state_hash: HASH32,
      terminal_state_hash: HASH32,
      verdict: "Rejected",
      rejection_code_hash: HASH32,
    } satisfies SDK.ValidationTraceDescriptor,
    SDK.ValidationTraceDescriptor,
  ),
  "hex",
);

/** Widest native header/count integers, fixed hash widths, every outer wrapper,
 * and one extra byte for each of the nine possibly nonempty entry lists. */
export const additiveDaFixedBytes = (): bigint => ADDITIVE_DA_FIXED_BYTES;

export const additiveEventTraceBytes = (
  eventKey: SDK.EventKey,
  phase: SDK.TransitionPhase,
  validation: boolean,
): bigint => {
  const key = encodeTransitionEventKeyCbor(eventKey);
  let bytes =
    daEntryTupleBytes(
      MAX_STEP_INDEX_KEY_CBOR,
      encodeTransitionStepCbor({
        schema_version: SDK.TRANSITION_STEP_SCHEMA_VERSION,
        step_index: UINT64_MAX,
        event_key: eventKey,
        phase,
        pre_utxos_root: HASH32,
        post_utxos_root: HASH32,
      }),
    ) +
    daEntryTupleBytes(
      key,
      encodeEventToStepValueCbor({ step_index: UINT64_MAX, phase }),
    );
  if (validation) {
    bytes += daEntryTupleBytes(key, MAX_VALIDATION_TRACE_DESCRIPTOR_BYTES);
  }
  return bytes;
};

/** Every reachable rejection arm carries at most four ordinal integers. Their
 * magnitudes are bounded by admitted field/collection counts, below uint64.
 * DuplicateInput supplies all four; one additional byte covers a constructor
 * tag above the short-tag range. No hash/string/expected value is a payload. */
export const forcedInclusionValueBytesUpperBound = (
  transaction: MidgardForcedTxFull,
): Buffer => {
  const source = deriveMidgardForcedTxProofSource(transaction);
  const value: SDK.ForcedInclusionTxV1 = {
    tx_id: computeMidgardNativeTxId(transaction.compact).toString("hex"),
    submitted_source: {
      compact_cbor: source.compactCbor.toString("hex"),
      witness_set_compact_cbor: source.witnessSetCompactCbor.toString("hex"),
      field_preimage_lengths_cbor:
        source.fieldPreimageLengthsCbor.toString("hex"),
    },
    verdict: {
      ForcedTxInvalid: {
        reason: {
          DuplicateInput: {
            first_field_index: UINT64_MAX,
            first_item_index: UINT64_MAX,
            second_field_index: UINT64_MAX,
            second_item_index: UINT64_MAX,
          },
        },
      },
    },
  };
  const encoded = Buffer.from(
    aikenSerialisedPlutusDataCbor(LucidData.to(value, SDK.ForcedInclusionTxV1)),
    "hex",
  );
  return Buffer.alloc(encoded.length + 1);
};

export const withdrawalValueBytesUpperBound = (raw: Buffer): Buffer => {
  const info = LucidData.from(raw.toString("hex"), SDK.WithdrawalInfo);
  // Every other current validity arm is empty; the spent arm adds a tx id.
  const widest: SDK.WithdrawalInfo = {
    ...info,
    validity: { SpentWithdrawalUtxo: { l2_tx_id: HASH32 } },
  };
  return Buffer.from(
    aikenSerialisedPlutusDataCbor(LucidData.to(widest, SDK.WithdrawalInfo)),
    "hex",
  );
};

export const ordinarySourceMaterial = (
  id: Buffer,
  cbor: Buffer,
  profile: MidgardConsensusProfile,
): { readonly bytes: bigint; readonly rootValue: Buffer } => {
  const rootValue = encodeTransactionRootValue(cbor, profile);
  return {
    bytes: daEntryTupleBytes(id, rootValue) + daEntryTupleBytes(id, cbor),
    rootValue,
  };
};
