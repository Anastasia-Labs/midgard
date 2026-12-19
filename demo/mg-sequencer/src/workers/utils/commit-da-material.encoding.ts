import {
  computeMidgardNativeTxId,
  deriveMidgardForcedTxProofSource,
  type MidgardForcedTxFull,
} from "@al-ft/midgard-core/codec";
import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  encodeEventToStepValueCbor,
  encodeTransitionEventKeyCbor,
  encodeTransitionIntegerCbor,
  encodeTransitionStepCbor,
} from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";

import { daKeyedEntryBytes } from "./commit-da-entries.js";

const UINT64_MAX = 0xffff_ffff_ffff_ffffn;
const HASH32 = "ff".repeat(32);

const TRANSITION_INDEX_MAX_BYTES =
  encodeTransitionIntegerCbor(UINT64_MAX).byteLength;

export const additiveEventTraceBytes = (
  eventKey: SDK.EventKey,
  phase: SDK.TransitionPhase,
): bigint => {
  const keyBytes = encodeTransitionEventKeyCbor(eventKey).byteLength;
  const stepBytes = encodeTransitionStepCbor({
    schema_version: SDK.TRANSITION_STEP_SCHEMA_VERSION,
    step_index: UINT64_MAX,
    event_key: eventKey,
    phase,
    pre_utxos_root: HASH32,
    post_utxos_root: HASH32,
    pre_fees_collected: UINT64_MAX,
    post_fees_collected: UINT64_MAX,
  }).byteLength;
  const eventToStepBytes = encodeEventToStepValueCbor({
    step_index: UINT64_MAX,
    phase,
  }).byteLength;
  return BigInt(
    daKeyedEntryBytes("transitionStep", TRANSITION_INDEX_MAX_BYTES, stepBytes) +
      daKeyedEntryBytes("eventToStep", keyBytes, eventToStepBytes),
  );
};

export const L2_EVENT_TRACE_BYTES = additiveEventTraceBytes(
  { L2TransactionEventKey: { tx_id: HASH32 } },
  "L2Transaction",
);

/** Every reachable rejection arm carries at most four ordinal integers. Their
 * magnitudes are bounded by admitted field/collection counts, below uint64.
 * DuplicateInput supplies all four; one additional byte covers a constructor
 * tag above the short-tag range. No hash/string/expected value is a payload. */
export const forcedInclusionValueBytesUpperBound = (
  transaction: MidgardForcedTxFull,
): number => {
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
  const encoded = aikenSerialisedPlutusDataCbor(
    LucidData.to(value, SDK.ForcedInclusionTxV1),
  );
  return encoded.length / 2 + 1;
};

export const withdrawalValueBytesUpperBound = (raw: Buffer): number => {
  const info = LucidData.from(raw.toString("hex"), SDK.WithdrawalInfo);
  // Every other current validity arm is empty; the spent arm adds a tx id.
  const widest: SDK.WithdrawalInfo = {
    ...info,
    validity: { SpentWithdrawalUtxo: { l2_tx_id: HASH32 } },
  };
  const encoded = aikenSerialisedPlutusDataCbor(
    LucidData.to(widest, SDK.WithdrawalInfo),
  );
  return encoded.length / 2;
};
