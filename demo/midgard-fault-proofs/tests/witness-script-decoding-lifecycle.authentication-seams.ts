import { buildMidgardBoundedItem } from "@al-ft/midgard-core";
import { type MidgardNativeTxFull } from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { expect } from "vitest";

import {
  WITNESS_SCRIPT_DECODING_FIELD_INDEX,
  witnessScriptDecodingCheckpoint,
  type WitnessScriptDecodingEvidence,
  WitnessScriptDecodingResultClasses,
} from "../src/witness-script-decoding/witness-script-decoding.js";
import { type CompleteSignedTransactionMeasurement } from "./support/emulator/measurement.js";
import { createLifecycleCoverageRecorder } from "./support/lifecycle-coverage.js";
import {
  DEEP_MAXIMUM_DEPTH,
  type WitnessSetCarriage,
} from "./support/witness-script-decoding-raw.over-bound-field-carriage-plan.js";

export const CATEGORY_ID = "00000022";

export const REASON_ARMS = [
  "WitnessScriptHeaderMalformed",
  "WitnessNativeScriptMalformed",
  "WitnessNativeScriptNodeLimit",
  "WitnessNativeScriptDepthLimit",
] as const;

export type ReasonArm = (typeof REASON_ARMS)[number];

/**
 * Every place a prover-supplied value is authenticated on chain. Each is
 * mutated once against a real bound thread and must be refused by a
 * validator, not by a builder.
 */
export const AUTHENTICATION_SEAMS = [
  "tx_membership",
  "forced_leaf_header",
  "forced_leaf_membership",
  "forced_leaf_reason",
  "forced_direction",
  "bound_witness_set_hash",
  "bound_accused_class",
  "script_coordinate",
  "successor_script",
  "native_tx_source",
  "witness_set",
  "field_raw_utxo",
  "field_certificate",
  "field_chunks",
  "item_commitment",
  "scan_chunk",
  "scan_control",
  "scan_frame",
  "scan_budget",
  "scan_checkpoint",
] as const;

export const CANCELLABLE_STEPS = [
  "step-01",
  "step-02",
  "step-03",
  "step-04",
] as const;

/**
 * The deep shape is 1,369 sixteen-step scan transactions at the field
 * bound; a shallower depth can be requested for a quick local pass.
 */
export const DEEP_DEPTH = Number(
  process.env.MIDGARD_WSD_DEEP_DEPTH ?? DEEP_MAXIMUM_DEPTH,
);

export const coverage = createLifecycleCoverageRecorder();

/** The name of every transaction {@link record} has checked, in order. */
export const recordedNames: string[] = [];

export const record = (
  name: string,
  measurement: CompleteSignedTransactionMeasurement,
): void => {
  if (measurement.redeemerCount > 0) {
    expect(measurement.executionMemory, name).toBeGreaterThan(0n);
    expect(measurement.executionSteps, name).toBeGreaterThan(0n);
  }
  expect(measurement.executionMemory, name).toBeLessThanOrEqual(16_500_000n);
  expect(measurement.executionSteps, name).toBeLessThanOrEqual(10_000_000_000n);
  recordedNames.push(name);
};

// ---------------------------------------------------------------------------
// Shapes
// ---------------------------------------------------------------------------

export type Shape = Readonly<{
  label: string;
  /** Field 6: the transaction's script-witness items, in order. */
  items: readonly Buffer[];
  nativeTx: MidgardNativeTxFull;
  txId: string;
  carriage: WitnessSetCarriage;
  fieldBytes: number;
  certified: boolean;
}>;

/**
 * The exact step-02 successor state for an evidence value, handing over to
 * the step-03 script `nextExpectedScriptHash`.
 */
export const exactWitnessScanState = (
  nextExpectedScriptHash: string,
  evidence: WitnessScriptDecodingEvidence,
): SDK.WitnessScriptDecodingScanState => ({
  bound: {
    subject: evidence.finding.subject,
    witness_set_hash: evidence.finding.witnessSetHash,
    script_index: BigInt(evidence.finding.scriptIndex),
    accused_class: BigInt(evidence.finding.accusedClass),
  },
  total_length: BigInt(evidence.itemLength),
  item_commitment: evidence.itemCommitmentHex,
  control_cbor: evidence.initialControlCbor,
  next_expected_script_hash: nextExpectedScriptHash,
  checkpoint_hash: witnessScriptDecodingCheckpoint({
    evidence,
    controlCbor: evidence.initialControlCbor,
    nextExpectedScriptHash,
  }),
  result_class: BigInt(evidence.initialResultClass),
});

/**
 * Exact step-02 successor state for an over-bound (32,769 B) accepted
 * header-malformed shape so step 02 is exercised with matching subject,
 * witness-set hash, item commitment and checkpoint, isolating the
 * `total_length <= 32,768` field-bound refusal.
 */
export const exactOverBoundWitnessScanState = (
  nextExpectedScriptHash: string,
  shape: Shape,
): SDK.WitnessScriptDecodingScanState => {
  const item = shape.items[0]!;
  const bounded = buildMidgardBoundedItem({
    fieldIndex: WITNESS_SCRIPT_DECODING_FIELD_INDEX,
    itemIndex: 0,
    bytes: item,
  });
  const subject = SDK.acceptedVerdictSubject(shape.txId);
  const itemCommitmentHex = bounded.commitment.toString("hex");
  const accusedClass = BigInt(WitnessScriptDecodingResultClasses.Pending);
  return {
    bound: {
      subject,
      witness_set_hash: shape.carriage.witnessSetHash,
      script_index: 0n,
      accused_class: accusedClass,
    },
    total_length: BigInt(item.length),
    item_commitment: itemCommitmentHex,
    control_cbor: "",
    next_expected_script_hash: nextExpectedScriptHash,
    checkpoint_hash: witnessScriptDecodingCheckpoint({
      evidence: {
        finding: {
          subject,
          witnessSetHash: shape.carriage.witnessSetHash,
          scriptIndex: 0n,
          accusedClass,
        },
        itemLength: item.length,
        itemCommitmentHex,
      } as WitnessScriptDecodingEvidence,
      controlCbor: "",
      nextExpectedScriptHash,
    }),
    result_class: BigInt(WitnessScriptDecodingResultClasses.HeaderMalformed),
  };
};
