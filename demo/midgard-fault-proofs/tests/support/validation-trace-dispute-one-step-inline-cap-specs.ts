/** Shared specs for the `describeInlineCap` test suites so each inline-cap
 * suite can split its inline / co-shape / over-limit cases cleanly across
 * parallel test files with zero duplicated definitions. */
import { readCborBytes } from "@al-ft/midgard-core/codec";
import {
  MIDGARD_CHUNK_BYTES_K,
  MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
} from "@al-ft/midgard-core/codec/native-tx-field-access";
import {
  encodeMidgardVersionedScriptListPreimage,
  type MidgardVersionedScript,
} from "@al-ft/midgard-core/codec/versioned-script";
import { plutusV3ScriptWitness } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { fromHex } from "@lucid-evolution/lucid";

import {
  VALIDATION_TRACE_INPUT_SETS_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_PHASE_A_NATIVE_ITEM_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_REQUIRED_OBSERVER_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_SCRIPT_SOURCES_OBSERVER_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_SCRIPT_SOURCES_REDEEMER_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_SCRIPT_SOURCES_WITNESS_SCRIPT_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_SIGNATURES_ADDRESS_INLINE_MAX_PREIMAGE_BYTES,
  VALIDATION_TRACE_SIGNATURES_REQUIRED_INLINE_MAX_PREIMAGE_BYTES,
} from "../../src/validation-trace-dispute/one-step-phase-evidence.js";
import { FAILING_SCRIPT } from "../helpers/plutus-execution-block-fixture.js";
import { applyExpectedScriptParams } from "./expected-parameter-application.js";
import {
  firstObserverHash,
  observedBy,
} from "./validation-trace-dispute-native-failing-shapes.js";
import type { describeInlineCap } from "./validation-trace-dispute-one-step-inline-cap.js";
import { redeemerDataForFieldPreimage } from "./validation-trace-dispute-redeemer-field.js";

type Spec = Parameters<typeof describeInlineCap>[0];

const PADDING_PARAMETER_BYTES = 4_096;

const grownScript = (bytes: number): MidgardVersionedScript => {
  const params: string[] = [];
  for (let left = bytes; left > 0; left -= PADDING_PARAMETER_BYTES)
    params.push("70".repeat(Math.min(left, PADDING_PARAMETER_BYTES)));
  const applied = applyExpectedScriptParams(
    FAILING_SCRIPT.scriptBytes.toString("hex"),
    params,
  );
  return plutusV3ScriptWitness(
    Buffer.from(readCborBytes(fromHex(applied), 0, "padded script").value),
  );
};

export const PHASE_A_SCRIPT_PRECONDITIONS_OBSERVER_INLINE_CAP_SPEC: Spec = {
  field: "required-observer field",
  phase: "phaseAScriptPreconditions",
  semantic: 1,
  at: "phaseAScriptPreconditionsItemSemantic",
  evidence: () => ({ fieldIndex: 3, itemIndex: 0 }),
  limit: VALIDATION_TRACE_REQUIRED_OBSERVER_INLINE_MAX_PREIMAGE_BYTES,
  itemBytes: 30,
  stepOf: (items) => 27 + 9 * (items - 1),
  installs: observedBy,
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 2 * 510,
    besideBytes: 2,
  },
};

export const SCRIPT_SOURCES_OBSERVER_INLINE_CAP_SPEC: Spec = {
  field: "required-observer field",
  phase: "scriptSources",
  semantic: 25,
  at: "scriptSourcesStageSevenObserverSemantic",
  evidence: (items) => ({
    fieldIndex: 3,
    itemIndex: 0,
    claims: [firstObserverHash(items), BigInt(items)],
    yieldFields: ["scriptSourcesObserverItem", "scriptSourcesObserverBound"],
  }),
  limit: VALIDATION_TRACE_SCRIPT_SOURCES_OBSERVER_INLINE_MAX_PREIMAGE_BYTES,
  itemBytes: 30,
  stepOf: (items) => 102 + 26 * (items - 1),
  installs: observedBy,
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 15 * 510,
    besideBytes: 304,
  },
};

export const SCRIPT_SOURCES_REDEEMER_INLINE_CAP_SPEC: Spec = {
  field: "redeemer field",
  phase: "scriptSources",
  semantic: 15,
  at: "scriptSourcesStageOneRedeemerSemantic",
  evidence: () => ({ auxiliary: 27 }),
  limit: VALIDATION_TRACE_SCRIPT_SOURCES_REDEEMER_INLINE_MAX_PREIMAGE_BYTES,
  unit: "byte",
  fieldBytes: (bytes) => bytes,
  stepOf: () => 48,
  installs: (bytes) => ({
    failingRedeemerData: redeemerDataForFieldPreimage(bytes),
  }),
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 14 * 510,
    besideBytes: 8,
  },
  overAt: [
    [
      "at the consensus field's largest",
      MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
    ],
  ],
};

export const SCRIPT_SOURCES_WITNESS_SCRIPT_INLINE_CAP_SPEC: Spec = {
  field: "witness-script field",
  phase: "scriptSources",
  semantic: 5,
  at: "scriptSourcesStageZeroBeginSemantic",
  evidence: () => ({ fieldIndex: 6, itemIndex: 0 }),
  limit:
    VALIDATION_TRACE_SCRIPT_SOURCES_WITNESS_SCRIPT_INLINE_MAX_PREIMAGE_BYTES,
  unit: "padding byte",
  fieldBytes: (bytes) =>
    encodeMidgardVersionedScriptListPreimage([grownScript(bytes)]).length,
  stepOf: () => 31,
  installs: (bytes) => ({ failingScript: grownScript(bytes) }),
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 14 * 510,
    besideBytes: 7,
  },
  overAt: [
    [
      "at the inline phase-A native scripts limit",
      VALIDATION_TRACE_PHASE_A_NATIVE_ITEM_INLINE_MAX_PREIMAGE_BYTES,
    ],
  ],
};

export const INPUT_SETS_INLINE_CAP_SPEC: Spec = {
  field: "reference-input field",
  phase: "inputSets",
  semantic: 1,
  at: "inputSetsItemSemantic",
  evidence: () => ({ fieldIndex: 1 }),
  limit: VALIDATION_TRACE_INPUT_SETS_INLINE_MAX_PREIMAGE_BYTES,
  itemBytes: 40,
  stepOf: (items) => items + 11,
  installs: (items) => ({ failingReferenceInputs: items }),
  coShape: {
    label: "100 required signers",
    installs: { failingSigners: { requiredOwner: 100 } },
    steps: 99,
    besideBytes: 2,
  },
};

export const SIGNATURES_ADDRESS_INLINE_CAP_SPEC: Spec = {
  field: "address-witness field",
  phase: "signatures",
  semantic: 1,
  at: "signaturesAddressItemSemantic",
  evidence: () => ({ fieldIndex: 7 }),
  limit: VALIDATION_TRACE_SIGNATURES_ADDRESS_INLINE_MAX_PREIMAGE_BYTES,
  itemBytes: 103,
  stepOf: (items) => items + 11,
  installs: (items) => ({ failingSigners: { extraSigners: items - 1 } }),
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 2 * 510,
    besideBytes: 5,
  },
  overAt: [
    ["at one raw publication's largest", MIDGARD_CHUNK_BYTES_K],
    [
      "at the consensus field's largest",
      MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
    ],
  ],
};

export const SIGNATURES_REQUIRED_INLINE_CAP_SPEC: Spec = {
  field: "required-signer field",
  phase: "signatures",
  semantic: 2,
  at: "signaturesRequiredItemSemantic",
  evidence: () => ({ requiredSigner: true }),
  limit: VALIDATION_TRACE_SIGNATURES_REQUIRED_INLINE_MAX_PREIMAGE_BYTES,
  itemBytes: 30,
  stepOf: (items) => items + 12,
  installs: (items) => ({ failingSigners: { requiredOwner: items } }),
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 2 * 510,
    besideBytes: 2,
  },
};

export const PHASE_A_NATIVE_ITEM_INLINE_CAP_SPEC: Spec = {
  field: "witness-script field",
  phase: "phaseANativeScripts",
  semantic: 1,
  at: "phaseANativeScriptsItemSemantic",
  evidence: () => ({
    fieldIndex: 6,
    itemIndex: 0,
    itemYield: { kind: 1, name: "phaseANativeItemForeign" },
  }),
  limit: VALIDATION_TRACE_PHASE_A_NATIVE_ITEM_INLINE_MAX_PREIMAGE_BYTES,
  unit: "padding byte",
  fieldBytes: (bytes) =>
    encodeMidgardVersionedScriptListPreimage([grownScript(bytes)]).length,
  stepOf: () => 15,
  installs: (bytes) => ({ failingScript: grownScript(bytes) }),
  coShape: {
    label: "510 reference inputs",
    installs: { failingReferenceInputs: 510 },
    steps: 2 * 510,
    besideBytes: 8,
  },
};
