#!/usr/bin/env node

/**
 * Produces the JSON golden vectors for the `committed-field-shape` family of
 * `docs/spec/midgard-tx.md` §12.8 — the `(field_index, preimage)` shape verdict
 * and the wire type its two steps carry.
 *
 * Emits `demo/midgard-sdk/tests/fixtures/committed-field-shape-v1.generated.json`,
 * recomputed by `tests/committed-field-shape.test.ts`.
 *
 * Vectors are regenerated, never hand-edited. Run with `--check` to assert the
 * checked-in artifact is exactly what the producers emit today.
 *
 * usage: node scripts/generate-committed-field-shape-v1-goldens.mjs [--check]
 */

import {
  MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
  midgardFieldCommitment,
  midgardFieldStride,
} from "@al-ft/midgard-core";
import { Data } from "@lucid-evolution/lucid";

import {
  isCommittedFieldShapeViolation,
  MIDGARD_ENVELOPE_VERDICT_GRAMMATICAL,
  MIDGARD_ENVELOPE_VERDICT_NAMES,
  MIDGARD_FIELD_SHAPE_VERDICT_CODE_COUNT,
  MIDGARD_FIELD_SHAPE_VERDICT_NAMES,
  MIDGARD_FIXED_STRIDE_FIELD_INDICES,
  midgardCommittedFieldShapeVerdict,
  midgardEnvelopeVerdict,
} from "../dist/index.js";
import {
  buildPreimage,
  generatedJsonPath,
  verdictVectors,
  wireVectors,
  writeOrCheck,
} from "./generate-committed-field-shape-v1-goldens.verdict-vectors.mjs";
import { hex } from "@al-ft/midgard-core/scripts/golden-channel.mjs";

const buildGolden = () => {
  const vectors = verdictVectors.map((vector) => {
    const preimage = buildPreimage(vector.construction);
    const verdict = midgardCommittedFieldShapeVerdict(
      vector.fieldIndex,
      preimage,
    );
    const envelopeVerdict = midgardEnvelopeVerdict(preimage);
    const convicts = isCommittedFieldShapeViolation({
      fieldIndex: vector.fieldIndex,
      verdict,
    });
    if (convicts && envelopeVerdict !== MIDGARD_ENVELOPE_VERDICT_GRAMMATICAL) {
      throw new Error(
        `vector ${vector.label} is convicted by both §12.7 and §12.8`,
      );
    }
    if (
      envelopeVerdict !== MIDGARD_ENVELOPE_VERDICT_GRAMMATICAL &&
      verdict !== 1
    ) {
      throw new Error(
        `vector ${vector.label} leaves §5.1 and is not deferred to §12.7`,
      );
    }
    return {
      label: vector.label,
      note: vector.note,
      fieldIndex: vector.fieldIndex,
      fieldStride: midgardFieldStride(vector.fieldIndex),
      construction: vector.construction,
      byteCount: preimage.length,
      preimageCommitment: hex(midgardFieldCommitment(preimage)),
      envelopeVerdict,
      envelopeVerdictName: MIDGARD_ENVELOPE_VERDICT_NAMES[envelopeVerdict],
      verdict,
      verdictName: MIDGARD_FIELD_SHAPE_VERDICT_NAMES[verdict],
      convicts,
    };
  });
  const reached = new Set(vectors.map((vector) => vector.verdict));
  if (reached.size !== MIDGARD_FIELD_SHAPE_VERDICT_CODE_COUNT) {
    throw new Error(
      `verdict vectors reach ${String(reached.size)} of ` +
        `${String(MIDGARD_FIELD_SHAPE_VERDICT_CODE_COUNT)} codes`,
    );
  }
  const slots = new Set(vectors.map((vector) => vector.fieldIndex));
  for (const fieldIndex of MIDGARD_FIXED_STRIDE_FIELD_INDICES) {
    if (!slots.has(fieldIndex)) {
      throw new Error(`no vector at fixed-stride slot ${String(fieldIndex)}`);
    }
  }
  return {
    schema: "midgard-committed-field-shape-golden",
    version: 1,
    specDocument: "docs/spec/midgard-tx.md",
    generator:
      "demo/midgard-sdk/scripts/generate-committed-field-shape-v1-goldens.mjs",
    verdictCodeCount: MIDGARD_FIELD_SHAPE_VERDICT_CODE_COUNT,
    verdictNames: [...MIDGARD_FIELD_SHAPE_VERDICT_NAMES],
    fixedStrideFieldIndices: [...MIDGARD_FIXED_STRIDE_FIELD_INDICES],
    fieldByteBound: MIDGARD_MAX_TRANSACTION_AGGREGATE_FIELD_BYTES,
    vectors,
    wireVectors: wireVectors.map((vector) => ({
      label: vector.label,
      aikenType: vector.aikenType,
      value: JSON.parse(
        JSON.stringify(vector.value, (_key, entry) =>
          typeof entry === "bigint" ? `${entry}n` : entry,
        ),
      ),
      cborHex: Data.to(vector.value, vector.schema),
    })),
  };
};

writeOrCheck(generatedJsonPath, `${JSON.stringify(buildGolden(), null, 2)}\n`);
