#!/usr/bin/env node

/**
 * Produces the JSON golden vectors for the `canonical-decodability` family of
 * `docs/spec/midgard-tx.md` §12.7 — the total §5.1 envelope verdict and the two
 * wire types the family's two steps carry.
 *
 * Emits `demo/midgard-sdk/tests/fixtures/canonical-decodability-v1.generated.json`,
 * recomputed by `tests/canonical-decodability.test.ts`.
 *
 * Vectors are regenerated, never hand-edited. Run with `--check` to assert the
 * checked-in artifact is exactly what the producers emit today.
 *
 * usage: node scripts/generate-canonical-decodability-v1-goldens.mjs [--check]
 */

import { Data } from "@lucid-evolution/lucid";

import {
  MIDGARD_ENVELOPE_VERDICT_CODE_COUNT,
  MIDGARD_ENVELOPE_VERDICT_NAMES,
  midgardEnvelopeVerdict,
} from "../dist/index.js";
import {
  generatedJsonPath,
  verdictVectors,
  wireVectors,
  writeOrCheck,
} from "./generate-canonical-decodability-v1-goldens.verdict-vectors.mjs";
import { hex } from "@al-ft/midgard-core/scripts/golden-channel.mjs";

const buildGolden = () => {
  const vectors = verdictVectors.map((vector) => {
    const verdict = midgardEnvelopeVerdict(vector.preimage);
    return {
      label: vector.label,
      note: vector.note,
      preimage: hex(vector.preimage),
      byteCount: vector.preimage.length,
      verdict,
      verdictName: MIDGARD_ENVELOPE_VERDICT_NAMES[verdict],
    };
  });
  const reached = new Set(vectors.map((vector) => vector.verdict));
  if (reached.size !== MIDGARD_ENVELOPE_VERDICT_CODE_COUNT) {
    throw new Error(
      `verdict vectors reach ${String(reached.size)} of ` +
        `${String(MIDGARD_ENVELOPE_VERDICT_CODE_COUNT)} codes`,
    );
  }
  return {
    schema: "midgard-canonical-decodability-golden",
    version: 1,
    specDocument: "docs/spec/midgard-tx.md",
    generator:
      "demo/midgard-sdk/scripts/generate-canonical-decodability-v1-goldens.mjs",
    verdictCodeCount: MIDGARD_ENVELOPE_VERDICT_CODE_COUNT,
    verdictNames: [...MIDGARD_ENVELOPE_VERDICT_NAMES],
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
