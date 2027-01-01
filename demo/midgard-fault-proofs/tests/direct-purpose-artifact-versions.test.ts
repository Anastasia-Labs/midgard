/** Every direct purpose family admits an artifact only under its own version,
 * never under another family's. */
import { describe, expect, it } from "vitest";

import { admitDirectPurposeArtifact } from "../src/direct-purpose-family/artifact.js";
import type { DirectPurposeReplay } from "../src/direct-purpose-family/artifact-family.js";
import { DISTINCT_ASSET_ACCUMULATION_LIMIT_ARTIFACT_FAMILY } from "../src/distinct-asset-accumulation-limit/replay.js";
import { EXECUTION_NATIVE_SCRIPT_INVALID_ARTIFACT_FAMILY } from "../src/execution-native-script-invalid/replay.js";
import { EXECUTION_SOURCE_SCRIPT_DECODING_ARTIFACT_FAMILY } from "../src/execution-source-script-decoding/replay.js";
import { MISSING_REDEEMER_ARTIFACT_FAMILY } from "../src/missing-redeemer/replay.js";
import { MISSING_SCRIPT_SOURCE_ARTIFACT_FAMILY } from "../src/missing-script-source/replay.js";
import { RECEIVE_PURPOSE_LANGUAGE_ARTIFACT_FAMILY } from "../src/receive-purpose-language/replay.js";
import { SCRIPT_INTEGRITY_HASH_MISMATCH_ARTIFACT_FAMILY } from "../src/script-integrity-hash-mismatch/replay.js";
import { UNUSED_REDEEMER_ARTIFACT_FAMILY } from "../src/unused-redeemer/replay.js";
import { UNUSED_SCRIPT_WITNESS_ARTIFACT_FAMILY } from "../src/unused-script-witness/replay.js";

const FAMILIES = [
  MISSING_REDEEMER_ARTIFACT_FAMILY,
  MISSING_SCRIPT_SOURCE_ARTIFACT_FAMILY,
  UNUSED_REDEEMER_ARTIFACT_FAMILY,
  RECEIVE_PURPOSE_LANGUAGE_ARTIFACT_FAMILY,
  EXECUTION_SOURCE_SCRIPT_DECODING_ARTIFACT_FAMILY,
  DISTINCT_ASSET_ACCUMULATION_LIMIT_ARTIFACT_FAMILY,
  EXECUTION_NATIVE_SCRIPT_INVALID_ARTIFACT_FAMILY,
  SCRIPT_INTEGRITY_HASH_MISMATCH_ARTIFACT_FAMILY,
  UNUSED_SCRIPT_WITNESS_ARTIFACT_FAMILY,
];

describe.each(FAMILIES)("the $label artifact", (family) => {
  it("refuses an artifact journaled under another family's version", async () => {
    const other = FAMILIES.find(
      (f) => f.artifactVersion !== family.artifactVersion,
    )!.artifactVersion;
    await expect(
      admitDirectPurposeArtifact<DirectPurposeReplay>(family, {
        schemaVersion: other,
        headerHash: "00",
        detectionId: "",
        coordinate: { sourceKind: 0, sourceIndex: 0 },
        payloadEnvelopeCbor: "00",
        predecessorWitness: null,
      }),
    ).rejects.toThrow(`${family.label} artifact shape changed`);
  });
});
