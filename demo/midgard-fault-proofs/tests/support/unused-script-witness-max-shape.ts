import type { MidgardVersionedScript } from "@al-ft/midgard-core";

import { prepareUnusedScriptWitnessProof } from "../../src/unused-script-witness/prover.js";
import { UNUSED_SCRIPT_WITNESS_DIRECT_WALK } from "../../src/unused-script-witness/workflow.js";
import {
  driveDirectWalkThread,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
} from "./direct-walk-emulator.js";
import { largest } from "./largest-fitting.js";
import {
  expectedHash,
  type IntegritySubjectShape,
  nativeScript,
  setupIntegrityScenario,
} from "./script-integrity-hash-mismatch-emulator.subject.js";
import {
  deepPurposeShape,
  FIELD_CAP,
  fieldBytes,
  ONE,
  type PurposeDimensions,
  RECEIVED,
  shapeOf,
  SPENT,
} from "./script-purpose-max-shape.js";

export const witnessCount = (shape: IntegritySubjectShape) =>
  (shape.observers ?? []).length +
  (shape.mints ?? []).length +
  (shape.witnesses ?? []).length;

export const FILLER_SLOT = 1 << 30;
const fillers = (count: number) =>
  Array.from({ length: count }, (_, index) =>
    nativeScript(BigInt(FILLER_SLOT + index)),
  );

export const fillWitnesses = (
  shape: IntegritySubjectShape,
  extra: readonly MidgardVersionedScript[],
): IntegritySubjectShape => {
  const withFillers = (count: number): IntegritySubjectShape => ({
    ...shape,
    witnesses: [...(shape.witnesses ?? []), ...fillers(count), ...extra],
  });
  return withFillers(
    largest(
      0,
      FIELD_CAP,
      (count) => fieldBytes(withFillers(count)).witnesses <= FIELD_CAP,
    ),
  );
};

export const honestMaximum = (dimensions: PurposeDimensions) => {
  const received = (bytes: number): MidgardVersionedScript => ({
    language: "PlutusV3",
    scriptBytes: Buffer.alloc(bytes, 0x5b),
  });
  const size = largest(
    2,
    FIELD_CAP,
    (bytes) =>
      fieldBytes(
        shapeOf(dimensions, expectedHash("PlutusV3"), [SPENT, received(bytes)]),
      ).witnesses <= FIELD_CAP,
  );
  return shapeOf(dimensions, expectedHash("PlutusV3"), [SPENT, received(size)]);
};

export const withUnused = (bytes: number) =>
  shapeOf(ONE, expectedHash("PlutusV3"), [
    SPENT,
    RECEIVED,
    { language: "PlutusV3", scriptBytes: Buffer.alloc(bytes, 0x5c) },
  ]);

export const deepShapeOf = (dimensions: PurposeDimensions) => {
  const { shape, received, extra } = deepPurposeShape(
    dimensions,
    expectedHash("PlutusV3"),
    1,
  );
  return { shape: fillWitnesses(shape, extra), audited: extra[0]!, received };
};

export const driveUnusedWitnessMaxShape = async (
  shape: IntegritySubjectShape,
  scriptIndex: bigint,
) => {
  const walk = UNUSED_SCRIPT_WITNESS_DIRECT_WALK;
  const harness = await makeDirectWalkHarness(walk);
  const references = await publishDirectWalkRoles(harness, walk);
  const scenario = await setupIntegrityScenario({
    harness,
    shape,
    source: { kind: "normal" },
  });
  const run = await driveDirectWalkThread({
    walk,
    prepare: (input) =>
      prepareUnusedScriptWitnessProof({ ...input, scriptIndex }),
    harness,
    scenario,
    references,
  });
  return { harness, scenario, run };
};
