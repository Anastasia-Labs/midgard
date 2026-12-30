import { prepareScriptIntegrityHashMismatchProof } from "../../src/script-integrity-hash-mismatch/prover.js";
import { SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK } from "../../src/script-integrity-hash-mismatch/workflow.js";
import {
  driveDirectWalkThread,
  makeDirectWalkHarness,
  publishDirectWalkRoles,
  type StepMeasurement,
} from "./direct-walk-emulator.js";
import {
  type IntegritySubjectShape,
  setupIntegrityScenario,
} from "./script-integrity-hash-mismatch-emulator.subject.js";

export const pageSizes = (steps: readonly StepMeasurement[], prefix: string) =>
  steps.flatMap(({ label }) => {
    const match = label.endsWith(")") && label.startsWith(`${prefix} `);
    return match ? [Number(label.slice(label.lastIndexOf("(") + 1, -1))] : [];
  });

export const driveIntegrityMaxShape = async (shape: IntegritySubjectShape) => {
  const walk = SCRIPT_INTEGRITY_HASH_MISMATCH_DIRECT_WALK;
  const harness = await makeDirectWalkHarness(walk);
  const references = await publishDirectWalkRoles(harness, walk);
  const scenario = await setupIntegrityScenario({
    harness,
    shape,
    source: { kind: "normal" },
  });
  const run = await driveDirectWalkThread({
    walk,
    prepare: prepareScriptIntegrityHashMismatchProof,
    harness,
    scenario,
    references,
  });
  return { harness, scenario, run };
};
