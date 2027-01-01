/**
 * Emulator fixtures and stage drivers for the `outputReferenceScriptDecoding`
 * lifecycle suite: canonical accepted and forced blocks whose subject outputs
 * carry a versioned reference script, the registered six-step chain, and one
 * recorder that checks every complete signed measurement.
 */

export {
  commitAcceptedBlock,
  createMeasurementRecorder,
  makeOutputReferenceHarness,
  maximumWideScriptOutput,
  nestedScript,
  OUTPUT_REFERENCE_CATEGORY_ID,
  OUTPUT_REFERENCE_MAX_OUTPUT_BYTES,
  OUTPUT_REFERENCE_REASON_ARMS,
  type OutputReferenceContext,
  outputWithNativeScript,
  outputWithoutReferenceScript,
  outputWithRawNativePayload,
  rawNativeOutputOfLength,
  signatureScript,
  subjectTransaction,
} from "./output-reference-script-decoding-emulator.commit-accepted-block.js";
export {
  commitForcedBlock,
  forcedEvidence,
  type ForcedLeaf,
  forcedSourceOf,
  foreignForcedMembership,
  publishFamilyReferences,
} from "./output-reference-script-decoding-emulator.commit-forced-block.js";
export { makeOutputReferenceStages } from "./output-reference-script-decoding-emulator.make-output-reference-stages.js";
