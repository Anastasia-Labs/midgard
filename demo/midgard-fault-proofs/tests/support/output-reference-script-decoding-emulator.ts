/**
 * Emulator fixtures and stage drivers for the `outputReferenceScriptDecoding`
 * lifecycle suite: canonical accepted and forced blocks whose subject outputs
 * carry a versioned reference script, the registered six-step chain, and one
 * recorder that checks every complete signed measurement.
 */

import "./emulator/harness.js";
import "./emulator/measurement.js";
import "./emulator/native-tx.js";
import "./emulator/reference-scripts.js";
import "./emulator/registered-chain.js";
import "./emulator/removal-deployment.js";
import "./submit-init-emulator-fixtures.js";
import "./submit-init-emulator-shared.js";
import "./output-reference-script-decoding-emulator.commit-accepted-block.js";
import "./output-reference-script-decoding-emulator.commit-forced-block.js";
import "./output-reference-script-decoding-emulator.make-output-reference-stages.js";
export {
  type AcceptedSubject,
  commitAcceptedBlock,
  createMeasurementRecorder,
  type ForcedLeafSpec,
  type Harness,
  makeOutputReferenceHarness,
  maximumWideScriptOutput,
  type Measurement,
  type MeasurementRecorder,
  nestedScript,
  network,
  OUTPUT_REFERENCE_CATEGORY_ID,
  OUTPUT_REFERENCE_MAX_OUTPUT_BYTES,
  OUTPUT_REFERENCE_REASON_ARMS,
  type OutputReferenceContext,
  outputWithNativeScript,
  outputWithoutReferenceScript,
  outputWithPlutusScript,
  outputWithRawNativePayload,
  rawNativeOutputOfLength,
  registeredContracts,
  signatureScript,
  subjectTransaction,
  wideScript,
} from "./output-reference-script-decoding-emulator.commit-accepted-block.js";
export {
  commitForcedBlock,
  type ForcedLeaf,
  foreignForcedMembership,
  publishFamilyReferences,
} from "./output-reference-script-decoding-emulator.commit-forced-block.js";
export { makeOutputReferenceStages } from "./output-reference-script-decoding-emulator.make-output-reference-stages.js";
