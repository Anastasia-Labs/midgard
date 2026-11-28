/** Shared real-contract emulator fixtures for the missing-signature family. */

import "./native-script-decoding-emulator.js";
import "./submit-init-emulator-shared.js";
import "./missing-signature-emulator.build-missing-signature-subject.js";
import "./missing-signature-emulator.submit-raw-missing-signature-step04.js";
export {
  buildMissingSignatureSubject,
  makeMissingSignatureEmulatorHarness,
  MISSING_SIGNATURE_EMULATOR_PROVER_POLICY,
  MISSING_SIGNATURE_FIRST_RAW_WITNESS_COUNT,
  MISSING_SIGNATURE_MAX_ADMISSIBLE_WITNESS_COUNT,
  MISSING_SIGNATURE_TARGET_HASH,
  MISSING_SIGNATURE_TARGET_VKEY,
  missingSignatureFinding,
  missingSignatureProverDeps,
  type MissingSignatureScenario,
  publishMissingSignatureReferenceScripts,
  setupMissingSignatureScenario,
} from "./missing-signature-emulator.build-missing-signature-subject.js";
export {
  publishMissingSignatureField07Certificate,
  submitRawMissingSignatureStep04,
} from "./missing-signature-emulator.submit-raw-missing-signature-step04.js";
