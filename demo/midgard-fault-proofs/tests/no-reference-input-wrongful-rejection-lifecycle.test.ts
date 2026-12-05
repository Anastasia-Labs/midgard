import { NO_REFERENCE_INPUT_KIND } from "../src/no-reference-input/wrongful-rejection.js";
import { registerInputExistenceWrongfulRejectionLifecycle } from "./support/input-existence-wrongful-rejection-lifecycle-cases.js";

registerInputExistenceWrongfulRejectionLifecycle(NO_REFERENCE_INPUT_KIND, {
  pinTranscript: true,
});
