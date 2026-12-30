/** Input-sets inline-cap slice: over inline limit. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { INPUT_SETS_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...INPUT_SETS_INLINE_CAP_SPEC,
  only: ["over"],
});
