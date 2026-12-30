/** Input-sets inline-cap slice: inline and co-shape. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { INPUT_SETS_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...INPUT_SETS_INLINE_CAP_SPEC,
  only: ["inline", "coShape"],
});
