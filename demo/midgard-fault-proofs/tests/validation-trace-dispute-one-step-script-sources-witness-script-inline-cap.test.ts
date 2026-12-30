/** Script-sources witness-script inline-cap slice: inline and co-shape. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { SCRIPT_SOURCES_WITNESS_SCRIPT_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...SCRIPT_SOURCES_WITNESS_SCRIPT_INLINE_CAP_SPEC,
  only: ["inline", "coShape"],
});
