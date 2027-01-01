/** Script-sources observer inline-cap slice: beside co-shape. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { SCRIPT_SOURCES_OBSERVER_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...SCRIPT_SOURCES_OBSERVER_INLINE_CAP_SPEC,
  only: ["coShape"],
});
