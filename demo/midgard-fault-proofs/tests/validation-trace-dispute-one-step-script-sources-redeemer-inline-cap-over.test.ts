/** Script-sources redeemer inline-cap slice: over inline limit. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { SCRIPT_SOURCES_REDEEMER_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...SCRIPT_SOURCES_REDEEMER_INLINE_CAP_SPEC,
  only: ["over"],
});
