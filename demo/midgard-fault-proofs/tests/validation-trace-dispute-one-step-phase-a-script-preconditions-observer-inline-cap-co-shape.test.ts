/** Phase-A script-preconditions observer inline-cap slice: beside co-shape. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { PHASE_A_SCRIPT_PRECONDITIONS_OBSERVER_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...PHASE_A_SCRIPT_PRECONDITIONS_OBSERVER_INLINE_CAP_SPEC,
  only: ["coShape"],
});
