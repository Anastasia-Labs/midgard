/** Phase-A native-item inline-cap slice: over inline limit. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { PHASE_A_NATIVE_ITEM_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...PHASE_A_NATIVE_ITEM_INLINE_CAP_SPEC,
  only: ["over"],
});
