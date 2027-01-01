/** Phase-A native-item inline-cap slice: inline and co-shape. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { PHASE_A_NATIVE_ITEM_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...PHASE_A_NATIVE_ITEM_INLINE_CAP_SPEC,
  only: ["inline", "coShape"],
});
