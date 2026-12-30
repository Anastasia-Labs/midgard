/** Signatures address-witness inline-cap slice: over inline limit. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { SIGNATURES_ADDRESS_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...SIGNATURES_ADDRESS_INLINE_CAP_SPEC,
  only: ["over"],
});
