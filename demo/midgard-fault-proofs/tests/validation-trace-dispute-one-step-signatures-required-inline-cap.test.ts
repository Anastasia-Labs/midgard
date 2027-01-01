/** Signatures required-signer inline-cap slice: inline and co-shape. */
import { describeInlineCap } from "./support/validation-trace-dispute-one-step-inline-cap.js";
import { SIGNATURES_REQUIRED_INLINE_CAP_SPEC } from "./support/validation-trace-dispute-one-step-inline-cap-specs.js";

describeInlineCap({
  ...SIGNATURES_REQUIRED_INLINE_CAP_SPEC,
  only: ["inline", "coShape"],
});
