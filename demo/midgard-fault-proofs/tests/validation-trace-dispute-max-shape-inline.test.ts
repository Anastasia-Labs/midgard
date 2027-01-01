/** The validation-trace dispute runner from Init to conviction at the
 * deepest trace admission takes, the failing transaction's redeemer field at
 * the inline observe limit and the operator's thread at the trace's last CEK
 * compute step (validation-trace-dispute-max-shape-case.ts). */
import { describe } from "vitest";

import { VALIDATION_TRACE_INLINE_OBSERVE_MAX_PREIMAGE_BYTES } from "../src/validation-trace-dispute/one-step-canonical-decode.js";
import { deepestCase } from "./support/validation-trace-dispute-max-shape-case.js";

describe("validation-trace dispute runner at the deepest trace admission takes", () => {
  deepestCase({
    group: 0,
    successor: {
      fieldBytes: VALIDATION_TRACE_INLINE_OBSERVE_MAX_PREIMAGE_BYTES,
    },
  });
});
