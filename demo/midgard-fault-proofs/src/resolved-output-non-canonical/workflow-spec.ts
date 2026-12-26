import type { CursorFamilySpec } from "../workflow/cursor-family-state.js";

export const RESOLVED_OUTPUT_NON_CANONICAL_CURSOR_SPEC = Object.freeze({
  category: "resolvedOutputNonCanonical",
  stepCount: 7,
  successors: Object.freeze({
    1: Object.freeze([2] as const),
    2: Object.freeze([2, 3] as const),
    // A coordinate naming no input skips the output reads.
    3: Object.freeze([4, 7] as const),
    4: Object.freeze([5] as const),
    5: Object.freeze([5, 6, 7] as const),
    6: Object.freeze([6, 7] as const),
    7: Object.freeze(["proof_token"] as const),
  }),
}) satisfies CursorFamilySpec<"resolvedOutputNonCanonical">;
