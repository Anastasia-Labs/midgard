import { describe, it } from "vitest";

import { exerciseForcedLifecycle } from "./input-set-uniqueness-wrongful-rejection-lifecycle.exercise-forced-lifecycle.js";

describe("input-set-uniqueness wrongful-rejection lifecycle", () => {
  it("cancels at every forced boundary, restarts, resumes exactly, and rejects reference-script substitution", async () => {
    await exerciseForcedLifecycle({ referenceCount: 400, complete: false });
  }, 600_000);

  it("authenticates the maximum 819-reference field through every batch, permanent mint, and leased removal", async () => {
    await exerciseForcedLifecycle({ referenceCount: 819, complete: true });
  }, 600_000);
});
