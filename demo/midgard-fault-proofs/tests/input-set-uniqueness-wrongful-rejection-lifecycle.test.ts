import "./support/emulator/emulator-context.js";
import "./support/emulator/measurement.js";
import "./support/emulator/reference-scripts.js";
import "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import "./support/emulator/setup-tx.js";
import "./support/input-set-uniqueness-emulator.build-input-set-uniqueness-fixture.js";
import "./support/submit-init/forced-transitions.js";
import "./support/emulator/proof-fit.js";
import "./support/emulator/blueprints.js";
import "./support/emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import "./input-set-uniqueness-wrongful-rejection-lifecycle.exercise-forced-lifecycle.js";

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
