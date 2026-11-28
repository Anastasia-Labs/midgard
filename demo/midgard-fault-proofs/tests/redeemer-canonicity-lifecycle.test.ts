import "./support/committed-field-shape-emulator.committed-field-shape-scenario-material.js";
import "./support/emulator/blueprints.js";
import "./support/emulator/emulator-context.js";
import "./support/emulator/harness.js";
import "./support/emulator/header-fixtures.js";
import "./support/emulator/measurement.js";
import "./support/emulator/reference-scripts.js";
import "./support/emulator/removal-deployment.build-removal-deployment-info.js";
import "./support/emulator/setup-tx.js";
import "./support/submit-init/removal.js";
import "./support/submit-init/successor.js";
import "./support/submit-init/forced-transitions.js";
import "./support/emulator/reference-scripts.publish-fault-proof-witness-reference-scripts.js";
import "./redeemer-canonicity-lifecycle.init-thread.js";
import "./redeemer-canonicity-lifecycle.redeemer-canonicity-accepted-lifecycle.js";
import "./redeemer-canonicity-lifecycle.redeemer-canonicity-forced-lifecycle.js";
import "./redeemer-canonicity-lifecycle.redeemer-canonicity-forced-accepted-lifecycle.js";

import { describe, it } from "vitest";

import { refuseFinalizeAgainstHonestCanonicalRedeemer } from "./redeemer-canonicity-lifecycle.redeemer-canonicity-forced-accepted-lifecycle.js";

describe("redeemer-canonicity forced wrongful acceptance", () => {
  it(
    "refuses to finalize a wrongful-acceptance thread against an honest canonical redeemer",
    refuseFinalizeAgainstHonestCanonicalRedeemer,
    300_000,
  );
});
