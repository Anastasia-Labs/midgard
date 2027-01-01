import { describe, it } from "vitest";

import { runInvalidSignatureWrongfulRejectionScenario } from "./support/invalid-signature-wrongful-emulator.run-invalid-signature-wrongful-rejection-scenario.js";

describe("invalidSignature forced verdict real lifecycle", () => {
  it.each([{ accused: "invalid" as const }, { accused: "honest" as const }])(
    "checks a forced acceptance with an $accused witness on chain",
    ({ accused }) =>
      runInvalidSignatureWrongfulRejectionScenario({
        decoyWitnessCount: 1,
        accused,
        rejectedIndex: null,
        accepted: true,
      }),
    600_000,
  );
  it.each([
    { decoyWitnessCount: 0, accused: "honest" as const, rejectedIndex: null },
    { decoyWitnessCount: 139, accused: "honest" as const, rejectedIndex: null },
    { decoyWitnessCount: 317, accused: "honest" as const, rejectedIndex: null },
    { decoyWitnessCount: 0, accused: "honest" as const, rejectedIndex: 1n },
    { decoyWitnessCount: 0, accused: "honest" as const, rejectedIndex: -1n },
    { decoyWitnessCount: 0, accused: "invalid" as const, rejectedIndex: null },
    {
      decoyWitnessCount: 317,
      accused: "honest" as const,
      rejectedIndex: null,
      deepMembership: true,
    },
  ])(
    "runs exact forced lifecycle $decoyWitnessCount/$accused/$rejectedIndex/$deepMembership",
    (scenario) => runInvalidSignatureWrongfulRejectionScenario(scenario),
    600_000,
  );
});
