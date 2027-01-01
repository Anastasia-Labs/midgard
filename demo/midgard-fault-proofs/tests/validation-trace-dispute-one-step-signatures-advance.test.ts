/** The validation-trace dispute runner at the signatures step after state
 * 13 of our trace, which closes the failing transaction's empty required-signer scan: driven through the phase resolver and the
 * signatures advance semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "signatures advance",
    from: 13,
    phase: "signatures",
    semantic: 0,
    at: "signaturesAdvanceSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the signatures advance semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/signatures_advance_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
