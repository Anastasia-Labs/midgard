/** The validation-trace dispute runner at the compact-binding step after
 * state 9 of our trace, driven through the phase resolver and the
 * compact-binding semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "compact-binding",
    from: 9,
    phase: "compactBinding",
    at: "compactBindingSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the compact-binding semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy: "fraud_proofs/validation_trace/compact_binding_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
