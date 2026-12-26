/** The validation-trace dispute runner at the resolve-inputs membership finalize at the thin terminal, which attaches nothing
 * after state 29 of our trace, driven through the phase resolver and the
 * resolve-inputs membership finalize semantic resolver, beside no descriptor yield, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "resolve-inputs membership finalize at the thin terminal, which attaches nothing",
    from: 29,
    phase: "resolveInputs",
    semantic: 4,
    evidence: { auxiliary: 31, yieldList: [] },
    at: "resolveInputsMembershipFinalizeSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the resolve-inputs membership finalize semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);

    it("refuses the step invoking a descriptor yield where it attaches nothing", async () => {
      const refused = await drive.otherYieldList([
        "ledgerOutputDescriptorScanFacts",
      ]);
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
