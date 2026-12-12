/** The validation-trace dispute runner at the signatures step after state
 * 13 of our trace, whose failing transaction requires its owner's signature: the step reads that required signer: driven through the phase resolver and the
 * signatures required item semantic resolver, beside the required-signer field carried inline and the signer's membership among the transaction's signers, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "signatures required item",
    from: 13,
    phase: "signatures",
    semantic: 2,
    evidence: { requiredSigner: true },
    failingSigners: { requiredOwner: 1 },
    at: "signaturesRequiredItemSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the signatures required item semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/signatures_required_item_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
