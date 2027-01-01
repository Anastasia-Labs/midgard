/** The validation-trace dispute runner at the signatures step after state
 * 12 of our trace, which reads the failing transaction's one address witness: driven through the phase resolver and the
 * signatures address item semantic resolver, beside the address-witness field carried inline, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "signatures address item",
    from: 12,
    phase: "signatures",
    semantic: 1,
    evidence: { fieldIndex: 7 },
    at: "signaturesAddressItemSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the signatures address item semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/signatures_address_item_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
