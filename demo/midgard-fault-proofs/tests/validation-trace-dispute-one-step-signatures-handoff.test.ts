/** The validation-trace dispute runner at the signatures step after state
 * 14 of our trace, which hands the transaction to the native-script phase: driven through the phase resolver and the
 * signatures handoff semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "signatures handoff",
    from: 14,
    phase: "signatures",
    semantic: 3,
    at: "signaturesHandoffSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the signatures handoff semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/signatures_handoff_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
