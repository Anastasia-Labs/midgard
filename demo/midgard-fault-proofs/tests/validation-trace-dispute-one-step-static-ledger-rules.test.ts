/** The validation-trace dispute runner at the static-ledger-rules step after
 * state 10 of our trace, driven through the phase resolver and the
 * static-ledger-rules semantic resolver to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "static-ledger-rules",
    from: 10,
    phase: "staticLedgerRules",
    at: "staticLedgerRulesSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the static-ledger-rules semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/static_ledger_rules_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
