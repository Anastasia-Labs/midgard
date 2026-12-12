/** The validation-trace dispute runner at the phase-A native scripts step
 * after state 15 of our trace, which reads the failing transaction's one
 * witness script, a Plutus script: driven through the phase resolver and
 * the phase-A native scripts item semantic resolver, beside the
 * witness-script field carried inline and the foreign item yield the
 * script's kind selects, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "phase-A native scripts item",
    from: 15,
    phase: "phaseANativeScripts",
    semantic: 1,
    evidence: {
      fieldIndex: 6,
      itemIndex: 0,
      itemYield: { kind: 1, name: "phaseANativeItemForeign" },
    },
    at: "phaseANativeScriptsItemSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the phase-A native scripts item semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/phase_a_native_scripts_item_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);

    it("refuses the item step invoking the native item yield beside a Plutus script, at that yield", async () => {
      const refused = await drive.otherYield({
        kind: 0,
        name: "phaseANativeItemNative",
      });
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
