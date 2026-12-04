/** The validation-trace dispute runner at the script-sources output proof finalize at the thin terminal, which attaches nothing, after state 71 of our
 * trace, driven through the phase resolver and the script-sources output
 * proof finalize semantic resolver, beside no descriptor yield, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources output proof finalize at the thin terminal, which attaches nothing",
    from: 71,
    phase: "scriptSources",
    semantic: 3,
    evidence: { auxiliary: 31, yieldList: [] },
    at: "scriptSourcesOutputProofFinalizeSemantic",
  },
  (drive) => {
    it("refuses a transition other than the one the phase resolver committed, at the script-sources output proof finalize semantic resolver", async () => {
      const refused = await drive.otherTransition();
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1",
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
          "fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
