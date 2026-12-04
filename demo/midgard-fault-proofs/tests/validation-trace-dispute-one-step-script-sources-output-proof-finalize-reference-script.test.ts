/** The validation-trace dispute runner at the script-sources output proof finalize that attaches the reference script, after state 69 of our
 * trace, driven through the phase resolver and the script-sources output
 * proof finalize semantic resolver, beside the reference-script descriptor yield, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources output proof finalize that attaches the reference script",
    from: 69,
    phase: "scriptSources",
    semantic: 3,
    evidence: {
      auxiliary: 31,
      yieldList: ["ledgerOutputDescriptorReferenceScript"],
    },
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

    it("refuses the step invoking a descriptor yield other than its fact group's", async () => {
      const refused = await drive.otherYieldList([
        "ledgerOutputDescriptorScanFacts",
      ]);
      await expectOnchainRefusal(refused.build, {
        refusedBy:
          "fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1",
        check: /^expect candidate_role == role_asset_name/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
