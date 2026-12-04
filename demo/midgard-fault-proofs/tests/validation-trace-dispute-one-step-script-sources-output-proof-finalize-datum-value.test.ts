/** The validation-trace dispute runner at the script-sources output proof finalize that attaches the datum and value summaries, after state 68 of our
 * trace, driven through the phase resolver and the script-sources output
 * proof finalize semantic resolver, beside the datum summary and value summary descriptor yields, to the award
 * (support/validation-trace-dispute-one-step-phase-step.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describePhaseStep } from "./support/validation-trace-dispute-one-step-phase-step.js";

describePhaseStep(
  {
    role: "script-sources output proof finalize that attaches the datum and value summaries",
    from: 68,
    phase: "scriptSources",
    semantic: 3,
    evidence: {
      auxiliary: 31,
      yieldList: [
        "ledgerOutputDescriptorDatumSummary",
        "ledgerOutputDescriptorValueSummary",
      ],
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

    it("refuses the step invoking its descriptor yields out of order", async () => {
      const refused = await drive.otherYieldList([
        "ledgerOutputDescriptorValueSummary",
        "ledgerOutputDescriptorDatumSummary",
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
