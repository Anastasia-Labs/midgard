/** The validation-trace dispute runner at a CEK builtin step of core group 8,
 * a BLS final verification (bls12_381_finalVerify), driven through the
 * binder and the group's arm chain to the award
 * (support/validation-trace-dispute-one-step-cek-builtin-drive.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describeCekBuiltinStep } from "./support/validation-trace-dispute-one-step-cek-builtin-drive.js";

describeCekBuiltinStep(
  {
    group: 8,
    arm: 37,
    arms: ["blsBudget", "blsRoots", "blsFinal"],
  },
  (drive) => {
    it("refuses a hop whose successor keeps the hop's own progress, at the BLS roots", async () => {
      const refused = await drive.unadvanced();
      await expectOnchainRefusal(refused.build, {
        refusedBy: "fraud_proofs/validation_trace/cek_core_bls_roots",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
