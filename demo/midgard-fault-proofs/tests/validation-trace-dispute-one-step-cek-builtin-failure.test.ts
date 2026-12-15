/** The validation-trace dispute runner at a CEK builtin step of core group 9,
 * a direct builtin's failure (divideInteger by zero), driven through the
 * binder and the group's arm chain to the award
 * (support/validation-trace-dispute-one-step-cek-builtin-drive.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describeCekBuiltinStep } from "./support/validation-trace-dispute-one-step-cek-builtin-drive.js";

describeCekBuiltinStep(
  {
    group: 9,
    arm: 38,
    arms: ["failureKnown", "failureBudget"],
  },
  (drive) => {
    it("refuses a hop whose successor keeps the hop's own progress, at the failure budget", async () => {
      const refused = await drive.unadvanced();
      await expectOnchainRefusal(refused.build, {
        refusedBy: "fraud_proofs/validation_trace/cek_core_failure_budget",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
