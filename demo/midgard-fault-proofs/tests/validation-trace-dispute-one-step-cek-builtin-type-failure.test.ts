/** The validation-trace dispute runner at a CEK builtin step of core group
 * 10, a builtin's type failure (addInteger over bytes), driven through the
 * binder and the group's arm chain to the award
 * (support/validation-trace-dispute-one-step-cek-builtin-drive.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describeCekBuiltinStep } from "./support/validation-trace-dispute-one-step-cek-builtin-drive.js";

describeCekBuiltinStep(
  {
    group: 10,
    arm: 39,
    arms: ["typeFailureRoots", "typeFailureKinds"],
  },
  (drive) => {
    it("refuses a hop whose successor keeps the hop's own progress, at the type failure kinds", async () => {
      const refused = await drive.unadvanced();
      await expectOnchainRefusal(refused.build, {
        refusedBy: "fraud_proofs/validation_trace/cek_core_type_failure_kinds",
        check: /^Validator returned false$/u,
      });
      await refused.unmoved();
    }, 600_000);
  },
);
