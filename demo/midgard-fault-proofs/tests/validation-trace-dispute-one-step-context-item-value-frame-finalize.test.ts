/** The validation-trace dispute runner at a CEK context step of the item
 * bind stage: a data scan's step that finalizes a frame of the item's value,
 * which continues the scan, driven through its redeemer item step and
 * resolution to the award
 * (support/validation-trace-dispute-one-step-context-item-drive.ts). */
import { it } from "vitest";

import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { describeContextItemStep } from "./support/validation-trace-dispute-one-step-context-item-drive.js";

describeContextItemStep(110, (drive) => {
  it("refuses a pending item step other than the one the stage binds, at the stage", async () => {
    const refused = await drive.unboundControl();
    await expectOnchainRefusal(refused.build, {
      refusedBy: "fraud_proofs/validation_trace/cek_context_item_bind",
      check: /^Validator returned false$/u,
    });
    await refused.unmoved();
  }, 600_000);
});
