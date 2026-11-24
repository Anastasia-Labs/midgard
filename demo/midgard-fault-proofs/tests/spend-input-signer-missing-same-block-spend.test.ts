/**
 * An accepted transaction that spends a key-locked output an earlier
 * transaction of the same block created, with no witness from its key, is a
 * spend-input-signer-missing fault exactly as a spend of a predecessor output
 * is.
 */
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { describe, expect, it } from "vitest";

import { SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY } from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import {
  buildFixtureTransaction,
  type FixtureTransactionInput,
} from "./helpers/canonical-block-evidence-fixture.js";
import { block, SPENT } from "./helpers/event-ledger-committed-steps.js";
import { outRef } from "./helpers/event-ledger-seeded-blocks.js";

describe("spend-input-signer-missing", () => {
  it("convicts an unsigned spend of a key-locked output created earlier in the block", async () => {
    // Neither transaction carries an address witness.
    const creating: FixtureTransactionInput = {
      spendInputs: [SPENT.outRef],
      outputs: [makeOutput(1_999_993n)],
      fee: 7n,
    };
    const fixture = await block([
      { input: creating, applied: true },
      {
        input: {
          spendInputs: [outRef(buildFixtureTransaction(creating).txId, 0)],
          outputs: [makeOutput(1_999_986n)],
          fee: 7n,
        },
        applied: true,
      },
    ]);
    const { detections } = await fixture.replay([
      SPEND_INPUT_SIGNER_MISSING_COMPLETE_CANONICAL_REPLAY,
    ]);
    const byPosition = (
      left: { position: bigint },
      right: { position: bigint },
    ) => (left.position < right.position ? -1 : 1);
    expect(
      detections
        .map(({ violationId, position }) => ({ violationId, position }))
        .sort(byPosition),
    ).toEqual(
      [0, 1]
        .map((index) => ({
          violationId: "spend-input-signer-missing",
          position: fixture.position(index),
        }))
        .sort(byPosition),
    );
  });
});
