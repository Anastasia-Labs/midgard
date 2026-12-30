/** `transactionOutputNonCanonical` repeated key at the maximum shape (forced
 * transaction leaf). */
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core";
import { describe, expect, it } from "vitest";

import { maximumAssetOutput } from "./support/duplicate-asset-output.js";
import {
  forcedOutputTransaction,
  runForcedLeaf,
} from "./transaction-output-non-canonical-duplicate-asset.scenario.js";

const OUTPUT_BYTES_AROUND_VALUE = 34;
const MAXIMUM_ASSET_OUTPUT_BYTES =
  MIDGARD_CONSENSUS_LIMITS.maxOutputValueCborBytes + OUTPUT_BYTES_AROUND_VALUE;

const repeatedAt = (targetBytes: number) =>
  maximumAssetOutput({ targetBytes, duplicateLast: true });

describe("transactionOutputNonCanonical repeated key at the maximum shape (forced)", () => {
  it("admits the forced maximum; the node's rejection is refused at step 04 and a leaf accepting it is convicted and removed", async () => {
    const forced = forcedOutputTransaction(
      repeatedAt(MAXIMUM_ASSET_OUTPUT_BYTES),
      2_000_000n,
    );
    expect(forced.admission).toBeNull();
    expect(await forced.verdict()).toStrictEqual({
      ForcedTxInvalid: {
        reason: { OutputNonCanonical: { output_index: 0n } },
      },
    });
    await runForcedLeaf({ transaction: forced.transaction, accepted: false });
    await runForcedLeaf({ transaction: forced.transaction, accepted: true });
  }, 3_600_000);
});
