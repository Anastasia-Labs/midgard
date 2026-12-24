/** The installed distinct-asset accumulation replay next to the item
 * canonicality families. An accepted leaf whose output or mint item is not in
 * the shape the accumulation fold reads has an earlier first fault: the
 * accumulation member finds nothing in it, and the union still returns the
 * canonicality family's finding for the block. */
import * as SDK from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import {
  mintStep,
  outputsStep,
  START_FOLD_POSITION,
} from "../src/distinct-asset-accumulation-limit/walk.steps.js";
import { canonicalBlockEvidenceFromVerifiedPayload } from "../src/evidence/canonical-block-evidence.js";
import {
  createCompleteCanonicalReplayUnion,
  MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
} from "../src/workflow/complete-replay.create-complete-canonical-replay-union.js";
import type { CompleteCanonicalReplay } from "../src/workflow/complete-replay.replay-context-identity.js";
import {
  DISTINCT_ASSET_ACCUMULATION_LIMIT_COMPLETE_CANONICAL_REPLAY,
  TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY,
} from "../src/workflow/complete-replay.resolved-output-non-canonical-complete-canonical-replay.js";
import {
  authenticatedHeaderObservation,
  buildCanonicalBlockFixture,
  buildFixtureTransaction,
  type FixtureTransactionInput,
} from "./helpers/canonical-block-evidence-fixture.js";
import { unreadableItemViolations } from "./support/unreadable-item-block.js";

const daProvenance = {
  trustClass: "public_or_permissionless_da",
  sourceId: "test/distinct-asset-accumulation-limit-replay-union",
  grade: "security",
} as const;

/** One accepted transaction with no inputs, committed at step 0 over the
 * empty pre-state. */
const blockOf = async (
  input: Omit<FixtureTransactionInput, "spendInputs" | "fee">,
) => {
  const tx = buildFixtureTransaction({ ...input, spendInputs: [], fee: 1n });
  const fixture = await buildCanonicalBlockFixture({
    transactions: [tx],
    transitionSteps: [
      {
        schema_version: 1n,
        step_index: 0n,
        event_key: { L2TransactionEventKey: { tx_id: tx.txId } },
        phase: "L2Transaction",
        pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
        pre_fees_collected: 0n,
        post_fees_collected: 0n,
      },
    ],
  });
  return await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation(fixture),
    payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
    daProvenance,
  });
};

const violations = async (
  replayer: CompleteCanonicalReplay,
  input: Omit<FixtureTransactionInput, "spendInputs" | "fee">,
) =>
  (await replayer.replay(await blockOf(input), {})).detections.map(
    (detection) => detection.violationId,
  );

const DAAL = DISTINCT_ASSET_ACCUMULATION_LIMIT_COMPLETE_CANONICAL_REPLAY;

describe("distinctAssetAccumulationLimit replay over an item it cannot read", () => {
  // Union members in catalogue order.
  it.each([
    [
      "an output",
      [TRANSACTION_OUTPUT_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY, DAAL],
      { outputs: [Buffer.alloc(64)] },
      "transaction-output-non-canonical",
    ],
    [
      "a mint item",
      [DAAL, MINT_ITEM_NON_CANONICAL_COMPLETE_CANONICAL_REPLAY],
      { mintPolicyItems: [Buffer.from("00", "hex")] },
      "mint-item-non-canonical",
    ],
  ] as const)(
    "finds nothing in a malformed accepted %s and leaves the union its canonicality finding",
    async (_label, members, input, violationId) => {
      await expect(violations(DAAL, input)).resolves.toEqual([]);
      await expect(
        violations(createCompleteCanonicalReplayUnion([...members]), input),
      ).resolves.toEqual([violationId]);
    },
  );

  it.each([
    [
      "a malformed output (short map)",
      { outputs: [Buffer.from("a200400100", "hex")] },
      { OutputAssetAccumulationLimit: { output_index: 0n, asset_index: 0n } },
    ],
    [
      "a malformed output (zero bytes)",
      { outputs: [Buffer.alloc(64)] },
      { OutputAssetAccumulationLimit: { output_index: 0n, asset_index: 0n } },
    ],
    [
      "a malformed mint item",
      { mintPolicyItems: [Buffer.from("00", "hex")] },
      { MintAssetAccumulationLimit: { mint_index: 0n } },
    ],
  ] as const)(
    "exits cleanly to terminal crossing=None in Dir B on %s",
    async (_label, items, reason) => {
      await expect(
        unreadableItemViolations(
          DAAL,
          { kind: "forced", verdict: { ForcedTxInvalid: { reason } } },
          items,
        ),
      ).resolves.toEqual(["distinct-asset-accumulation-limit"]);
      // A non-accumulation-limit reason does not convict with crossing=None.
      await expect(
        unreadableItemViolations(
          DAAL,
          {
            kind: "forced",
            verdict: { ForcedTxInvalid: { reason: "ValueNotPreserved" } },
          },
          items,
        ),
      ).resolves.toEqual([]);
    },
  );

  it("exits outputsStep and mintStep cleanly with kind=malformed only when allowMalformed is set", () => {
    const badOutput = [Buffer.from("a200400100", "hex")];
    expect(
      outputsStep(badOutput, START_FOLD_POSITION, 8n, { allowMalformed: true }),
    ).toEqual({ kind: "malformed" });
    expect(() => outputsStep(badOutput, START_FOLD_POSITION, 8n)).toThrow(
      /not canonical/u,
    );

    const badMint = [Buffer.from("00", "hex")];
    expect(
      mintStep(badMint, START_FOLD_POSITION, 1, { allowMalformed: true }),
    ).toEqual({ kind: "malformed" });
    expect(() => mintStep(badMint, START_FOLD_POSITION, 1)).toThrow(
      /not canonical/u,
    );
  });
});
