import {
  computeMidgardNativeTxId,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  materializeMidgardNativeTxFromCanonical,
} from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { detectMintItemNonCanonicalCompleteReplay } from "../src/mint-item-non-canonical/replay.js";
import { createMintItemNonCanonicalRawL1StageResolver } from "../src/mint-item-non-canonical/workflow.derive-mint-item-non-canonical-authenticated-source.js";
import {
  deriveMintItemNonCanonicalEvidenceFromCanonicalBlock,
  MINT_ITEM_NON_CANONICAL_MANIFEST_CONTRACTS,
  MINT_ITEM_NON_CANONICAL_VIOLATION_ID,
} from "../src/mint-item-non-canonical/workflow.load-manifest-bound-mint-item-non-canonical-config.js";
import { FRAUD_PROOF_DEPLOYMENT_ENTRIES_BY_CATEGORY } from "../src/runtime.js";
import { committedFieldShapeScenarioMaterial } from "./support/committed-field-shape-emulator.committed-field-shape-scenario-material.js";

describe("mintItemNonCanonical production workflow", () => {
  it("names the deployment registry's step contracts in step order", () => {
    // The registry that binds the published deployment is declared
    // independently of the workflow's manifest map; the two must agree, or the
    // workflow would look up reference scripts the deployment never published.
    expect([
      MINT_ITEM_NON_CANONICAL_MANIFEST_CONTRACTS.step01,
      MINT_ITEM_NON_CANONICAL_MANIFEST_CONTRACTS.step02,
      MINT_ITEM_NON_CANONICAL_MANIFEST_CONTRACTS.step03,
      MINT_ITEM_NON_CANONICAL_MANIFEST_CONTRACTS.step04,
    ]).toEqual(FRAUD_PROOF_DEPLOYMENT_ENTRIES_BY_CATEGORY.mintItemNonCanonical);
  });

  it("scans every retained field-5 mint item and derives the sole exact violation", () => {
    const material = committedFieldShapeScenarioMaterial("honest");
    if (material.fullTx === null) throw new Error("missing full transaction");
    const canonical = Buffer.from(`82581c${"11".repeat(28)}a14001`, "hex");
    const malformed = Buffer.from(`82581c${"22".repeat(28)}a14000`, "hex");
    const blockWithOutputs = (outputs: readonly Buffer[]) => {
      const fullTx = materializeMidgardNativeTxFromCanonical({
        ...material.fullTx!,
        body: {
          ...material.fullTx!.body,
          mintPreimageCbor: encodeMidgardFieldPreimage([...outputs]),
        },
      });
      const nodeTxId = computeMidgardNativeTxId(fullTx).toString("hex");
      return {
        nodeTxId,
        block: {
          headerHash: "a".repeat(56),
          transactions: [
            {
              nodeTxId,
              txCbor: encodeMidgardNativeTxCanonical(fullTx).toString("hex"),
            },
          ],
          reconstruction: { forcedTransactions: [] },
        },
      };
    };

    const { nodeTxId, block } = blockWithOutputs([canonical, malformed]);
    const detections = detectMintItemNonCanonicalCompleteReplay(block as never);
    expect(detections).toHaveLength(1);
    // Position, header and coordinate are all part of the detection contract:
    // transaction 0, field 2, item 1, and the malformed item's own width.
    expect(detections[0]).toEqual({
      detectionId: `${MINT_ITEM_NON_CANONICAL_VIOLATION_ID}:0:${nodeTxId}:1`,
      headerHash: "a".repeat(56),
      violationId: MINT_ITEM_NON_CANONICAL_VIOLATION_ID,
      position: 0n,
      frontier: "accepted",
      subjectEventKeyCbors: [
        Data.to({ L2TransactionEventKey: { tx_id: nodeTxId } }, SDK.EventKey),
      ],
      diagnostic: `transaction ${nodeTxId} mint policy item 1 violates the field-5 grammar or policy ordering`,
    });

    const evidence = deriveMintItemNonCanonicalEvidenceFromCanonicalBlock(
      block as never,
    );
    expect(evidence.itemIndex).toBe(1);
    expect(evidence.fieldIndex).toBe(5);
    expect(evidence.subject.transaction_id).toBe(nodeTxId);
    expect(evidence.itemHex).toBe(malformed.toString("hex"));
    expect(evidence.canonical).toBe(false);
    expect(evidence.decisiveFaultHolds).toBe(true);

    // The scan must not flag a canonical retained output ...
    const honest = blockWithOutputs([canonical]);
    expect(
      detectMintItemNonCanonicalCompleteReplay(honest.block as never),
    ).toEqual([]);
    expect(() =>
      deriveMintItemNonCanonicalEvidenceFromCanonicalBlock(
        honest.block as never,
      ),
    ).toThrow(/contains no finding/u);

    const pair = blockWithOutputs([malformed, malformed]);
    const pairDetections = detectMintItemNonCanonicalCompleteReplay(
      pair.block as never,
    );
    expect(pairDetections).toHaveLength(2);
    expect(
      deriveMintItemNonCanonicalEvidenceFromCanonicalBlock(pair.block as never)
        .itemIndex,
    ).toBe(0);
    // The shared runner proves the finding its classifier selected.
    expect(
      deriveMintItemNonCanonicalEvidenceFromCanonicalBlock(
        pair.block as never,
        pairDetections[1]!.detectionId,
      ).itemIndex,
    ).toBe(1);
  });

  it("resolves each physical checkpoint against the authenticated raw-L1 stage", async () => {
    const headerHash = "a".repeat(56);
    const observedHeaderHashes: string[] = [];
    const resolverFor = (
      stage: Record<string, unknown>,
    ): ReturnType<typeof createMintItemNonCanonicalRawL1StageResolver> =>
      createMintItemNonCanonicalRawL1StageResolver({
        config: { binding: { definition: { headerHash } } } as never,
        l1: {
          observe: async (request: { readonly headerHash: string }) => {
            observedHeaderHashes.push(request.headerHash);
            return { stage };
          },
        } as never,
        source: { nativeTxCompactCbor: "aa", witnessSetCompactCbor: "bb" },
      });
    const stepStage = (step: number) => ({
      kind: "step",
      step,
      threadOutRef: `${"b".repeat(64)}#0`,
      stateQueueBlockOutRef: `${"c".repeat(64)}#0`,
    });

    // Accept: the requested step is the one L1 actually stands at, and the
    // resolved stage carries the observed out-refs plus the authenticated
    // source bytes.
    await expect(
      resolverFor(stepStage(4))({
        action: "submitStep04",
        evidence: {} as never,
      }),
    ).resolves.toEqual({
      fraudulentBlockOutRef: `${"c".repeat(64)}#0`,
      threadOutRef: `${"b".repeat(64)}#0`,
      nativeTxCompactCbor: "aa",
      witnessSetCompactCbor: "bb",
    });
    // The stage is read for the workflow's own bound header.
    expect(observedHeaderHashes).toEqual([headerHash]);

    // Reject: the same action against any other authenticated step.
    for (const step of [1, 2, 3]) {
      await expect(
        resolverFor(stepStage(step))({
          action: "submitStep04",
          evidence: {} as never,
        }),
      ).rejects.toThrow(
        /submitStep04 differs from authenticated raw-L1 stage/u,
      );
    }
    // Reject: the right step for a different action.
    await expect(
      resolverFor(stepStage(4))({
        action: "submitStep03",
        evidence: {} as never,
      }),
    ).rejects.toThrow(/submitStep03 differs from authenticated raw-L1 stage/u);

    // Init and removal have their own stage predicates in both polarities.
    await expect(
      resolverFor({
        kind: "not_started",
        stateQueueBlockOutRef: `${"c".repeat(64)}#0`,
      })({ action: "submitInit", evidence: {} as never }),
    ).resolves.toEqual({ fraudulentBlockOutRef: `${"c".repeat(64)}#0` });
    await expect(
      resolverFor(stepStage(4))({
        action: "submitInit",
        evidence: {} as never,
      }),
    ).rejects.toThrow(/init requires raw-L1 not_started/u);
    await expect(
      resolverFor({
        kind: "proof_token",
        stateQueueBlockOutRef: `${"c".repeat(64)}#0`,
      })({ action: "removeDescendants", evidence: {} as never }),
    ).resolves.toEqual({ fraudulentBlockOutRef: `${"c".repeat(64)}#0` });
    await expect(
      resolverFor(stepStage(4))({
        action: "removeDescendants",
        evidence: {} as never,
      }),
    ).rejects.toThrow(/removal requires raw-L1 proof token/u);
  });
});
