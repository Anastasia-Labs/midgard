import { describe, expect, it } from "vitest";

import { parseStateQueueAuthenticatedReplayCheckpoint } from "../src/index.js";
import {
  appendFixture,
  derive,
  deriveRaw,
  h28,
  h32,
  header1,
  header2,
  mergeRedeemer,
  outRef,
} from "./state-queue.replay-checkpoint-fixture.js";

describe("authenticated state-queue replay checkpoint V1", () => {
  it("embeds exact timeout and fraud-removal terminal envelopes using O(1) queueDelta", () => {
    const h1Ref = outRef("1");
    const h2Ref = outRef("2");
    const timeout = derive({
      sequence: 6,
      queueDelta: {
        previousLength: 3,
        nextLength: 2,
        consumedNodes: [
          { headerHash: header1, nextHeaderHash: header2, outRef: h1Ref },
          { headerHash: header2, nextHeaderHash: null, outRef: h2Ref },
        ],
        producedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: null,
            outRef: `${h32("6")}#0`,
          },
        ],
      },
      value: {
        RemoveUnavailableBlockAfterTimeout: {
          yield_to_ref_input_index: 0n,
          unavailable_header_hash: header1,
          challenge_asset_name: `44414348${header1}`,
          removal_approach: {
            PruneUnavailableBlockDescendant: {
              unavailable_node_input_outref: {
                transactionId: h32("1"),
                outputIndex: 0n,
              },
              unavailable_node_output_index: 0n,
            },
          },
        },
      },
      spentInputOutRefs: [h1Ref, h2Ref],
    });
    const fraud = derive({
      sequence: 7,
      queueDelta: {
        previousLength: 3,
        nextLength: 2,
        consumedNodes: [
          { headerHash: header1, nextHeaderHash: header2, outRef: h1Ref },
          { headerHash: header2, nextHeaderHash: null, outRef: h2Ref },
        ],
        producedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: null,
            outRef: `${h32("7")}#0`,
          },
        ],
      },
      value: {
        RemoveFraudulentBlockHeader: {
          yield_to_ref_input_index: 0n,
          fraudulent_operator: h28("f"),
          fraudulent_blocks_header_hash: header2,
          slashing_approach: {
            OperatorAlreadySlashed: {
              active_operators_element_ref_input_index: 0n,
              retired_operators_element_ref_input_index: 1n,
            },
          },
          fraud_proof_ref_input_index: 0n,
          block_removal_approach: {
            RemoveLastFraudulentBlock: {
              anchor_element_input_outref: {
                transactionId: h32("1"),
                outputIndex: 0n,
              },
              anchor_element_output_index: 0n,
            },
          },
        },
      },
      spentInputOutRefs: [h1Ref, h2Ref],
    });
    expect([timeout.checkpointKind, fraud.checkpointKind]).toEqual([
      "timeout_correction",
      "fraud_removal",
    ]);
    expect(timeout.terminalTransition?.correctionTransition).not.toBeNull();
    expect(fraud.terminalTransition?.correctionTransition).toBeNull();
    expect(fraud.terminalTransition?.removedHeaderHashes).toEqual([header2]);
    expect(parseStateQueueAuthenticatedReplayCheckpoint(fraud)).toEqual(fraud);
  });

  it("binds up to twenty distinct and consecutive child outputs to the mint", () => {
    const children = [header2, h28("4"), h28("3"), h28("5")];
    const batch = Array.from({ length: 21 }, (_, i) =>
      Buffer.alloc(28, i + 32).toString("hex"),
    );
    for (const n of [2, 20]) {
      const checkpoint = appendFixture(batch.slice(0, n));
      expect(checkpoint?.checkpointKind).toBe("append");
      expect(parseStateQueueAuthenticatedReplayCheckpoint(checkpoint)).toEqual(
        checkpoint,
      );
    }
    expect(appendFixture([])).toBeNull();
    expect(appendFixture(batch)).toBeNull();
    expect(appendFixture([header2, h28("3"), header2])).toBeNull();
    expect(appendFixture(children, [0, 1, 3, 2, 4])).toBeNull();
    expect(appendFixture(children, [0, 1, 2, 3, 5])).toBeNull();
    expect(appendFixture(children, [0, 1, 2, 3, 0])).toBeNull();
  });

  it("derives init, append, no-mint datum update, merge, and deinit", () => {
    const init = derive({
      sequence: 1,
      queueDelta: {
        previousLength: 0,
        nextLength: 1,
        consumedNodes: [],
        producedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: `${h32("1")}#0` },
        ],
      },
      value: { InitV1: { output_index: 0n } },
      spentInputOutRefs: [],
    });
    const rootRef = init.queueDelta.producedNodes[0]!.outRef;
    const append = appendFixture([header2])!;
    const appendedH1Ref = append.queueDelta.producedNodes[0]!.outRef;
    const update = derive({
      sequence: 3,
      queueDelta: {
        previousLength: 3,
        nextLength: 3,
        consumedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: header2,
            outRef: appendedH1Ref,
          },
        ],
        producedNodes: [
          {
            headerHash: header1,
            nextHeaderHash: header2,
            outRef: `${h32("3")}#0`,
          },
        ],
      },
      spentInputOutRefs: [appendedH1Ref],
      withPolicy: false,
    });
    const updatedH1Ref = update.queueDelta.producedNodes[0]!.outRef;
    const merge = derive({
      sequence: 4,
      queueDelta: {
        previousLength: 3,
        nextLength: 2,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: header1, outRef: rootRef },
          {
            headerHash: header1,
            nextHeaderHash: header2,
            outRef: updatedH1Ref,
          },
        ],
        producedNodes: [
          {
            headerHash: null,
            nextHeaderHash: header2,
            outRef: `${h32("4")}#0`,
          },
        ],
      },
      value: mergeRedeemer(),
      spentInputOutRefs: [rootRef, updatedH1Ref],
    });
    const mergedRootRef = merge.queueDelta.producedNodes[0]!.outRef;
    const deinit = derive({
      sequence: 5,
      queueDelta: {
        previousLength: 1,
        nextLength: 0,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: mergedRootRef },
        ],
        producedNodes: [],
      },
      value: "Deinit",
      spentInputOutRefs: [mergedRootRef],
    });
    expect(
      [init, append, update, merge, deinit].map((item) => item.checkpointKind),
    ).toEqual(["init", "append", "datum_update", "merge", "deinit"]);
    expect(merge.terminalTransition?.transitionKind).toBe("merge");
    for (const item of [init, append, update, merge, deinit]) {
      expect(parseStateQueueAuthenticatedReplayCheckpoint(item)).toEqual(item);
    }
  });

  it("round-trips all departures of one batch in queue order", () => {
    const root = outRef("0");
    const batch = derive({
      sequence: 3,
      spentInputOutRefs: [root, outRef("1"), outRef("2")],
      value: mergeRedeemer("0201"),
      queueDelta: {
        previousLength: 3,
        nextLength: 1,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: header1, outRef: root },
          { headerHash: header1, nextHeaderHash: header2, outRef: outRef("2") },
          { headerHash: header2, nextHeaderHash: null, outRef: outRef("1") },
        ],
        producedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: outRef("3") },
        ],
      },
    });
    expect(batch.terminalTransition?.removedHeaderHashes).toEqual([
      header1,
      header2,
    ]);
    expect(parseStateQueueAuthenticatedReplayCheckpoint(batch)).toEqual(batch);
  });

  it("rejects forged terminal embedding and structurally extended/reordered deltas", () => {
    const root = outRef("0");
    const checkpoint = derive({
      sequence: 1,
      queueDelta: {
        previousLength: 2,
        nextLength: 1,
        consumedNodes: [
          { headerHash: null, nextHeaderHash: header1, outRef: root },
          { headerHash: header1, nextHeaderHash: null, outRef: outRef("1") },
        ],
        producedNodes: [
          { headerHash: null, nextHeaderHash: null, outRef: `${h32("1")}#0` },
        ],
      },
      value: mergeRedeemer(),
      spentInputOutRefs: [root, outRef("1")],
    });
    expect(
      parseStateQueueAuthenticatedReplayCheckpoint({
        ...checkpoint,
        terminalTransition: null,
      }),
    ).toBeNull();
    expect(
      parseStateQueueAuthenticatedReplayCheckpoint({
        ...checkpoint,
        queueDelta: {
          ...checkpoint.queueDelta,
          consumedNodes: [...checkpoint.queueDelta.consumedNodes].reverse(),
        },
      }),
    ).toBeNull();
    expect(
      parseStateQueueAuthenticatedReplayCheckpoint({
        ...checkpoint,
        trusted: true,
      }),
    ).toBeNull();
  });

  it("rejects malformed non-null mint redeemer, malformed non-null terminalTransition, and self-referential datum_update", () => {
    const node = (ref: string) => ({
      headerHash: header1,
      nextHeaderHash: null,
      outRef: ref,
    });
    const h1Ref = outRef("1");
    const update = derive({
      sequence: 3,
      queueDelta: {
        previousLength: 2,
        nextLength: 2,
        consumedNodes: [node(h1Ref)],
        producedNodes: [node(`${h32("3")}#0`)],
      },
      spentInputOutRefs: [h1Ref],
      withPolicy: false,
    });
    for (const bad of [
      { ...update, stateQueueMintRedeemer: { bogus: "redeemer" } },
      { ...update, terminalTransition: { bogus: "transition" } },
    ]) {
      expect(parseStateQueueAuthenticatedReplayCheckpoint(bad)).toBeNull();
    }
    const self = node(`${h32("9")}#0`);
    expect(
      deriveRaw({
        sequence: 9,
        withPolicy: false,
        spentInputOutRefs: [self.outRef],
        queueDelta: {
          previousLength: 2,
          nextLength: 2,
          consumedNodes: [self],
          producedNodes: [self],
        },
      }),
    ).toBeNull();
  });
});
