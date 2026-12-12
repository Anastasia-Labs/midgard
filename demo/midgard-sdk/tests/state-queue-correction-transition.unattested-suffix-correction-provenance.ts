import "./state-queue-correction-transition.state-queue-correction-transition-v1.js";

import { h28, h32 } from "@al-ft/midgard-test-support/hex";
import { describe, expect, it } from "vitest";

import {
  deriveStateQueueAuthenticatedTransition,
  parseStateQueueAuthenticatedTransition,
} from "../src/index.js";
import {
  challengeAssetFor,
  common,
  outRef,
  timeoutLock,
  timeoutRedeemer,
} from "./state-queue-correction-transition.fraud-lock.js";

describe("non-head unavailable suffix correction provenance", () => {
  const predecessor = h28(0x11);
  const target = h28(0x22);
  const terminal = () => ({
    ...common,
    ...timeoutLock(target, true),
    transactionIndex: "0",
    spentInputOutRefs: [outRef(0x11, 0), outRef(0x22, 0), outRef(0xff, 0)],
    queueDelta: {
      previousLength: 3,
      nextLength: 2,
      consumedNodes: [
        {
          headerHash: predecessor,
          nextHeaderHash: target,
          outRef: outRef(0x11, 0),
        },
        {
          headerHash: target,
          nextHeaderHash: null,
          outRef: outRef(0x22, 0),
        },
      ],
      producedNodes: [
        {
          headerHash: predecessor,
          nextHeaderHash: null,
          outRef: outRef(0xcc, 0),
        },
      ],
    },
    redeemers: timeoutRedeemer({
      RemoveUnavailableBlockAfterTimeout: {
        yield_to_ref_input_index: 0n,
        unavailable_header_hash: target,
        challenge_asset_name: challengeAssetFor(target),
        removal_approach: {
          RemoveLastUnavailableBlock: {
            predecessor_input_outref: {
              transactionId: h32(0x11),
              outputIndex: 0n,
            },
            predecessor_output_index: 0n,
          },
        },
      },
    }),
  });
  it("authenticates terminal non-head unavailable removal behind an untouched prefix and releases the exact lock", () => {
    const result = deriveStateQueueAuthenticatedTransition(terminal());
    expect(result?.removedHeaderHashes).toEqual([target]);
    expect(result?.correctionTransition?.removalApproach).toBe(
      "RemoveLastUnavailableBlock",
    );
    expect(parseStateQueueAuthenticatedTransition(result)).toEqual(result);
    expect(
      deriveStateQueueAuthenticatedTransition({
        ...terminal(),
        queueDelta: {
          ...terminal().queueDelta,
          producedNodes: [
            {
              headerHash: null,
              nextHeaderHash: predecessor,
              outRef: outRef(0xcc, 2),
            },
            terminal().queueDelta.producedNodes[0]!,
          ],
        },
      }),
    ).toBeNull();
    expect(
      deriveStateQueueAuthenticatedTransition({
        ...terminal(),
        ...timeoutLock(h28(0x99), true),
      }),
    ).toBeNull();
  });
  it("authenticates suffix pruning behind predecessors and rejects non-descendant removal", () => {
    const descendant = h28(0x33);
    const tail = h28(0x44);
    const input = {
      ...terminal(),
      ...timeoutLock(target, false),
      spentInputOutRefs: [outRef(0x22, 0), outRef(0x33, 0), outRef(0xff, 0)],
      queueDelta: {
        previousLength: 5,
        nextLength: 4,
        consumedNodes: [
          {
            headerHash: target,
            nextHeaderHash: descendant,
            outRef: outRef(0x22, 0),
          },
          {
            headerHash: descendant,
            nextHeaderHash: tail,
            outRef: outRef(0x33, 0),
          },
        ],
        producedNodes: [
          {
            headerHash: target,
            nextHeaderHash: tail,
            outRef: outRef(0xcc, 0),
          },
        ],
      },
      redeemers: timeoutRedeemer({
        RemoveUnavailableBlockAfterTimeout: {
          yield_to_ref_input_index: 0n,
          unavailable_header_hash: target,
          challenge_asset_name: challengeAssetFor(target),
          removal_approach: {
            PruneUnavailableBlockDescendant: {
              unavailable_node_input_outref: {
                transactionId: h32(0x22),
                outputIndex: 0n,
              },
              unavailable_node_output_index: 0n,
            },
          },
        },
      }),
    };
    const result = deriveStateQueueAuthenticatedTransition(input);
    expect(result?.removedHeaderHashes).toEqual([descendant]);
    expect(parseStateQueueAuthenticatedTransition(result)).toEqual(result);
    expect(
      deriveStateQueueAuthenticatedTransition({
        ...input,
        queueDelta: {
          ...input.queueDelta,
          producedNodes: [
            {
              headerHash: target,
              nextHeaderHash: descendant,
              outRef: outRef(0xcc, 0),
            },
          ],
        },
      }),
    ).toBeNull();
    expect(
      deriveStateQueueAuthenticatedTransition({
        ...input,
        queueDelta: {
          ...input.queueDelta,
          consumedNodes: [...input.queueDelta.consumedNodes].reverse(),
        },
      }),
    ).toBeNull();
  });
});
