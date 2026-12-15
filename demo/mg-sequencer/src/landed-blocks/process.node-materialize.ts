import { Effect } from "effect";

import type {
  LandedStateQueueElement,
  LandedStateQueueOutlineNode,
} from "../l1-state-queue/index.js";
import { type LandedNode, landedNodeOf } from "./history.js";
import { type LandedBlockPorts, ViewMoved } from "./ports.js";

export type SequenceItem =
  | Readonly<{ kind: "landed"; node: LandedNode }>
  | Readonly<{ kind: "element"; element: LandedStateQueueElement }>
  | Readonly<{ kind: "outline"; outline: LandedStateQueueOutlineNode }>;

export const itemHeaderHash = (item: SequenceItem): string =>
  item.kind === "landed"
    ? item.node.headerHash
    : item.kind === "element"
      ? item.element.headerHash
      : item.outline.headerHash;

export const itemEndTime = (item: SequenceItem): bigint =>
  item.kind === "landed"
    ? item.node.header.endTime
    : item.kind === "element"
      ? item.element.endTimeMs
      : item.outline.endTimeMs;

/**
 * Lazily hydrates a single unprocessed queue node's datum on demand when
 * walking an unhydrated `LandedStateQueueOutline`.
 */
export const materializeNode = <R>(
  ports: LandedBlockPorts<R>,
  item: SequenceItem,
) =>
  Effect.gen(function* () {
    if (item.kind === "landed") return item.node;
    if (item.kind === "element") {
      return yield* landedNodeOf(
        item.element.headerHash,
        item.element.element.datum,
        item.element.created?.slot ?? null,
      );
    }
    if (ports.readNodeDatum === undefined) {
      return yield* Effect.fail(
        new Error(
          `cannot materialize outline node ${item.outline.headerHash} without readNodeDatum port`,
        ),
      );
    }
    const node = yield* ports.readNodeDatum({
      txHash: item.outline.txHash,
      index: item.outline.outputIndex,
    });
    if (node === null) {
      return yield* Effect.fail(new ViewMoved({}));
    }
    return {
      headerHash: item.outline.headerHash,
      header: node.header,
      blockTime: node.block_time,
      daCommitment: node.da_commitment,
      availabilityChallenge: node.availability_challenge,
      enteredSlot: item.outline.created?.slot ?? null,
    } satisfies LandedNode;
  });
