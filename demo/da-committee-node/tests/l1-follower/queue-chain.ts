import { type OutRef } from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  simStoreOptions,
  type SimTx,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";

import { committeeProjection } from "../../src/l1/follower/projection.js";
import { slotTimeMs } from "./obligations.js";
import {
  nodeDatum,
  queueOutput,
  rootDatum,
  SIM_QUEUE,
  SIM_SLOT_TIME,
  simHeader,
  type SimNodeDaState,
} from "./queue-sim.js";

const GENESIS_HASH = "00".repeat(28);

export type QueueChainNode = {
  outRef: OutRef;
  header: SDK.Header;
  hash: string;
  status: SimNodeDaState;
  link: string | null;
};

type QueueRoot = {
  outRef: OutRef;
  headerHash: string;
  endTimeMs: number;
  link: string | null;
};

/**
 * A linear state queue on the simulator's chain: a root, then one append or
 * merge per block. The tail is relinked by each append, as the validator
 * requires.
 */
export class QueueChain {
  readonly chain = new SimChain(
    simUniverse(),
    SIM_ORIGIN,
    simStoreOptions([committeeProjection(SIM_QUEUE)], 1, "sqlite").trackedSet,
  );
  private root: QueueRoot | null = null;
  readonly nodes: QueueChainNode[] = [];

  private forward(tx: SimTx) {
    const step = this.chain.forward([tx]);
    return { event: step.event, txHash: step.encoded.txHashes[0] as Buffer };
  }

  /** A block that touches nothing the queue holds. */
  empty() {
    return this.chain.forward([]).event;
  }

  init() {
    const step = this.forward({
      inputs: [this.chain.outsideInput()],
      outputs: [
        queueOutput(
          SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
          rootDatum(GENESIS_HASH, 0, null),
        ),
      ],
      nonce: this.chain.nonce(),
    });
    this.root = {
      outRef: { txHash: step.txHash, index: 0 },
      headerHash: GENESIS_HASH,
      endTimeMs: 0,
      link: null,
    };
    return step.event;
  }

  append() {
    const root = this.root!;
    const tail = this.nodes.at(-1);
    const nonce = this.chain.nonce();
    const header = simHeader(
      nonce,
      tail?.hash ?? root.headerHash,
      slotTimeMs(this.chain.tip.point.slot + 3, SIM_SLOT_TIME),
    );
    const hash = SDKStateQueue.stateQueueHeaderHash(header);
    const relinked =
      tail === undefined
        ? queueOutput(
            SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
            rootDatum(root.headerHash, root.endTimeMs, hash),
          )
        : queueOutput(
            `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${tail.hash}`,
            nodeDatum(tail.header, tail.status, hash),
          );
    const step = this.forward({
      inputs: [tail?.outRef ?? root.outRef],
      outputs: [
        relinked,
        queueOutput(
          `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${hash}`,
          nodeDatum(header, "aa".repeat(32), null),
        ),
      ],
      nonce,
    });
    if (tail === undefined)
      this.root = {
        ...root,
        outRef: { txHash: step.txHash, index: 0 },
        link: hash,
      };
    else {
      tail.outRef = { txHash: step.txHash, index: 0 };
      tail.link = hash;
    }
    this.nodes.push({
      outRef: { txHash: step.txHash, index: 1 },
      header,
      hash,
      status: {
        daCommitment: nonce.toString(16).padStart(64, "0"),
        availabilityChallenge: null,
      },
      link: null,
    });
    return step.event;
  }

  /** Merges the oldest node into the root: both spent, one new root. */
  merge() {
    const root = this.root!;
    const node = this.nodes.shift()!;
    const endTimeMs = Number(node.header.endTime);
    const step = this.forward({
      inputs: [root.outRef, node.outRef],
      outputs: [
        queueOutput(
          SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
          rootDatum(node.hash, endTimeMs, node.link),
        ),
      ],
      nonce: this.chain.nonce(),
    });
    this.root = {
      outRef: { txHash: step.txHash, index: 0 },
      headerHash: node.hash,
      endTimeMs,
      link: node.link,
    };
    return step.event;
  }
}
