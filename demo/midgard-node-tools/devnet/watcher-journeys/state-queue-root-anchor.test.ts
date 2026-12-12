import * as SDK from "@al-ft/midgard-sdk/core";
import type { UTxO } from "@lucid-evolution/lucid";
import {
  header,
  stateQueueAddress,
} from "mg-challenger/tests/published-da-target-consumption.scenario";
import { describe, expect, it } from "vitest";

import {
  type QueueRootState,
  readStateQueueTail,
  rebuildMergedRootBlock,
  stagingAppendPoint,
} from "./state-queue-root-anchor.js";
import {
  ATTESTED,
  headerHash,
  kupoUrl,
  mergedHistory,
  mergedRoot,
  nodeOutput,
  nodeUnit,
  olderHash,
  otherHash,
  rootOutput,
  stateQueue,
} from "./state-queue-root-anchor.test-support.js";

describe("the merged block a root tail holds, rebuilt from L1", () => {
  it("is the header in the node output its merge spent, which hashes to the root", async () => {
    const history = mergedHistory();
    const rebuilt = await rebuildMergedRootBlock({
      root: mergedRoot,
      ...history.lookup,
    });
    expect(rebuilt).toEqual({ header, commitTxHash: history.attestTxHash });
  });

  it("refuses a header that does not hash to the root's", async () => {
    // A node keyed by the root's hash whose header is another block's.
    const history = mergedHistory({ hash: otherHash });
    await expect(
      rebuildMergedRootBlock({
        root: { ...mergedRoot, headerHash: otherHash },
        ...history.lookup,
      }),
    ).rejects.toThrow("header hash");
  });

  it("refuses a header whose UTxO root or end time is not the root's", async () => {
    const history = mergedHistory();
    const rebuild = (root: QueueRootState) =>
      rebuildMergedRootBlock({ root, ...history.lookup });
    await expect(
      rebuild({ ...mergedRoot, utxoRoot: "66".repeat(32) }),
    ).rejects.toThrow("UTxO root");
    await expect(
      rebuild({ ...mergedRoot, endTime: mergedRoot.endTime + 1n }),
    ).rejects.toThrow("end time");
  });

  it("refuses an output that does not hold the block's node, or a transaction that is not valid", async () => {
    const elsewhere = mergedHistory({
      attestedNode: nodeOutput(otherHash, null, header, ATTESTED),
    });
    await expect(
      rebuildMergedRootBlock({ root: mergedRoot, ...elsewhere.lookup }),
    ).rejects.toThrow(`does not hold merged block ${headerHash}`);
    const invalid = mergedHistory({ attestValid: false });
    await expect(
      rebuildMergedRootBlock({ root: mergedRoot, ...invalid.lookup }),
    ).rejects.toThrow("is not the exact valid included body");
  });

  it("refuses a genesis root, which holds no block to extend", async () => {
    let reads = 0;
    await expect(
      rebuildMergedRootBlock({
        root: { ...mergedRoot, headerHash: SDK.GENESIS_HEADER_HASH },
        ...mergedHistory().lookup,
        fetchImpl: async () => {
          reads += 1;
          return Response.json([]);
        },
      }),
    ).rejects.toThrow("no block to extend");
    expect(reads).toBe(0);
  });

  it("refuses without a reader of confirmed transactions", async () => {
    const { fetchImpl } = mergedHistory().lookup;
    await expect(
      rebuildMergedRootBlock({
        root: mergedRoot,
        kupoUrl,
        stateQueue,
        fetchImpl,
      }),
    ).rejects.toThrow("reads no confirmed transactions");
  });
});

/** The staging append point over a fake L1 holding `outputs`. */
const appendPoint = (outputs: UTxO[]) => {
  const provider = {
    getUtxosWithUnit: async (address: string, unit: string) =>
      outputs.filter(
        (output) => output.address === address && output.assets[unit] === 1n,
      ),
  };
  return stagingAppendPoint({
    provider,
    stateQueue,
    readNode: async (hash) =>
      (await provider.getUtxosWithUnit(stateQueueAddress, nodeUnit(hash)))[0],
  });
};

describe("the output a staged block is committed on after its parent", () => {
  const parent = { headerHash, header };

  it("is the parent's node while it is the exact tail", async () => {
    const node = nodeOutput(headerHash, null);
    const point = appendPoint([rootOutput(olderHash, headerHash), node]);
    expect(await point.tailOutput(parent)).toBe(node);
    expect(await point.queueHead()).toBe(node);
  });

  it("is the root once the parent merged and nothing follows it", async () => {
    const root = rootOutput(headerHash, null);
    const point = appendPoint([root]);
    expect(await point.tailOutput(parent)).toBe(root);
    // A commit on the root takes no head.
    expect(await point.queueHead()).toBeUndefined();
  });

  it("is absent for a root holding the hash when the block's header does not hash to it", async () => {
    const point = appendPoint([rootOutput(otherHash, null)]);
    expect(
      await point.tailOutput({ headerHash: otherHash, header }),
    ).toBeUndefined();
  });

  it("is absent once a newer block follows the parent, merged or not", async () => {
    expect(
      await appendPoint([
        rootOutput(olderHash, headerHash),
        nodeOutput(headerHash, otherHash),
        nodeOutput(otherHash, null),
      ]).tailOutput(parent),
    ).toBeUndefined();
    expect(
      await appendPoint([
        rootOutput(headerHash, otherHash),
        nodeOutput(otherHash, null),
      ]).tailOutput(parent),
    ).toBeUndefined();
  });

  it("is absent once the parent was removed, or its node holds another header", async () => {
    expect(
      await appendPoint([rootOutput(olderHash, null)]).tailOutput(parent),
    ).toBeUndefined();
    expect(
      await appendPoint([
        rootOutput(olderHash, headerHash),
        nodeOutput(headerHash, null, { ...header, endTime: 2n }),
      ]).tailOutput(parent),
    ).toBeUndefined();
  });
});

describe("the committed tail of an attached stack", () => {
  const root: QueueRootState = {
    headerHash: "ee".repeat(28),
    prevHeaderHash: "dd".repeat(28),
    utxoRoot: "55".repeat(32),
    endTime: 1_000_000n,
  };
  it("uses the latest queued block directly, even when an older one merged", async () => {
    const decoded: string[] = [];
    const tail = await readStateQueueTail({
      readQueue: async () => ({ root, blocks: [otherHash, headerHash] }),
      decodeBlock: async (hash) => {
        decoded.push(hash);
        return hash;
      },
      mergedRoot: async () => {
        throw new Error("should not rebuild a root");
      },
    });
    expect(tail).toBe(headerHash);
    expect(decoded).toEqual([headerHash]);
  });

  it("reconstructs only the last merged block when the stack is idle", async () => {
    const tail = await readStateQueueTail({
      readQueue: async () => ({ root, blocks: [] }),
      decodeBlock: async () => {
        throw new Error("no queued blocks");
      },
      mergedRoot: async (state) => state.headerHash,
    });
    expect(tail).toBe(root.headerHash);
  });
});
