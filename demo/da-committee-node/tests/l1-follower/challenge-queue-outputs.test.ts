import { fakeL1NodeTransport } from "@al-ft/l1-node-transport/testing";
import type { FactStore, OutRef, SqlTx } from "@al-ft/midgard-l1-follower";
import { L1FollowerProvider } from "@al-ft/midgard-l1-follower/provider";
import type { SimOutput } from "@al-ft/midgard-l1-follower/testing";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { describe, expect, it } from "vitest";

import { readChallengeQueueOutputs } from "../../src/l1/follower/challenge-queue-outputs.js";
import { openLandingChain } from "./landing-chain.js";
import {
  nodeDatum,
  queueOutput,
  rootDatum,
  simHeader,
} from "./queue-sim-traffic.js";

const DA_COMMITMENT = "cc".repeat(32);

/** The header numbered `nonce` chained to `prevHeaderHash`, and its hash. */
const header = (nonce: number, prevHeaderHash: string) => {
  const built = simHeader(nonce, prevHeaderHash, 1_600_000_000_000 + nonce);
  return {
    header: built,
    headerHash: SDKStateQueue.stateQueueHeaderHash(built),
  };
};

type QueueHeader = ReturnType<typeof header>;

/** The header the root has confirmed, merged from a node. */
const ROOT_HEADER = header(0, "00".repeat(28));

const nodeOutput = (node: QueueHeader, link: string | null): SimOutput =>
  queueOutput(
    `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${node.headerHash}`,
    nodeDatum(node.header, DA_COMMITMENT, link),
  );

const rootOutput = (link: string | null): SimOutput =>
  queueOutput(
    SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
    rootDatum(ROOT_HEADER.headerHash, 1_600_000_000_000, link),
  );

/** `count` headers, each chained to the one before and the first to the root. */
const chainOf = (count: number): QueueHeader[] => {
  const headers: QueueHeader[] = [];
  for (let nonce = 1; nonce <= count; nonce += 1)
    headers.push(
      header(nonce, headers.at(-1)?.headerHash ?? ROOT_HEADER.headerHash),
    );
  return headers;
};

const key = ({
  txHash,
  outputIndex,
}: {
  txHash: string;
  outputIndex: number;
}) => `${txHash}#${outputIndex.toString()}`;

/**
 * A member's follower holding, from one transaction, the root and the nodes
 * of `nodes` linked in order, plus `extra` outputs nothing links to. Reads
 * through a store that counts the rows its queries return.
 */
const queueOf = async (
  nodes: readonly QueueHeader[],
  extra: readonly SimOutput[] = [],
) => {
  const member = await openLandingChain();
  const outputs = [
    rootOutput(nodes[0]?.headerHash ?? null),
    ...nodes.map((node, index) =>
      nodeOutput(node, nodes[index + 1]?.headerHash ?? null),
    ),
    ...extra,
  ];
  const { txHashes } = await member.forwardTxs([
    {
      inputs: [member.chain.outsideInput()],
      outputs,
      nonce: member.chain.nonce(),
    },
  ]);
  const txHash = txHashes[0]!;
  const counts = { rows: 0 };
  const countingTx = (tx: SqlTx): SqlTx => ({
    query: async (sql, params) => {
      const rows = await tx.query(sql, params);
      counts.rows += rows.length;
      return rows;
    },
    exec: (sql) => tx.exec(sql),
  });
  const store = member.store();
  const counted = new Proxy(store, {
    get: (target, property) => {
      if (property === "transaction")
        return ((mode, run, options) =>
          target.transaction(
            mode,
            (tx) => run(countingTx(tx)),
            options,
          )) satisfies FactStore["transaction"];
      const value: unknown = Reflect.get(target, property);
      return typeof value === "function" ? value.bind(target) : value;
    },
  });
  const provider = new L1FollowerProvider({
    store: counted,
    transport: fakeL1NodeTransport(),
  });
  return {
    member,
    counts,
    /** The outref of the output at `index` of the queue's transaction. */
    at: (index: number) => `${txHash.toString("hex")}#${index.toString()}`,
    read: async (headerHash: string) =>
      (await readChallengeQueueOutputs(counted, provider, headerHash)).map(key),
  };
};

/** The root is output 0 and node `n` (from 0) is output `n + 1`. */
const ROOT = 0;
const node = (index: number) => index + 1;

describe("the state-queue outputs a challenge reads by key", () => {
  it("are the challenged node in the middle of a queue, the root, and the nodes before and after", async () => {
    const nodes = chainOf(3);
    const queue = await queueOf(nodes);

    expect(await queue.read(nodes[1]!.headerHash)).toEqual([
      queue.at(node(1)),
      queue.at(ROOT),
      queue.at(node(0)),
      queue.at(node(2)),
    ]);
  });

  it("take the root as the node before the first node, even when an unlinked node carries the root's header", async () => {
    const nodes = chainOf(2);
    const queue = await queueOf(nodes, [nodeOutput(ROOT_HEADER, null)]);

    expect(await queue.read(nodes[0]!.headerHash)).toEqual([
      queue.at(node(0)),
      queue.at(ROOT),
      queue.at(node(1)),
    ]);
  });

  it("have no node after the last node", async () => {
    const nodes = chainOf(3);
    const queue = await queueOf(nodes);

    expect(await queue.read(nodes[2]!.headerHash)).toEqual([
      queue.at(node(2)),
      queue.at(ROOT),
      queue.at(node(1)),
    ]);
  });

  it("are exactly four in a queue of many nodes, and no other row is read", async () => {
    const nodes = chainOf(40);
    const queue = await queueOf(nodes);
    queue.counts.rows = 0;

    expect(await queue.read(nodes[20]!.headerHash)).toEqual([
      queue.at(node(20)),
      queue.at(ROOT),
      queue.at(node(19)),
      queue.at(node(21)),
    ]);
    // Four queue rows, then the same four outputs by reference.
    expect(queue.counts.rows).toBe(8);
  });

  it("are the root alone for a header with no live node", async () => {
    const queue = await queueOf(chainOf(2));

    expect(await queue.read("ee".repeat(28))).toEqual([queue.at(ROOT)]);
  });

  it("leave out a node spent since, and read the output that replaced it", async () => {
    const nodes = chainOf(2);
    const queue = await queueOf(nodes);
    const tail = nodes[1]!;
    const appended = header(3, tail.headerHash);
    const spent: OutRef = {
      txHash: Buffer.from(queue.at(node(1)).split("#")[0]!, "hex"),
      index: node(1),
    };
    const { txHashes } = await queue.member.forwardTxs([
      {
        inputs: [queue.member.chain.outsideInput(), spent],
        outputs: [
          nodeOutput(tail, appended.headerHash),
          nodeOutput(appended, null),
        ],
        nonce: queue.member.chain.nonce(),
      },
    ]);
    const append = txHashes[0]!.toString("hex");

    expect(await queue.read(tail.headerHash)).toEqual([
      `${append}#0`,
      queue.at(ROOT),
      queue.at(node(0)),
      `${append}#1`,
    ]);
  });
});
