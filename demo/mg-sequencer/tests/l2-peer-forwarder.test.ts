/**
 * Two operators' nodes, each on its own database, over real libp2p (`Noise` +
 * `Yamux`): the production forwarder on the first shares what users submit to
 * it with the second through the second's libp2p peer handlers. A user's
 * transfer reaches the peer by delta push with the same id and bytes; a peer
 * that is down never holds the sender back and gets the transfer once it is
 * back; a peer that never answers holds back no other peer; a peer that forgot
 * a transfer it could not yet validate gets it again on the next L1 advance;
 * and with nothing pending no request is ever sent.
 */

import { zstdDecompressSync } from "node:zlib";

import { SqlClient } from "@effect/sql";
import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { Effect, SubscriptionRef } from "effect";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { createL2PeerStreamHandlers } from "../src/l2-peer/libp2p-handlers.js";
import {
  decodePeerList,
  decodePeerRequestEnvelope,
  encodePeerList,
  encodePeerResponse,
  PEER_ENCODING_ZSTD,
  PEER_INVENTORY_MAX_IDS,
} from "../src/l2-peer/protocol.js";
import { successorHoldsAllPending } from "../src/l2-peer/successor-holds-pending.js";
import { publishL1HeadChange } from "../src/services/l1-head-trigger.js";
import { createPeerDatabase } from "./helpers/l2-peer-database.js";
import { startStandaloneL2PeerLibp2pServer } from "./helpers/l2-peer-libp2p-server.js";
import {
  buildTransfer,
  l2Output,
  operatorFromSeed,
  PEER_TEST_DEPLOYMENT,
  PEER_TEST_INVENTORY_PROTOCOL,
  PEER_TEST_TXS_PROTOCOL,
  type PeerNode,
  type PeerNodeOptions,
  startPeerNode,
  startShardNode,
  submitTx,
} from "./helpers/l2-peer-node.js";

const op1 = operatorFromSeed(generateSeedPhrase());
const op2 = operatorFromSeed(generateSeedPhrase());
const user = operatorFromSeed(generateSeedPhrase());
const funding = l2Output(user, 0x33, 50_000_000n);
const active = [op1.keyHash, op2.keyHash];

let lucid: Awaited<ReturnType<typeof Lucid>>;
const cleanups: (() => Promise<unknown>)[] = [];

beforeAll(async () => {
  lucid = await Lucid(new Emulator([]), "Custom");
});

afterEach(async () => {
  for (const cleanup of cleanups.splice(0).reverse()) await cleanup();
});

const startOp2 = async () => {
  const { database, drop } = await createPeerDatabase("op2");
  cleanups.push(drop);
  const node = await startPeerNode({
    database,
    operator: op2,
    activeOperators: active,
    lucid,
  });
  cleanups.push(node.close);
  await node.seedLedger([funding]);
  return node;
};

const startOp1 = async (
  peer: Pick<PeerNode, "peerMultiaddr">,
  config: PeerNodeOptions["config"] = {},
) => {
  const node = await startShardNode({
    operator: op1,
    activeOperators: active,
    peers: [peer.peerMultiaddr],
    config,
    lucid,
  });
  cleanups.push(node.close);
  await node.seedLedger([funding]);
  return node;
};

const eventually = async (check: () => Promise<boolean>, what: string) => {
  const deadline = performance.now() + 10_000;
  while (!(await check())) {
    if (performance.now() >= deadline)
      throw new Error(`Timed out waiting for ${what}`);
    await new Promise((resolve) => setTimeout(resolve, 50));
  }
};

const holds = async (node: PeerNode, txId: Buffer) =>
  (await node.admissions()).some((row) => row.tx_id.equals(txId));

const submitChain = async (node: PeerNode) => {
  const first = await buildTransfer(user, [funding], 10_000_000n, node.config);

  expect((await submitTx(node.url, first.txCbor)).status).toBe(202);
  await node.drain();
  const [change] = (await node.spendable(user.address)).filter(
    (utxo) => utxo.txHash === first.txIdHex,
  );
  const second = await buildTransfer(user, [change!], 5_000_000n, node.config);
  expect((await submitTx(node.url, second.txCbor)).status).toBe(202);
  await node.drain();
  return { first, second };
};

describe("L2 transaction sharing between operators over libp2p", () => {
  it("sends nothing while nothing is pending", async () => {
    const peer = await startOp2();
    const node = await startOp1(peer);

    for (let i = 0; i < 3; i++) {
      await node.run(publishL1HeadChange(node.globals));
      await node.drain();
      await new Promise((resolve) => setTimeout(resolve, 200));
    }
    expect(peer.received(PEER_TEST_TXS_PROTOCOL)).toBe(0);
    expect(peer.received(PEER_TEST_INVENTORY_PROTOCOL)).toBe(0);
  });

  it("pushes the same bytes and withdraws handoff evidence when the peer includes the transfer", async () => {
    const peer = await startOp2();
    const node = await startOp1(peer);
    const tx = await buildTransfer(user, [funding], 10_000_000n, node.config);

    expect((await submitTx(node.url, tx.txCbor)).status).toBe(202);
    await node.drain();
    await eventually(() => holds(peer, tx.txId), "the peer to admit it");
    expect(await peer.admissions()).toMatchObject([
      { tx_id: tx.txId, submit_source: "peer" },
    ]);
    expect(peer.received(PEER_TEST_INVENTORY_PROTOCOL)).toBe(0);

    await peer.drain();
    // Only the operator that accepted the user's submission has a native
    // delta to push. The peer still participates in inventory repair below.
    for (const [operator, expected] of [
      [node, 1],
      [peer, 0],
    ] as const) {
      expect(
        await operator.run(
          SubscriptionRef.get(operator.globals.L2_PEER_FORWARD_GENERATION),
        ),
      ).toBe(expected);
    }
    const [sent] = await node.mempool();
    expect(await peer.mempool()).toEqual([{ tx_id: tx.txId, tx: sent!.tx }]);
    expect(sent!.tx.equals(Buffer.from(tx.txCbor))).toBe(true);

    const successorHolds = () =>
      node.run(successorHoldsAllPending(node.globals, op2.keyHash));
    await node.run(publishL1HeadChange(node.globals));
    await eventually(successorHolds, "signed receipt of the pending transfer");

    await peer.run(
      Effect.flatMap(
        SqlClient.SqlClient,
        (sql) =>
          sql`UPDATE mempool SET included_by = ${Buffer.alloc(28, 1)} WHERE tx_id = ${tx.txId}`,
      ),
    );
    await node.run(publishL1HeadChange(node.globals));
    await eventually(
      async () => !(await successorHolds()),
      "the next inventory to clear the successor's receipt",
    );
    expect(peer.received(PEER_TEST_TXS_PROTOCOL)).toBe(1);
  });

  it("repairs a reordered inventory answer once per tx, parent first", async () => {
    const repaired: Buffer[] = [];
    let repairing = false;
    const server = await startStandaloneL2PeerLibp2pServer({
      handlers: createL2PeerStreamHandlers({
        deploymentPolicyIdHex: PEER_TEST_DEPLOYMENT,
        handleInventoryFrame: async (raw) => {
          const ids = decodePeerList(
            decodePeerRequestEnvelope(raw).body,
            PEER_INVENTORY_MAX_IDS,
          );
          repairing = true;
          return encodePeerResponse({
            status: 200,
            body: encodePeerList([ids[1]!, ids[0]!, ids[1]!]),
          });
        },
        handleTxsFrame: async (raw) => {
          if (repairing) {
            const { body, encoding } = decodePeerRequestEnvelope(raw);
            repaired.push(
              ...decodePeerList(
                encoding === PEER_ENCODING_ZSTD
                  ? zstdDecompressSync(body)
                  : body,
                PEER_INVENTORY_MAX_IDS,
              ),
            );
          }
          return encodePeerResponse({ status: 200, body: Buffer.alloc(0) });
        },
      }),
    });
    cleanups.push(server.close);
    const node = await startOp1({ peerMultiaddr: server.multiaddr });
    const { first, second } = await submitChain(node);
    await node.run(publishL1HeadChange(node.globals));
    await eventually(async () => repaired.length >= 2, "the catch-up batch");
    expect(repaired).toEqual([
      Buffer.from(first.txCbor),
      Buffer.from(second.txCbor),
    ]);
    expect(
      await node.run(successorHoldsAllPending(node.globals, op2.keyHash)),
    ).toBe(false);
  });

  it("keeps admitting while the peer is down and repairs parent and child across pages", async () => {
    const peer = await startOp2();
    const node = await startOp1(peer, { MEMPOOL_RETRIEVE_PAGE_SIZE: 1 });
    await peer.stopServing();
    const { first, second } = await submitChain(node);
    expect(
      (await node.admissions()).map(({ tx_id, status }) => [tx_id, status]),
    ).toEqual([
      [first.txId, "accepted"],
      [second.txId, "accepted"],
    ]);

    await peer.resumeServing();
    await node.run(publishL1HeadChange(node.globals));
    await eventually(
      async () =>
        (await holds(peer, first.txId)) && (await holds(peer, second.txId)),
      "the peer to receive both",
    );
    await peer.drain();
    expect(
      (await peer.admissions()).map(({ tx_id, status }) => [tx_id, status]),
    ).toEqual([
      [first.txId, "accepted"],
      [second.txId, "accepted"],
    ]);
    // Each signed answer now omits the held ID. The first empty answer
    // must still advance the cursor and collect the child's receipt.
    await node.run(publishL1HeadChange(node.globals));
    await eventually(
      () => node.run(successorHoldsAllPending(node.globals, op2.keyHash)),
      "signed coverage of both pages",
    );
  });

  it("keeps pushing to one peer while another never answers", async () => {
    const peer = await startOp2();
    let releaseHung: (() => void) | undefined;
    const hungGate = new Promise<void>((resolve) => {
      releaseHung = resolve;
    });
    const hungServer = await startStandaloneL2PeerLibp2pServer({
      handlers: new Map([
        [PEER_TEST_TXS_PROTOCOL, async () => hungGate],
        [PEER_TEST_INVENTORY_PROTOCOL, async () => hungGate],
      ]),
    });
    cleanups.push(async () => {
      releaseHung?.();
      await hungServer.close();
    });
    const node = await startShardNode({
      operator: op1,
      activeOperators: active,
      peers: [hungServer.multiaddr, peer.peerMultiaddr],
      lucid,
    });
    cleanups.push(node.close);
    await node.seedLedger([funding]);

    const first = await buildTransfer(
      user,
      [funding],
      10_000_000n,
      node.config,
    );
    expect((await submitTx(node.url, first.txCbor)).status).toBe(202);
    await node.drain();
    await eventually(() => holds(peer, first.txId), "the first push");
    const [change] = (await node.spendable(user.address)).filter(
      (utxo) => utxo.txHash === first.txIdHex,
    );
    const second = await buildTransfer(
      user,
      [change!],
      5_000_000n,
      node.config,
    );
    expect((await submitTx(node.url, second.txCbor)).status).toBe(202);
    await node.drain();
    await eventually(() => holds(peer, second.txId), "the second push");
  });

  it("re-offers on the next L1 advance a transfer the peer forgot", async () => {
    const { database, drop } = await createPeerDatabase("op2");
    cleanups.push(drop);
    const options = { database, operator: op2, activeOperators: active, lucid };
    const peer = await startPeerNode(options);
    cleanups.push(peer.close);
    const node = await startOp1(peer);
    const tx = await buildTransfer(user, [funding], 10_000_000n, node.config);

    expect((await submitTx(node.url, tx.txCbor)).status).toBe(202);
    await node.drain();
    await eventually(() => holds(peer, tx.txId), "the first push");
    await peer.drain();
    expect(await holds(peer, tx.txId)).toBe(false);

    await peer.seedLedger([funding]);
    await peer.close();
    const restarted = await startPeerNode({
      ...options,
      port: peer.port,
      p2pPort: peer.p2pPort,
      p2pPrivateKey: peer.p2pPrivateKey,
    });
    cleanups.push(restarted.close);
    await node.run(publishL1HeadChange(node.globals));
    await eventually(() => holds(restarted, tx.txId), "the catch-up");
    expect(restarted.received(PEER_TEST_INVENTORY_PROTOCOL)).toBe(1);
    await restarted.drain();
    expect(await restarted.admissions()).toMatchObject([
      { tx_id: tx.txId, status: "accepted" },
    ]);
  });
});
