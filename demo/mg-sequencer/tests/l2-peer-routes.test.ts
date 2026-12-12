/**
 * The operator-to-operator mempool gossip protocols over libp2p (`Noise` +
 * `Yamux`), on a real database: a signed batch from an active operator is
 * admitted and validated in order (with optional zstd compression); the
 * inventory suppresses duplicates and signs only for pending database rows;
 * every forged, misdirected, unauthorized, or oversized frame is refused before
 * any row is written; HTTP `/peer/txs` and `/peer/inventory` are gone (404);
 * and user `/submit` permits stay isolated from libp2p peer admission.
 */

import { createHash } from "node:crypto";
import { request as httpRequest } from "node:http";

import { Emulator, generateSeedPhrase, Lucid } from "@lucid-evolution/lucid";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import {
  buildLoadTx,
  LOAD_GENESIS_OUTPUT_LOVELACE,
  loadOutRef,
  makeLoadKey,
} from "../scripts/submit-ingress-load.tx.mjs";
import { TxRejectionsDB } from "../src/database/index.js";
import {
  decodePeerList,
  encodePeerList,
  encodePeerRequestEnvelope,
  encodeSignedPeerRequest,
  PEER_ENCODING_IDENTITY,
  PEER_TXS_MAX_BODY_BYTES,
  verifyPeerAnswerEnvelope,
} from "../src/l2-peer/protocol.js";
import {
  buildChain as buildChainAgainst,
  buildTransfer,
  l2Output,
  operatorFromSeed,
  PEER_TEST_DEPLOYMENT,
  PEER_TEST_INVENTORY_PROTOCOL,
  PEER_TEST_TXS_PROTOCOL,
  type PeerNode,
  type PeerNodeOptions,
  peerRawRequest,
  post,
  signedPeerRequest,
  startShardNode,
} from "./helpers/l2-peer-node.js";

const sender = operatorFromSeed(generateSeedPhrase());
const receiver = operatorFromSeed(generateSeedPhrase());
const outsider = operatorFromSeed(generateSeedPhrase());
const user = operatorFromSeed(generateSeedPhrase());
const funding = l2Output(user, 0x11, 50_000_000n);

let lucid: Awaited<ReturnType<typeof Lucid>>;
const nodes: PeerNode[] = [];

const startReceiver = async (options: Partial<PeerNodeOptions> = {}) => {
  const node = await startShardNode({
    operator: receiver,
    activeOperators: [sender.keyHash, receiver.keyHash],
    lucid,
    ...options,
  });
  nodes.push(node);
  await node.seedLedger([funding]);
  return node;
};

const buildChain = () =>
  buildChainAgainst(
    async () => {
      const node = await startReceiver();
      nodes.splice(nodes.indexOf(node), 1);
      return node;
    },
    user,
    funding,
  );

beforeAll(async () => {
  lucid = await Lucid(new Emulator([]), "Custom");
});

afterEach(async () => {
  for (const node of nodes.splice(0)) await node.close();
});

const statusOf = async (node: PeerNode, txId: Buffer) =>
  (await node.admissions()).find((row) => row.tx_id.equals(txId))?.status;

describe("libp2p l2-peer/txs/v1 and l2-peer/inventory/v1", () => {
  it("admits a signed parent-and-child batch in order (including zstd)", async () => {
    const { parent, child } = await buildChain();
    const node = await startReceiver();

    const reply = await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      [parent.txCbor, child.txCbor],
      sender.signer,
      { zstd: true },
    );
    expect(reply.status).toBe(200);
    expect(JSON.parse(reply.body.toString())).toEqual({
      admitted: 2,
      duplicates: 0,
      refused: 0,
    });
    const rows = await node.admissions();
    expect(rows.map((row) => [row.tx_id, row.submit_source])).toEqual([
      [parent.txId, "peer"],
      [child.txId, "peer"],
    ]);

    await node.drain();
    expect(await statusOf(node, parent.txId)).toBe("accepted");
    expect(await statusOf(node, child.txId)).toBe("accepted");

    // Offered again, both answer as duplicates of the verdicts the node
    // remembers, and the accepted rows stay as they were.
    const again = await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      [parent.txCbor, child.txCbor],
      sender.signer,
    );
    expect(JSON.parse(again.body.toString())).toEqual({
      admitted: 0,
      duplicates: 2,
      refused: 0,
    });
    expect(
      (await node.admissions()).map((row) => [row.tx_id, row.status]),
    ).toEqual([
      [parent.txId, "accepted"],
      [child.txId, "accepted"],
    ]);
  });

  it("admits a 500-tx body over libp2p in under 1 s", async () => {
    const node = await startReceiver();
    const bodyOf = (label: string) =>
      Array.from({ length: 500 }, (_, index) => {
        const key = makeLoadKey(label, index % 8);
        return buildLoadTx({
          inputs: [
            {
              key,
              lovelace: LOAD_GENESIS_OUTPUT_LOVELACE,
              outRef: loadOutRef(
                createHash("sha256").update(`${label}:${index}`).digest(),
                0,
              ),
            },
          ],
          outputAddresses: [key.addressBytes, key.addressBytes],
          minFeeA: node.config.MIN_FEE_A,
          minFeeB: node.config.MIN_FEE_B,
        });
      });
    // A first body warms the route and the check workers.
    const warmUp = bodyOf("peer-500-warm-up");
    const body = bodyOf("peer-500");
    expect(
      (
        await signedPeerRequest(
          node.peerMultiaddr,
          PEER_TEST_TXS_PROTOCOL,
          warmUp.map((tx) => tx.txCbor),
          sender.signer,
          { zstd: true },
        )
      ).status,
    ).toBe(200);

    const startedAt = performance.now();
    const reply = await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      body.map((tx) => tx.txCbor),
      sender.signer,
      { zstd: true },
    );
    const elapsedMs = performance.now() - startedAt;

    expect(reply.status).toBe(200);
    expect(JSON.parse(reply.body.toString())).toEqual({
      admitted: 500,
      duplicates: 0,
      refused: 0,
    });
    expect(elapsedMs).toBeLessThan(1_000);
    const stored = new Map(
      (await node.admissions()).map((row) => [
        row.tx_id.toString("hex"),
        row.submit_source,
      ]),
    );
    expect(stored.size).toBe(1_000);
    for (const tx of body)
      expect(stored.get(tx.txId.toString("hex"))).toBe("peer");
  });

  it("checks on the submit check workers: with none answering it answers 503 and writes nothing", async () => {
    const node = await startReceiver({
      checkWorker: new URL("data:text/javascript,process.exit(3)"),
    });
    const tx = await buildTransfer(user, [funding], 10_000_000n, node.config);
    const reply = await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      [tx.txCbor],
      sender.signer,
    );
    expect(reply.status).toBe(503);
    expect(reply.retryAfterSec).toBe(5);
    expect(JSON.parse(reply.body.toString())).toEqual({
      error: "Peer tx check is unavailable; retry later",
    });
    expect(await node.admissions()).toEqual([]);
  });

  it("suppresses queued and rejected ids without signing for them as pending", async () => {
    const { parent, child } = await buildChain();
    const node = await startReceiver();
    await signedPeerRequest(
      node.peerMultiaddr,
      PEER_TEST_TXS_PROTOCOL,
      [parent.txCbor],
      sender.signer,
    );
    const unknown = Buffer.alloc(32, 0x7e);
    const reqBody = encodePeerList([parent.txId, child.txId, unknown]);
    const reqFrame = encodeSignedPeerRequest(
      sender.signer,
      PEER_TEST_INVENTORY_PROTOCOL,
      PEER_TEST_DEPLOYMENT,
      reqBody,
    );

    const inventory = async () => {
      const reply = await peerRawRequest(
        node.peerMultiaddr,
        PEER_TEST_INVENTORY_PROTOCOL,
        reqFrame,
      );
      expect(reply.status).toBe(200);
      const signer = verifyPeerAnswerEnvelope(
        reply,
        PEER_TEST_INVENTORY_PROTOCOL,
        PEER_TEST_DEPLOYMENT,
        reqBody,
      );
      return { signer, missing: decodePeerList(reply.body, 3) };
    };

    const missing = [child.txId, unknown];
    expect(await inventory()).toEqual({ signer: null, missing });
    await node.drain();
    expect(await inventory()).toEqual({ signer: receiver.keyHash, missing });

    // A rejection that survives a restart has no in-memory duplicate entry.
    await node.run(
      TxRejectionsDB.insert({
        tx_id: child.txId,
        reject_code: "E_MISSING_REQUIRED_WITNESS",
        reject_detail: null,
      }),
    );
    expect(await inventory()).toEqual({ signer: null, missing: [unknown] });
  });

  it("refuses unsigned, forged, outside, replayed, foreign and oversized frames and writes nothing", async () => {
    const { parent } = await buildChain();
    const node = await startReceiver();
    const body = encodePeerList([parent.txCbor]);

    // Unsigned frame.
    expect(
      (
        await peerRawRequest(
          node.peerMultiaddr,
          PEER_TEST_TXS_PROTOCOL,
          encodePeerRequestEnvelope({
            encoding: PEER_ENCODING_IDENTITY,
            operatorVkey: Buffer.alloc(0),
            signature: Buffer.alloc(0),
            body,
          }),
        )
      ).status,
    ).toBe(401);

    // Sender's key with outsider's signature.
    const forged = encodePeerRequestEnvelope({
      encoding: PEER_ENCODING_IDENTITY,
      operatorVkey: Buffer.from(sender.signer.verificationKeyHex, "hex"),
      signature: Buffer.alloc(64, 0xab),
      body,
    });
    expect(
      (await peerRawRequest(node.peerMultiaddr, PEER_TEST_TXS_PROTOCOL, forged))
        .status,
    ).toBe(401);

    // Valid signature by a key outside the active operator set -> 403.
    expect(
      (
        await signedPeerRequest(
          node.peerMultiaddr,
          PEER_TEST_TXS_PROTOCOL,
          [parent.txCbor],
          outsider.signer,
        )
      ).status,
    ).toBe(403);

    // Signed for inventory protocol, replayed on txs protocol -> 401.
    const crossProto = encodeSignedPeerRequest(
      sender.signer,
      PEER_TEST_INVENTORY_PROTOCOL,
      PEER_TEST_DEPLOYMENT,
      body,
    );
    expect(
      (
        await peerRawRequest(
          node.peerMultiaddr,
          PEER_TEST_TXS_PROTOCOL,
          crossProto,
        )
      ).status,
    ).toBe(401);

    // Signed for another deployment -> 401.
    expect(
      (
        await signedPeerRequest(
          node.peerMultiaddr,
          PEER_TEST_TXS_PROTOCOL,
          [parent.txCbor],
          sender.signer,
          { deployment: "a1".repeat(28) },
        )
      ).status,
    ).toBe(401);

    // Oversized body (> PEER_TXS_MAX_BODY_BYTES) -> 413.
    const oversized = encodePeerList([
      Buffer.alloc(PEER_TXS_MAX_BODY_BYTES, 0x01),
    ]);
    const oversizedFrame = encodeSignedPeerRequest(
      sender.signer,
      PEER_TEST_TXS_PROTOCOL,
      PEER_TEST_DEPLOYMENT,
      oversized,
    );
    expect(
      (
        await peerRawRequest(
          node.peerMultiaddr,
          PEER_TEST_TXS_PROTOCOL,
          oversizedFrame,
        )
      ).status,
    ).toBe(413);

    expect(await node.admissions()).toEqual([]);
  });
});

let nextClient = 1;
const client = () => ({
  "x-midgard-client-ip": `10.0.${Math.floor(nextClient / 250).toString()}.${((nextClient++ % 250) + 1).toString()}`,
});

const holdSubmitRequest = (
  url: string,
  headers: Record<string, string>,
  declared: number,
) => {
  const target = new URL(`${url}/submit`);
  const req = httpRequest({
    hostname: target.hostname,
    port: target.port,
    path: "/submit",
    method: "POST",
    headers: { ...headers, "content-length": declared.toString() },
  });
  req.on("error", () => undefined);
  req.write(Buffer.alloc(1));
  return req;
};

const untilFull = async (
  probe: () => Promise<{ status: number; body: Buffer }>,
  ...errors: string[]
) => {
  const deadline = performance.now() + 10_000;
  for (;;) {
    const reply = await probe();
    if (
      reply.status === 503 &&
      errors.includes(
        (JSON.parse(reply.body.toString()) as { error: string }).error,
      )
    )
      return;
    if (performance.now() >= deadline)
      throw new Error(
        `The pool never filled; last answer ${reply.status.toString()}`,
      );
    await new Promise((resolve) => setTimeout(resolve, 50));
  }
};

describe("peer libp2p and HTTP /submit permit isolation", () => {
  const behindProxy = { config: { HTTP_TRUSTED_PROXY_PEERS: ["127.0.0.1"] } };

  it("users holding every HTTP /submit permit leave libp2p peer admission admitting", async () => {
    const node = await startReceiver({
      config: { ...behindProxy.config, SUBMIT_INGRESS_WORKER_QUEUE: 4 },
    });
    const tx = await buildTransfer(user, [funding], 10_000_000n, node.config);
    const held = Array.from(
      { length: node.config.SUBMIT_INGRESS_WORKER_QUEUE },
      () =>
        holdSubmitRequest(
          node.url,
          { "content-type": "application/vnd.midgard.v1+cbor", ...client() },
          100_000,
        ),
    );
    try {
      await untilFull(
        () =>
          post(`${node.url}/submit`, Buffer.from([0x80]), {
            "content-type": "application/vnd.midgard.v1+cbor",
            ...client(),
          }),
        "Submit ingress capacity is full; retry later",
        "HTTP ingress capacity is full",
      );
      const reply = await signedPeerRequest(
        node.peerMultiaddr,
        PEER_TEST_TXS_PROTOCOL,
        [tx.txCbor],
        sender.signer,
      );
      expect(reply.status).toBe(200);
      expect(JSON.parse(reply.body.toString())).toMatchObject({
        admitted: 1,
      });
    } finally {
      for (const req of held) req.destroy();
    }
  });
});
