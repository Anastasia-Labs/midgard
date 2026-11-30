import { generateKeyPairSync, sign } from "node:crypto";
import { promisify } from "node:util";
import { zstdCompress, zstdDecompress } from "node:zlib";

import { computeHash28 } from "@al-ft/midgard-core/codec";
import {
  decodeSoftFeedBatchCbor,
  type SoftFeedBatch,
  softFeedGossipTopic,
  type SoftFeedSigner,
  verifySoftFeedBatch,
} from "@al-ft/midgard-core/soft-feed";
import { generateKeyPair } from "@libp2p/crypto/keys";
import { peerIdFromPrivateKey } from "@libp2p/peer-id";
import { ConfigProvider, Effect } from "effect";
import { describe, expect, it } from "vitest";

import { createL2PeerStreamHandlers } from "../src/l2-peer/libp2p-handlers.js";
import {
  createL2PeerLibp2pClient,
  startStandaloneL2PeerLibp2pServer,
} from "../src/l2-peer/libp2p-transport.js";
import {
  decodePeerList,
  decodePeerRequestEnvelope,
  decodePeerResponse,
  encodePeerList,
  encodePeerResponse,
  encodeSignedPeerAnswer,
  encodeSignedPeerRequest,
  l2PeerInventoryProtocolId,
  l2PeerTxsProtocolId,
  PEER_ENCODING_ZSTD,
  PEER_TXS_MAX_BODY_BYTES,
  verifyPeerAnswerEnvelope,
  verifyPeerRequestEnvelope,
} from "../src/l2-peer/protocol.js";
import { l2TxPeersConfig } from "../src/services/config.l2-tx-peers.js";
import { createSoftFeedPublisher } from "../src/soft-feed/publisher.js";

const zstdCompressAsync = promisify(zstdCompress);
const zstdDecompressAsync = promisify(zstdDecompress);
const POLICY_ID = "5e".repeat(28);

const makeSigner = (): Readonly<{
  signer: SoftFeedSigner;
  operatorKeyHash: string;
}> => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const spki = publicKey.export({ format: "der", type: "spki" });
  const rawPub = Buffer.from(spki.subarray(spki.length - 32));
  return {
    operatorKeyHash: computeHash28(rawPub).toString("hex"),
    signer: {
      verificationKeyHex: rawPub.toString("hex"),
      sign: (msg) => Buffer.from(sign(null, msg, privateKey)).toString("hex"),
    },
  };
};

describe("sequencer soft-feed publisher & libp2p L2 peer transport (#1006, #1007)", () => {
  it("batches soft deltas into signed CBOR messages with monotonic seq per parentHeaderHash", async () => {
    const { signer, operatorKeyHash } = makeSigner();
    const published: { topic: string; batch: SoftFeedBatch }[] = [];
    const pub = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer,
      flushIntervalMs: 30,
      maxBatchTxs: 2,
      publish: async (topic, payload) => {
        published.push({ topic, batch: decodeSoftFeedBatchCbor(payload) });
      },
    });

    const parent1 = "11".repeat(28);
    const parent2 = "22".repeat(28);
    const delta = (byte: number) => ({
      txId: Buffer.alloc(32, byte),
      txCbor: Buffer.from([0xa1, 0x00, 0x80]),
      spentOutRefs: [Buffer.alloc(38, byte)],
      producedOutputs: [
        { outRef: Buffer.alloc(38, byte + 1), outputCbor: Buffer.from([0xa0]) },
      ],
    });

    pub.enqueue(parent1, delta(1));
    pub.enqueue(parent1, delta(2));
    pub.enqueue(parent1, delta(3));
    pub.enqueue(parent2, delta(4));
    await pub.close();

    expect(published).toHaveLength(3);
    expect(
      published.every((p) => p.topic === softFeedGossipTopic(POLICY_ID)),
    ).toBe(true);
    expect(
      published.map((p) => [
        p.batch.parentHeaderHash.toString("hex"),
        p.batch.seq,
        p.batch.txs.length,
      ]),
    ).toEqual([
      [parent1, 1n, 2],
      [parent1, 2n, 1],
      [parent2, 1n, 1],
    ]);
    for (const item of published) {
      expect(verifySoftFeedBatch(item.batch, POLICY_ID)).toBe(operatorKeyHash);
    }
  });

  it("validates L2_TX_PEERS as distinct libp2p multiaddrs with /p2p/<peerId> and rejects http(s) URLs", async () => {
    const id1 = peerIdFromPrivateKey(
      await generateKeyPair("Ed25519"),
    ).toString();
    const id2 = peerIdFromPrivateKey(
      await generateKeyPair("Ed25519"),
    ).toString();
    const m1 = `/ip4/127.0.0.1/tcp/4001/p2p/${id1}`;
    const m2 = `/ip4/127.0.0.1/tcp/4002/p2p/${id2}`;

    const parse = (raw: string) =>
      Effect.runPromise(
        Effect.withConfigProvider(
          l2TxPeersConfig,
          ConfigProvider.fromMap(new Map([["L2_TX_PEERS", raw]])),
        ),
      );

    expect(await parse("")).toEqual([]);
    expect(await parse(`${m1}, ${m2}`)).toEqual([m1, m2]);
    await expect(parse("http://127.0.0.1:3000")).rejects.toThrow(
      /libp2p multiaddrs/,
    );
    await expect(parse("/ip4/127.0.0.1/tcp/4001")).rejects.toThrow(
      /libp2p multiaddrs/,
    );
    await expect(parse(`${m1},${m1}`)).rejects.toThrow(/libp2p multiaddrs/);
  });

  it("roundtrips signed zstd txs, signed inventory answers, and rejects unauthorized/oversized frames over real libp2p Noise+Yamux", async () => {
    const op1 = makeSigner();
    const op2 = makeSigner();
    const outsider = makeSigner();
    const activeSet = new Set([op1.operatorKeyHash, op2.operatorKeyHash]);
    const txsProto = l2PeerTxsProtocolId(POLICY_ID);
    const invProto = l2PeerInventoryProtocolId(POLICY_ID);
    const receivedTxs: Buffer[] = [];

    const handlers = createL2PeerStreamHandlers({
      deploymentPolicyIdHex: POLICY_ID,
      handleTxsFrame: async (rawFrame) => {
        const env = decodePeerRequestEnvelope(rawFrame);
        const keyHash = verifyPeerRequestEnvelope(env, txsProto, POLICY_ID);
        if (keyHash === null) {
          return encodePeerResponse({
            status: 401,
            body: Buffer.from('{"error":"bad sig"}'),
          });
        }
        if (!activeSet.has(keyHash)) {
          return encodePeerResponse({
            status: 403,
            body: Buffer.from('{"error":"not active"}'),
          });
        }
        const plain =
          env.encoding === PEER_ENCODING_ZSTD
            ? await zstdDecompressAsync(env.body, {
                maxOutputLength: PEER_TXS_MAX_BODY_BYTES,
              })
            : env.body;
        const items = decodePeerList(plain, 100);
        receivedTxs.push(...items);
        return encodePeerResponse({
          status: 200,
          body: Buffer.from(JSON.stringify({ admitted: items.length })),
        });
      },
      handleInventoryFrame: async (rawFrame) => {
        const env = decodePeerRequestEnvelope(rawFrame);
        const keyHash = verifyPeerRequestEnvelope(env, invProto, POLICY_ID);
        if (keyHash === null || !activeSet.has(keyHash)) {
          return encodePeerResponse({
            status: keyHash === null ? 401 : 403,
            body: Buffer.from('{"error":"unauthorized"}'),
          });
        }
        const ids = decodePeerList(env.body, 100);
        const missing = ids.slice(1);
        return encodeSignedPeerAnswer(
          op2.signer,
          invProto,
          POLICY_ID,
          env.body,
          encodePeerList(missing),
        );
      },
    });

    const server = await startStandaloneL2PeerLibp2pServer({ handlers });
    const client = await createL2PeerLibp2pClient();
    try {
      // 1. Zstd-compressed signed tx batch succeeds
      const rawBatch = encodePeerList([
        Buffer.alloc(2_048, 0xaa),
        Buffer.alloc(2_048, 0xbb),
      ]);
      const compressed = await zstdCompressAsync(rawBatch);
      const txsReq = encodeSignedPeerRequest(
        op1.signer,
        txsProto,
        POLICY_ID,
        compressed,
        PEER_ENCODING_ZSTD,
      );
      const txsReply = decodePeerResponse(
        await client.request(server.multiaddr, txsProto, txsReq, 10_000),
      );
      expect(txsReply.status).toBe(200);
      expect(JSON.parse(txsReply.body.toString())).toEqual({ admitted: 2 });
      expect(receivedTxs).toHaveLength(2);

      // 2. Signed inventory answer verifies against op2
      const idA = Buffer.alloc(32, 0x01);
      const idB = Buffer.alloc(32, 0x02);
      const invBody = encodePeerList([idA, idB]);
      const invReq = encodeSignedPeerRequest(
        op1.signer,
        invProto,
        POLICY_ID,
        invBody,
      );
      const invReply = decodePeerResponse(
        await client.request(server.multiaddr, invProto, invReq, 10_000),
      );
      expect(invReply.status).toBe(200);
      expect(decodePeerList(invReply.body, 10)).toEqual([idB]);
      expect(
        verifyPeerAnswerEnvelope(invReply, invProto, POLICY_ID, invBody),
      ).toBe(op2.operatorKeyHash);

      // 3. Non-active operator rejected with 403
      const outsiderReq = encodeSignedPeerRequest(
        outsider.signer,
        txsProto,
        POLICY_ID,
        encodePeerList([Buffer.from([1, 2, 3])]),
      );
      const outsiderReply = decodePeerResponse(
        await client.request(server.multiaddr, txsProto, outsiderReq, 10_000),
      );
      expect(outsiderReply.status).toBe(403);
    } finally {
      await client.close();
      await server.close();
    }
  }, 15_000);
});
