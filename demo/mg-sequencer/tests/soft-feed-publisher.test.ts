import { generateKeyPairSync, sign } from "node:crypto";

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

import type { DaProducerStream } from "../src/da/libp2p-producer.parse-committee-peers.js";
import { createL2PeerStreamHandlers } from "../src/l2-peer/libp2p-handlers.js";
import { l2PeerTxsProtocolId } from "../src/l2-peer/protocol.js";
import { l2TxPeersConfig } from "../src/services/config.l2-tx-peers.js";
import { createSoftFeedPublisher } from "../src/soft-feed/publisher.js";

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

describe("sequencer soft-feed publisher & libp2p L2 peer hardening", () => {
  it("batches soft deltas with monotonic seq per parentHeaderHash and isolates signer/parent errors", async () => {
    const { signer, operatorKeyHash } = makeSigner();
    const published: { topic: string; batch: SoftFeedBatch }[] = [];
    const errors: unknown[] = [];
    const pub = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer,
      flushIntervalMs: 30,
      maxBatchTxs: 2,
      publish: async (topic, payload) => {
        published.push({ topic, batch: decodeSoftFeedBatchCbor(payload) });
      },
      onPublishError: (err) => errors.push(err),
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

    pub.enqueue("not-a-header-hash", delta(0)); // isolated via onPublishError
    pub.enqueue(parent1, delta(1));
    pub.enqueue(parent1, delta(2));
    pub.enqueue(parent1, delta(3));
    pub.enqueue(parent2, delta(4));
    await pub.close();

    expect(errors).toHaveLength(1);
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

    // A later queued batch cannot silently take the failed batch’s sequence.
    const signerErrors: unknown[] = [];
    const badPub = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer: {
        verificationKeyHex: signer.verificationKeyHex,
        sign: (message) => {
          if (signerErrors.length === 0) throw new Error("hsm unavailable");
          return signer.sign(message);
        },
      },
      maxBatchTxs: 1,
      publish: async () => undefined,
      onPublishError: (err) => signerErrors.push(err),
    });
    badPub.enqueue(parent1, delta(9));
    badPub.enqueue(parent1, delta(10));
    await badPub.close();
    expect(signerErrors).toHaveLength(1);
    expect(badPub.stats().publishedTxs).toBe(0);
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

  it("aborts stalled libp2p L2 peer streams after readTimeoutMs", async () => {
    const handlers = createL2PeerStreamHandlers({
      deploymentPolicyIdHex: POLICY_ID,
      readTimeoutMs: 40,
      handleTxsFrame: async () => Buffer.alloc(0),
      handleInventoryFrame: async () => Buffer.alloc(0),
    });
    const handler = handlers.get(l2PeerTxsProtocolId(POLICY_ID))!;
    let abortedError: Error | undefined;
    const stalledStream: DaProducerStream = {
      async *[Symbol.asyncIterator]() {
        await new Promise(() => undefined);
        yield new Uint8Array(0);
      },
      send: () => true,
      abort: (err) => {
        abortedError = err;
      },
    };
    await handler(stalledStream);
    expect(abortedError?.name).toBe("PeerStreamTimeoutError");
  });
});
