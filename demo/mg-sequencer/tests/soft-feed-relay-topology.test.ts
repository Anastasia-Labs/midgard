import { generateKeyPairSync, randomBytes, sign } from "node:crypto";

import { computeHash28 } from "@al-ft/midgard-core/codec";
import {
  decodeSoftFeedEnvelope,
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SoftFeedContentEncoding,
  softFeedGossipTopic,
  type SoftFeedSigner,
  type SoftFeedTxDelta,
  verifyAndDecodeSoftFeedBatch,
  verifySoftFeedEnvelope,
} from "@al-ft/midgard-core/soft-feed";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { generateKeyPair } from "@libp2p/crypto/keys";
import {
  type GossipSub,
  gossipsub,
  StrictSign,
  TopicValidatorResult,
} from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { peerIdFromPrivateKey } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { ConfigProvider, Effect, Fiber } from "effect";
import { createLibp2p } from "libp2p";
import { describe, expect, it } from "vitest";

import { retainedPayloadServerThread } from "../src/commands/listen.retained-payload-server-thread.js";
import { softFeedRelayPeersConfig } from "../src/services/config.soft-feed.js";
import {
  createSoftFeedPublisher,
  type SoftFeedPublisherDropReason,
} from "../src/soft-feed/publisher.js";
import { startSoftFeedRelayPublisherTransport } from "../src/soft-feed/relay-transport.js";

const POLICY_ID = "5e".repeat(28);
const PARENT_1 = "11".repeat(28);
const PARENT_2 = "22".repeat(28);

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

const makeDelta = (index: number, txCborOverride?: Buffer): SoftFeedTxDelta => {
  const txId = Buffer.alloc(32);
  txId.writeUInt32BE(index + 1, 0);
  txId.fill(0x33, 4);
  const spent = Buffer.alloc(38, 0x44);
  spent.writeUInt32BE(index, 2);
  const outRef = Buffer.alloc(38, 0x55);
  outRef.writeUInt32BE(index + 1, 2);
  const txCbor = txCborOverride ?? Buffer.alloc(320, 0x80);
  if (txCborOverride === undefined) txCbor.writeUInt32BE(index, 8);
  return {
    txId,
    txCbor,
    spentOutRefs: [spent],
    producedOutputs: [{ outRef, outputCbor: Buffer.alloc(64, 0x66) }],
  };
};

const waitFor = async (
  predicate: () => boolean,
  timeoutMs = 10_000,
): Promise<void> => {
  const deadline = Date.now() + timeoutMs;
  while (!predicate()) {
    if (Date.now() > deadline) throw new Error("Timed out waiting");
    await new Promise((resolve) => setTimeout(resolve, 25));
  }
};

describe("sequencer zstd soft-feed publisher & 2-tier relay transport", () => {
  it("streams enqueueBatch with async zstd compression, auto-splits oversized incompressible batches, and surfaces queue-full drops", async () => {
    const { signer, operatorKeyHash } = makeSigner();
    const wires: Uint8Array[] = [];
    const pub = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer,
      flushIntervalMs: 25,
      maxBatchTxs: 1_024,
      publish: async (_topic, payload) => {
        wires.push(payload);
      },
    });

    // Stream 2,500 txs via enqueueBatch -> 3 compressed batches (1024, 1024, 452)
    const batchA = Array.from({ length: 2_500 }, (_, i) => makeDelta(i));
    pub.enqueueBatch(PARENT_1, batchA);
    pub.enqueueBatch(PARENT_2, [makeDelta(9_000)]);
    await pub.close();

    expect(wires).toHaveLength(4);
    const stats = pub.stats();
    expect(stats.publishedBatches).toBe(4);
    expect(stats.publishedTxs).toBe(2_501);
    expect(stats.zstdBatches).toBe(3); // large batches compressed with zstd
    expect(stats.droppedBatches).toBe(0);
    expect(stats.compressionRatio).toBeGreaterThan(2.5);

    const decodedMeta: [string, bigint, number][] = [];
    for (const wire of wires) {
      const verified = await verifyAndDecodeSoftFeedBatch(wire, {
        expectedHubOraclePolicyId: POLICY_ID,
        expectedActiveOperatorKey: operatorKeyHash,
      });
      expect(verified.ok).toBe(true);
      if (verified.ok) {
        decodedMeta.push([
          verified.batch.parentHeaderHash.toString("hex"),
          verified.batch.seq,
          verified.batch.txs.length,
        ]);
      }
    }
    expect(decodedMeta).toEqual([
      [PARENT_1, 1n, 1_024],
      [PARENT_1, 2n, 1_024],
      [PARENT_1, 3n, 452],
      [PARENT_2, 1n, 1],
    ]);

    // Auto-split incompressible batch that exceeds 2 MiB wire limit
    const splitWires: Uint8Array[] = [];
    const splitPub = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer,
      maxBatchTxs: 10,
      maxBatchBytes: 4 * 1024 * 1024,
      publish: async (_topic, payload) => {
        splitWires.push(payload);
      },
    });
    const hugeIncompressible = Array.from({ length: 4 }, (_, i) =>
      makeDelta(i, randomBytes(700 * 1024)),
    );
    splitPub.enqueueBatch(PARENT_1, hugeIncompressible);
    await splitPub.close();
    expect(splitWires.length).toBeGreaterThanOrEqual(2);
    expect(
      splitWires.every((w) => w.byteLength <= SOFT_FEED_MAX_MESSAGE_BYTES),
    ).toBe(true);
    expect(splitPub.stats().publishedTxs).toBe(4);
    expect(splitPub.stats().droppedBatches).toBe(0);

    // Bounded maxPendingPublishes surfaces explicit drops (never silent)
    let releasePublish!: () => void;
    const gate = new Promise<void>((resolve) => {
      releasePublish = resolve;
    });
    const dropEvents: [SoftFeedPublisherDropReason, number][] = [];
    const bpPub = createSoftFeedPublisher({
      hubOraclePolicyId: POLICY_ID,
      signer,
      maxBatchTxs: 1,
      maxPendingPublishes: 2,
      publish: async () => {
        await gate;
      },
      onDrop: (reason, count) => dropEvents.push([reason, count]),
    });
    bpPub.enqueue(PARENT_1, makeDelta(1));
    bpPub.enqueue(PARENT_1, makeDelta(2));
    bpPub.enqueue(PARENT_1, makeDelta(3)); // exceeds maxPendingPublishes=2
    releasePublish();
    await bpPub.close();
    expect(dropEvents).toEqual([["queue_full", 1]]);
    expect(bpPub.stats().droppedBatches).toBe(1);
    expect(bpPub.stats().droppedByReason["queue_full"]).toBe(1);
  });

  it("validates SOFT_FEED_RELAY_PEERS env config", async () => {
    const id1 = peerIdFromPrivateKey(
      await generateKeyPair("Ed25519"),
    ).toString();
    const id2 = peerIdFromPrivateKey(
      await generateKeyPair("Ed25519"),
    ).toString();
    const m1 = `/ip4/127.0.0.1/tcp/39010/p2p/${id1}`;
    const m2 = `/ip4/127.0.0.1/tcp/39011/p2p/${id2}`;
    const parse = (raw: string) =>
      Effect.runPromise(
        Effect.withConfigProvider(
          softFeedRelayPeersConfig,
          ConfigProvider.fromMap(new Map([["SOFT_FEED_RELAY_PEERS", raw]])),
        ),
      );
    expect(await parse("")).toEqual([]);
    expect(await parse(`${m1}, ${m2}`)).toEqual([m1, m2]);
    await expect(parse("http://127.0.0.1:39010")).rejects.toThrow(
      /SOFT_FEED_RELAY_PEERS/,
    );
    await expect(parse(`${m1},${m1}`)).rejects.toThrow(/SOFT_FEED_RELAY_PEERS/);
  });

  it("publishes over real libp2p 2-tier relay transport (1 sequencer -> 2 relays -> 6 subscribers) with constant 2-peer egress", async () => {
    const { signer, operatorKeyHash } = makeSigner();
    const topic = softFeedGossipTopic(POLICY_ID);

    const startRelayNode = async () => {
      const node = await createLibp2p({
        addresses: { listen: ["/ip4/127.0.0.1/tcp/0"] },
        connectionManager: {
          maxConnections: 128,
          inboundConnectionThreshold: 64,
          maxIncomingPendingConnections: 64,
        },
        transports: [tcp()],
        connectionEncrypters: [noise()],
        streamMuxers: [
          yamux({ maxMessageSize: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES }),
        ],
        services: {
          identify: identify(),
          pubsub: gossipsub({
            globalSignaturePolicy: StrictSign,
            allowPublishToZeroTopicPeers: true,
            allowedTopics: new Set([topic]),
            maxInboundDataLength: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
            doPX: true,
            D: 12,
            Dlo: 6,
            Dhi: 24,
            heartbeatInterval: 100,
          }),
        },
      });
      const ps = node.services.pubsub as GossipSub;
      ps.topicValidators.set(topic, (_peer, message) => {
        try {
          const env = decodeSoftFeedEnvelope(message.data);
          return verifySoftFeedEnvelope(env, POLICY_ID) === operatorKeyHash
            ? TopicValidatorResult.Accept
            : TopicValidatorResult.Reject;
        } catch {
          return TopicValidatorResult.Reject;
        }
      });
      ps.subscribe(topic);
      await node.start();
      return node;
    };

    const relays = [await startRelayNode(), await startRelayNode()];
    const relayAddrs = relays.map((r) => r.getMultiaddrs()[0]!.toString());

    const transport = await startSoftFeedRelayPublisherTransport({
      hubOraclePolicyId: POLICY_ID,
      relayPeers: relayAddrs,
      reconnectIntervalMs: 0,
      heartbeatIntervalMs: 100,
    });

    const subscribers: Awaited<ReturnType<typeof createLibp2p>>[] = [];
    const receivedBySub: Uint8Array[][] = [];
    try {
      for (let i = 0; i < 6; i += 1) {
        const sub = await createLibp2p({
          addresses: { listen: [] },
          transports: [tcp()],
          connectionEncrypters: [noise()],
          streamMuxers: [
            yamux({ maxMessageSize: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES }),
          ],
          services: {
            identify: identify(),
            pubsub: gossipsub({
              globalSignaturePolicy: StrictSign,
              allowPublishToZeroTopicPeers: true,
              allowedTopics: new Set([topic]),
              maxInboundDataLength: SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
              heartbeatInterval: 100,
            }),
          },
        });
        const bucket: Uint8Array[] = [];
        receivedBySub.push(bucket);
        const ps = sub.services.pubsub as GossipSub;
        ps.addEventListener("message", (evt) => {
          if (evt.detail.topic === topic) bucket.push(evt.detail.data);
        });
        ps.subscribe(topic);
        await sub.start();
        await sub.dial(multiaddr(relayAddrs[i % 2]!));
        subscribers.push(sub);
      }

      await waitFor(
        () =>
          transport.topicSubscriberPeerIds().length === 2 &&
          (relays[0]!.services.pubsub as GossipSub).getSubscribers(topic)
            .length >= 3 &&
          (relays[1]!.services.pubsub as GossipSub).getSubscribers(topic)
            .length >= 3,
        10_000,
      );
      await new Promise((resolve) => setTimeout(resolve, 350));

      const publisher = createSoftFeedPublisher({
        hubOraclePolicyId: POLICY_ID,
        signer,
        flushIntervalMs: 25,
        maxBatchTxs: 20,
        publish: (t, payload) => transport.publish(t, payload),
      });

      const deltas = Array.from({ length: 100 }, (_, i) => makeDelta(i));
      publisher.enqueueBatch(PARENT_1, deltas);
      await publisher.close();

      await waitFor(
        () => receivedBySub.every((bucket) => bucket.length === 5),
        10_000,
      );

      // Publisher egress is strictly constant (only the 2 relays, never the 6 leaf subscribers!)
      const tStats = transport.stats();
      expect(tStats.connectedRelayPeers).toBe(2);
      expect(tStats.publishedMessages).toBe(5);
      expect(tStats.maxRecipientsPerPublish).toBe(2);
      expect(tStats.totalRecipientSends).toBe(10); // 5 batches x 2 relays

      // Every subscriber decodes and verifies every zstd-compressed batch!
      for (const bucket of receivedBySub) {
        let totalTxs = 0;
        for (const wire of bucket) {
          const verified = await verifyAndDecodeSoftFeedBatch(wire, {
            expectedHubOraclePolicyId: POLICY_ID,
            expectedActiveOperatorKey: operatorKeyHash,
            expectedParentHeaderHash: PARENT_1,
          });
          expect(verified.ok).toBe(true);
          if (verified.ok) {
            expect(verified.contentEncoding).toBe(SoftFeedContentEncoding.zstd);
            totalTxs += verified.batch.txs.length;
          }
        }
        expect(totalTxs).toBe(100);
      }
    } finally {
      await Promise.all(subscribers.map((s) => s.stop()));
      await transport.close();
      await Promise.all(relays.map((r) => r.stop()));
    }
  }, 45_000);

  it("runs onStopped and closes the retained-payload server even if onStarted throws or is interrupted", async () => {
    let stoppedCount = 0;
    let closedCount = 0;
    const baseServer = () => ({
      configured: true as const,
      deploymentFingerprint: POLICY_ID,
      localPeerId: "peer-1",
      listenMultiaddrs: ["/ip4/127.0.0.1/tcp/4001"],
      announceMultiaddrs: [],
      close: async () => {
        closedCount += 1;
      },
    });

    await expect(
      Effect.runPromise(
        retainedPayloadServerThread(
          { retrieveByHeaderHash: async () => undefined },
          {
            start: async () => baseServer(),
            onStarted: () => Effect.die(new Error("onStarted boom")),
            onStopped: () =>
              Effect.sync(() => {
                stoppedCount += 1;
              }),
          },
        ),
      ),
    ).rejects.toThrow(/onStarted boom/u);
    expect(stoppedCount).toBe(1);
    expect(closedCount).toBe(1);

    let enteredOnStarted = false;
    const fiber = Effect.runFork(
      retainedPayloadServerThread(
        { retrieveByHeaderHash: async () => undefined },
        {
          start: async () => baseServer(),
          onStarted: () =>
            Effect.sync(() => {
              enteredOnStarted = true;
            }).pipe(Effect.zipRight(Effect.never)),
          onStopped: () =>
            Effect.sync(() => {
              stoppedCount += 1;
            }),
        },
      ),
    );
    await waitFor(() => enteredOnStarted, 5_000);
    await Effect.runPromise(Fiber.interrupt(fiber));
    expect(stoppedCount).toBe(2);
    expect(closedCount).toBe(2);
  });

  it("bounds unreachable relay dials via dialTimeoutMs and closes cleanly without overlapping reconnect storms", async () => {
    const fakePeerId = peerIdFromPrivateKey(
      await generateKeyPair("Ed25519"),
    ).toString();
    const unreachableAddr = `/ip4/127.0.0.1/tcp/1/p2p/${fakePeerId}`;
    let dialErrors = 0;
    const started = performance.now();
    const transport = await startSoftFeedRelayPublisherTransport({
      hubOraclePolicyId: POLICY_ID,
      relayPeers: [unreachableAddr],
      reconnectIntervalMs: 50,
      dialTimeoutMs: 250,
      onDialError: () => {
        dialErrors += 1;
      },
    });
    try {
      expect(performance.now() - started).toBeLessThan(3_000);
      expect(dialErrors).toBeGreaterThanOrEqual(1);
      await new Promise((resolve) => setTimeout(resolve, 120));
    } finally {
      await transport.close();
    }
    const errorsAfterClose = dialErrors;
    await new Promise((resolve) => setTimeout(resolve, 120));
    expect(dialErrors).toBe(errorsAfterClose);
  });
});
