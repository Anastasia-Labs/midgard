import { zstdCompressSync } from "node:zlib";

import { encodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import {
  signAndEncodeSoftFeedBatch,
  signPreEncodedSoftFeedBatch,
  SOFT_FEED_GOSSIP_MAX_INBOUND_BYTES,
  SOFT_FEED_MAX_MESSAGE_BYTES,
  SoftFeedContentEncoding,
  softFeedGossipTopic,
  type SoftFeedTxDelta,
} from "@al-ft/midgard-core/soft-feed";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { type GossipSub, gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";
import { describe, expect, it } from "vitest";

import { MgNodeSoftOverlay } from "../src/soft-feed/overlay.js";
import {
  type SoftFeedRelay,
  startSoftFeedRelay,
} from "../src/soft-feed/relay.js";
import {
  type SoftFeedSubscriber,
  startMgNodeSoftFeedSubscriber,
} from "../src/soft-feed/subscriber.js";
import {
  ALICE_ADDR,
  BOB_ADDR_BYTES,
  HUB_ORACLE_POLICY_ID,
} from "./support/chain-fixture.js";
import {
  makeOperatorSigner,
  makeOutRef,
  waitFor,
} from "./support/soft-feed-fixture.js";

const POLICY_BUF = Buffer.from(HUB_ORACLE_POLICY_ID, "hex");
const PARENT_1_HEX = "11".repeat(28);

const makeTxId = (index: number): Buffer => {
  const buf = Buffer.alloc(32);
  buf.writeUInt32BE(index + 1, 0);
  buf.fill(0x5c, 4, 28);
  buf.writeUInt32BE((index * 2654435761) >>> 0, 28);
  return buf;
};

const createOutboundPublisherHost = async (topic: string) =>
  createLibp2p({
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
        floodPublish: true,
        emitSelf: false,
        heartbeatInterval: 100,
      }),
    },
  });

describe("mg-node reactive operator-key cache & 2-tier libp2p relay fanout", () => {
  it.each(["rollback", "rotation"])(
    "drops a batch when %s happens during zstd decode",
    async (change) => {
      const op = makeOperatorSigner();
      const overlay = new MgNodeSoftOverlay();
      let parent = PARENT_1_HEX;
      const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);
      const host = await createOutboundPublisherHost(topic);
      const sub = await startMgNodeSoftFeedSubscriber({
        hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
        overlay,
        existingHost: host,
        peers: [],
        landedTipHeaderHash: () => parent,
      });
      try {
        sub.setActiveOperatorKey(op.operatorKeyHash);
        const { wire } = await signAndEncodeSoftFeedBatch(
          {
            hubOraclePolicyId: POLICY_BUF,
            parentHeaderHash: Buffer.from(parent, "hex"),
            seq: 1n,
            publishedAtMs: BigInt(Date.now()),
            txs: [
              {
                txId: makeTxId(0),
                txCbor: Buffer.alloc(2000, 8),
                spentOutRefs: [makeOutRef("55".repeat(32), 0)],
                producedOutputs: [],
              },
            ],
          },
          op.signer,
          { compression: "zstd" },
        );
        host.services.pubsub.dispatchEvent(
          new CustomEvent("message", { detail: { topic, data: wire } }),
        );
        // The subscriber has entered the async decoder on the next microtask.
        await Promise.resolve();
        expect(sub.stats().queuedCount).toBe(1);
        if (change === "rollback") {
          parent = "22".repeat(28);
          overlay.clear();
        } else sub.setActiveOperatorKey(makeOperatorSigner().operatorKeyHash);
        await waitFor(() => sub.stats().queuedCount === 0);
        expect(overlay.stats().overlayTxs).toBe(0);
        expect(
          sub.stats().droppedByReason[
            change === "rollback"
              ? "parent_header_mismatch"
              : "not_active_operator"
          ],
        ).toBe(1);
      } finally {
        await sub.close();
        await host.stop();
      }
    },
  );

  it("caches activeOperatorKey reactively (zero per-message async lookups) and rejects old operator immediately on shift rotation", async () => {
    const op1 = makeOperatorSigner();
    const op2 = makeOperatorSigner();
    const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);
    const out = encodeMidgardTxOutput({
      address: BOB_ADDR_BYTES,
      value: { lovelace: 2_000_000n, assets: new Map() },
    });
    const mkTx = (n: number): SoftFeedTxDelta => {
      const txId = makeTxId(n);
      return {
        txId,
        txCbor: Buffer.alloc(320, n & 0xff),
        spentOutRefs: [makeOutRef(makeTxId(10_000 + n).toString("hex"), 0)],
        producedOutputs: [
          { outRef: makeOutRef(txId.toString("hex"), 0), outputCbor: out },
        ],
      };
    };

    const relay = await startSoftFeedRelay({
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
      heartbeatIntervalMs: 100,
    });
    const pubHost = await createOutboundPublisherHost(topic);
    let lookupCalls = 0;
    const subOverlay = new MgNodeSoftOverlay();
    const sub = await startMgNodeSoftFeedSubscriber({
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      peers: [relay.multiaddrs[0]!],
      overlay: subOverlay,
      landedTipHeaderHash: () => PARENT_1_HEX,
      activeOperatorKey: async () => {
        lookupCalls += 1;
        return op1.operatorKeyHash;
      },
      activeOperatorKeyTtlMs: 60_000,
      heartbeatIntervalMs: 100,
    });

    try {
      await pubHost.start();
      await pubHost.dial(multiaddr(relay.multiaddrs[0]!));
      const pubsub = pubHost.services.pubsub as GossipSub;
      await waitFor(
        () =>
          pubsub.getSubscribers(topic).length >= 1 &&
          relay.stats().topicSubscribers >= 1,
        10_000,
      );
      await new Promise((resolve) => setTimeout(resolve, 250));

      for (let seq = 1; seq <= 10; seq += 1) {
        const enc = await signAndEncodeSoftFeedBatch(
          {
            hubOraclePolicyId: POLICY_BUF,
            parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
            seq: BigInt(seq),
            publishedAtMs: BigInt(Date.now()),
            txs: [mkTx(100 + seq)],
          },
          op1.signer,
        );
        await pubsub.publish(topic, enc.wire);
      }
      await waitFor(() => subOverlay.stats().overlayTxs === 10, 10_000);
      expect(lookupCalls).toBe(1);
      expect(sub.stats().operatorKeyLookups).toBe(1);

      // Push shift rotation reactively to op2 -> clears op1 overlay and rejects op1 immediately
      sub.setActiveOperatorKey(op2.operatorKeyHash);
      expect(subOverlay.active).toBe(false);

      const staleOp1 = await signAndEncodeSoftFeedBatch(
        {
          hubOraclePolicyId: POLICY_BUF,
          parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
          seq: 11n,
          publishedAtMs: BigInt(Date.now()),
          txs: [mkTx(200)],
        },
        op1.signer,
      );
      await pubsub.publish(topic, staleOp1.wire);
      await waitFor(
        () => (sub.stats().droppedByReason["not_active_operator"] ?? 0) >= 1,
        5_000,
      );
      expect(subOverlay.active).toBe(false);

      const validOp2 = await signAndEncodeSoftFeedBatch(
        {
          hubOraclePolicyId: POLICY_BUF,
          parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
          seq: 1n,
          publishedAtMs: BigInt(Date.now()),
          txs: [mkTx(201)],
        },
        op2.signer,
      );
      await pubsub.publish(topic, validOp2.wire);
      await waitFor(() => subOverlay.stats().overlayTxs === 1, 5_000);
      expect(lookupCalls).toBe(1);
    } finally {
      await sub.close();
      await pubHost.stop();
      await relay.close();
    }
  }, 30_000);

  it("fans out over real libp2p 2-tier relays (1 publisher -> 2 relays -> 6..10 mg-node subscribers) with constant publisher egress and relay-side bomb filtering", async () => {
    const op = makeOperatorSigner();
    const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);
    const out = encodeMidgardTxOutput({
      address: ALICE_ADDR_BYTES,
      value: { lovelace: 3_000_000n, assets: new Map() },
    });

    const relays: SoftFeedRelay[] = [];
    const subscribers: SoftFeedSubscriber[] = [];
    const overlays: MgNodeSoftOverlay[] = [];
    const pubHost = await createOutboundPublisherHost(topic);
    const attackerHost = await createOutboundPublisherHost(topic);

    try {
      for (let r = 0; r < 2; r += 1) {
        relays.push(
          await startSoftFeedRelay({
            hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
            listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
            heartbeatIntervalMs: 100,
            meshD: 16,
            meshDlo: 8,
            meshDhi: 32,
          }),
        );
      }

      await pubHost.start();
      for (const relay of relays) {
        await pubHost.dial(multiaddr(relay.multiaddrs[0]!));
      }
      const pubsub = pubHost.services.pubsub as GossipSub;
      await waitFor(() => pubsub.getSubscribers(topic).length === 2, 10_000);

      const spawnSubscriber = async (relayIdx: number) => {
        const ov = new MgNodeSoftOverlay();
        overlays.push(ov);
        const sub = await startMgNodeSoftFeedSubscriber({
          hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
          peers: [relays[relayIdx]!.multiaddrs[0]!],
          overlay: ov,
          landedTipHeaderHash: () => PARENT_1_HEX,
          activeOperatorKeySync: () => op.operatorKeyHash,
          heartbeatIntervalMs: 100,
        });
        subscribers.push(sub);
      };

      // Phase 1: 6 mg-node subscribers (3 per relay)
      for (let i = 0; i < 6; i += 1) {
        await spawnSubscriber(i % 2);
      }
      await waitFor(
        () =>
          relays[0]!.stats().topicSubscribers >= 3 &&
          relays[1]!.stats().topicSubscribers >= 3,
        10_000,
      );
      await new Promise((resolve) => setTimeout(resolve, 350));

      const makeBatchWire = async (seq: number) => {
        const txs: SoftFeedTxDelta[] = Array.from({ length: 10 }, (_, j) => {
          const txId = makeTxId(seq * 100 + j);
          return {
            txId,
            txCbor: Buffer.alloc(320, (seq + j) & 0xff),
            spentOutRefs: [
              makeOutRef(makeTxId(50_000 + seq * 100 + j).toString("hex"), 0),
            ],
            producedOutputs: [
              { outRef: makeOutRef(txId.toString("hex"), 0), outputCbor: out },
            ],
          };
        });
        return signAndEncodeSoftFeedBatch(
          {
            hubOraclePolicyId: POLICY_BUF,
            parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
            seq: BigInt(seq),
            publishedAtMs: BigInt(Date.now()),
            txs,
          },
          op.signer,
          { compression: "auto" },
        );
      };

      const phase1Recipients: number[] = [];
      for (let seq = 1; seq <= 5; seq += 1) {
        const enc = await makeBatchWire(seq);
        expect(enc.contentEncoding).toBe(SoftFeedContentEncoding.zstd);
        const res = await pubsub.publish(topic, enc.wire);
        phase1Recipients.push(res.recipients.length);
      }

      await waitFor(
        () => overlays.every((ov) => ov.stats().overlayTxs === 50),
        10_000,
      );
      expect(pubHost.getConnections().length).toBe(2);
      expect(phase1Recipients).toEqual([2, 2, 2, 2, 2]);
      expect(
        overlays[0]!.overlayAddressUtxos(ALICE_ADDR, [], { limit: 100 }).length,
      ).toBe(50);

      // Separate attacker peer sends a forged zstd bomb: relays reject it pre-decompression
      // and penalize the attacker without affecting the honest publisher's score!
      await attackerHost.start();
      for (const relay of relays) {
        await attackerHost.dial(multiaddr(relay.multiaddrs[0]!));
      }
      const attackerPubsub = attackerHost.services.pubsub as GossipSub;
      await waitFor(
        () => attackerPubsub.getSubscribers(topic).length === 2,
        10_000,
      );
      const forgedBomb = signPreEncodedSoftFeedBatch(
        {
          hubOraclePolicyId: POLICY_BUF,
          parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
          seq: 999n,
          publishedAtMs: BigInt(Date.now()),
        },
        {
          contentEncoding: SoftFeedContentEncoding.zstd,
          txsPayloadBytes: zstdCompressSync(Buffer.alloc(2 * 1024 * 1024, 0)),
          uncompressedBytes: 2 * 1024 * 1024,
        },
        op.signer,
      );
      const corrupted = Buffer.from(forgedBomb.wire);
      corrupted[100] ^= 0xff;
      await attackerPubsub.publish(topic, corrupted);
      await waitFor(
        () =>
          relays[0]!.stats().rejectedMessages +
            relays[1]!.stats().rejectedMessages >=
          2,
        5_000,
      );
      await new Promise((resolve) => setTimeout(resolve, 200));
      for (const sub of subscribers) {
        expect(sub.stats().droppedMessages).toBe(0);
      }

      // Phase 2: Scale fleet from 6 -> 10 subscribers; publisher egress stays strictly 2!
      for (let i = 6; i < 10; i += 1) {
        await spawnSubscriber(i % 2);
      }
      await waitFor(
        () =>
          relays[0]!.stats().topicSubscribers >= 5 &&
          relays[1]!.stats().topicSubscribers >= 5,
        10_000,
      );
      await new Promise((resolve) => setTimeout(resolve, 350));

      const phase2Recipients: number[] = [];
      for (let seq = 6; seq <= 10; seq += 1) {
        const enc = await makeBatchWire(seq);
        const res = await pubsub.publish(topic, enc.wire);
        phase2Recipients.push(res.recipients.length);
      }

      await waitFor(
        () =>
          overlays.slice(0, 6).every((ov) => ov.stats().overlayTxs === 100) &&
          overlays.slice(6).every((ov) => ov.stats().overlayTxs === 50),
        10_000,
      );
      expect(pubHost.getConnections().length).toBe(2);
      expect(phase2Recipients).toEqual([2, 2, 2, 2, 2]);
    } finally {
      await Promise.all(subscribers.map((s) => s.close()));
      await attackerHost.stop();
      await pubHost.stop();
      await Promise.all(relays.map((r) => r.close()));
    }
  }, 45_000);

  it("rejects a valid self-signed attacker 2 MiB frame at the relay when allowedOperatorKeys is set", async () => {
    const allowedOp = makeOperatorSigner();
    const attacker = makeOperatorSigner();
    const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);

    const relay = await startSoftFeedRelay({
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
      allowedOperatorKeys: [allowedOp.operatorKeyHash],
      heartbeatIntervalMs: 100,
    });
    const attackerHost = await createOutboundPublisherHost(topic);
    const subOverlay = new MgNodeSoftOverlay();
    const sub = await startMgNodeSoftFeedSubscriber({
      hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
      peers: [relay.multiaddrs[0]!],
      overlay: subOverlay,
      landedTipHeaderHash: () => PARENT_1_HEX,
      activeOperatorKeySync: () => allowedOp.operatorKeyHash,
      heartbeatIntervalMs: 100,
    });

    try {
      await attackerHost.start();
      await attackerHost.dial(multiaddr(relay.multiaddrs[0]!));
      const attackerPubsub = attackerHost.services.pubsub as GossipSub;
      await waitFor(
        () =>
          attackerPubsub.getSubscribers(topic).length >= 1 &&
          relay.stats().topicSubscribers >= 1,
        10_000,
      );
      await new Promise((resolve) => setTimeout(resolve, 200));

      // Attacker signs a valid ~2 MiB frame with their own Ed25519 keypair.
      const payload = Buffer.alloc(SOFT_FEED_MAX_MESSAGE_BYTES - 1_024, 0xaa);
      const attackerFrame = signPreEncodedSoftFeedBatch(
        {
          hubOraclePolicyId: POLICY_BUF,
          parentHeaderHash: Buffer.from(PARENT_1_HEX, "hex"),
          seq: 1n,
          publishedAtMs: BigInt(Date.now()),
        },
        {
          contentEncoding: SoftFeedContentEncoding.identity,
          txsPayloadBytes: payload,
          uncompressedBytes: payload.length,
        },
        attacker.signer,
      );
      expect(attackerFrame.wireBytes).toBeLessThanOrEqual(
        SOFT_FEED_MAX_MESSAGE_BYTES,
      );
      await attackerPubsub.publish(topic, attackerFrame.wire);

      await waitFor(() => relay.stats().rejectedMessages >= 1, 5_000);
      await new Promise((resolve) => setTimeout(resolve, 200));
      expect(relay.stats().forwardedMessages).toBe(0);
      expect(relay.stats().forwardedBytes).toBe(0);
      expect(sub.stats().receivedMessages).toBe(0);
    } finally {
      await sub.close();
      await attackerHost.stop();
      await relay.close();
    }
  }, 30_000);
});
