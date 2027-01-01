import { zstdCompressSync } from "node:zlib";

import {
  signPreEncodedSoftFeedBatch,
  SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES,
  SoftFeedContentEncoding,
  softFeedGossipTopic,
} from "@al-ft/midgard-core/soft-feed";
import { expect, it } from "vitest";

import { MgNodeSoftOverlay } from "../src/soft-feed/overlay.js";
import { startMgNodeSoftFeedSubscriber } from "../src/soft-feed/subscriber.js";
import { HUB_ORACLE_POLICY_ID } from "./support/chain-fixture.js";
import {
  makeOperatorSigner,
  startTestSoftFeedPublisherNode,
  waitFor,
} from "./support/soft-feed-fixture.js";

it("drops pre-sync zstd bombs BEFORE decompression when activeOperatorKey or landedTipHeaderHash is undefined", async () => {
  const attacker = makeOperatorSigner();
  const topic = softFeedGossipTopic(HUB_ORACLE_POLICY_ID);
  const publisherNode = await startTestSoftFeedPublisherNode(topic);
  const pubAddr = publisherNode.getMultiaddrs()[0]!.toString();
  let opKey: string | undefined;
  let tipHash: string | undefined;
  const overlay = new MgNodeSoftOverlay();
  const subscriber = await startMgNodeSoftFeedSubscriber({
    hubOraclePolicyId: HUB_ORACLE_POLICY_ID,
    peers: [pubAddr],
    overlay,
    landedTipHeaderHash: () => tipHash,
    activeOperatorKeySync: () => opKey,
    heartbeatIntervalMs: 100,
  });
  try {
    await waitFor(
      () => publisherNode.services.pubsub.getSubscribers(topic).length >= 1,
    );
    const bomb = zstdCompressSync(
      Buffer.alloc(SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES + 2 * 1024 * 1024),
    );
    const mkBomb = (seq: bigint) =>
      signPreEncodedSoftFeedBatch(
        {
          hubOraclePolicyId: Buffer.from(HUB_ORACLE_POLICY_ID, "hex"),
          parentHeaderHash: Buffer.alloc(28, 0x11),
          seq,
          publishedAtMs: BigInt(Date.now()),
        },
        {
          contentEncoding: SoftFeedContentEncoding.zstd,
          txsPayloadBytes: bomb,
          uncompressedBytes: SOFT_FEED_MAX_UNCOMPRESSED_PAYLOAD_BYTES + 1,
        },
        attacker.signer,
      ).wire;

    // Case 1: activeOperatorKey === undefined -> drops before zstd runs.
    await publisherNode.services.pubsub.publish(topic, mkBomb(1n));
    await waitFor(() => subscriber.stats().droppedMessages >= 1);
    expect(subscriber.stats().totalUncompressedBytes).toBe(0);
    expect(subscriber.stats().droppedByReason["not_active_operator"]).toBe(1);
    expect(
      subscriber.stats().droppedByReason["decompression_limit_exceeded"],
    ).toBeUndefined();

    // Case 2: activeOperatorKey known, landedTipHeaderHash === undefined -> drops before zstd runs.
    opKey = attacker.operatorKeyHash;
    await publisherNode.services.pubsub.publish(topic, mkBomb(2n));
    await waitFor(() => subscriber.stats().droppedMessages >= 2);
    expect(subscriber.stats().totalUncompressedBytes).toBe(0);
    expect(subscriber.stats().droppedByReason["parent_header_mismatch"]).toBe(
      1,
    );
    expect(
      subscriber.stats().droppedByReason["decompression_limit_exceeded"],
    ).toBeUndefined();
  } finally {
    await subscriber.close();
    await publisherNode.stop();
  }
}, 20_000);
