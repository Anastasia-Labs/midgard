import { randomBytes } from "node:crypto";

import {
  DA_GOSSIP_MESSAGE_MAX_BYTES,
  DaBlobGossipTopic,
  daBlobGossipTopicId,
} from "@al-ft/midgard-core/da-blob";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  deferred,
  libp2pNodes,
} from "@al-ft/midgard-test-support/libp2p-nodes";
import { type GossipSub, gossipsub } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import type { PeerId } from "@libp2p/interface";
import { describe, expect, it } from "vitest";

import {
  daGossipsubOptions,
  hangUpOnLostGossipStream,
  keepDaConnection,
} from "../src/blob-net.js";
import { eventLog, handTimer } from "./helpers/kept-connection.js";

const FINGERPRINT = "ef".repeat(28);
const TOPIC = daBlobGossipTopicId(FINGERPRINT, DaBlobGossipTopic.blobOffers);

const startNode = libp2pNodes(DA_TRANSPORT_LIMITS);

/** A node set up as the committee's: the DA options and the hang-up. */
const gossipNode = async (options = daGossipsubOptions(FINGERPRINT)) => {
  const node = await startNode<{
    identify: ReturnType<ReturnType<typeof identify>>;
    pubsub: GossipSub;
  }>({
    services: { identify: identify(), pubsub: gossipsub(options) },
  });
  hangUpOnLostGossipStream(node);
  return node;
};

const untilSubscribed = (pubsub: GossipSub, peer: PeerId) =>
  new Promise<void>((resolve) => {
    const check = () => {
      if (pubsub.getSubscribers(TOPIC).some((id) => id.equals(peer))) {
        resolve();
      }
    };
    pubsub.addEventListener("subscription-change", check);
    check();
  });

/** Resolves when `peer` next sends its subscriptions. */
const nextSubscriptions = (pubsub: GossipSub, peer: PeerId) =>
  new Promise<void>((resolve) => {
    pubsub.addEventListener("subscription-change", (event) => {
      if (event.detail.peerId.equals(peer)) {
        resolve();
      }
    });
  });

/** Two subscribed nodes, the publisher's options given. */
const subscribedPair = async (
  publisherOptions = daGossipsubOptions(FINGERPRINT),
) => {
  const [publisher, receiver] = await Promise.all([
    gossipNode(publisherOptions),
    gossipNode(),
  ]);
  publisher.services.pubsub.subscribe(TOPIC);
  receiver.services.pubsub.subscribe(TOPIC);
  await publisher.dial(receiver.getMultiaddrs());
  await Promise.all([
    untilSubscribed(publisher.services.pubsub, receiver.peerId),
    untilSubscribed(receiver.services.pubsub, publisher.peerId),
  ]);
  const received: Uint8Array[] = [];
  let onMessage: (() => void) | undefined;
  receiver.services.pubsub.addEventListener("message", (event) => {
    received.push(event.detail.data);
    onMessage?.();
  });
  const until = async (count: number) => {
    while (received.length < count) {
      await new Promise<void>((resolve) => {
        onMessage = resolve;
      });
    }
  };
  return { publisher, receiver, received, until };
};

describe("daGossipsubOptions", () => {
  it("sets the mesh, flood publish, peer exchange, signing and the topics of the deployment", () => {
    const options = daGossipsubOptions(FINGERPRINT);
    expect(options).toMatchObject({
      D: 6,
      Dlo: 4,
      Dhi: 12,
      floodPublish: true,
      doPX: false,
      fallbackToFloodsub: false,
      globalSignaturePolicy: "StrictSign",
      scoreParams: { IPColocationFactorWeight: 0, behaviourPenaltyWeight: 0 },
      emitSelf: false,
      allowPublishToZeroTopicPeers: false,
      maxOutboundBufferSize: 1_048_576,
    });
    expect(options.allowedTopics).toEqual(
      ["blob-offers", "block-manifests", "attestations"].map(
        (name) => `/midgard/${FINGERPRINT}/da/${name}/1`,
      ),
    );
  });

  it("delivers a message of the largest size between two nodes and refuses to publish a larger one", async () => {
    const { publisher, received, until } = await subscribedPair();
    const largest = randomBytes(DA_GOSSIP_MESSAGE_MAX_BYTES);

    await publisher.services.pubsub.publish(TOPIC, largest);
    await until(1);
    expect(Buffer.from(received[0]).equals(largest)).toBe(true);

    await expect(
      publisher.services.pubsub.publish(
        TOPIC,
        randomBytes(DA_GOSSIP_MESSAGE_MAX_BYTES + 1),
      ),
    ).rejects.toThrow(RangeError);
  });

  it("drops a received message over the limit", async () => {
    const { publisher, received, until } = await subscribedPair({
      ...daGossipsubOptions(FINGERPRINT),
      dataTransform: undefined,
    });
    const after = randomBytes(32);

    await publisher.services.pubsub.publish(
      TOPIC,
      randomBytes(DA_GOSSIP_MESSAGE_MAX_BYTES + 1),
    );
    await publisher.services.pubsub.publish(TOPIC, after);
    await until(1);

    expect(received).toHaveLength(1);
    expect(Buffer.from(received[0]).equals(after)).toBe(true);
  });
});

describe("hangUpOnLostGossipStream", () => {
  it("hangs up when the outbound gossip stream dies, so the kept connection redials and gossip flows again", async () => {
    const [node, peer] = await Promise.all([gossipNode(), gossipNode()]);
    node.services.pubsub.subscribe(TOPIC);
    peer.services.pubsub.subscribe(TOPIC);
    const timers = handTimer();
    const log = eventLog();
    const kept = keepDaConnection(
      node,
      { id: peer.peerId, addresses: peer.getMultiaddrs() },
      log.onChange,
      timers.timer,
    );
    await Promise.all([
      log.until(1),
      untilSubscribed(node.services.pubsub, peer.peerId),
      untilSubscribed(peer.services.pubsub, node.peerId),
    ]);

    const [connection] = log.connections;
    const outbound = connection.streams.filter(
      (stream) =>
        stream.direction === "outbound" &&
        node.services.pubsub.protocols.includes(stream.protocol),
    );
    expect(outbound).toHaveLength(1);
    outbound[0].abort(new Error("lost gossip stream"));
    await log.until(2);
    expect(connection.status).not.toBe("open");

    const redial = await timers.nth(1);
    expect(redial.delayMs).toBe(1_000);
    const resubscribed = Promise.all([
      nextSubscriptions(node.services.pubsub, peer.peerId),
      nextSubscriptions(peer.services.pubsub, node.peerId),
    ]);
    redial.fire();
    await log.until(3);
    await resubscribed;
    expect(log.events).toEqual(["connected", "disconnected", "connected"]);

    const delivered = deferred<Uint8Array>();
    peer.services.pubsub.addEventListener("message", (event) => {
      delivered.resolve(event.detail.data);
    });
    const message = randomBytes(32);
    await node.services.pubsub.publish(TOPIC, message);
    expect(Buffer.from(await delivered.promise).equals(message)).toBe(true);
    kept.stop();
  });

  it.each(["publisher", "receiver"] as const)(
    "lets the %s's side abort the connection",
    async (side) => {
      const pair = await subscribedPair();
      const other = side === "publisher" ? pair.receiver : pair.publisher;
      const [connection] = pair[side].getConnections(other.peerId);
      const [otherConnection] = other.getConnections(pair[side].peerId);
      const otherClosed = new Promise((resolve) => {
        otherConnection.addEventListener("close", resolve, { once: true });
      });

      expect(() => {
        connection.abort(new Error("hung up by the test"));
      }).not.toThrow();
      await otherClosed;
      expect(connection.status).not.toBe("open");
    },
  );

  it("lets connected nodes stop", async () => {
    const { publisher, receiver } = await subscribedPair();

    await expect(publisher.stop()).resolves.toBeUndefined();
    await expect(receiver.stop()).resolves.toBeUndefined();
  });
});
