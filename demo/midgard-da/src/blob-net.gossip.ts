import {
  DA_GOSSIP_OUTBOUND_BUFFER_BYTES,
  DA_GOSSIP_PARAMETERS,
  DaBlobGossipTopic,
  daBlobGossipTopicId,
} from "@al-ft/midgard-core/da-blob";
import {
  type GossipSub,
  type GossipsubOpts,
  StrictSign,
} from "@libp2p/gossipsub";
import type { Connection, Libp2p, StreamMiddleware } from "@libp2p/interface";

/** A message over the limit throws: published, `publish` rejects; received,
 * gossipsub drops it as invalid and does not forward it. */
const checkMessageSize = (_topic: string, data: Uint8Array): Uint8Array => {
  if (data.byteLength > DA_GOSSIP_PARAMETERS.maxMessageBytes) {
    throw new RangeError(
      `gossip message of ${data.byteLength.toString()} bytes exceeds ${DA_GOSSIP_PARAMETERS.maxMessageBytes.toString()}`,
    );
  }
  return data;
};

/** Gossipsub options for the three DA topics of one deployment. */
export const daGossipsubOptions = (
  deploymentFingerprint: string | Uint8Array,
): Partial<GossipsubOpts> => ({
  D: DA_GOSSIP_PARAMETERS.meshTarget,
  Dlo: DA_GOSSIP_PARAMETERS.meshLow,
  Dhi: DA_GOSSIP_PARAMETERS.meshHigh,
  floodPublish: DA_GOSSIP_PARAMETERS.floodPublish,
  doPX: DA_GOSSIP_PARAMETERS.peerExchange,
  fallbackToFloodsub: false,
  globalSignaturePolicy: StrictSign,
  // Gossipsub has no switch for scoring. With no topic parameters, an
  // application score of zero and these two weights at zero, every peer's
  // score stays zero, so no threshold ever applies.
  scoreParams: { IPColocationFactorWeight: 0, behaviourPenaltyWeight: 0 },
  dataTransform: {
    inboundTransform: checkMessageSize,
    outboundTransform: checkMessageSize,
  },
  emitSelf: false,
  allowPublishToZeroTopicPeers: false,
  allowedTopics: Object.values(DaBlobGossipTopic).map((topic) =>
    daBlobGossipTopicId(deploymentFingerprint, topic),
  ),
  maxOutboundBufferSize: DA_GOSSIP_OUTBOUND_BUFFER_BYTES,
});

/**
 * Hangs up a connection when its outbound gossip stream closes while the
 * connection is open. Gossipsub opens that stream once per connection, so
 * one lost to a full buffer or a reset by the peer would silence gossip to
 * the peer for the life of the connection; once hung up, the kept connection
 * redials and gossipsub opens a fresh stream.
 *
 * `onOutboundStreamOpen` hears each connection whose outbound gossip stream
 * gossipsub has taken into use, from then on a publish reaches the peer
 * through it if the peer's subscription is known. Gossipsub takes the stream
 * only after this middleware, when `newStream` resolves, and at once writes
 * the node's subscriptions to it; the first time its write queue empties is
 * after that. So it is heard only on a node subscribed to some topic.
 */
export const hangUpOnLostGossipStream = (
  node: Pick<Libp2p<{ pubsub: GossipSub }>, "services" | "use">,
  onOutboundStreamOpen?: (connection: Connection) => void,
): void => {
  for (const protocol of node.services.pubsub.protocols) {
    const middleware: StreamMiddleware = (stream, connection, next) => {
      // libp2p 3.3 appends each inbound stream's handler to the registered
      // list itself, so every later stream would run those handlers;
      // registering afresh drops it. libp2p 3.4 hands out a copy instead.
      node.use(protocol, middleware);
      if (stream.direction === "outbound") {
        stream.addEventListener(
          "close",
          () => {
            // When the stream closes because the connection is being
            // aborted, aborting it again from within makes the first abort
            // throw. That abort is over by the next microtask, and the
            // connection no longer open.
            queueMicrotask(() => {
              if (connection.status === "open") {
                connection.abort(new Error("outbound gossip stream closed"));
              }
            });
          },
          { once: true },
        );
        if (onOutboundStreamOpen !== undefined) {
          stream.addEventListener(
            "idle",
            () => {
              onOutboundStreamOpen(connection);
            },
            { once: true },
          );
        }
      }
      next(stream, connection);
    };
    node.use(protocol, middleware);
  }
};
