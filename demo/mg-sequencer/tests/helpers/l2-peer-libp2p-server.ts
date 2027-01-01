/**
 * A minimal libp2p TCP+Noise+Yamux listener serving L2 peer protocol
 * handlers, for multi-operator tests that run without a DA host.
 */
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { tcp } from "@libp2p/tcp";
import { createLibp2p } from "libp2p";

import type {
  DaProducerStream,
  DaProducerStreamHandler,
} from "../../src/da/libp2p-producer.parse-committee-peers.js";
import { L2_PEER_YAMUX_MAX_MESSAGE_BYTES } from "../../src/l2-peer/libp2p-transport.js";

export type StandaloneL2PeerLibp2pServer = Readonly<{
  peerId: string;
  multiaddr: string;
  multiaddrs: readonly string[];
  close(): Promise<void>;
}>;

const stopSafely = async (node: { stop(): Promise<void> | void }) => {
  await Promise.resolve()
    .then(() => node.stop())
    .catch(() => undefined);
};

export const startStandaloneL2PeerLibp2pServer = async (options: {
  readonly listenMultiaddrs?: readonly string[];
  readonly handlers: ReadonlyMap<string, DaProducerStreamHandler>;
  readonly privateKey?: NonNullable<
    Parameters<typeof createLibp2p>[0]
  >["privateKey"];
}): Promise<StandaloneL2PeerLibp2pServer> => {
  const node = await createLibp2p({
    ...(options.privateKey === undefined
      ? {}
      : { privateKey: options.privateKey }),
    addresses: {
      listen: [...(options.listenMultiaddrs ?? ["/ip4/127.0.0.1/tcp/0"])],
    },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [yamux({ maxMessageSize: L2_PEER_YAMUX_MAX_MESSAGE_BYTES })],
  });
  try {
    for (const [protocolId, handler] of options.handlers) {
      await node.handle(
        protocolId,
        async (stream) => {
          await handler(stream as DaProducerStream);
        },
        { runOnLimitedConnection: false },
      );
    }
    await node.start();
  } catch (error) {
    await stopSafely(node);
    throw error;
  }
  const addrs = node.getMultiaddrs().map((ma) => ma.toString());
  const first = addrs[0];
  if (first === undefined) {
    await stopSafely(node);
    throw new Error("Standalone L2 peer libp2p server bound zero addresses");
  }
  return Object.freeze({
    peerId: node.peerId.toString(),
    multiaddr: first,
    multiaddrs: addrs,
    close: async () => {
      for (const protocolId of options.handlers.keys()) {
        await Promise.resolve()
          .then(() => node.unhandle(protocolId))
          .catch(() => undefined);
      }
      await stopSafely(node);
    },
  });
};
