/**
 * Libp2p transport helpers for operator L2 mempool gossip (`Noise` + `Yamux`).
 *
 * In production, `midgard-node` multiplexes the L2 peer protocols onto its
 * single libp2p host (`createDaLibp2pProducerTransport`). When the forwarder
 * runs without a configured DA host (or in standalone multi-operator tests),
 * this module provides a dial-only libp2p client and a minimal standalone
 * libp2p server speaking the exact same framed stream protocol.
 */
import { withDaRequestDeadline } from "@al-ft/midgard-core/da-request-deadline";
import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { createLibp2p } from "libp2p";

import type {
  DaProducerStream,
  DaProducerStreamHandler,
} from "../da/libp2p-producer.parse-committee-peers.js";
import { PEER_MAX_FRAME_BYTES } from "./protocol.js";

const L2_PEER_YAMUX_MAX_MESSAGE_BYTES = Math.max(
  PEER_MAX_FRAME_BYTES + 64 * 1024,
  1_048_576,
);

/**
 * Parses and normalises a libp2p peer multiaddr containing `/p2p/<peerId>`.
 * Returns `undefined` if syntactically invalid or missing a `/p2p/<peerId>`.
 */
export const parseL2PeerMultiaddr = (
  raw: string,
): Readonly<{ multiaddr: string; peerId: string }> | undefined => {
  const trimmed = raw.trim();
  if (trimmed.length === 0) return undefined;
  try {
    const parsed = multiaddr(trimmed);
    const components = parsed.getComponents();
    const p2pComponent = components.find((c) => c.name === "p2p");
    const peerId = p2pComponent?.value?.trim();
    if (peerId === undefined || peerId.length === 0) return undefined;
    // Must carry a dialable transport component before /p2p/<peerId>.
    if (components.length < 2) return undefined;
    const normalized = parsed.toString();
    if (!normalized.endsWith(`/p2p/${peerId}`)) return undefined;
    return { multiaddr: normalized, peerId };
  } catch {
    return undefined;
  }
};

export type L2PeerLibp2pClient = Readonly<{
  peerId: string;
  request(
    peerMultiaddr: string,
    protocolId: string,
    payload: Uint8Array,
    timeoutMs: number,
  ): Promise<Uint8Array>;
  close(): Promise<void>;
}>;

/** Creates a dial-only libp2p client for operator L2 mempool gossip. */
export const createL2PeerLibp2pClient =
  async (): Promise<L2PeerLibp2pClient> => {
    const node = await createLibp2p({
      addresses: { listen: [] },
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [
        yamux({ maxMessageSize: L2_PEER_YAMUX_MAX_MESSAGE_BYTES }),
      ],
    });
    await node.start();
    return Object.freeze({
      peerId: node.peerId.toString(),
      request: (peerMultiaddr, protocolId, payload, timeoutMs) =>
        withDaRequestDeadline({
          timeoutMs,
          open: (signal) =>
            node.dialProtocol(multiaddr(peerMultiaddr), protocolId, { signal }),
          run: async (stream) => {
            await writeDaStreamFrame(stream, payload, {
              maxFrameBytes: PEER_MAX_FRAME_BYTES,
              close: true,
            });
            return readSingleDaStreamFrame(stream, {
              maxFrameBytes: PEER_MAX_FRAME_BYTES,
            });
          },
          abort: (stream, error) => stream.abort?.(error),
        }),
      close: async () => {
        await node.stop();
      },
    });
  };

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

/**
 * Starts a minimal libp2p TCP+Noise+Yamux listener serving the given L2 peer
 * protocol handlers (used by multi-operator tests without a DA manifest).
 */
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
