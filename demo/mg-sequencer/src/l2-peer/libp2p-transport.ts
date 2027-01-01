/**
 * Libp2p transport helpers for operator L2 mempool gossip (`Noise` + `Yamux`).
 *
 * In production, `midgard-node` multiplexes the L2 peer protocols onto its
 * single libp2p host (`createDaLibp2pProducerTransport`). When the forwarder
 * runs without a configured DA host, this module provides a dial-only libp2p
 * client speaking the exact same framed stream protocol.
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

import { PEER_MAX_FRAME_BYTES } from "./protocol.js";

export const L2_PEER_YAMUX_MAX_MESSAGE_BYTES = Math.max(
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
