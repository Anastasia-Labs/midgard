import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  DA_TRANSPORT_LIMITS,
  daDeploymentFingerprintFromHex,
  daLedgerSnapshotPage,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaLedgerSnapshotRequestCbor,
  encodeDaLedgerSnapshotResponseCbor,
} from "@al-ft/midgard-core/da-transport";
import { SOFT_FEED_MAX_MESSAGE_BYTES } from "@al-ft/midgard-core/soft-feed";
import {
  serveDaBlobById,
  serveDaManifestByHeader,
} from "@al-ft/midgard-da/blob-net";
import {
  LedgerNodeMissing,
  LedgerNotRetained,
  LedgerOutputMissing,
  type LedgerStore,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { gossipsub, StrictSign } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import { ping } from "@libp2p/ping";
import { tcp } from "@libp2p/tcp";
import { createLibp2p, type Libp2p } from "libp2p";

import type { MgNodeProjectionStore } from "../projection/store.js";

export type MgNodePeerServerOptions = Readonly<{
  /** Deployment fingerprint: the hub oracle policy id (56 hex chars). */
  deploymentFingerprint: string;
  /** Listen multiaddrs (e.g. `["/ip4/127.0.0.1/tcp/0"]`). */
  listenMultiaddrs: readonly string[];
  projection: MgNodeProjectionStore;
  ledgerStore: LedgerStore;
  /** Optional GossipSub topics (e.g. soft-feed) multiplexed on this single libp2p host. */
  gossipsubTopics?: readonly string[];
  maxPayloadBytes?: number;
  maxInlineResponseBytes?: number;
  requestTimeoutMs?: number;
}>;

export type MgNodePeerServer = Readonly<{
  peerId: string;
  multiaddrs: readonly string[];
  /** Shared libp2p host so soft-feed GossipSub multiplexes on the same peerId/socket. */
  libp2p: Libp2p;
  close(): Promise<void>;
}>;

const withTimeout = async <T>(
  promise: Promise<T>,
  timeoutMs: number,
): Promise<T> => {
  let timer: NodeJS.Timeout | undefined;
  try {
    return await Promise.race([
      promise,
      new Promise<never>((_resolve, reject) => {
        timer = setTimeout(
          () => reject(new Error("libp2p DA request timed out")),
          timeoutMs,
        );
      }),
    ]);
  } finally {
    if (timer !== undefined) clearTimeout(timer);
  }
};

/**
 * Starts `mg-node`'s libp2p peer server exposing retained DA payload retrieval
 * and paginated ledger-snapshot bootstrap so peer `mg-node` and `mg-challenger`
 * instances can bootstrap directly from this replica.
 */
export const startMgNodePeerServer = async (
  options: MgNodePeerServerOptions,
): Promise<MgNodePeerServer> => {
  const deploymentFingerprint = daDeploymentFingerprintFromHex(
    options.deploymentFingerprint,
  );
  const maxPayloadBytes =
    options.maxPayloadBytes ?? DA_TRANSPORT_LIMITS.maxPayloadBytes;
  const maxInlineResponseBytes =
    options.maxInlineResponseBytes ??
    DA_TRANSPORT_LIMITS.maxInlineResponseBytes;
  const requestTimeoutMs = options.requestTimeoutMs ?? 10_000;

  const gossipTopics = options.gossipsubTopics ?? [];
  const baseHostConfig = {
    addresses: { listen: [...options.listenMultiaddrs] },
    transports: [tcp()],
    connectionEncrypters: [noise()],
    streamMuxers: [
      yamux({
        maxMessageSize: Math.max(maxPayloadBytes, SOFT_FEED_MAX_MESSAGE_BYTES),
      }),
    ],
  };
  const node: Libp2p =
    gossipTopics.length > 0
      ? await createLibp2p({
          ...baseHostConfig,
          services: {
            ping: ping(),
            identify: identify(),
            pubsub: gossipsub({
              globalSignaturePolicy: StrictSign,
              allowPublishToZeroTopicPeers: true,
              allowedTopics: new Set(gossipTopics),
              maxInboundDataLength: SOFT_FEED_MAX_MESSAGE_BYTES,
            }),
          },
        })
      : await createLibp2p({
          ...baseHostConfig,
          services: { ping: ping() },
        });

  const register = (
    protocol: DaRequestResponseProtocol,
    handle: (requestCbor: Uint8Array) => Promise<Buffer>,
  ): void => {
    const protocolId = daRequestResponseProtocolId(
      options.deploymentFingerprint,
      protocol,
    );
    void node.handle(protocolId, async (stream) => {
      try {
        const requestCbor = await withTimeout(
          readSingleDaStreamFrame(stream, { maxFrameBytes: maxPayloadBytes }),
          requestTimeoutMs,
        );
        const responseCbor = await handle(requestCbor);
        await writeDaStreamFrame(stream, responseCbor, {
          maxFrameBytes: maxPayloadBytes,
          close: true,
        });
      } catch (error) {
        stream.abort(error instanceof Error ? error : new Error(String(error)));
      }
    });
  };

  await serveDaManifestByHeader(
    node,
    deploymentFingerprint,
    async (headerHash) => {
      const row = options.projection.queryRetainedManifest(headerHash);
      return row === undefined
        ? undefined
        : encodeDaBlockManifest({ deploymentFingerprint, ...row });
    },
  );
  await serveDaBlobById(node, deploymentFingerprint, async (blobId) =>
    options.projection.queryRetainedBlob(blobId),
  );

  register(DaRequestResponseProtocol.ledgerSnapshot, async (requestCbor) => {
    const request = decodeDaLedgerSnapshotRequestCbor(requestCbor);
    if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
      return encodeDaLedgerSnapshotResponseCbor({ status: "rejected" });
    }
    try {
      const ledger = await options.ledgerStore.at(
        request.utxosRoot.toString("hex"),
      );
      const page = await daLedgerSnapshotPage(
        ledger.entries(
          request.after === null ? undefined : { after: request.after },
        ),
        maxInlineResponseBytes,
      );
      return encodeDaLedgerSnapshotResponseCbor({ status: "ok", ...page });
    } catch (error) {
      if (
        error instanceof LedgerNotRetained ||
        error instanceof LedgerNodeMissing ||
        error instanceof LedgerOutputMissing
      ) {
        return encodeDaLedgerSnapshotResponseCbor({ status: "not_held" });
      }
      throw error;
    }
  });

  await node.start();
  return Object.freeze({
    peerId: node.peerId.toString(),
    multiaddrs: node.getMultiaddrs().map((ma) => ma.toString()),
    libp2p: node,
    close: async () => {
      await node.stop();
    },
  });
};
