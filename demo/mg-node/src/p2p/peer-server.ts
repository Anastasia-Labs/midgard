import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  BoundedChunkTransferCache,
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  daDeploymentFingerprintFromHex,
  daLedgerSnapshotPage,
  type DaPayloadChunkManifest,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaLedgerSnapshotRequestCbor,
  decodeDaPayloadByHeaderRequestCbor,
  decodeDaPayloadChunkRequestCbor,
  encodeDaLedgerSnapshotResponseCbor,
  encodeDaMetadataByHeaderResponseCbor,
  encodeDaPayloadByHeaderResponseCbor,
  encodeDaPayloadChunkResponseCbor,
} from "@al-ft/midgard-core/da-transport";
import { SOFT_FEED_MAX_MESSAGE_BYTES } from "@al-ft/midgard-core/soft-feed";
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
  /** Deployment fingerprint (64 hex chars). */
  deploymentFingerprint: string;
  /** Listen multiaddrs (e.g. `["/ip4/127.0.0.1/tcp/0"]`). */
  listenMultiaddrs: readonly string[];
  projection: MgNodeProjectionStore;
  ledgerStore: LedgerStore;
  /** Optional GossipSub topics (e.g. soft-feed) multiplexed on this single libp2p host. */
  gossipsubTopics?: readonly string[];
  maxPayloadBytes?: number;
  maxInlineResponseBytes?: number;
  maxChunkBytes?: number;
  requestTimeoutMs?: number;
}>;

export type MgNodePeerServer = Readonly<{
  peerId: string;
  multiaddrs: readonly string[];
  /** Shared libp2p host so soft-feed GossipSub multiplexes on the same peerId/socket. */
  libp2p: Libp2p;
  close(): Promise<void>;
}>;

const containsHash = (hashes: readonly Buffer[], target: Buffer): boolean =>
  hashes.some((hash) => hash.equals(target));

const chunkManifestFor = (
  payloadBytes: Buffer,
  chunkSize: number,
  payloadHash: Buffer,
): DaPayloadChunkManifest => {
  const chunkHashes: Buffer[] = [];
  for (let offset = 0; offset < payloadBytes.length; offset += chunkSize) {
    chunkHashes.push(
      computeDaSha256Hash(payloadBytes.subarray(offset, offset + chunkSize)),
    );
  }
  return {
    payloadHash,
    totalBytes: payloadBytes.length,
    chunkSize,
    chunkHashes,
  };
};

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
  const maxChunkBytes =
    options.maxChunkBytes ?? DA_TRANSPORT_LIMITS.maxChunkBytes;
  const requestTimeoutMs = options.requestTimeoutMs ?? 10_000;
  const chunkCache = new BoundedChunkTransferCache();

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

  register(DaRequestResponseProtocol.payloadByHeader, async (requestCbor) => {
    const request = decodeDaPayloadByHeaderRequestCbor(requestCbor);
    const headerHash = request.headerHash;
    if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
      return encodeDaPayloadByHeaderResponseCbor({
        status: "rejected",
        headerHash,
        payloadHash: null,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: "deployment_fingerprint_mismatch",
      });
    }
    const row = options.projection.queryRetainedDaPayload(headerHash);
    if (row === undefined) {
      return encodeDaPayloadByHeaderResponseCbor({
        status: "not_found",
        headerHash,
        payloadHash: null,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: "payload_not_found",
      });
    }
    if (
      request.acceptedPayloadHashes !== null &&
      !containsHash(request.acceptedPayloadHashes, row.payloadSha256)
    ) {
      return encodeDaPayloadByHeaderResponseCbor({
        status: "conflict",
        headerHash,
        payloadHash: row.payloadSha256,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: "payload_hash_not_accepted",
      });
    }
    const inlineLimit = Math.min(
      request.maxInlineBytes,
      maxInlineResponseBytes,
    );
    if (row.payloadCbor.length <= inlineLimit) {
      return encodeDaPayloadByHeaderResponseCbor({
        status: "found_inline",
        headerHash,
        payloadHash: row.payloadSha256,
        payloadBytes: row.payloadCbor,
        chunkManifest: null,
        reasonCode: null,
      });
    }
    const headerHashHex = headerHash.toString("hex");
    const payloadHashHex = row.payloadSha256.toString("hex");
    const cached = chunkCache.get(headerHashHex, payloadHashHex);
    const expectedChunks = Math.ceil(row.payloadCbor.length / maxChunkBytes);
    let chunkManifest: DaPayloadChunkManifest;
    if (
      cached !== undefined &&
      cached.chunkHashes.length === expectedChunks &&
      cached.chunkHashes.every((h) => h !== undefined)
    ) {
      chunkManifest = {
        payloadHash: row.payloadSha256,
        totalBytes: row.payloadCbor.length,
        chunkSize: maxChunkBytes,
        chunkHashes: cached.chunkHashes,
      };
    } else {
      chunkManifest = chunkManifestFor(
        row.payloadCbor,
        maxChunkBytes,
        row.payloadSha256,
      );
      chunkCache.set(
        headerHashHex,
        payloadHashHex,
        row.payloadCbor,
        chunkManifest.chunkHashes,
      );
    }
    return encodeDaPayloadByHeaderResponseCbor({
      status: "found_chunked",
      headerHash,
      payloadHash: row.payloadSha256,
      payloadBytes: null,
      chunkManifest,
      reasonCode: null,
    });
  });

  register(DaRequestResponseProtocol.payloadChunk, async (requestCbor) => {
    const request = decodeDaPayloadChunkRequestCbor(requestCbor);
    const { headerHash, payloadHash, chunkIndex } = request;
    if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
      return encodeDaPayloadChunkResponseCbor({
        status: "rejected",
        headerHash,
        payloadHash,
        chunkIndex,
        chunkBytes: null,
        chunkHash: null,
      });
    }
    const headerHashHex = headerHash.toString("hex");
    const payloadHashHex = payloadHash.toString("hex");
    let cached = chunkCache.get(headerHashHex, payloadHashHex);
    if (cached !== undefined) {
      const liveSha =
        options.projection.queryRetainedDaPayloadSha256(headerHash);
      if (liveSha === undefined || !liveSha.equals(payloadHash)) {
        chunkCache.evictHeader(headerHashHex);
        cached = undefined;
      }
    }
    let payloadBytes = cached?.payloadBytes;
    if (payloadBytes === undefined) {
      const row = options.projection.queryRetainedDaPayload(headerHash);
      if (row !== undefined && row.payloadSha256.equals(payloadHash)) {
        cached = chunkCache.set(
          headerHashHex,
          payloadHashHex,
          row.payloadCbor,
          [],
        );
        payloadBytes = row.payloadCbor;
      }
    }
    const offset = chunkIndex * maxChunkBytes;
    if (payloadBytes === undefined || offset >= payloadBytes.length) {
      return encodeDaPayloadChunkResponseCbor({
        status: "not_found",
        headerHash,
        payloadHash,
        chunkIndex,
        chunkBytes: null,
        chunkHash: null,
      });
    }
    const chunkBytes = payloadBytes.subarray(
      offset,
      Math.min(offset + maxChunkBytes, payloadBytes.length),
    );
    const chunkHash =
      cached?.chunkHashes[chunkIndex] ?? computeDaSha256Hash(chunkBytes);
    if (cached !== undefined && cached.chunkHashes[chunkIndex] === undefined) {
      cached.chunkHashes[chunkIndex] = chunkHash;
    }
    return encodeDaPayloadChunkResponseCbor({
      status: "found",
      headerHash,
      payloadHash,
      chunkIndex,
      chunkBytes,
      chunkHash,
    });
  });

  const emptyMetadata = (
    headerHash: Buffer,
    status: "rejected" | "not_found" | "conflict",
    payloadHash: Buffer | null = null,
  ) => ({
    status,
    headerHash,
    payloadHash,
    payloadSchemaVersion: null,
    payloadBytes: null,
    rootSummaryHash: null,
    proofBundleHash: null,
    transitionTraceRoot: null,
    eventToStepRoot: null,
    retainedUntilSlot: null,
    localStatus: null,
  });

  register(DaRequestResponseProtocol.metadataByHeader, async (requestCbor) => {
    const request = decodeDaPayloadByHeaderRequestCbor(requestCbor);
    const headerHash = request.headerHash;
    if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
      return encodeDaMetadataByHeaderResponseCbor(
        emptyMetadata(headerHash, "rejected"),
      );
    }
    const meta = options.projection.queryRetainedDaPayloadMeta(headerHash);
    if (meta === undefined) {
      return encodeDaMetadataByHeaderResponseCbor(
        emptyMetadata(headerHash, "not_found"),
      );
    }
    if (
      request.acceptedPayloadHashes !== null &&
      !containsHash(request.acceptedPayloadHashes, meta.payloadSha256)
    ) {
      return encodeDaMetadataByHeaderResponseCbor(
        emptyMetadata(headerHash, "conflict", meta.payloadSha256),
      );
    }
    return encodeDaMetadataByHeaderResponseCbor({
      status: "found",
      headerHash,
      payloadHash: meta.payloadSha256,
      payloadSchemaVersion: 1,
      payloadBytes: meta.payloadBytes,
      rootSummaryHash: null,
      proofBundleHash: null,
      transitionTraceRoot: null,
      eventToStepRoot: null,
      retainedUntilSlot: null,
      localStatus: "verified",
    });
  });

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
