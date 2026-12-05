import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  BoundedChunkTransferCache,
  computeDaSha256Hash,
  daDeploymentFingerprintFromHex,
  daLedgerSnapshotPage,
  type DaLedgerSnapshotRequest,
  type DaLedgerSnapshotResponse,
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
import {
  LedgerNodeMissing,
  LedgerNotRetained,
  LedgerOutputMissing,
} from "@al-ft/midgard-fault-proofs/ledger-store";

import {
  type DaLedgerSnapshotLookup,
  type DaProducerPublicationManifest,
  type DaProducerStreamHandler,
  type DaRetainedPayloadServerLookups,
} from "./libp2p-producer.parse-committee-peers.js";
import {
  emptyRetainedPayloadMetadataResponse,
  metadataForRetainedPayload,
  resolveRetainedPayloadRow,
  retainedPayloadAbsentResponse,
  retainedPayloadMetadataAbsentResponse,
  type RetainedPayloadResolution,
} from "./libp2p-producer.parse-da-producer-publication-manifest.js";

export type DaRetainedPayloadHandlerConfig = Pick<
  DaProducerPublicationManifest,
  | "deploymentFingerprint"
  | "maxPayloadBytes"
  | "maxInlineResponseBytes"
  | "maxChunkBytes"
  | "requestTimeoutMs"
>;

const wrapFramedStreamHandler = (
  manifest: Pick<
    DaRetainedPayloadHandlerConfig,
    "maxPayloadBytes" | "requestTimeoutMs"
  >,
  handle: (requestCbor: Uint8Array) => Promise<Buffer>,
): DaProducerStreamHandler => {
  return async (stream) => {
    const requestCbor = await withTimeout(
      readSingleDaStreamFrame(stream, {
        maxFrameBytes: manifest.maxPayloadBytes,
      }),
      manifest.requestTimeoutMs,
    ).catch((error: unknown) => {
      stream.abort?.(error instanceof Error ? error : new Error(String(error)));
      throw error;
    });
    const responseCbor = await handle(requestCbor);
    await writeDaStreamFrame(stream, responseCbor, {
      maxFrameBytes: manifest.maxPayloadBytes,
      close: true,
    });
  };
};

/**
 * DA-agnostic `ledger-snapshot` stream handler entry, mounted alone on
 * non-committee deployments (`celestia-v1`) without exposing committee
 * retained-payload protocols or allocating a chunk transfer cache.
 */
export const createLedgerSnapshotRequestHandler = ({
  manifest,
  ledgerEntries,
}: {
  readonly manifest: Pick<
    DaRetainedPayloadHandlerConfig,
    | "deploymentFingerprint"
    | "maxPayloadBytes"
    | "maxInlineResponseBytes"
    | "requestTimeoutMs"
  >;
  readonly ledgerEntries: DaLedgerSnapshotLookup;
}): readonly [string, DaProducerStreamHandler] => {
  const deploymentFingerprint = daDeploymentFingerprintFromHex(
    manifest.deploymentFingerprint,
  );
  const protocolId = daRequestResponseProtocolId(
    manifest.deploymentFingerprint,
    DaRequestResponseProtocol.ledgerSnapshot,
  );
  return [
    protocolId,
    wrapFramedStreamHandler(manifest, async (requestCbor) => {
      const request = decodeRetainedPayloadRequest(
        () => decodeDaLedgerSnapshotRequestCbor(requestCbor),
        "ledger-snapshot request",
      );
      if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
        return encodeDaLedgerSnapshotResponseCbor({ status: "rejected" });
      }
      return encodeDaLedgerSnapshotResponseCbor(
        await ledgerSnapshotResponse(
          ledgerEntries,
          request,
          manifest.maxInlineResponseBytes,
        ),
      );
    }),
  ];
};

/**
 * The stream handlers of the retained-payload protocols, and of
 * `ledger-snapshot` when `ledgerEntries` is given.
 */
export const createDaLibp2pRetainedPayloadRequestHandlers = ({
  manifest,
  retrieveByHeaderHash,
  retrievePayloadSha256ByHeaderHash,
  ledgerEntries,
}: DaRetainedPayloadServerLookups & {
  readonly manifest: DaRetainedPayloadHandlerConfig;
}): ReadonlyMap<string, DaProducerStreamHandler> => {
  const deploymentFingerprint = daDeploymentFingerprintFromHex(
    manifest.deploymentFingerprint,
  );
  const handlerMap = new Map<string, DaProducerStreamHandler>();
  const chunkCache = new BoundedChunkTransferCache();
  const isCachedPayloadLive = async (
    headerHash: Buffer,
    payloadHash: Buffer,
  ): Promise<boolean> => {
    const liveSha256 =
      retrievePayloadSha256ByHeaderHash !== undefined
        ? await retrievePayloadSha256ByHeaderHash(headerHash)
        : (await retrieveByHeaderHash(headerHash))?.payload_sha256;
    return liveSha256 !== undefined && liveSha256.equals(payloadHash);
  };
  const addHandler = (
    protocol: DaRequestResponseProtocol,
    handle: (requestCbor: Uint8Array) => Promise<Buffer>,
  ): void => {
    handlerMap.set(
      daRequestResponseProtocolId(manifest.deploymentFingerprint, protocol),
      wrapFramedStreamHandler(manifest, handle),
    );
  };

  const resolveRow = async (
    headerHash: Buffer,
  ): Promise<RetainedPayloadResolution> => {
    const row = await retrieveByHeaderHash(headerHash);
    if (row === undefined) {
      return { kind: "missing" };
    }
    return resolveRetainedPayloadRow(row, manifest.maxPayloadBytes);
  };

  addHandler(DaRequestResponseProtocol.payloadByHeader, async (requestCbor) => {
    const request = decodeRetainedPayloadRequest(
      () => decodeDaPayloadByHeaderRequestCbor(requestCbor),
      "payload-by-header request",
    );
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

    const resolved = await resolveRow(headerHash);
    if (resolved.kind !== "found") {
      return encodeDaPayloadByHeaderResponseCbor(
        retainedPayloadAbsentResponse(headerHash, resolved),
      );
    }
    if (
      request.acceptedPayloadHashes !== null &&
      !containsHash(request.acceptedPayloadHashes, resolved.payloadHash)
    ) {
      return encodeDaPayloadByHeaderResponseCbor({
        status: "conflict",
        headerHash,
        payloadHash: resolved.payloadHash,
        payloadBytes: null,
        chunkManifest: null,
        reasonCode: "payload_hash_not_accepted",
      });
    }

    const inlineLimit = Math.min(
      request.maxInlineBytes,
      manifest.maxInlineResponseBytes,
    );
    if (resolved.payloadBytes.length <= inlineLimit) {
      return encodeDaPayloadByHeaderResponseCbor({
        status: "found_inline",
        headerHash,
        payloadHash: resolved.payloadHash,
        payloadBytes: resolved.payloadBytes,
        chunkManifest: null,
        reasonCode: null,
      });
    }

    const chunkManifest = retainedPayloadChunkManifestFor(
      resolved.payloadBytes,
      manifest.maxChunkBytes,
      resolved.payloadHash,
    );
    chunkCache.set(
      headerHash.toString("hex"),
      resolved.payloadHash.toString("hex"),
      resolved.payloadBytes,
      chunkManifest.chunkHashes,
    );
    return encodeDaPayloadByHeaderResponseCbor({
      status: "found_chunked",
      headerHash,
      payloadHash: resolved.payloadHash,
      payloadBytes: null,
      chunkManifest,
      reasonCode: null,
    });
  });

  addHandler(DaRequestResponseProtocol.payloadChunk, async (requestCbor) => {
    const request = decodeRetainedPayloadRequest(
      () => decodeDaPayloadChunkRequestCbor(requestCbor),
      "payload-chunk request",
    );
    const headerHash = request.headerHash;
    const payloadHash = request.payloadHash;
    if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
      return encodeDaPayloadChunkResponseCbor({
        status: "rejected",
        headerHash,
        payloadHash,
        chunkIndex: request.chunkIndex,
        chunkBytes: null,
      });
    }

    const headerHashHex = headerHash.toString("hex");
    const payloadHashHex = payloadHash.toString("hex");
    let cached = chunkCache.get(headerHashHex, payloadHashHex);
    if (
      cached !== undefined &&
      !(await isCachedPayloadLive(headerHash, payloadHash))
    ) {
      chunkCache.evictHeader(headerHashHex);
      cached = undefined;
    }
    const payloadBytes =
      cached !== undefined
        ? cached.payloadBytes
        : await resolveRow(headerHash).then((resolved) => {
            if (
              resolved.kind !== "found" ||
              !resolved.payloadHash.equals(payloadHash)
            )
              return undefined;
            chunkCache.set(
              headerHashHex,
              payloadHashHex,
              resolved.payloadBytes,
              [],
            );
            return resolved.payloadBytes;
          });
    if (payloadBytes === undefined) {
      return encodeRetainedPayloadChunkNotFound(
        headerHash,
        payloadHash,
        request.chunkIndex,
      );
    }

    const offset = request.chunkIndex * manifest.maxChunkBytes;
    if (offset >= payloadBytes.length) {
      return encodeRetainedPayloadChunkNotFound(
        headerHash,
        payloadHash,
        request.chunkIndex,
      );
    }
    const chunkBytes = payloadBytes.subarray(
      offset,
      Math.min(offset + manifest.maxChunkBytes, payloadBytes.length),
    );
    return encodeDaPayloadChunkResponseCbor({
      status: "found",
      headerHash,
      payloadHash,
      chunkIndex: request.chunkIndex,
      chunkBytes,
    });
  });

  addHandler(
    DaRequestResponseProtocol.metadataByHeader,
    async (requestCbor) => {
      const request = decodeRetainedPayloadRequest(
        () => decodeDaPayloadByHeaderRequestCbor(requestCbor),
        "metadata-by-header request",
      );
      const headerHash = request.headerHash;
      if (!request.deploymentFingerprint.equals(deploymentFingerprint)) {
        return encodeDaMetadataByHeaderResponseCbor({
          ...emptyRetainedPayloadMetadataResponse(headerHash),
          status: "rejected",
        });
      }

      const resolved = await resolveRow(headerHash);
      if (resolved.kind !== "found") {
        return encodeDaMetadataByHeaderResponseCbor(
          retainedPayloadMetadataAbsentResponse(headerHash, resolved),
        );
      }
      if (
        request.acceptedPayloadHashes !== null &&
        !containsHash(request.acceptedPayloadHashes, resolved.payloadHash)
      ) {
        return encodeDaMetadataByHeaderResponseCbor({
          ...emptyRetainedPayloadMetadataResponse(headerHash),
          status: "conflict",
          payloadHash: resolved.payloadHash,
        });
      }

      return encodeDaMetadataByHeaderResponseCbor(
        metadataForRetainedPayload(headerHash, resolved),
      );
    },
  );

  if (ledgerEntries !== undefined) {
    const [protocolId, handler] = createLedgerSnapshotRequestHandler({
      manifest,
      ledgerEntries,
    });
    handlerMap.set(protocolId, handler);
  }

  return handlerMap;
};

/**
 * One page of the ledger `request` names, opened afresh at its root and
 * read from its cursor: the server keeps nothing between pages. A root the
 * store does not hold, or one whose node or output a read no longer finds
 * (a `retain` dropped it, or a fold's spent rows were pruned), is
 * `not_held`; the asker tries another peer.
 */
const ledgerSnapshotResponse = async (
  ledgerEntries: DaLedgerSnapshotLookup,
  request: DaLedgerSnapshotRequest,
  maxResponseBytes: number,
): Promise<DaLedgerSnapshotResponse> => {
  try {
    const entries = await ledgerEntries(
      request.utxosRoot.toString("hex"),
      request.after ?? undefined,
    );
    if (entries === undefined) return { status: "not_held" };
    return {
      status: "ok",
      ...(await daLedgerSnapshotPage(entries, maxResponseBytes)),
    };
  } catch (error) {
    if (
      error instanceof LedgerNotRetained ||
      error instanceof LedgerNodeMissing ||
      error instanceof LedgerOutputMissing
    )
      return { status: "not_held" };
    throw error;
  }
};

export const loadAndValidateProducerIdentity = async (
  manifest: DaProducerPublicationManifest,
) => {
  const identity = await loadDaLibp2pIdentity(manifest.localPrivateKeySource);
  assertProducerIdentityInManifest(manifest, identity.peerId);
  return identity;
};

export const assertProducerIdentityInManifest = (
  manifest: DaProducerPublicationManifest,
  localPeerId: string,
): void => {
  if (
    !manifest.announceMultiaddrs.some((addr) =>
      addr.endsWith(`/p2p/${localPeerId}`),
    )
  ) {
    throw new Error(
      `DA libp2p private key peer id ${localPeerId} is not present in announce_multiaddrs`,
    );
  }
};

const retainedPayloadChunkManifestFor = (
  payloadBytes: Buffer,
  chunkSize: number,
  payloadHash?: Buffer,
): DaPayloadChunkManifest => {
  const chunkHashes: Buffer[] = [];
  for (let offset = 0; offset < payloadBytes.length; offset += chunkSize) {
    chunkHashes.push(
      computeDaSha256Hash(payloadBytes.subarray(offset, offset + chunkSize)),
    );
  }
  return {
    payloadHash: payloadHash ?? computeDaSha256Hash(payloadBytes),
    totalBytes: payloadBytes.length,
    chunkSize,
    chunkHashes,
  };
};

const encodeRetainedPayloadChunkNotFound = (
  headerHash: Buffer,
  payloadHash: Buffer,
  chunkIndex: number,
): Buffer =>
  encodeDaPayloadChunkResponseCbor({
    status: "not_found",
    headerHash,
    payloadHash,
    chunkIndex,
    chunkBytes: null,
  });

const decodeRetainedPayloadRequest = <T>(decode: () => T, label: string): T => {
  try {
    return decode();
  } catch (cause) {
    throw new Error(`invalid ${label}`, { cause });
  }
};

const containsHash = (hashes: readonly Buffer[], target: Buffer): boolean =>
  hashes.some((hash) => hash.equals(target));

const withTimeout = async <T>(
  promise: Promise<T>,
  timeoutMs: number,
): Promise<T> => {
  let timeout: NodeJS.Timeout | undefined;
  try {
    return await Promise.race([
      promise,
      new Promise<never>((_resolve, reject) => {
        timeout = setTimeout(
          () => reject(new Error("libp2p DA request timed out")),
          timeoutMs,
        );
      }),
    ]);
  } finally {
    if (timeout !== undefined) {
      clearTimeout(timeout);
    }
  }
};
