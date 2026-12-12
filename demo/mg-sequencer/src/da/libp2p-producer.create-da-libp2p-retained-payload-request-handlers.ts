import { DaBlobProtocol, daBlobProtocolId } from "@al-ft/midgard-core/da-blob";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  DaBlobProtocolFrames,
  decodeDaBlobByIdRequest,
  decodeDaManifestByHeaderRequest,
} from "@al-ft/midgard-core/da-messages";
import {
  readSingleDaStreamFrame,
  writeDaStreamFrame,
} from "@al-ft/midgard-core/da-stream-codec";
import {
  daDeploymentFingerprintFromHex,
  daLedgerSnapshotPage,
  type DaLedgerSnapshotRequest,
  type DaLedgerSnapshotResponse,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaLedgerSnapshotRequestCbor,
  encodeDaLedgerSnapshotResponseCbor,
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
 * blob protocols.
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
  readBlob,
  ledgerEntries,
}: DaRetainedPayloadServerLookups & {
  readonly manifest: DaRetainedPayloadHandlerConfig;
}): ReadonlyMap<string, DaProducerStreamHandler> => {
  const handlers = new Map<string, DaProducerStreamHandler>();
  const add = (
    protocol: DaBlobProtocol,
    request: { readonly maxFrameBytes: number; readonly allowEmpty: boolean },
    decode: (bytes: Uint8Array) => Buffer,
    lookup: (key: Buffer) => Promise<Buffer | undefined>,
    response: { readonly maxFrameBytes: number; readonly allowEmpty: boolean },
  ) => {
    handlers.set(
      daBlobProtocolId(manifest.deploymentFingerprint, protocol),
      async (stream) => {
        const requested = await withTimeout(
          readSingleDaStreamFrame(stream, request),
          manifest.requestTimeoutMs,
        ).catch((cause: unknown) => {
          stream.abort?.(
            cause instanceof Error ? cause : new Error(String(cause)),
          );
          throw cause;
        });
        const bytes = await lookup(decode(requested));
        await writeDaStreamFrame(stream, bytes ?? Buffer.alloc(0), {
          ...response,
          close: true,
        });
      },
    );
  };
  add(
    DaBlobProtocol.blobById,
    DaBlobProtocolFrames.blobByIdRequest,
    decodeDaBlobByIdRequest,
    readBlob,
    DaBlobProtocolFrames.blobByIdResponse,
  );
  add(
    DaBlobProtocol.manifestByHeader,
    DaBlobProtocolFrames.manifestByHeaderRequest,
    decodeDaManifestByHeaderRequest,
    retrieveByHeaderHash,
    DaBlobProtocolFrames.manifestByHeaderResponse,
  );
  if (ledgerEntries !== undefined) {
    const [protocol, handle] = createLedgerSnapshotRequestHandler({
      manifest,
      ledgerEntries,
    });
    handlers.set(protocol, handle);
  }
  return handlers;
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

const decodeRetainedPayloadRequest = <T>(decode: () => T, label: string): T => {
  try {
    return decode();
  } catch (cause) {
    throw new Error(`invalid ${label}`, { cause });
  }
};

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
