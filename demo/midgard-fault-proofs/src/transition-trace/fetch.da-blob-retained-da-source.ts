import {
  DA_READER_REQUEST_LIMIT_MS,
  DaBlobProtocol,
} from "@al-ft/midgard-core/da-blob";
import {
  encodeDaBlobByIdRequest,
  encodeDaManifestByHeaderRequest,
} from "@al-ft/midgard-core/da-messages";
import { daDeploymentFingerprintFromHex } from "@al-ft/midgard-core/da-transport";
import {
  type DaTimer,
  requestDaBlob,
  requestDaManifest,
  verifyDaBlobResponse,
  verifyDaManifestResponse,
} from "@al-ft/midgard-da/blob-net";

import {
  type DaBlobRetainedDaSourceOptions,
  normalizeHeaderHash,
  type RetainedDaPayloadFetchOptions,
  type RetainedDaPayloadSource,
  type RetainedDaPayloadSourceResult,
} from "./fetch.admit-retained-da-provenance.js";
import { fetchDaBlobBlock } from "./fetch.da-blob-block-fetch.js";

const systemTimer: DaTimer = (callback, delayMs) => {
  const handle = setTimeout(callback, delayMs);
  return () => {
    clearTimeout(handle);
  };
};

/**
 * Fetches a block stored as blobs: its manifest over `manifest-by-header`,
 * then its blobs over `blob-by-id` from several peers at once. The payload it
 * returns is the blobs concatenated in manifest order.
 */
export class DaBlobRetainedDaSource implements RetainedDaPayloadSource {
  readonly sourceId: string;

  private readonly deploymentFingerprint: Buffer;
  private readonly options: DaBlobRetainedDaSourceOptions;

  constructor(options: DaBlobRetainedDaSourceOptions) {
    this.sourceId = options.sourceId ?? "da-blob";
    this.deploymentFingerprint = daDeploymentFingerprintFromHex(
      options.deploymentFingerprint,
    );
    this.options = options;
  }

  fetchPayloadByHeaderHash(
    headerHash: string,
    options: RetainedDaPayloadFetchOptions = {},
  ): Promise<RetainedDaPayloadSourceResult> {
    const normalized = normalizeHeaderHash(headerHash);
    const headerHashBytes = Buffer.from(normalized, "hex");
    const source = this.options;
    const fingerprint = this.deploymentFingerprint;
    return fetchDaBlobBlock({
      sourceId: this.sourceId,
      peers: this.options.peers,
      requestManifest: async (peer, signal) => {
        if ("connect" in source)
          return requestDaManifest(
            await source.connect(peer, signal),
            fingerprint,
            headerHashBytes,
            signal,
          );
        const response = await source.transport.request({
          peer,
          signal,
          headerHash: normalized,
          protocol: DaBlobProtocol.manifestByHeader,
          payload: encodeDaManifestByHeaderRequest(headerHashBytes),
          timeoutMs: source.timeoutMs ?? DA_READER_REQUEST_LIMIT_MS,
        });
        return verifyDaManifestResponse(
          Buffer.from(
            response.buffer,
            response.byteOffset,
            response.byteLength,
          ),
          headerHashBytes,
        );
      },
      requestBlob: async (peer, blobId, signal) => {
        if ("connect" in source)
          return requestDaBlob(
            await source.connect(peer, signal),
            fingerprint,
            blobId,
            signal,
          );
        const response = await source.transport.request({
          peer,
          signal,
          headerHash: normalized,
          protocol: DaBlobProtocol.blobById,
          payload: encodeDaBlobByIdRequest(blobId),
          timeoutMs: source.timeoutMs ?? DA_READER_REQUEST_LIMIT_MS,
        });
        return verifyDaBlobResponse(
          Buffer.from(
            response.buffer,
            response.byteOffset,
            response.byteLength,
          ),
          blobId,
        );
      },
      timer: this.options.timer ?? systemTimer,
      verifyPayload: options.verifyPayload,
    });
  }
}
