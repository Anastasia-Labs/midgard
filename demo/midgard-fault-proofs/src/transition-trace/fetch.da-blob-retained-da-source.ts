import { daDeploymentFingerprintFromHex } from "@al-ft/midgard-core/da-transport";
import {
  type DaTimer,
  requestDaBlob,
  requestDaManifest,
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
    const headerHashBytes = Buffer.from(normalizeHeaderHash(headerHash), "hex");
    const { connect } = this.options;
    const fingerprint = this.deploymentFingerprint;
    return fetchDaBlobBlock({
      sourceId: this.sourceId,
      peers: this.options.peers,
      requestManifest: async (peer, signal) =>
        requestDaManifest(
          await connect(peer, signal),
          fingerprint,
          headerHashBytes,
          signal,
        ),
      requestBlob: async (peer, blobId, signal) =>
        requestDaBlob(await connect(peer, signal), fingerprint, blobId, signal),
      timer: this.options.timer ?? systemTimer,
      verifyPayload: options.verifyPayload,
    });
  }
}
