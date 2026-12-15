import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import {
  daDeploymentFingerprintFromHex,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
} from "@al-ft/midgard-core/da-transport";
import { encodeHeaderCbor, type Header } from "@al-ft/midgard-sdk/core";
import { vi } from "vitest";

import { WatcherPublicDaLibp2pTransport } from "../../src/storage/public-da-libp2p-transport.js";

type Block = Readonly<{
  headerHash: string;
  header: Header;
  payloadEnvelopeCbor: Uint8Array;
}>;

/** Serve the staged block manifests and their blobs at the public transport boundary. */
export const serveEmulatorRetainedDa = (
  input: Readonly<{
    deploymentFingerprint: string;
    blocks: readonly Block[];
  }>,
) => {
  const deploymentFingerprint = daDeploymentFingerprintFromHex(
    input.deploymentFingerprint,
  );
  const manifests = new Map<string, Buffer>();
  const blobs = new Map<string, Uint8Array>();
  const addBlock = (block: Block) => {
    const parts = splitDaBlockBytes(block.payloadEnvelopeCbor);
    const manifest = encodeDaBlockManifest({
      deploymentFingerprint,
      header: encodeHeaderCbor(block.header),
      blobs: parts.map((blob) => ({
        blobId: daBlobId(blob),
        byteLength: blob.byteLength,
      })),
    });
    const previous = manifests.get(block.headerHash);
    if (previous !== undefined && !previous.equals(manifest))
      throw new Error(
        "Retained DA fixture cannot replace an existing header payload",
      );
    manifests.set(block.headerHash, manifest);
    for (const part of parts) blobs.set(daBlobId(part).toString("hex"), part);
  };
  input.blocks.forEach(addBlock);
  vi.spyOn(
    WatcherPublicDaLibp2pTransport.prototype,
    "start",
  ).mockResolvedValue();
  vi.spyOn(
    WatcherPublicDaLibp2pTransport.prototype,
    "stop",
  ).mockResolvedValue();
  const requests = vi
    .spyOn(WatcherPublicDaLibp2pTransport.prototype, "request")
    .mockImplementation(async (request) => {
      request.signal.throwIfAborted();
      if (
        request.protocolId !==
        daRequestResponseProtocolId(
          input.deploymentFingerprint,
          request.protocol,
        )
      ) {
        throw new Error("Fixture DA request belongs to another deployment");
      }
      const key = Buffer.from(request.requestCbor).toString("hex");
      if (request.protocol === DaRequestResponseProtocol.manifestByHeader)
        return manifests.get(key) ?? Buffer.alloc(0);
      if (request.protocol === DaRequestResponseProtocol.blobById)
        return blobs.get(key) ?? Buffer.alloc(0);
      throw new Error(`Fixture has no DA request for ${request.protocol}`);
    });
  return { requests, addBlock };
};
