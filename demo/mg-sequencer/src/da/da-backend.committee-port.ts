import {
  computeDaSha256Hash,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  decodeDaCapabilitiesResponseCbor,
  decodeDaPayloadByHeaderResponseCbor,
  decodeDaPayloadChunkResponseCbor,
  decodeDaPayloadSubmitResponseCbor,
  encodeDaCapabilitiesRequestCbor,
  encodeDaPayloadByHeaderRequestCbor,
  encodeDaPayloadChunkRequestCbor,
  encodeDaPayloadSubmitRequestCbor,
} from "@al-ft/midgard-core/da-transport";
import type { CommitteeLibp2pPort } from "@al-ft/midgard-da";

import type {
  DaProducerPublicationManifest,
  DaProducerTransport,
} from "./libp2p-producer.parse-committee-peers.js";

export const makeCommitteeLibp2pPort = (
  deploymentFingerprint: string,
  manifest: DaProducerPublicationManifest,
  transport: DaProducerTransport,
): CommitteeLibp2pPort => {
  const peerById = new Map(
    manifest.committeePeers.map((peer) => [peer.peerId, peer]),
  );
  const fpBytes = Buffer.from(deploymentFingerprint, "hex");
  const encodedSubmitByEnvelope = new WeakMap<
    Buffer,
    { readonly headerHash: string; readonly requestCbor: Buffer }
  >();

  const resolvePeer = (peerId: string) => {
    const peer = peerById.get(peerId);
    if (peer === undefined) {
      throw new Error(`Unknown committee peerId ${peerId}`);
    }
    return peer;
  };

  return {
    peers: manifest.committeePeers.map((p) => ({
      peerId: p.peerId,
      signerIndex: p.signerIndex,
      daVkeyHex: p.daVkey,
      multiaddrs: p.multiaddrs,
    })),
    submitPayload: async (peerDesc, req) => {
      const peer = resolvePeer(peerDesc.peerId);
      let cached = encodedSubmitByEnvelope.get(req.payloadEnvelopeCbor);
      if (cached === undefined || cached.headerHash !== req.headerHash) {
        const headerHashBuf = Buffer.from(req.headerHash, "hex");
        const payloadHashBuf = computeDaSha256Hash(req.payloadEnvelopeCbor);
        cached = {
          headerHash: req.headerHash,
          requestCbor: encodeDaPayloadSubmitRequestCbor({
            deploymentFingerprint: fpBytes,
            headerHash: headerHashBuf,
            payloadSchemaVersion: 1,
            mode: "inline",
            payloadHash: payloadHashBuf,
            payloadBytes: req.payloadEnvelopeCbor,
            chunkManifest: null,
          }),
        };
        encodedSubmitByEnvelope.set(req.payloadEnvelopeCbor, cached);
      }
      const responseCbor = await transport.request(
        peer,
        daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadSubmit,
        ),
        cached.requestCbor,
        manifest.requestTimeoutMs,
      );
      const decoded = decodeDaPayloadSubmitResponseCbor(responseCbor);
      const signatureWitness = decoded.signatureWitness;
      if (
        (decoded.status === "accepted" || decoded.status === "duplicate") &&
        signatureWitness !== null &&
        signatureWitness !== undefined
      ) {
        return {
          accepted: true,
          signatureWitness,
          ...(decoded.availabilityCommitmentCbor === null ||
          decoded.availabilityCommitmentCbor === undefined
            ? {}
            : {
                availabilityCommitmentCbor: decoded.availabilityCommitmentCbor,
              }),
        };
      }
      return {
        accepted: false,
        detail: decoded.reasonCode ?? decoded.status,
        retryable: decoded.status === "deferred",
      };
    },
    fetchPayload: async (peerDesc, headerHash) => {
      const peer = resolvePeer(peerDesc.peerId);
      const headerHashBuf = Buffer.from(headerHash, "hex");
      const requestCbor = encodeDaPayloadByHeaderRequestCbor({
        deploymentFingerprint: fpBytes,
        headerHash: headerHashBuf,
        acceptedPayloadHashes: null,
        maxInlineBytes: manifest.maxInlineResponseBytes,
      });
      const responseCbor = await transport.request(
        peer,
        daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadByHeader,
        ),
        requestCbor,
        manifest.requestTimeoutMs,
      );
      const decoded = decodeDaPayloadByHeaderResponseCbor(responseCbor);
      if (decoded.status === "found_inline" && decoded.payloadBytes !== null) {
        return decoded.payloadBytes;
      }
      if (
        decoded.status === "found_chunked" &&
        decoded.chunkManifest !== null
      ) {
        const chunkCount = decoded.chunkManifest.chunkHashes.length;
        const chunks: (Buffer | undefined)[] = Array.from({
          length: chunkCount,
        });
        const chunkProtocol = daRequestResponseProtocolId(
          deploymentFingerprint,
          DaRequestResponseProtocol.payloadChunk,
        );
        const payloadHash = decoded.chunkManifest.payloadHash;
        let nextIndex = 0;
        let missingChunk = false;
        const workerCount = Math.min(4, chunkCount);
        await Promise.all(
          Array.from({ length: workerCount }, async () => {
            while (!missingChunk) {
              const idx = nextIndex++;
              if (idx >= chunkCount) return;
              const chunkReq = encodeDaPayloadChunkRequestCbor({
                deploymentFingerprint: fpBytes,
                headerHash: headerHashBuf,
                chunkIndex: idx,
                payloadHash,
              });
              const chunkResp = decodeDaPayloadChunkResponseCbor(
                await transport.request(
                  peer,
                  chunkProtocol,
                  chunkReq,
                  manifest.requestTimeoutMs,
                ),
              );
              if (
                chunkResp.status !== "found" ||
                chunkResp.chunkBytes === null
              ) {
                missingChunk = true;
                return;
              }
              chunks[idx] = chunkResp.chunkBytes;
            }
          }),
        );
        if (missingChunk || chunks.some((chunk) => chunk === undefined)) {
          return null;
        }
        return Buffer.concat(chunks as Buffer[]);
      }
      return null;
    },
    ping: async (peerDesc) => {
      const target = resolvePeer(peerDesc.peerId);
      const reqCbor = encodeDaCapabilitiesRequestCbor({
        deploymentFingerprint: fpBytes,
      });
      const resp = decodeDaCapabilitiesResponseCbor(
        await transport.request(
          target,
          daRequestResponseProtocolId(
            deploymentFingerprint,
            DaRequestResponseProtocol.capabilities,
          ),
          reqCbor,
          manifest.requestTimeoutMs,
        ),
      );
      return resp.transportProtocolVersion >= 1;
    },
  };
};
