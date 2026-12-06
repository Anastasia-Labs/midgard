import { encodeDaStreamFrame } from "@al-ft/midgard-core/da-stream-codec";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_PROTOCOL_VERSION,
  daDeploymentFingerprintFromHex,
  DaGossipTopic,
  daGossipTopic,
  DaRequestResponseProtocol,
  daRequestResponseProtocolId,
  DaTransportSigningDomain,
  decodeDaPayloadSubmitResponseCbor,
  encodeDaPayloadAnnouncementCbor,
  encodeDaPayloadSubmitRequestCbor,
} from "@al-ft/midgard-core/da-transport";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";

import { DaPayloadsDB } from "../database/index.js";
import {
  ACCEPTED_RESPONSE_STATUSES,
  DaPayloadPublicationError,
  type DaProducerAnnouncementResult,
  type DaProducerCommitteePeer,
  type DaProducerPeerResult,
  type DaProducerPublicationManifest,
  type DaProducerPublicationReport,
  type DaProducerTransport,
} from "./libp2p-producer.parse-committee-peers.js";
import { rootSummaryHash } from "./libp2p-producer.parse-da-producer-publication-manifest.js";

export type PreparedPayloadSubmitFrame = {
  readonly headerHash: Buffer;
  readonly payloadHash: Buffer;
  readonly protocolId: string;
  readonly request: Buffer;
  readonly requestFrame: Buffer;
};

export const preparePayloadSubmitFrame = (
  insert: DaPayloadsDB.InsertInput,
  manifest: DaProducerPublicationManifest,
): PreparedPayloadSubmitFrame => {
  const headerHash = insert[DaPayloadsDB.Columns.HEADER_HASH];
  const payloadBytes = insert[DaPayloadsDB.Columns.PAYLOAD_CBOR];
  const payloadHash = verifyPayloadHash(insert);
  if (payloadBytes.length > manifest.maxPayloadBytes) {
    throw new Error(
      `DA payload ${headerHash.toString(
        "hex",
      )} is ${payloadBytes.length.toString()} bytes, exceeding max_payload_bytes=${manifest.maxPayloadBytes.toString()}`,
    );
  }
  const protocolId = daRequestResponseProtocolId(
    manifest.deploymentFingerprint,
    DaRequestResponseProtocol.payloadSubmit,
  );
  const request = encodeDaPayloadSubmitRequestCbor({
    deploymentFingerprint: daDeploymentFingerprintFromHex(
      manifest.deploymentFingerprint,
    ),
    headerHash,
    payloadHash,
    payloadSchemaVersion: insert[DaPayloadsDB.Columns.VERSION],
    mode: "inline",
    payloadBytes,
    chunkManifest: null,
  });
  const requestFrame = encodeDaStreamFrame(request, {
    maxFrameBytes: manifest.maxPayloadBytes,
  });
  return { headerHash, payloadHash, protocolId, request, requestFrame };
};

const DEFAULT_DA_PUBLISH_CONCURRENCY = 8;

export const publishDaPayloadInsert = async ({
  insert,
  manifest,
  transport,
  announcedAtSlot = 0,
  publishConcurrency = DEFAULT_DA_PUBLISH_CONCURRENCY,
  onPeerResult,
}: {
  readonly insert: DaPayloadsDB.InsertInput;
  readonly manifest: DaProducerPublicationManifest;
  readonly transport: DaProducerTransport;
  readonly announcedAtSlot?: number;
  /** The most peers it publishes to at once. */
  readonly publishConcurrency?: number;
  readonly onPeerResult?: (args: {
    readonly peer: DaProducerCommitteePeer;
    readonly result: DaProducerPeerResult;
  }) => Promise<void>;
}): Promise<DaProducerPublicationReport> => {
  const {
    headerHash,
    payloadHash,
    protocolId,
    request,
    requestFrame: sharedRequestFrame,
  } = preparePayloadSubmitFrame(insert, manifest);
  const peerResults: DaProducerPeerResult[] = [];
  let acceptedPeers = 0;
  let settledPeers = 0;
  let nextPeerIndex = 0;
  let activePeers = 0;
  let thresholdReached = false;
  const concurrency = Math.max(
    1,
    Math.min(publishConcurrency, manifest.committeePeers.length),
  );
  let resolveDecision!: (reached: boolean) => void;
  let resolveAll!: () => void;
  const decision = new Promise<boolean>((resolve) => {
    resolveDecision = resolve;
  });
  const allSettled = new Promise<void>((resolve) => {
    resolveAll = resolve;
  });
  const launch = (): void => {
    while (
      activePeers < concurrency &&
      nextPeerIndex < manifest.committeePeers.length
    ) {
      const peer = manifest.committeePeers[nextPeerIndex++]!;
      activePeers += 1;
      void submitPayloadToPeer({
        peer,
        headerHash,
        protocolId,
        request,
        requestFrame: sharedRequestFrame,
        timeoutMs: manifest.requestTimeoutMs,
        maxChunkBytes: manifest.maxChunkBytes,
        payloadHash,
        transport,
      }).then((result) => {
        activePeers -= 1;
        settledPeers += 1;
        peerResults.push(result);
        void Promise.resolve(onPeerResult?.({ peer, result })).catch(
          () => undefined,
        );
        if (result.status === "conflict") {
          console.error(
            `DA publication conflict header=${headerHash.toString("hex")},peer=${result.peerId}; durable conflict evidence retained`,
          );
        }
        if (ACCEPTED_RESPONSE_STATUSES.has(result.status)) {
          acceptedPeers += 1;
          if (!thresholdReached && acceptedPeers >= manifest.threshold) {
            thresholdReached = true;
            resolveDecision(true);
          }
        }
        launch();
        if (settledPeers === manifest.committeePeers.length) {
          if (!thresholdReached) {
            resolveDecision(false);
          }
          resolveAll();
        }
      });
    }
  };
  launch();
  const reachedThreshold = await decision;
  const allPeerResults = allSettled.then(() => [...peerResults]);
  const reportWithoutAnnouncement: DaProducerPublicationReport = {
    configured: true,
    headerHash: headerHash.toString("hex"),
    payloadHash: payloadHash.toString("hex"),
    deploymentFingerprint: manifest.deploymentFingerprint,
    threshold: manifest.threshold,
    acceptedPeers,
    peerResults: [...peerResults],
    allPeerResults,
  };
  if (!reachedThreshold) {
    throw new DaPayloadPublicationError(
      `DA payload publication accepted by ${acceptedPeers.toString()} peer(s), below threshold ${manifest.threshold.toString()}`,
      reportWithoutAnnouncement,
    );
  }
  const announcement = await publishDaPayloadAnnouncement({
    insert,
    payloadHash,
    manifest,
    transport,
    announcedAtSlot,
  });
  return {
    ...reportWithoutAnnouncement,
    announcement,
  };
};

export const publicationTransportKey = (
  manifest: DaProducerPublicationManifest,
): string =>
  JSON.stringify({
    deploymentFingerprint: manifest.deploymentFingerprint,
    localPrivateKeySource: manifest.localPrivateKeySource,
    committeePeers: manifest.committeePeers,
  });

export const submitPayloadToPeer = async ({
  peer,
  headerHash,
  protocolId,
  request,
  requestFrame,
  timeoutMs,
  maxChunkBytes,
  payloadHash,
  transport,
}: {
  readonly peer: DaProducerCommitteePeer;
  readonly headerHash: Buffer;
  readonly protocolId: string;
  readonly request: Uint8Array;
  readonly requestFrame?: Uint8Array;
  readonly timeoutMs: number;
  readonly maxChunkBytes?: number;
  readonly payloadHash: Buffer;
  readonly transport: DaProducerTransport;
}): Promise<DaProducerPeerResult> => {
  try {
    const responseBytes =
      requestFrame !== undefined &&
      maxChunkBytes !== undefined &&
      transport.requestFramed !== undefined
        ? await transport.requestFramed(
            peer,
            protocolId,
            requestFrame,
            timeoutMs,
            maxChunkBytes,
          )
        : await transport.request(peer, protocolId, request, timeoutMs);
    const response = decodeDaPayloadSubmitResponseCbor(responseBytes);
    if (!response.headerHash.equals(headerHash)) {
      throw new Error("payload-submit response header_hash mismatch");
    }
    if (!response.payloadHash.equals(payloadHash)) {
      throw new Error("payload-submit response payload_hash mismatch");
    }
    return {
      peerId: peer.peerId,
      signerIndex: peer.signerIndex,
      protocolId,
      status: response.status,
      payloadHash: response.payloadHash.toString("hex"),
      ...(response.reasonCode === null ? {} : { error: response.reasonCode }),
    };
  } catch (error) {
    return {
      peerId: peer.peerId,
      signerIndex: peer.signerIndex,
      protocolId,
      status: "transport_error",
      payloadHash: payloadHash.toString("hex"),
      error: formatUnknownError(error),
    };
  }
};

const publishDaPayloadAnnouncement = async ({
  insert,
  payloadHash,
  manifest,
  transport,
  announcedAtSlot,
}: {
  readonly insert: DaPayloadsDB.InsertInput;
  readonly payloadHash: Buffer;
  readonly manifest: DaProducerPublicationManifest;
  readonly transport: DaProducerTransport;
  readonly announcedAtSlot: number;
}): Promise<DaProducerAnnouncementResult> => {
  const headerHash = insert[DaPayloadsDB.Columns.HEADER_HASH];
  const payloadBytes = insert[DaPayloadsDB.Columns.PAYLOAD_CBOR];
  const deploymentFingerprint = daDeploymentFingerprintFromHex(
    manifest.deploymentFingerprint,
  );
  const topic = daGossipTopic(
    manifest.deploymentFingerprint,
    DaGossipTopic.payloadAnnouncements,
  );
  const localPeerId = await transport.localPeerId();
  const announcementWithoutSignature = {
    deploymentFingerprint,
    headerHash,
    payloadHash,
    payloadSchemaVersion: insert[DaPayloadsDB.Columns.VERSION],
    payloadBytes: payloadBytes.length,
    chunkSize: payloadBytes.length,
    chunkCount: 1,
    rootSummaryHash: rootSummaryHash(insert),
    announcedByPeerId: localPeerId,
    announcedAtSlot,
  };
  const signature = Buffer.from(
    await transport.sign(
      payloadAnnouncementSigningPreimage(announcementWithoutSignature),
    ),
  );
  const announcementBytes = encodeDaPayloadAnnouncementCbor({
    ...announcementWithoutSignature,
    signature,
  });
  if (announcementBytes.length > manifest.maxGossipMessageBytes) {
    throw new Error(
      `DA payload announcement is ${announcementBytes.length.toString()} bytes, exceeding max_gossip_message_bytes=${manifest.maxGossipMessageBytes.toString()}`,
    );
  }
  const published = await transport.publish(topic, announcementBytes);
  return {
    topic,
    payloadHash: payloadHash.toString("hex"),
    recipients: published.recipients,
  };
};

const payloadAnnouncementSigningPreimage = (message: {
  readonly deploymentFingerprint: Buffer;
  readonly headerHash: Buffer;
  readonly payloadHash: Buffer;
  readonly payloadSchemaVersion: 1;
  readonly payloadBytes: number;
  readonly chunkSize: number;
  readonly chunkCount: number;
  readonly rootSummaryHash: Buffer;
  readonly announcedByPeerId: string;
  readonly announcedAtSlot: number;
}): Buffer =>
  Buffer.concat([
    Buffer.from(DaTransportSigningDomain.payloadAnnouncement, "utf8"),
    Buffer.from([0]),
    Buffer.from([DA_TRANSPORT_PROTOCOL_VERSION]),
    encodeDaPayloadAnnouncementCbor({
      ...message,
      signature: Buffer.alloc(0),
    }),
  ]);

const verifyPayloadHash = (insert: DaPayloadsDB.InsertInput): Buffer => {
  const expected = insert[DaPayloadsDB.Columns.PAYLOAD_SHA256];
  const actual = computeDaSha256Hash(insert[DaPayloadsDB.Columns.PAYLOAD_CBOR]);
  if (!expected.equals(actual)) {
    throw new Error(
      `DA payload hash mismatch for ${insert[
        DaPayloadsDB.Columns.HEADER_HASH
      ].toString("hex")}`,
    );
  }
  return expected;
};
