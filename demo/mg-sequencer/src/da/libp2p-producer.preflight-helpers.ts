import { decodeDaMetadataByHeaderResponseCbor } from "@al-ft/midgard-core/da-transport";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";

import { assertProducerIdentityInManifest } from "./libp2p-producer.create-da-libp2p-retained-payload-request-handlers.js";
import {
  type DaLibp2pPreflightFailure,
  type DaLibp2pPreflightListenCheck,
  type DaLibp2pPreflightMode,
  type DaLibp2pPreflightPeerResult,
  type DaProducerCommitteePeer,
  type DaProducerProbeTransport,
  type DaProducerPublicationManifest,
} from "./libp2p-producer.parse-committee-peers.js";

export const preflightIdentityFailure = (
  manifest: DaProducerPublicationManifest,
  localPeerId: string,
): DaLibp2pPreflightFailure | undefined => {
  try {
    assertProducerIdentityInManifest(manifest, localPeerId);
    return undefined;
  } catch (error) {
    return {
      phase: "identity",
      kind: "identity_mismatch",
      error: formatUnknownError(error),
      remediation:
        "Use the same DA_LIBP2P_PRIVATE_KEY_SOURCE that generated the producer announce_multiaddrs.",
    };
  }
};

export const boundListenCheck = (
  manifest: DaProducerPublicationManifest,
): DaLibp2pPreflightListenCheck => ({
  checked: true,
  status: "bound",
  listenMultiaddrs: manifest.listenMultiaddrs,
  announceMultiaddrs: manifest.announceMultiaddrs,
});

export const skippedListenCheck = (
  listenMultiaddrs: readonly string[],
  announceMultiaddrs: readonly string[],
): DaLibp2pPreflightListenCheck => ({
  checked: false,
  status: "skipped",
  listenMultiaddrs,
  announceMultiaddrs,
});

export const preflightWarnings = (
  mode: DaLibp2pPreflightMode,
): readonly string[] =>
  mode === "dial-only"
    ? [
        "dial-only preflight does not bind, announce, or validate the producer listener; use bind-listen before producer startup for listener validation.",
      ]
    : [];

export const uniqueReachableSignerIndexes = (
  peerResults: readonly DaLibp2pPreflightPeerResult[],
): readonly number[] =>
  [
    ...new Set(
      peerResults
        .filter(
          (result) =>
            result.status === "reachable" || result.status === "not_found",
        )
        .map((result) => result.signerIndex),
    ),
  ].sort((left, right) => left - right);

export const preflightPeerFailures = (
  peerResults: readonly DaLibp2pPreflightPeerResult[],
): readonly DaLibp2pPreflightFailure[] =>
  peerResults.flatMap((result): DaLibp2pPreflightFailure[] => {
    if (result.status === "protocol_error") {
      return [
        {
          phase: "protocol",
          kind: "protocol_mismatch",
          peerId: result.peerId,
          signerIndex: result.signerIndex,
          error: result.error ?? "metadata probe protocol mismatch",
        },
      ];
    }
    if (result.status === "transport_error") {
      return [
        {
          phase: "dial",
          kind: "peer_unreachable",
          peerId: result.peerId,
          signerIndex: result.signerIndex,
          error: result.error ?? "metadata probe transport error",
        },
      ];
    }
    return [];
  });

export const preflightCommitteePeer = async ({
  peer,
  protocolId,
  request,
  timeoutMs,
  transport,
}: {
  readonly peer: DaProducerCommitteePeer;
  readonly protocolId: string;
  readonly request: Uint8Array;
  readonly timeoutMs: number;
  readonly transport: DaProducerProbeTransport;
}): Promise<DaLibp2pPreflightPeerResult> => {
  try {
    const responseBytes = await transport.request(
      peer,
      protocolId,
      request,
      timeoutMs,
    );
    const response = decodeDaMetadataByHeaderResponseCbor(responseBytes);
    if (response.status === "not_found" || response.status === "found") {
      return {
        peerId: peer.peerId,
        signerIndex: peer.signerIndex,
        address: peer.multiaddrs,
        protocolId,
        status: response.status === "not_found" ? "not_found" : "reachable",
        metadataStatus: response.status,
      };
    }
    return {
      peerId: peer.peerId,
      signerIndex: peer.signerIndex,
      address: peer.multiaddrs,
      protocolId,
      status: "protocol_error",
      metadataStatus: response.status,
      error: `metadata probe returned ${response.status}`,
    };
  } catch (error) {
    return {
      peerId: peer.peerId,
      signerIndex: peer.signerIndex,
      address: peer.multiaddrs,
      protocolId,
      status: "transport_error",
      error: formatUnknownError(error),
    };
  }
};
