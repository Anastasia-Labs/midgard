import { decodeDaMetadataByHeaderResponseCbor } from "@al-ft/midgard-core/da-transport";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { DaPayloadPublicationsDB, DaPayloadsDB } from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import { NodeConfig } from "../services/config.js";
import type { Database } from "../services/database.js";
import { assertProducerIdentityInManifest } from "./libp2p-producer.create-da-libp2p-retained-payload-request-handlers.js";
import {
  type DaLibp2pPreflightFailure,
  type DaLibp2pPreflightListenCheck,
  type DaLibp2pPreflightMode,
  type DaLibp2pPreflightPeerResult,
  type DaProducerCommitteePeer,
  type DaProducerPeerResult,
  type DaProducerProbeTransport,
  type DaProducerPublicationManifest,
  type DaProducerTransport,
} from "./libp2p-producer.parse-committee-peers.js";
import { getPublicationTransport } from "./libp2p-producer.publication-transport.js";
import {
  type PreparedPayloadSubmitFrame,
  preparePayloadSubmitFrame,
  submitPayloadToPeer,
} from "./libp2p-producer.publish-da-payload-insert.js";

export const reconcileDaPayloadPeer = ({
  insert,
  peerId,
  manifest,
  prepared,
  transport,
  lease,
}: {
  readonly insert: DaPayloadsDB.InsertInput;
  readonly peerId: string;
  readonly manifest: DaProducerPublicationManifest;
  readonly prepared?: PreparedPayloadSubmitFrame;
  readonly transport?: DaProducerTransport;
  readonly lease?: { readonly owner: string; readonly token: string };
}): Effect.Effect<DaProducerPeerResult, DatabaseError, Database | NodeConfig> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const config = yield* NodeConfig;
    return yield* Effect.tryPromise({
      try: async () => {
        const peer = manifest.committeePeers.find(
          (candidate) => candidate.peerId === peerId,
        );
        if (peer === undefined) {
          throw new Error(
            `DA reconciliation peer ${peerId} is not in the current committee manifest`,
          );
        }
        const frame = prepared ?? preparePayloadSubmitFrame(insert, manifest);
        const resolvedTransport =
          transport ?? (await getPublicationTransport(manifest));
        const result = await submitPayloadToPeer({
          peer,
          headerHash: frame.headerHash,
          protocolId: frame.protocolId,
          request: frame.request,
          requestFrame: frame.requestFrame,
          timeoutMs: manifest.requestTimeoutMs,
          maxChunkBytes: manifest.maxChunkBytes,
          payloadHash: frame.payloadHash,
          transport: resolvedTransport,
        });
        const status: Exclude<
          DaPayloadPublicationsDB.PublicationStatus,
          "pending"
        > = result.status === "deferred" ? "rejected" : result.status;
        const recorded = await Effect.runPromise(
          DaPayloadPublicationsDB.recordAttempt({
            headerHash: frame.headerHash,
            peer,
            status,
            error: result.error,
            retryBackoffMs: config.MIDGARD_DA_PUBLISH_RETRY_BACKOFF_MS,
            retryBackoffMaxMs: config.MIDGARD_DA_PUBLISH_RETRY_BACKOFF_MAX_MS,
            lease,
          }).pipe(Effect.provideService(SqlClient.SqlClient, sql)),
        );
        if (!recorded) {
          throw new Error(
            `DA publication claim fence was lost for header=${frame.headerHash.toString("hex")},peer=${peer.peerId}`,
          );
        }
        return result;
      },
      catch: (cause) =>
        new DatabaseError({
          table: DaPayloadPublicationsDB.tableName,
          message: "Failed to reconcile DA payload publication peer",
          cause,
        }),
    });
  });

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
