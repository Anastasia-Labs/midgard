import type { DaBlobProtocol } from "@al-ft/midgard-core/da-blob";
import type { DaRequestResponseProtocol } from "@al-ft/midgard-core/da-transport";
import { normalizeHex } from "@al-ft/midgard-core/hex";
import type { DaTimer } from "@al-ft/midgard-da/blob-net";
import {
  admitEvidenceProvenance,
  assertSecurityGradeEvidence,
  type EvidenceProvenance,
} from "@al-ft/midgard-sdk/fraud-proof";
import type { Connection } from "@libp2p/interface";

export type RetainedDaLibp2pPeer = {
  readonly peerId: string;
};

export type RetainedDaLibp2pRequest = {
  readonly peer: RetainedDaLibp2pPeer;
  readonly protocol:
    | typeof DaBlobProtocol.manifestByHeader
    | typeof DaBlobProtocol.blobById;
  readonly headerHash: string;
  readonly signal: AbortSignal;
  readonly payload: Buffer;
  readonly timeoutMs: number;
};

export interface RetainedDaLibp2pTransport {
  request(args: RetainedDaLibp2pRequest): Promise<Uint8Array>;
}

export type RetainedDaFetchAttemptStatus =
  | "not_found"
  | "transport_error"
  | "timeout"
  | "invalid_content"
  | "failed_verification";

export type RetainedDaFetchAttempt = {
  readonly sourceId: string;
  readonly sourcePeerId: string;
  readonly protocol: DaRequestResponseProtocol;
  readonly status: RetainedDaFetchAttemptStatus;
  readonly detail: string;
};

export type RetainedDaPayloadFetchResult = {
  readonly provenance: EvidenceProvenance;
  readonly sourceId: string;
  readonly sourcePeerId: string;
  readonly payloadEnvelopeCbor: Buffer;
  readonly metadata?: unknown;
  readonly attempts: readonly RetainedDaFetchAttempt[];
};

export type RetainedDaPayloadSourceResult =
  | ({
      readonly ok: true;
    } & RetainedDaPayloadFetchResult)
  | {
      readonly ok: false;
      readonly sourceId: string;
      readonly attempts: readonly RetainedDaFetchAttempt[];
    };

/**
 * A peer supplies the blob list, so a well-formed response proves
 * nothing about the requested header. A verifier judges one served copy;
 * `reason` names why the copy is not the requested payload.
 */
export type RetainedDaPayloadVerdict =
  | { readonly ok: true }
  | { readonly ok: false; readonly reason: string };

export type RetainedDaPayloadVerifier = (
  payloadEnvelopeCbor: Buffer,
) => Promise<RetainedDaPayloadVerdict>;

export type RetainedDaPayloadFetchOptions = {
  /** A source that holds several peers tries the next one on a refusal. */
  readonly verifyPayload?: RetainedDaPayloadVerifier;
};

export interface RetainedDaPayloadSource {
  readonly sourceId: string;
  fetchPayloadByHeaderHash(
    headerHash: string,
    options?: RetainedDaPayloadFetchOptions,
  ): Promise<RetainedDaPayloadSourceResult>;
}

export type FetchRetainedDaPayloadOptions = {
  readonly headerHash: string;
  readonly sources: readonly RetainedDaPayloadSource[];
  readonly retries?: number;
  /**
   * A further check a copy must pass once its header verified (for example
   * against the block's attested availability commitment); a copy it refuses
   * is a failed attempt for its peer, as one the header check refuses is.
   */
  readonly verifyPayload?: RetainedDaPayloadVerifier;
};

export type DaBlobRetainedDaSourceOptions = {
  readonly sourceId?: string;
  readonly deploymentFingerprint: string;
  readonly peers: readonly RetainedDaLibp2pPeer[];
  readonly timer?: DaTimer;
} & (
  | {
      /** A node the caller owns, already able to dial these peers. */
      readonly connect: (
        peer: RetainedDaLibp2pPeer,
        signal: AbortSignal,
      ) => Promise<Connection>;
    }
  | {
      /** An admitted public reader transport, sharing its permits and deadlines with ledger snapshots. */
      readonly transport: RetainedDaLibp2pTransport;
      readonly timeoutMs?: number;
    }
);

/**
 * Public retained-DA records are security inputs. Construct and admit their
 * provenance at the transport boundary, before any block bytes can
 * leave this module.
 */
export const admitRetainedDaProvenance = (
  sourceId: string,
  sourcePeerId: string,
): EvidenceProvenance =>
  assertSecurityGradeEvidence(
    admitEvidenceProvenance({
      provenance: {
        trustClass: "public_or_permissionless_da",
        sourceId: `${sourceId}/${sourcePeerId}`,
        grade: "security",
      },
    }),
  );

export const normalizeHeaderHash = (value: string): string =>
  normalizeHex(value, {
    fieldName: "header_hash",
    byteLength: 28,
    trim: true,
  });
