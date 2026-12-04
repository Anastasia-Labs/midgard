import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";

import type {
  DaAttestationExchange,
  DaAttestationPeer,
} from "../da/libp2p/attestations.store-backed-da-attestation-protocol.js";
import { isVerifiedPayload } from "../da/libp2p/attestations.store-backed-da-attestation-protocol.js";
import type { DaSignatureRecord } from "../domain.da-payload-record.js";
import type { DaCommitteeValidation } from "../signer.js";
import type { CommitteeStore } from "../store.committee-store.js";
import {
  buildDaSignatureConflictEvidence,
  validateDaSignatureRecord,
} from "./signatures.js";

export type PeerSignaturePollerDeps = {
  readonly deploymentFingerprint: string;
  readonly peers: readonly DaAttestationPeer[];
  readonly localPeerId?: string;
  readonly attestationExchange?: DaAttestationExchange;
  readonly signerValidation: DaCommitteeValidation;
  readonly store: Pick<
    CommitteeStore,
    | "getDaPayload"
    | "getDaPayloadStatus"
    | "saveDaSignature"
    | "listDaSignatures"
    | "saveDaConflictEvidence"
    | "savePeerHealth"
    | "listPeerHealth"
  >;
  readonly requestTimeoutMs?: number;
};

const HEALTHY_WRITE_COALESCE_MS = 10_000;

export class PeerSignaturePoller {
  private readonly deps: PeerSignaturePollerDeps;
  private readonly lastHealthyWriteMs = new Map<string, number>();

  constructor(deps: PeerSignaturePollerDeps) {
    this.deps = deps;
  }

  notePeerFailure(peerId: string): void {
    this.lastHealthyWriteMs.delete(peerId);
  }

  async pollPeerSignatures(headerHash: string): Promise<void> {
    await this.pollPeerSignaturesWithHealthy(headerHash);
  }

  async pollPeerSignaturesWithHealthy(
    headerHash: string,
  ): Promise<ReadonlySet<string>> {
    // Before the per-peer catch: an unready verifier is not a peer failure.
    await ledgerEd25519SignatureReady();
    // Peer signatures are stored only once this member holds the verified
    // payload; a record without verified bytes is a local gap, not a peer's
    // fault, and the next poll retries.
    const verified =
      this.deps.store.getDaPayloadStatus !== undefined
        ? (await this.deps.store.getDaPayloadStatus(headerHash))
            ?.validationStatus === "verified"
        : isVerifiedPayload(await this.deps.store.getDaPayload(headerHash));
    if (!verified) return new Set();
    const succeededPeers = new Set<string>();
    await Promise.all(
      this.deps.peers.map(async (peer) => {
        if (await this.pollPeerSignaturesFrom(peer, headerHash)) {
          succeededPeers.add(peer.peerId);
        }
      }),
    );
    return succeededPeers;
  }

  private async pollPeerSignaturesFrom(
    peer: DaAttestationPeer,
    headerHash: string,
  ): Promise<boolean> {
    try {
      if (this.deps.attestationExchange === undefined) {
        throw new Error("libp2p attestation exchange is not configured");
      }
      const signatures =
        await this.deps.attestationExchange.attestationsByHeader({
          peer,
          deploymentFingerprint: this.deps.deploymentFingerprint,
          headerHash,
        });
      const existing =
        signatures.length > 0
          ? [...(await this.deps.store.listDaSignatures(headerHash))]
          : [];
      for (const signature of signatures) {
        if (typeof signature !== "object" || signature === null) continue;
        const candidate = signature as Partial<DaSignatureRecord>;
        if (
          existing.some(
            (entry) =>
              entry.signerIndex === candidate.signerIndex &&
              entry.availabilityCommitmentDigest ===
                candidate.availabilityCommitmentDigest &&
              entry.signatureWitness === candidate.signatureWitness,
          )
        ) {
          continue;
        }
        const cryptographicValidationError = validateDaSignatureRecord({
          body: candidate,
          headerHash,
          deploymentFingerprint: this.deps.deploymentFingerprint,
          signerValidation: this.deps.signerValidation,
        });
        if (cryptographicValidationError !== undefined) continue;
        const now = new Date().toISOString();
        const canonicalCandidate: DaSignatureRecord = {
          ...(candidate as DaSignatureRecord),
          broadcastStatus: "posted",
          source: "peer",
          sourcePeer: peer.peerId,
          receivedAt: now,
          verifiedAt: now,
        };
        const priorSameHeaderSigner = existing.find(
          (entry) =>
            entry.signerIndex === canonicalCandidate.signerIndex &&
            entry.availabilityCommitmentDigest !==
              canonicalCandidate.availabilityCommitmentDigest,
        );
        await this.deps.store.saveDaSignature(canonicalCandidate);
        existing.push(canonicalCandidate);
        if (priorSameHeaderSigner !== undefined) {
          const conflict = buildDaSignatureConflictEvidence({
            first: priorSameHeaderSigner,
            second: canonicalCandidate,
            daVkey:
              this.deps.signerValidation.committeeKeys[
                canonicalCandidate.signerIndex
              ]!,
            reporterPeerId: this.deps.localPeerId ?? "local-da-committee",
            receivedAt: now,
          });
          if (
            conflict !== undefined &&
            (await this.deps.store.saveDaConflictEvidence(conflict.record))
          ) {
            await this.deps.attestationExchange.publishConflictEvidence(
              conflict.gossipCbor,
            );
          }
        }
      }
      const nowMs = Date.now();
      const lastWritten = this.lastHealthyWriteMs.get(peer.peerId);
      if (
        lastWritten === undefined ||
        nowMs - lastWritten >= HEALTHY_WRITE_COALESCE_MS
      ) {
        await recordPeerSuccess(this.deps.store, peer);
        this.lastHealthyWriteMs.set(peer.peerId, nowMs);
      }
      return true;
    } catch (error) {
      this.lastHealthyWriteMs.delete(peer.peerId);
      await recordPeerFailure(
        this.deps.store,
        peer,
        error instanceof Error ? error.message : String(error),
      );
      return false;
    }
  }
}

export const recordPeerSuccess = async (
  store: Pick<CommitteeStore, "savePeerHealth">,
  peer: DaAttestationPeer,
): Promise<void> => {
  await store.savePeerHealth({
    peerId: peer.peerId,
    signerIndex: peer.signerIndex,
    lastSuccessAt: new Date().toISOString(),
    consecutiveFailures: 0,
    updatedAt: new Date().toISOString(),
  });
};

export const recordPeerFailure = async (
  store: Pick<CommitteeStore, "listPeerHealth" | "savePeerHealth">,
  peer: DaAttestationPeer,
  lastError: string,
): Promise<void> => {
  const existing = (await store.listPeerHealth()).find(
    (entry) => entry.peerId === peer.peerId,
  );
  await store.savePeerHealth({
    peerId: peer.peerId,
    signerIndex: peer.signerIndex,
    lastFailureAt: new Date().toISOString(),
    lastError,
    consecutiveFailures: (existing?.consecutiveFailures ?? 0) + 1,
    updatedAt: new Date().toISOString(),
  });
};
