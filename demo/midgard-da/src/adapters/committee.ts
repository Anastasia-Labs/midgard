import type { DaPayloadEmissionMode } from "@al-ft/midgard-core/da-payload-sizing";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";

import {
  buildCommitteeCommitment,
  committeeCommitmentHashFromCbor,
  encodeCommitteeCommitmentCbor,
  encodeCommitteeDaVerifierRedeemerHex,
  verifyAndPackCommitteeWitnesses,
  verifyCommitteePayloadBinding,
} from "../engine/committee-commitment.js";
import {
  maxPayloadInnerBytesForEnvelopeLimit,
  normalizeHeaderHash,
  verifyCandidateEnvelope,
} from "../engine/envelope.js";
import {
  asAbortError,
  type DaAttemptRecord,
  DaError,
  resolveOperationSignal,
} from "../errors.js";
import type {
  CommitteeL1ReadPort,
  CommitteeLibp2pPort,
  CommitteePeerDescriptor,
} from "../ports.js";
import type {
  AvailabilityChallengeCapability,
  DaBlockRef,
  DaCommitProof,
  DaFetchOptions,
  DaPreflightReport,
  DaPublisher,
  DaPublishInput,
  DaPublishOptions,
  DaResponseGeometry,
  VerifiedDaBlock,
} from "../types.js";

export type CommitteeDaBackendConfig = {
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  readonly responseGeometry: DaResponseGeometry;
  readonly libp2p: CommitteeLibp2pPort;
  readonly l1Read?: CommitteeL1ReadPort;
  readonly availabilityChallengePolicyId?: string;
  readonly daBondPoolPolicyId?: string;
  readonly maxEnvelopeBytes?: number;
  /** Set false only in unit tests that pass synthetic opaque envelopes without DaPayloadV1 headers. */
  readonly verifyEmbeddedHeader?: boolean;
};

/**
 * Midgard bonded DA committee backend (`committee-v1`) backed by the pure
 * protocol engine + `CommitteeLibp2pPort` + `CommitteeL1ReadPort`.
 */
export class CommitteeDaBackend implements DaPublisher {
  readonly scheme = "committee-v1" as const;
  readonly deploymentIdentity: string;
  readonly maxEnvelopeBytes: number;
  readonly availabilityChallenge?: AvailabilityChallengeCapability;

  private readonly verifierScriptHash: string;
  private readonly responseGeometry: DaResponseGeometry;
  private readonly libp2p: CommitteeLibp2pPort;
  private readonly l1Read?: CommitteeL1ReadPort;
  private readonly verifyEmbeddedHeader: boolean;

  constructor(config: CommitteeDaBackendConfig) {
    this.deploymentIdentity = config.deploymentIdentity.toLowerCase();
    this.verifierScriptHash = config.verifierScriptHash.toLowerCase();
    this.responseGeometry = config.responseGeometry;
    this.libp2p = config.libp2p;
    this.l1Read = config.l1Read;
    this.maxEnvelopeBytes =
      config.maxEnvelopeBytes ?? DA_TRANSPORT_LIMITS.maxPayloadBytes;
    this.verifyEmbeddedHeader = config.verifyEmbeddedHeader ?? true;

    if (
      config.availabilityChallengePolicyId !== undefined &&
      config.daBondPoolPolicyId !== undefined
    ) {
      const l1Read = config.l1Read;
      this.availabilityChallenge = {
        availabilityChallengePolicyId:
          config.availabilityChallengePolicyId.toLowerCase(),
        daBondPoolPolicyId: config.daBondPoolPolicyId.toLowerCase(),
        daVerifierScriptHash: this.verifierScriptHash,
        responseGeometry: this.responseGeometry,
        recoverAttestedCommitment: async (headerHash, commitTxHash, signal) => {
          if (l1Read?.recoverCommitment === undefined) {
            throw new DaError(
              "unsupported",
              "CommitteeL1ReadPort.recoverCommitment is not configured",
            );
          }
          return l1Read.recoverCommitment(headerHash, commitTxHash, signal);
        },
      };
    }
  }

  maxPayloadInnerBytes(mode: DaPayloadEmissionMode = "zstd"): number {
    return maxPayloadInnerBytesForEnvelopeLimit(
      this.maxEnvelopeBytes,
      mode,
      true,
    );
  }

  async publish(
    input: DaPublishInput,
    opts?: DaPublishOptions,
  ): Promise<DaCommitProof> {
    const signal = resolveOperationSignal(opts);
    const aborted = asAbortError(signal);
    if (aborted !== null) throw aborted;

    if (this.l1Read === undefined) {
      throw new DaError(
        "unsupported",
        "CommitteeDaBackend.publish requires a configured CommitteeL1ReadPort",
      );
    }

    const verified = await verifyCandidateEnvelope({
      headerHash: input.headerHash,
      payloadEnvelopeCbor: input.payloadEnvelopeCbor,
      maxEnvelopeBytes: this.maxEnvelopeBytes,
      verifyEmbeddedHeader: this.verifyEmbeddedHeader,
    });

    const context = await this.l1Read.readCommitContext(signal);
    const afterContextAbort = asAbortError(signal);
    if (afterContextAbort !== null) throw afterContextAbort;
    if (context.poolStatus !== "Bonded") {
      throw new DaError(
        "pool_under_backed",
        `DA bond pool is not Bonded (status=${context.poolStatus})`,
        { retryable: false },
      );
    }
    const backing = context.poolLovelace - context.poolFloorLovelace;
    if (backing < context.daBondLovelace) {
      throw new DaError(
        "pool_under_backed",
        `DA bond pool backing ${backing.toString()} lovelace is below da_bond_lovelace ${context.daBondLovelace.toString()}`,
        { retryable: false },
      );
    }

    const commitment = buildCommitteeCommitment({
      deploymentIdentity: this.deploymentIdentity,
      headerHash: verified.headerHash,
      payload: verified.payloadEnvelopeCbor,
      responseGeometry: this.responseGeometry,
    });
    const commitmentCbor = encodeCommitteeCommitmentCbor(commitment);
    const daCommitment = committeeCommitmentHashFromCbor(commitmentCbor);

    const attempts: DaAttemptRecord[] = [];
    const acceptedEntries: {
      readonly peerId: string;
      readonly witness: Buffer;
    }[] = [];
    const peers = this.libp2p.peers;
    if (peers.length === 0) {
      throw new DaError(
        "quorum_not_reached",
        "No committee DA peers configured for publish",
        { retryable: true },
      );
    }

    const settled = await Promise.all(
      peers.map(async (peer) => {
        try {
          const outcome = await this.libp2p.submitPayload(
            peer,
            {
              headerHash: verified.headerHash,
              payloadEnvelopeCbor: verified.payloadEnvelopeCbor,
              availabilityCommitment: commitment,
              availabilityCommitmentCbor: commitmentCbor,
            },
            signal,
          );
          return { peer, outcome };
        } catch (cause) {
          return {
            peer,
            outcome: {
              accepted: false as const,
              detail: cause instanceof Error ? cause.message : String(cause),
              retryable: true,
            },
          };
        }
      }),
    );

    const afterSubmitAbort = asAbortError(signal);
    if (afterSubmitAbort !== null) throw afterSubmitAbort;

    for (const { peer, outcome } of settled) {
      if (outcome.accepted) {
        if (
          outcome.availabilityCommitmentCbor !== undefined &&
          !outcome.availabilityCommitmentCbor.equals(commitmentCbor)
        ) {
          attempts.push({
            source: `committee:${peer.peerId}`,
            outcome: "rejected",
            detail: "Peer returned mismatched availabilityCommitmentCbor",
          });
          continue;
        }
        acceptedEntries.push({
          peerId: peer.peerId,
          witness: outcome.signatureWitness,
        });
      } else {
        attempts.push({
          source: `committee:${peer.peerId}`,
          outcome: "error",
          detail: outcome.detail,
        });
      }
    }

    const { packedWitnesses, validCount, rejected } =
      await verifyAndPackCommitteeWitnesses({
        commitment,
        commitmentCbor,
        committeeVkeysHex: context.committeeVkeysHex,
        witnesses: acceptedEntries.map((entry) => entry.witness),
      });

    for (const entry of rejected) {
      const peerId = acceptedEntries[entry.index]?.peerId ?? "unknown";
      attempts.push({
        source: `committee:${peerId}`,
        outcome: "rejected",
        detail: entry.reason,
      });
    }

    if (validCount < context.daThreshold) {
      throw new DaError(
        "quorum_not_reached",
        `Committee DA quorum not reached for ${verified.headerHash}: got ${validCount.toString()} valid witness(es), need ${context.daThreshold.toString()}${attempts
          .map((attempt) => `; ${attempt.source}: ${attempt.detail}`)
          .join("")}`,
        { retryable: true, attempts },
      );
    }

    const extraRefInputs = [
      context.daParamsOutRef,
      context.poolOutRef,
    ] as const;
    const verifierScriptHash = this.verifierScriptHash;
    const headerHash = verified.headerHash;
    return {
      scheme: "committee-v1",
      daCommitment,
      verifierScriptHash,
      extraRefInputs,
      encodeVerifierRedeemer: (layout) =>
        encodeCommitteeDaVerifierRedeemerHex({
          headerHash,
          daCommitment,
          availabilityCommitment: commitment,
          daParamsRefInputIndex: layout.refInputIndexOf(context.daParamsOutRef),
          poolRefInputIndex: layout.refInputIndexOf(context.poolOutRef),
          packedSignatures: packedWitnesses,
        }),
    };
  }

  private async tryValidateCandidate(
    source: string,
    ref: DaBlockRef,
    headerHash: string,
    rawBytes: Buffer,
    attempts: DaAttemptRecord[],
  ): Promise<VerifiedDaBlock | null> {
    if (rawBytes.length === 0 || rawBytes.length > this.maxEnvelopeBytes) {
      attempts.push({
        source,
        outcome: "rejected",
        detail:
          rawBytes.length === 0
            ? "Payload envelope is empty"
            : `Payload envelope (${rawBytes.length.toString()} bytes) exceeds maxEnvelopeBytes (${this.maxEnvelopeBytes.toString()})`,
      });
      return null;
    }
    if (
      !verifyCommitteePayloadBinding({
        deploymentIdentity: this.deploymentIdentity,
        responseGeometry: this.responseGeometry,
        headerHash,
        daCommitment: ref.daCommitment,
        challengeStatus: ref.challengeStatus,
        payload: rawBytes,
      })
    ) {
      attempts.push({
        source,
        outcome: "rejected",
        detail: "Payload failed CommitteeV1 commitment binding",
      });
      return null;
    }
    try {
      const verified = await verifyCandidateEnvelope({
        headerHash,
        payloadEnvelopeCbor: rawBytes,
        maxEnvelopeBytes: this.maxEnvelopeBytes,
        verifyEmbeddedHeader: this.verifyEmbeddedHeader,
      });
      return {
        headerHash,
        payloadEnvelopeCbor: verified.payloadEnvelopeCbor,
        payloadInnerCbor: verified.payloadInnerCbor,
        daCommitment: Buffer.from(ref.daCommitment),
        source,
      };
    } catch (error) {
      attempts.push({
        source,
        outcome: "rejected",
        detail: error instanceof Error ? error.message : String(error),
      });
      return null;
    }
  }

  async fetch(
    ref: DaBlockRef,
    opts?: DaFetchOptions,
  ): Promise<VerifiedDaBlock> {
    const signal = resolveOperationSignal(opts);
    const aborted = asAbortError(signal);
    if (aborted !== null) throw aborted;

    const headerHash = normalizeHeaderHash(ref.headerHash);
    if (ref.daCommitment.length !== 32) {
      throw new DaError(
        "commitment_mismatch",
        `Committee DA commitment must be 32 bytes, got ${ref.daCommitment.length.toString()}`,
      );
    }

    const attempts: DaAttemptRecord[] = [];
    const peers: readonly CommitteePeerDescriptor[] = this.libp2p.peers;

    for (const peer of peers) {
      const abortErr = asAbortError(signal);
      if (abortErr !== null) throw abortErr;
      const source = `committee:${peer.peerId}`;
      let raw: Buffer | null;
      try {
        raw = await this.libp2p.fetchPayload(peer, headerHash, signal);
      } catch (cause) {
        const innerAbort = asAbortError(signal);
        if (innerAbort !== null) throw innerAbort;
        attempts.push({
          source,
          outcome: "error",
          detail: cause instanceof Error ? cause.message : String(cause),
        });
        continue;
      }
      if (raw === null) {
        attempts.push({
          source,
          outcome: "not_found",
          detail: "Peer does not retain payload",
        });
        continue;
      }
      const verified = await this.tryValidateCandidate(
        source,
        ref,
        headerHash,
        raw,
        attempts,
      );
      if (verified !== null) return verified;
    }

    if (
      opts?.allowL1Fallback !== false &&
      ref.challengeStatus?.kind === "Published" &&
      this.l1Read?.readPublishedPayload !== undefined
    ) {
      const abortBeforeL1 = asAbortError(signal);
      if (abortBeforeL1 !== null) throw abortBeforeL1;
      const source = "committee:l1-published-carriers";
      try {
        const reconstructed = await this.l1Read.readPublishedPayload(
          ref,
          signal,
        );
        if (reconstructed !== null) {
          const verified = await this.tryValidateCandidate(
            source,
            ref,
            headerHash,
            reconstructed,
            attempts,
          );
          if (verified !== null) return verified;
        } else {
          attempts.push({
            source,
            outcome: "not_found",
            detail: "L1 published carriers not available",
          });
        }
      } catch (cause) {
        const l1Abort = asAbortError(signal);
        if (l1Abort !== null) throw l1Abort;
        attempts.push({
          source,
          outcome: "error",
          detail: cause instanceof Error ? cause.message : String(cause),
        });
      }
    }

    const hadMismatch = attempts.some((a) => a.outcome === "rejected");
    const hadTransient = attempts.some(
      (a) => a.outcome === "error" || a.outcome === "not_found",
    );
    const allRejected = hadMismatch && !hadTransient;
    throw new DaError(
      allRejected ? "commitment_mismatch" : "not_found",
      `Failed to fetch verified committee DA payload for ${headerHash} across ${attempts.length.toString()} source(s)`,
      { retryable: !allRejected, attempts },
    );
  }

  async preflight(opts?: {
    readonly signal?: AbortSignal;
  }): Promise<DaPreflightReport> {
    const peerCount = this.libp2p.peers.length;
    if (peerCount === 0) {
      return {
        ok: false,
        scheme: "committee-v1",
        detail: "No committee DA peers configured",
      };
    }
    let reachable = peerCount;
    if (this.libp2p.ping !== undefined) {
      const pings = await Promise.all(
        this.libp2p.peers.map((peer) =>
          this.libp2p.ping!(peer, opts?.signal).catch(() => false),
        ),
      );
      reachable = pings.filter(Boolean).length;
    }
    return {
      ok: reachable > 0,
      scheme: "committee-v1",
      detail: `Committee DA reachable peers: ${reachable.toString()}/${peerCount.toString()}`,
      metrics: {
        peerCount,
        reachablePeers: reachable,
        maxEnvelopeBytes: this.maxEnvelopeBytes,
      },
    };
  }
}
