import type { DaPayloadEmissionMode } from "@al-ft/midgard-core/da-payload-sizing";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";

import {
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  encodeCelestiaDaVerifierRedeemerHex,
  shareCommitmentV0,
  userNamespaceV0,
} from "../engine/celestia-commitment.js";
import {
  buildCommitteeCommitment,
  committeeCommitmentHash,
  encodeCommitteeDaVerifierRedeemerHex,
  verifyCommitteePayloadBinding,
} from "../engine/committee-commitment.js";
import {
  maxPayloadInnerBytesForEnvelopeLimit,
  normalizeHeaderHash,
  verifyCandidateEnvelope,
} from "../engine/envelope.js";
import { asAbortError, DaError, resolveOperationSignal } from "../errors.js";
import type {
  AvailabilityChallengeCapability,
  DaAvailabilityCommitmentData,
  DaBlockRef,
  DaCommitProof,
  DaFetchOptions,
  DaOutRef,
  DaPreflightReport,
  DaPublisher,
  DaPublishInput,
  DaPublishOptions,
  DaResponseGeometry,
  DaScheme,
  VerifiedDaBlock,
} from "../types.js";
import { DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES } from "./celestia.js";

const DEFAULT_GEOMETRY: DaResponseGeometry = {
  chunkByteLength: 14_020,
  trancheByteLength: 4 * 1024 * 1024,
  maxTrancheCount: 16,
};

export type InMemoryDaBackendConfig = {
  readonly scheme?: DaScheme;
  readonly deploymentIdentity?: string;
  readonly verifierScriptHash?: string;
  readonly authorityKeyHash?: string;
  readonly maxEnvelopeBytes?: number;
  readonly celestiaNamespaceId?: Uint8Array;
  readonly responseGeometry?: DaResponseGeometry;
  readonly availabilityChallengePolicyId?: string;
  readonly daBondPoolPolicyId?: string;
  readonly committeeOutRefs?: {
    readonly daParamsOutRef: DaOutRef;
    readonly poolOutRef: DaOutRef;
    readonly packedSignatures?: Buffer;
  };
  /** Set false only for tests that publish synthetic envelopes without DaPayloadV1 headers. */
  readonly verifyEmbeddedHeader?: boolean;
};

type StoredEntry = {
  readonly payloadEnvelopeCbor: Buffer;
  readonly daCommitment: Buffer;
  readonly committeeCommitment?: DaAvailabilityCommitmentData;
};

/**
 * In-memory DA backend driving the REAL pure verification pipeline (envelope
 * unwrap, embedded header binding, and Celestia/Committee commitment checks)
 * with deterministic fault-injection helpers (`withhold`, `corrupt`, `restore`).
 */
export class InMemoryDaBackend implements DaPublisher {
  readonly scheme: DaScheme;
  readonly deploymentIdentity: string;
  readonly maxEnvelopeBytes: number;
  readonly availabilityChallenge?: AvailabilityChallengeCapability;

  private readonly verifierScriptHash: string;
  private readonly authorityKeyHash?: string;
  private readonly celestiaNamespace: Buffer;
  private readonly responseGeometry: DaResponseGeometry;
  private readonly committeeOutRefs?: InMemoryDaBackendConfig["committeeOutRefs"];
  private readonly verifyEmbeddedHeader: boolean;

  private readonly stored = new Map<string, StoredEntry>();
  private readonly withheld = new Set<string>();
  private readonly corrupted = new Map<string, Buffer>();
  private nextCelestiaHeight = 1n;

  constructor(config: InMemoryDaBackendConfig = {}) {
    this.scheme = config.scheme ?? "celestia-v1";
    this.deploymentIdentity = (
      config.deploymentIdentity ?? "11".repeat(28)
    ).toLowerCase();
    this.verifierScriptHash = (
      config.verifierScriptHash ?? "22".repeat(28)
    ).toLowerCase();
    if (config.authorityKeyHash !== undefined) {
      const normalized = config.authorityKeyHash.trim().toLowerCase();
      if (!/^[0-9a-f]{56}$/u.test(normalized)) {
        throw new DaError(
          "config",
          `Celestia authorityKeyHash must be 28-byte (56-hex) PKH, got "${config.authorityKeyHash}"`,
        );
      }
      this.authorityKeyHash = normalized;
    }
    this.maxEnvelopeBytes =
      config.maxEnvelopeBytes ??
      (this.scheme === "celestia-v1"
        ? DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES
        : DA_TRANSPORT_LIMITS.maxPayloadBytes);
    this.celestiaNamespace = userNamespaceV0(
      config.celestiaNamespaceId ?? Buffer.from("midgard"),
    );
    this.responseGeometry = config.responseGeometry ?? DEFAULT_GEOMETRY;
    this.committeeOutRefs = config.committeeOutRefs;
    this.verifyEmbeddedHeader = config.verifyEmbeddedHeader ?? true;

    if (this.scheme === "committee-v1") {
      this.availabilityChallenge = {
        availabilityChallengePolicyId: (
          config.availabilityChallengePolicyId ?? "33".repeat(28)
        ).toLowerCase(),
        daBondPoolPolicyId: (
          config.daBondPoolPolicyId ?? "44".repeat(28)
        ).toLowerCase(),
        daVerifierScriptHash: this.verifierScriptHash,
        responseGeometry: this.responseGeometry,
        recoverAttestedCommitment: async (headerHash) => {
          const entry = this.stored.get(normalizeHeaderHash(headerHash));
          if (entry?.committeeCommitment === undefined) {
            throw new DaError(
              "not_found",
              `No committee commitment stored for ${headerHash}`,
            );
          }
          return entry.committeeCommitment;
        },
      };
    }
  }

  /** Fault injection: simulate withholding for `headerHash`. */
  withhold(headerHash: string): void {
    this.withheld.add(normalizeHeaderHash(headerHash));
  }

  /** Fault injection: return corrupted bytes on `fetch(headerHash)`. */
  corrupt(headerHash: string, corruptedBytes: Uint8Array): void {
    this.corrupted.set(
      normalizeHeaderHash(headerHash),
      Buffer.from(corruptedBytes),
    );
  }

  /** Clear withholding/corruption for `headerHash`. */
  restore(headerHash: string): void {
    const key = normalizeHeaderHash(headerHash);
    this.withheld.delete(key);
    this.corrupted.delete(key);
  }

  maxPayloadInnerBytes(mode: DaPayloadEmissionMode = "zstd"): number {
    return maxPayloadInnerBytesForEnvelopeLimit(
      this.maxEnvelopeBytes,
      mode,
      this.scheme === "committee-v1",
    );
  }

  async publish(
    input: DaPublishInput,
    opts?: DaPublishOptions,
  ): Promise<DaCommitProof> {
    const aborted = asAbortError(resolveOperationSignal(opts));
    if (aborted !== null) throw aborted;

    const verified = await verifyCandidateEnvelope({
      headerHash: input.headerHash,
      payloadEnvelopeCbor: input.payloadEnvelopeCbor,
      maxEnvelopeBytes: this.maxEnvelopeBytes,
      verifyEmbeddedHeader: this.verifyEmbeddedHeader,
    });
    const headerHash = verified.headerHash;

    if (this.scheme === "celestia-v1") {
      const shareComm = shareCommitmentV0(
        this.celestiaNamespace,
        verified.payloadEnvelopeCbor,
      );
      const height = this.nextCelestiaHeight++;
      const daCommitment = encodeCelestiaDaCommitment(height, shareComm);
      this.stored.set(headerHash, {
        payloadEnvelopeCbor: Buffer.from(verified.payloadEnvelopeCbor),
        daCommitment,
      });
      return {
        scheme: "celestia-v1",
        daCommitment,
        verifierScriptHash: this.verifierScriptHash,
        extraRefInputs: [],
        ...(this.authorityKeyHash === undefined
          ? {}
          : { extraRequiredSigners: [this.authorityKeyHash] }),
        encodeVerifierRedeemer: () =>
          encodeCelestiaDaVerifierRedeemerHex({ headerHash, daCommitment }),
      };
    }

    const commitment = buildCommitteeCommitment({
      deploymentIdentity: this.deploymentIdentity,
      headerHash,
      payload: verified.payloadEnvelopeCbor,
      responseGeometry: this.responseGeometry,
    });
    const daCommitment = committeeCommitmentHash(commitment);
    this.stored.set(headerHash, {
      payloadEnvelopeCbor: Buffer.from(verified.payloadEnvelopeCbor),
      daCommitment,
      committeeCommitment: commitment,
    });
    const daParamsOutRef = this.committeeOutRefs?.daParamsOutRef ?? {
      txHash: "aa".repeat(32),
      outputIndex: 0,
    };
    const poolOutRef = this.committeeOutRefs?.poolOutRef ?? {
      txHash: "bb".repeat(32),
      outputIndex: 0,
    };
    const packedSignatures =
      this.committeeOutRefs?.packedSignatures ?? Buffer.alloc(65);
    return {
      scheme: "committee-v1",
      daCommitment,
      verifierScriptHash: this.verifierScriptHash,
      extraRefInputs: [daParamsOutRef, poolOutRef],
      encodeVerifierRedeemer: (layout) =>
        encodeCommitteeDaVerifierRedeemerHex({
          headerHash,
          daCommitment,
          availabilityCommitment: commitment,
          daParamsRefInputIndex: layout.refInputIndexOf(daParamsOutRef),
          poolRefInputIndex: layout.refInputIndexOf(poolOutRef),
          packedSignatures,
        }),
    };
  }

  async fetch(
    ref: DaBlockRef,
    opts?: DaFetchOptions,
  ): Promise<VerifiedDaBlock> {
    const aborted = asAbortError(resolveOperationSignal(opts));
    if (aborted !== null) throw aborted;

    const headerHash = normalizeHeaderHash(ref.headerHash);
    if (this.withheld.has(headerHash)) {
      throw new DaError(
        "not_found",
        `InMemoryDaBackend withholding payload for ${headerHash}`,
        {
          retryable: true,
          attempts: [
            { source: "in-memory", outcome: "not_found", detail: "withheld" },
          ],
        },
      );
    }

    const entry = this.stored.get(headerHash);
    if (entry === undefined) {
      throw new DaError(
        "not_found",
        `InMemoryDaBackend has no payload for ${headerHash}`,
        {
          retryable: true,
          attempts: [
            { source: "in-memory", outcome: "not_found", detail: "missing" },
          ],
        },
      );
    }

    const candidateBytes =
      this.corrupted.get(headerHash) ?? entry.payloadEnvelopeCbor;

    if (this.scheme === "celestia-v1") {
      const { height, shareCommitment } = decodeCelestiaDaCommitment(
        ref.daCommitment,
      );
      const stored = decodeCelestiaDaCommitment(entry.daCommitment);
      if (height !== stored.height) {
        throw new DaError(
          "not_found",
          `InMemoryDaBackend has no Celestia blob for ${headerHash} at height ${height.toString()}`,
          {
            retryable: true,
            attempts: [
              {
                source: "in-memory",
                outcome: "not_found",
                detail: `stored at height ${stored.height.toString()}, requested ${height.toString()}`,
              },
            ],
          },
        );
      }
      if (candidateBytes.length === 0) {
        throw new DaError(
          "envelope_invalid",
          `InMemoryDaBackend Celestia blob for ${headerHash} is empty`,
          {
            retryable: false,
            attempts: [
              {
                source: "in-memory",
                outcome: "rejected",
                detail: "empty blob",
              },
            ],
          },
        );
      }
      const recomputed = shareCommitmentV0(
        this.celestiaNamespace,
        candidateBytes,
      );
      if (!recomputed.equals(shareCommitment)) {
        throw new DaError(
          "commitment_mismatch",
          `InMemoryDaBackend Celestia share commitment mismatch for ${headerHash}`,
          {
            retryable: false,
            attempts: [
              {
                source: "in-memory",
                outcome: "rejected",
                detail: "share commitment mismatch",
              },
            ],
          },
        );
      }
    } else if (
      !verifyCommitteePayloadBinding({
        deploymentIdentity: this.deploymentIdentity,
        responseGeometry: this.responseGeometry,
        headerHash,
        daCommitment: ref.daCommitment,
        challengeStatus: ref.challengeStatus,
        payload: candidateBytes,
      })
    ) {
      throw new DaError(
        "commitment_mismatch",
        `InMemoryDaBackend Committee commitment mismatch for ${headerHash}`,
        {
          retryable: false,
          attempts: [
            {
              source: "in-memory",
              outcome: "rejected",
              detail: "committee commitment mismatch",
            },
          ],
        },
      );
    }

    const verified = await verifyCandidateEnvelope({
      headerHash,
      payloadEnvelopeCbor: candidateBytes,
      maxEnvelopeBytes: this.maxEnvelopeBytes,
      verifyEmbeddedHeader: this.verifyEmbeddedHeader,
    });

    return {
      headerHash,
      payloadEnvelopeCbor: Buffer.from(verified.payloadEnvelopeCbor),
      payloadInnerCbor: verified.payloadInnerCbor,
      daCommitment: Buffer.from(ref.daCommitment),
      source: "in-memory",
    };
  }

  async preflight(): Promise<DaPreflightReport> {
    return {
      ok: true,
      scheme: this.scheme,
      detail: `InMemoryDaBackend ready (${this.scheme})`,
      metrics: {
        storedCount: this.stored.size,
        maxEnvelopeBytes: this.maxEnvelopeBytes,
      },
    };
  }
}
