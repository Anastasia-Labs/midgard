import type { DaPayloadEmissionMode } from "@al-ft/midgard-core/da-payload-sizing";

import {
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  shareCommitmentV0,
  userNamespaceV0,
  validateUserNamespace,
} from "../engine/celestia-commitment.js";
import { encodeCelestiaDaVerifierRedeemerHex } from "../engine/committee-commitment.js";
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
import type { CelestiaRpcPort } from "../ports.js";
import type {
  DaBlockRef,
  DaCommitProof,
  DaFetchOptions,
  DaPreflightReport,
  DaPublisher,
  DaPublishInput,
  DaPublishOptions,
  VerifiedDaBlock,
} from "../types.js";

export {
  DEFAULT_CELESTIA_RPC_TIMEOUT_MS,
  HttpCelestiaRpcAdapter,
  type HttpCelestiaRpcConfig,
} from "./celestia-http-rpc.js";

/** Default Celestia single-blob max envelope bytes (1.8 MiB conservative Celestia square limit). */
export const DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES = 1_800_000;

export type CelestiaDaBackendConfig = {
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  /** Either a 29-byte full v0 namespace OR a 1..10-byte user namespace id. */
  readonly namespace: Uint8Array;
  readonly rpc: CelestiaRpcPort;
  readonly maxEnvelopeBytes?: number;
  readonly gasPrice?: number;
  /** Set false only in unit tests that pass synthetic opaque envelopes without DaPayloadV1 headers. */
  readonly verifyEmbeddedHeader?: boolean;
};

/**
 * Native Celestia DA backend (`celestia-v1`) implementing `DaPublisher` & `DaReader`
 * over `CelestiaRpcPort` with local pure-TS NMT/RFC-6962 share-commitment verification.
 * Exposes `availabilityChallenge = undefined`.
 */
export class CelestiaDaBackend implements DaPublisher {
  readonly scheme = "celestia-v1" as const;
  readonly deploymentIdentity: string;
  readonly maxEnvelopeBytes: number;
  readonly availabilityChallenge = undefined;

  private readonly verifierScriptHash: string;
  private readonly namespace: Buffer;
  private readonly namespaceBase64: string;
  private readonly rpc: CelestiaRpcPort;
  private readonly gasPrice?: number;
  private readonly verifyEmbeddedHeader: boolean;

  constructor(config: CelestiaDaBackendConfig) {
    this.deploymentIdentity = config.deploymentIdentity.toLowerCase();
    this.verifierScriptHash = config.verifierScriptHash.toLowerCase();
    this.namespace =
      config.namespace.length === 29
        ? validateUserNamespace(config.namespace)
        : userNamespaceV0(config.namespace);
    this.namespaceBase64 = this.namespace.toString("base64");
    this.rpc = config.rpc;
    this.maxEnvelopeBytes =
      config.maxEnvelopeBytes ?? DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES;
    if (
      !Number.isSafeInteger(this.maxEnvelopeBytes) ||
      this.maxEnvelopeBytes <= 0
    ) {
      throw new DaError(
        "config",
        `Celestia maxEnvelopeBytes must be a positive safe integer`,
      );
    }
    if (
      config.gasPrice !== undefined &&
      (!Number.isFinite(config.gasPrice) || config.gasPrice < 0)
    ) {
      throw new DaError(
        "config",
        `Celestia gasPrice must be finite and non-negative`,
      );
    }
    this.gasPrice = config.gasPrice;
    this.verifyEmbeddedHeader = config.verifyEmbeddedHeader ?? true;
  }

  get namespaceBytes(): Buffer {
    return Buffer.from(this.namespace);
  }

  maxPayloadInnerBytes(mode: DaPayloadEmissionMode = "zstd"): number {
    return maxPayloadInnerBytesForEnvelopeLimit(
      this.maxEnvelopeBytes,
      mode,
      false,
    );
  }

  async publish(
    input: DaPublishInput,
    opts?: DaPublishOptions,
  ): Promise<DaCommitProof> {
    const signal = resolveOperationSignal(opts);
    const aborted = asAbortError(signal);
    if (aborted !== null) throw aborted;

    const verified = await verifyCandidateEnvelope({
      headerHash: input.headerHash,
      payloadEnvelopeCbor: input.payloadEnvelopeCbor,
      maxEnvelopeBytes: this.maxEnvelopeBytes,
      verifyEmbeddedHeader: this.verifyEmbeddedHeader,
    });

    const shareCommitment = shareCommitmentV0(
      this.namespace,
      verified.payloadEnvelopeCbor,
    );
    const height = await this.rpc.submitBlob(
      {
        namespaceBase64: this.namespaceBase64,
        dataBase64: verified.payloadEnvelopeCbor.toString("base64"),
        shareVersion: 0,
        commitmentBase64: shareCommitment.toString("base64"),
        ...(this.gasPrice !== undefined ? { gasPrice: this.gasPrice } : {}),
      },
      signal,
    );
    const daCommitment = encodeCelestiaDaCommitment(height, shareCommitment);
    const verifierScriptHash = this.verifierScriptHash;
    const headerHash = verified.headerHash;
    return {
      scheme: "celestia-v1",
      daCommitment,
      verifierScriptHash,
      extraRefInputs: [],
      encodeVerifierRedeemer: () =>
        encodeCelestiaDaVerifierRedeemerHex({ headerHash, daCommitment }),
    };
  }

  async fetch(
    ref: DaBlockRef,
    opts?: DaFetchOptions,
  ): Promise<VerifiedDaBlock> {
    const signal = resolveOperationSignal(opts);
    const aborted = asAbortError(signal);
    if (aborted !== null) throw aborted;

    const headerHash = normalizeHeaderHash(ref.headerHash);
    const { height, shareCommitment } = decodeCelestiaDaCommitment(
      ref.daCommitment,
    );
    const source = `celestia:height=${height.toString()}`;
    const attempts: DaAttemptRecord[] = [];

    const blob = await this.rpc.getBlob(
      {
        height,
        namespaceBase64: this.namespaceBase64,
        commitmentBase64: shareCommitment.toString("base64"),
      },
      signal,
    );
    if (blob === null) {
      attempts.push({
        source,
        outcome: "not_found",
        detail: `Celestia blob not found at height ${height.toString()}`,
      });
      throw new DaError(
        "not_found",
        `Celestia blob not found for header ${headerHash} at height ${height.toString()}`,
        { retryable: true, attempts },
      );
    }

    const rawBytes = Buffer.from(blob.dataBase64, "base64");
    if (rawBytes.length === 0) {
      attempts.push({
        source,
        outcome: "rejected",
        detail: "Celestia RPC returned an empty blob payload",
      });
      throw new DaError(
        "envelope_invalid",
        `Celestia blob for header ${headerHash} is empty`,
        { retryable: false, attempts },
      );
    }
    if (rawBytes.length > this.maxEnvelopeBytes) {
      attempts.push({
        source,
        outcome: "rejected",
        detail: `Celestia blob (${rawBytes.length.toString()} bytes) exceeds maxEnvelopeBytes (${this.maxEnvelopeBytes.toString()})`,
      });
      throw new DaError(
        "payload_too_large",
        `Celestia blob for header ${headerHash} exceeds maxEnvelopeBytes (${this.maxEnvelopeBytes.toString()})`,
        { retryable: false, attempts },
      );
    }
    const recomputed = shareCommitmentV0(this.namespace, rawBytes);
    if (!recomputed.equals(shareCommitment)) {
      attempts.push({
        source,
        outcome: "rejected",
        detail: `Recomputed share commitment ${recomputed.toString("hex")} does not match expected ${shareCommitment.toString("hex")}`,
      });
      throw new DaError(
        "commitment_mismatch",
        `Celestia blob for header ${headerHash} failed local NMT/RFC-6962 share commitment verification`,
        { retryable: false, attempts },
      );
    }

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
  }

  async preflight(opts?: {
    readonly signal?: AbortSignal;
  }): Promise<DaPreflightReport> {
    try {
      const headHeight = await this.rpc.getNetworkHeadHeight(opts?.signal);
      return {
        ok: true,
        scheme: "celestia-v1",
        detail: `Celestia RPC reachable at height ${headHeight.toString()}`,
        metrics: {
          headHeight: headHeight.toString(),
          namespaceHex: this.namespace.toString("hex"),
          maxEnvelopeBytes: this.maxEnvelopeBytes,
        },
      };
    } catch (error) {
      return {
        ok: false,
        scheme: "celestia-v1",
        detail: `Celestia preflight failed: ${error instanceof Error ? error.message : String(error)}`,
      };
    }
  }
}
