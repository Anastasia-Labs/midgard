import type { DaPayloadEmissionMode } from "@al-ft/midgard-core/da-payload-sizing";

import {
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  encodeCelestiaDaVerifierRedeemerHex,
  shareCommitmentV0,
  userNamespaceV0,
  validateUserNamespace,
} from "../engine/celestia-commitment.js";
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

/** Default Celestia single-blob max envelope bytes (1.8 MiB conservative Celestia square limit). */
export const DEFAULT_CELESTIA_MAX_ENVELOPE_BYTES = 1_800_000;

export type CelestiaDaBackendConfig = {
  readonly deploymentIdentity: string;
  readonly verifierScriptHash: string;
  /** Either a 29-byte full v0 namespace OR a 1..10-byte user namespace id. */
  readonly namespace: Uint8Array;
  /** Write (and default read) RPC endpoint. Optional when `readRpcs` is provided for a read-only reader. */
  readonly rpc?: CelestiaRpcPort;
  /**
   * Optional ordered read endpoints for `fetch()` (and read-only `preflight()`).
   * Defaults to `[rpc]`. Uses a sticky preferred endpoint and fails over on
   * transport errors, timeouts, `not_found`, or local share-commitment mismatch.
   */
  readonly readRpcs?: readonly CelestiaRpcPort[];
  readonly maxEnvelopeBytes?: number;
  readonly gasPrice?: number;
  /** Set false only in unit tests that pass synthetic opaque envelopes without DaPayloadV1 headers. */
  readonly verifyEmbeddedHeader?: boolean;
};

const rethrowIfAborted = (
  signal: AbortSignal | undefined,
  error: unknown,
): void => {
  const abortErr = asAbortError(signal);
  if (abortErr !== null) throw abortErr;
  if (error instanceof DaError && error.code === "aborted") throw error;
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
  private readonly rpc?: CelestiaRpcPort;
  private readonly readRpcs: readonly CelestiaRpcPort[];
  private readonly gasPrice?: number;
  private readonly verifyEmbeddedHeader: boolean;
  private preferredReadIndex = 0;

  constructor(config: CelestiaDaBackendConfig) {
    this.deploymentIdentity = config.deploymentIdentity.toLowerCase();
    this.verifierScriptHash = config.verifierScriptHash.toLowerCase();
    this.namespace =
      config.namespace.length === 29
        ? validateUserNamespace(config.namespace)
        : userNamespaceV0(config.namespace);
    this.namespaceBase64 = this.namespace.toString("base64");
    this.rpc = config.rpc;
    const resolvedReads =
      config.readRpcs !== undefined && config.readRpcs.length > 0
        ? [...config.readRpcs]
        : config.rpc !== undefined
          ? [config.rpc]
          : [];
    if (resolvedReads.length === 0) {
      throw new DaError(
        "config",
        "CelestiaDaBackend requires rpc or at least one readRpcs endpoint",
      );
    }
    this.readRpcs = resolvedReads;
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
    if (this.rpc === undefined) {
      throw new DaError(
        "config",
        "CelestiaDaBackend is configured read-only without a write RPC endpoint",
      );
    }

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

  private async fetchFromEndpoint(input: {
    readonly rpc: CelestiaRpcPort;
    readonly source: string;
    readonly headerHash: string;
    readonly height: bigint;
    readonly shareCommitment: Buffer;
    readonly daCommitment: Uint8Array;
    readonly signal?: AbortSignal;
  }): Promise<
    | { readonly ok: true; readonly block: VerifiedDaBlock }
    | {
        readonly ok: false;
        readonly attempt: DaAttemptRecord;
        readonly error: DaError;
      }
  > {
    const {
      rpc,
      source,
      headerHash,
      height,
      shareCommitment,
      daCommitment,
      signal,
    } = input;
    let blob: Awaited<ReturnType<CelestiaRpcPort["getBlob"]>>;
    try {
      blob = await rpc.getBlob(
        {
          height,
          namespaceBase64: this.namespaceBase64,
          commitmentBase64: shareCommitment.toString("base64"),
        },
        signal,
      );
    } catch (cause) {
      rethrowIfAborted(signal, cause);
      const daErr =
        cause instanceof DaError
          ? cause
          : new DaError(
              "transport",
              `Celestia getBlob failed: ${cause instanceof Error ? cause.message : String(cause)}`,
              { retryable: true, cause },
            );
      return {
        ok: false,
        attempt: { source, outcome: "error", detail: daErr.message },
        error: daErr,
      };
    }

    if (blob === null) {
      const detail = `Celestia blob not found at height ${height.toString()}`;
      return {
        ok: false,
        attempt: { source, outcome: "not_found", detail },
        error: new DaError(
          "not_found",
          `Celestia blob not found for header ${headerHash} at height ${height.toString()}`,
          { retryable: true },
        ),
      };
    }

    const rawBytes = Buffer.from(blob.dataBase64, "base64");
    if (rawBytes.length === 0) {
      const detail = "Celestia RPC returned an empty blob payload";
      return {
        ok: false,
        attempt: { source, outcome: "rejected", detail },
        error: new DaError(
          "envelope_invalid",
          `Celestia blob for header ${headerHash} is empty`,
          { retryable: false },
        ),
      };
    }
    if (rawBytes.length > this.maxEnvelopeBytes) {
      const detail = `Celestia blob (${rawBytes.length.toString()} bytes) exceeds maxEnvelopeBytes (${this.maxEnvelopeBytes.toString()})`;
      return {
        ok: false,
        attempt: { source, outcome: "rejected", detail },
        error: new DaError(
          "payload_too_large",
          `Celestia blob for header ${headerHash} exceeds maxEnvelopeBytes (${this.maxEnvelopeBytes.toString()})`,
          { retryable: false },
        ),
      };
    }
    const recomputed = shareCommitmentV0(this.namespace, rawBytes);
    if (!recomputed.equals(shareCommitment)) {
      const detail = `Recomputed share commitment ${recomputed.toString("hex")} does not match expected ${shareCommitment.toString("hex")}`;
      return {
        ok: false,
        attempt: { source, outcome: "rejected", detail },
        error: new DaError(
          "commitment_mismatch",
          `Celestia blob for header ${headerHash} failed local NMT/RFC-6962 share commitment verification`,
          { retryable: false },
        ),
      };
    }

    let verified: Awaited<ReturnType<typeof verifyCandidateEnvelope>>;
    try {
      verified = await verifyCandidateEnvelope({
        headerHash,
        payloadEnvelopeCbor: rawBytes,
        maxEnvelopeBytes: this.maxEnvelopeBytes,
        verifyEmbeddedHeader: this.verifyEmbeddedHeader,
      });
    } catch (cause) {
      const daErr =
        cause instanceof DaError
          ? cause
          : new DaError(
              "envelope_invalid",
              `Celestia envelope verification failed: ${cause instanceof Error ? cause.message : String(cause)}`,
              { retryable: false, cause },
            );
      return {
        ok: false,
        attempt: { source, outcome: "rejected", detail: daErr.message },
        error: daErr,
      };
    }

    return {
      ok: true,
      block: {
        headerHash,
        payloadEnvelopeCbor: verified.payloadEnvelopeCbor,
        payloadInnerCbor: verified.payloadInnerCbor,
        daCommitment: Buffer.from(daCommitment),
        source,
      },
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
    const attempts: DaAttemptRecord[] = [];
    const total = this.readRpcs.length;
    const startIdx = this.preferredReadIndex;
    let lastError: DaError | undefined;
    let lastRetryableError: DaError | undefined;

    for (let step = 0; step < total; step += 1) {
      const idx = (startIdx + step) % total;
      const source =
        total === 1
          ? `celestia:height=${height.toString()}`
          : `celestia[${idx.toString()}]:height=${height.toString()}`;
      const outcome = await this.fetchFromEndpoint({
        rpc: this.readRpcs[idx]!,
        source,
        headerHash,
        height,
        shareCommitment,
        daCommitment: ref.daCommitment,
        ...(signal === undefined ? {} : { signal }),
      });
      if (outcome.ok) {
        this.preferredReadIndex = idx;
        return outcome.block;
      }
      attempts.push(outcome.attempt);
      lastError = outcome.error;
      if (outcome.error.retryable) {
        lastRetryableError = outcome.error;
      }
    }

    const chosen = lastRetryableError ?? lastError!;
    throw new DaError(chosen.code, chosen.message, {
      retryable: chosen.retryable,
      attempts,
      cause: chosen.cause,
    });
  }

  private async probeReadPool(signal?: AbortSignal): Promise<bigint> {
    const total = this.readRpcs.length;
    const startIdx = this.preferredReadIndex;
    let lastError: unknown;
    for (let step = 0; step < total; step += 1) {
      const idx = (startIdx + step) % total;
      try {
        const headHeight =
          await this.readRpcs[idx]!.getNetworkHeadHeight(signal);
        this.preferredReadIndex = idx;
        return headHeight;
      } catch (error) {
        rethrowIfAborted(signal, error);
        lastError = error;
      }
    }
    throw lastError instanceof Error ? lastError : new Error(String(lastError));
  }

  async preflight(opts?: {
    readonly signal?: AbortSignal;
  }): Promise<DaPreflightReport> {
    try {
      let headHeight: bigint;
      if (this.rpc !== undefined) {
        // Publisher mode always verifies the write endpoint required by publish().
        headHeight = await this.rpc.getNetworkHeadHeight(opts?.signal);
        if (!this.readRpcs.includes(this.rpc)) {
          await this.probeReadPool(opts?.signal);
        }
      } else {
        headHeight = await this.probeReadPool(opts?.signal);
      }
      return {
        ok: true,
        scheme: "celestia-v1",
        detail: `Celestia RPC reachable at height ${headHeight.toString()}`,
        metrics: {
          headHeight: headHeight.toString(),
          namespaceHex: this.namespace.toString("hex"),
          maxEnvelopeBytes: this.maxEnvelopeBytes,
          ...(this.readRpcs.length > 1
            ? { readEndpoints: this.readRpcs.length }
            : {}),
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
