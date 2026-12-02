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
import { asAbortError, type DaAttemptRecord, DaError } from "../errors.js";
import type {
  CelestiaGetBlobRequest,
  CelestiaGetBlobResponse,
  CelestiaRpcPort,
  CelestiaSubmitBlobRequest,
} from "../ports.js";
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
/** Default Celestia JSON-RPC timeout (blob.Submit blocks until inclusion). */
export const DEFAULT_CELESTIA_RPC_TIMEOUT_MS = 60_000;

export type HttpCelestiaRpcConfig = {
  readonly url: string;
  readonly authToken?: string;
  readonly timeoutMs?: number;
  readonly fetchImpl?: typeof globalThis.fetch;
};

type JsonRpcResponse = {
  readonly jsonrpc?: string;
  readonly id?: unknown;
  readonly result?: unknown;
  readonly error?: { readonly code?: number; readonly message?: string };
};

const combineSignal = (
  signal: AbortSignal | undefined,
  timeoutMs: number,
): AbortSignal => {
  const timeoutSignal = AbortSignal.timeout(timeoutMs);
  return signal === undefined
    ? timeoutSignal
    : AbortSignal.any([signal, timeoutSignal]);
};

const isNotFoundRpcMessage = (message: string): boolean =>
  /not\s*found|blob:\s*not\s*found|datastore:\s*key\s*not\s*found/iu.test(
    message,
  );

/**
 * Native Node `fetch` JSON-RPC 2.0 client for `celestia-node` OpenRPC v0.34.4
 * (`blob.Submit`, `blob.Get`, `header.NetworkHead`).
 */
export class HttpCelestiaRpcAdapter implements CelestiaRpcPort {
  private readonly url: string;
  private readonly authToken?: string;
  private readonly defaultTimeoutMs: number;
  private readonly fetchImpl: typeof globalThis.fetch;
  private nextId = 1;

  constructor(config: HttpCelestiaRpcConfig) {
    if (
      !config.url.startsWith("http://") &&
      !config.url.startsWith("https://")
    ) {
      throw new DaError(
        "config",
        `Celestia RPC url must start with http:// or https://, got "${config.url}"`,
      );
    }
    this.url = config.url;
    this.authToken = config.authToken;
    this.defaultTimeoutMs = config.timeoutMs ?? DEFAULT_CELESTIA_RPC_TIMEOUT_MS;
    this.fetchImpl = config.fetchImpl ?? globalThis.fetch;
  }

  private async rpcCall(
    method: string,
    params: readonly unknown[],
    signal?: AbortSignal,
  ): Promise<unknown> {
    const aborted = asAbortError(signal);
    if (aborted !== null) throw aborted;
    const id = this.nextId++;
    const headers: Record<string, string> = {
      "content-type": "application/json",
    };
    if (this.authToken !== undefined && this.authToken.length > 0) {
      headers.authorization = `Bearer ${this.authToken}`;
    }
    let response: Response;
    try {
      response = await this.fetchImpl(this.url, {
        method: "POST",
        headers,
        body: JSON.stringify({ jsonrpc: "2.0", id, method, params }),
        signal: combineSignal(signal, this.defaultTimeoutMs),
      });
    } catch (cause) {
      const abortErr = asAbortError(signal);
      if (abortErr !== null) throw abortErr;
      const isTimeout = cause instanceof Error && cause.name === "TimeoutError";
      throw new DaError(
        isTimeout ? "timeout" : "transport",
        `Celestia JSON-RPC ${method} failed: ${cause instanceof Error ? cause.message : String(cause)}`,
        { retryable: true, cause },
      );
    }
    if (!response.ok) {
      const bodyText = await response.text().catch(() => "");
      throw new DaError(
        "transport",
        `Celestia JSON-RPC ${method} returned HTTP ${response.status.toString()}: ${bodyText}`,
        { retryable: response.status >= 500 || response.status === 429 },
      );
    }
    let parsed: JsonRpcResponse;
    try {
      parsed = (await response.json()) as JsonRpcResponse;
    } catch (cause) {
      throw new DaError(
        "transport",
        `Celestia JSON-RPC ${method} returned invalid JSON`,
        { retryable: true, cause },
      );
    }
    if (parsed.error !== undefined) {
      const msg = parsed.error.message ?? "unknown JSON-RPC error";
      throw new DaError(
        isNotFoundRpcMessage(msg) ? "not_found" : "transport",
        `Celestia JSON-RPC ${method} error (${String(parsed.error.code ?? "none")}): ${msg}`,
        { retryable: !isNotFoundRpcMessage(msg) },
      );
    }
    return parsed.result;
  }

  async submitBlob(
    request: CelestiaSubmitBlobRequest,
    signal?: AbortSignal,
  ): Promise<bigint> {
    const options =
      request.gasPrice !== undefined
        ? { gas_price: request.gasPrice, is_gas_price_set: true }
        : {};
    const result = await this.rpcCall(
      "blob.Submit",
      [
        [
          {
            namespace: request.namespaceBase64,
            data: request.dataBase64,
            share_version: request.shareVersion,
            commitment: request.commitmentBase64,
            index: -1,
          },
        ],
        options,
      ],
      signal,
    );
    const height =
      typeof result === "number" && Number.isSafeInteger(result)
        ? BigInt(result)
        : typeof result === "string" && /^\d+$/u.test(result)
          ? BigInt(result)
          : undefined;
    if (height === undefined || height <= 0n) {
      throw new DaError(
        "transport",
        `Celestia blob.Submit returned invalid height: ${JSON.stringify(result)}`,
      );
    }
    return height;
  }

  async getBlob(
    request: CelestiaGetBlobRequest,
    signal?: AbortSignal,
  ): Promise<CelestiaGetBlobResponse | null> {
    let result: unknown;
    try {
      result = await this.rpcCall(
        "blob.Get",
        [
          Number(request.height),
          request.namespaceBase64,
          request.commitmentBase64,
        ],
        signal,
      );
    } catch (error) {
      if (error instanceof DaError && error.code === "not_found") return null;
      throw error;
    }
    if (result === null || result === undefined || typeof result !== "object") {
      return null;
    }
    const obj = result as Record<string, unknown>;
    if (typeof obj.data !== "string") {
      throw new DaError(
        "transport",
        "Celestia blob.Get response missing base64 data field",
      );
    }
    return {
      dataBase64: obj.data,
      namespaceBase64:
        typeof obj.namespace === "string" ? obj.namespace : undefined,
      commitmentBase64:
        typeof obj.commitment === "string" ? obj.commitment : undefined,
      shareVersion:
        typeof obj.share_version === "number" ? obj.share_version : undefined,
    };
  }

  async getNetworkHeadHeight(signal?: AbortSignal): Promise<bigint> {
    const result = await this.rpcCall("header.NetworkHead", [], signal);
    const headerObj =
      result !== null &&
      typeof result === "object" &&
      "header" in result &&
      (result as { header?: unknown }).header !== null &&
      typeof (result as { header?: unknown }).header === "object"
        ? (result as { header: Record<string, unknown> }).header
        : undefined;
    const rawHeight = headerObj?.height;
    const height =
      typeof rawHeight === "string" && /^\d+$/u.test(rawHeight)
        ? BigInt(rawHeight)
        : typeof rawHeight === "number" && Number.isSafeInteger(rawHeight)
          ? BigInt(rawHeight)
          : undefined;
    if (height === undefined || height < 0n) {
      throw new DaError(
        "transport",
        `Celestia header.NetworkHead returned invalid height: ${JSON.stringify(result)}`,
      );
    }
    return height;
  }
}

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
    const aborted = asAbortError(opts?.signal);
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
      opts?.signal,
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
    const aborted = asAbortError(opts?.signal);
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
      opts?.signal,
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
