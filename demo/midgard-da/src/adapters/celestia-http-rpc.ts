import { asAbortError, DaError } from "../errors.js";
import type {
  CelestiaGetBlobRequest,
  CelestiaGetBlobResponse,
  CelestiaRpcPort,
  CelestiaSubmitBlobRequest,
} from "../ports.js";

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
  readonly error?: { readonly code?: number; readonly message?: string } | null;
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

const isNotFoundRpcError = (
  method: string,
  error: NonNullable<JsonRpcResponse["error"]>,
): boolean =>
  method === "blob.Get" &&
  error.code !== -32601 &&
  /\bnot\s*found\b/iu.test(error.message ?? "");

export const validateHttpUrl = (raw: string, label: string): string => {
  const trimmed = raw.trim();
  let parsed: URL;
  try {
    parsed = new URL(trimmed);
  } catch (cause) {
    throw new DaError("config", `${label} is not a valid URL: "${trimmed}"`, {
      cause,
    });
  }
  if (parsed.protocol !== "http:" && parsed.protocol !== "https:") {
    throw new DaError(
      "config",
      `${label} must use http:// or https://, got "${trimmed}"`,
    );
  }
  return trimmed;
};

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
    this.url = validateHttpUrl(config.url, "Celestia RPC url");
    this.authToken = config.authToken;
    const timeoutMs = config.timeoutMs ?? DEFAULT_CELESTIA_RPC_TIMEOUT_MS;
    if (!Number.isSafeInteger(timeoutMs) || timeoutMs <= 0) {
      throw new DaError(
        "config",
        `Celestia RPC timeoutMs must be a positive safe integer, got ${String(config.timeoutMs)}`,
      );
    }
    this.defaultTimeoutMs = timeoutMs;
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
    const effectiveSignal = combineSignal(signal, this.defaultTimeoutMs);
    let response: Response;
    try {
      response = await this.fetchImpl(this.url, {
        method: "POST",
        headers,
        body: JSON.stringify({ jsonrpc: "2.0", id, method, params }),
        signal: effectiveSignal,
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
        `Celestia JSON-RPC ${method} returned HTTP status ${response.status.toString()}: ${bodyText}`,
        { retryable: response.status >= 500 || response.status === 429 },
      );
    }
    let parsedRaw: unknown;
    try {
      parsedRaw = await response.json();
    } catch (cause) {
      const abortErr = asAbortError(signal) ?? asAbortError(effectiveSignal);
      if (abortErr !== null) throw abortErr;
      throw new DaError(
        "transport",
        `Celestia JSON-RPC ${method} returned invalid JSON`,
        { retryable: true, cause },
      );
    }
    if (
      parsedRaw === null ||
      typeof parsedRaw !== "object" ||
      Array.isArray(parsedRaw)
    ) {
      throw new DaError(
        "transport",
        `Celestia JSON-RPC ${method} returned non-object JSON response`,
        { retryable: true },
      );
    }
    const parsed = parsedRaw as JsonRpcResponse;
    if (parsed.error !== undefined && parsed.error !== null) {
      const msg = parsed.error.message ?? "unknown JSON-RPC error";
      const notFound = isNotFoundRpcError(method, parsed.error);
      throw new DaError(
        notFound ? "not_found" : "transport",
        `Celestia JSON-RPC ${method} error (${String(parsed.error.code ?? "none")}): ${msg}`,
        { retryable: !notFound && parsed.error.code !== -32601 },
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
    if (
      request.height <= 0n ||
      request.height > BigInt(Number.MAX_SAFE_INTEGER)
    ) {
      throw new DaError(
        "invalid_input",
        `Celestia blob.Get height ${request.height.toString()} is outside safe JSON-RPC integer range`,
      );
    }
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
