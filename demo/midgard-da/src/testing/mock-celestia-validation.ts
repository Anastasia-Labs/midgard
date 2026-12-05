import {
  shareCommitment,
  validateUserNamespace,
} from "../engine/celestia-commitment.js";

const PARSE_ERROR = -32700;
const INVALID_REQUEST = -32600;
export const METHOD_NOT_FOUND = -32601;
const INVALID_PARAMS = -32602;
const APP_ERROR = 1;

const CELESTIA_COMMITMENT_BYTES = 32;
const STRICT_BASE64_RE =
  /^(?:[A-Za-z0-9+/]{4})*(?:[A-Za-z0-9+/]{2}==|[A-Za-z0-9+/]{3}=)?$/u;

export class RpcError extends Error {
  readonly code: number;

  constructor(code: number, message: string) {
    super(message);
    this.name = "RpcError";
    this.code = code;
  }

  static params(message: string): RpcError {
    return new RpcError(INVALID_PARAMS, message);
  }

  static app(message: string): RpcError {
    return new RpcError(APP_ERROR, message);
  }
}

export type DecodedSubmitBlob = {
  readonly namespaceBase64: string;
  readonly data: Buffer;
  readonly shareVersion: 0 | 1;
  readonly commitmentBase64: string;
  readonly signerBase64?: string;
};

const isPlainObject = (value: unknown): value is Record<string, unknown> =>
  value !== null && typeof value === "object" && !Array.isArray(value);

const isUnsignedSafeInt = (value: unknown): value is number =>
  typeof value === "number" && Number.isSafeInteger(value) && value >= 0;

export const expectParams = (
  params: readonly unknown[],
  count: number,
  method: string,
): void => {
  if (params.length !== count) {
    throw RpcError.params(
      `${method}: wrong param count (method takes ${count.toString()}, ${params.length.toString()} given)`,
    );
  }
};

type ParsedJsonRpcEnvelope =
  | {
      readonly ok: true;
      readonly id: unknown;
      readonly method: string;
      readonly params: readonly unknown[];
    }
  | {
      readonly ok: false;
      readonly id: unknown;
      readonly error: RpcError;
    };

export const parseJsonRpcEnvelope = (
  rawBody: Buffer,
): ParsedJsonRpcEnvelope => {
  let envelope: unknown;
  try {
    envelope = JSON.parse(rawBody.toString("utf8"));
  } catch (error) {
    return {
      ok: false,
      id: null,
      error: new RpcError(
        PARSE_ERROR,
        `parse error: ${error instanceof Error ? error.message : String(error)}`,
      ),
    };
  }
  if (!isPlainObject(envelope)) {
    return {
      ok: false,
      id: null,
      error: new RpcError(
        INVALID_REQUEST,
        "request envelope must be a JSON object",
      ),
    };
  }
  const id = envelope.id ?? null;
  if (typeof envelope.method !== "string" || envelope.method.length === 0) {
    return {
      ok: false,
      id,
      error: new RpcError(INVALID_REQUEST, "missing method"),
    };
  }
  if (envelope.params === undefined || envelope.params === null) {
    return { ok: true, id, method: envelope.method, params: [] };
  }
  if (!Array.isArray(envelope.params)) {
    return {
      ok: false,
      id,
      error: new RpcError(INVALID_REQUEST, "params must be a positional array"),
    };
  }
  return { ok: true, id, method: envelope.method, params: envelope.params };
};

const decodeStrictBase64 = (value: unknown, what: string): Buffer => {
  if (typeof value !== "string") {
    throw RpcError.params(`${what} must be a base64 string`);
  }
  if (!STRICT_BASE64_RE.test(value)) {
    throw RpcError.params(`${what} is not valid base64`);
  }
  return Buffer.from(value, "base64");
};

export const decodeNamespace = (value: unknown): Buffer => {
  const bytes = decodeStrictBase64(value, "namespace");
  try {
    return validateUserNamespace(bytes);
  } catch (error) {
    throw RpcError.params(
      error instanceof Error ? error.message : String(error),
    );
  }
};

export const decodeHeight = (value: unknown): bigint => {
  if (!isUnsignedSafeInt(value)) {
    throw RpcError.params("height must be an unsigned integer");
  }
  return BigInt(value);
};

export const decodeCommitment = (value: unknown): Buffer => {
  const bytes = decodeStrictBase64(value, "commitment");
  if (bytes.length !== CELESTIA_COMMITMENT_BYTES) {
    throw RpcError.params(
      `commitment must be ${CELESTIA_COMMITMENT_BYTES.toString()} bytes, got ${bytes.length.toString()}`,
    );
  }
  return bytes;
};

export const checkHeight = (head: bigint, height: bigint): void => {
  if (height <= 0n) {
    throw RpcError.app("height must be greater than zero");
  }
  if (height > head) {
    throw RpcError.app(
      `header: given height ${height.toString()} is from the future, head is ${head.toString()}`,
    );
  }
};

export const decodeBlob = (
  value: unknown,
  position: number,
  maxBlobBytes: number,
): DecodedSubmitBlob => {
  try {
    if (!isPlainObject(value)) {
      throw new Error("must be an object");
    }
    const namespace = decodeNamespace(value.namespace);
    const data = decodeStrictBase64(value.data, "data");
    if (data.length > maxBlobBytes) {
      throw new Error(
        `blob size ${data.length.toString()} exceeds the maximum of ${maxBlobBytes.toString()} bytes`,
      );
    }

    const rawShareVersion = value.share_version;
    if (rawShareVersion !== 0 && rawShareVersion !== 1) {
      throw new Error(`unsupported share_version: ${String(rawShareVersion)}`);
    }

    let signer: Buffer | undefined;
    if (value.signer !== undefined && value.signer !== null) {
      const rawSigner = decodeStrictBase64(value.signer, "signer");
      if (rawSigner.length > 0) signer = rawSigner;
    }

    if (
      value.index !== undefined &&
      value.index !== null &&
      (typeof value.index !== "number" || !Number.isSafeInteger(value.index))
    ) {
      throw new Error("index must be an integer");
    }

    const suppliedCommitment = decodeCommitment(value.commitment);
    const recomputed = shareCommitment(
      namespace,
      data,
      rawShareVersion,
      signer,
    );
    if (!suppliedCommitment.equals(recomputed)) {
      throw new Error(
        `commitment mismatch: supplied ${suppliedCommitment.toString("base64")}, computed ${recomputed.toString("base64")} from namespace and data`,
      );
    }

    return {
      namespaceBase64: namespace.toString("base64"),
      data,
      shareVersion: rawShareVersion,
      commitmentBase64: recomputed.toString("base64"),
      signerBase64: signer?.toString("base64"),
    };
  } catch (error) {
    throw RpcError.params(
      `blob ${position.toString()}: ${error instanceof Error ? error.message : String(error)}`,
    );
  }
};

export const checkSubmitOptions = (value: unknown): void => {
  if (value === null) return;
  if (!isPlainObject(value)) {
    throw RpcError.params("options must be an object or null");
  }

  const readFiniteNumber = (key: string): number | undefined => {
    const raw = value[key];
    if (raw === undefined || raw === null) return undefined;
    if (typeof raw !== "number" || !Number.isFinite(raw)) {
      throw RpcError.params(`options.${key} must be a finite number`);
    }
    return raw;
  };

  const gasPrice = readFiniteNumber("gas_price");
  readFiniteNumber("max_gas_price");

  let isGasPriceSet = false;
  if (value.is_gas_price_set !== undefined && value.is_gas_price_set !== null) {
    if (typeof value.is_gas_price_set !== "boolean") {
      throw RpcError.params("options.is_gas_price_set must be a boolean");
    }
    isGasPriceSet = value.is_gas_price_set;
  }
  if (isGasPriceSet && (gasPrice === undefined || gasPrice < 0)) {
    throw RpcError.params(
      "options.is_gas_price_set is true but gas_price is missing or negative",
    );
  }

  for (const key of ["gas", "tx_priority"] as const) {
    const raw = value[key];
    if (raw !== undefined && raw !== null && !isUnsignedSafeInt(raw)) {
      throw RpcError.params(`options.${key} must be an unsigned integer`);
    }
  }
  for (const key of [
    "key_name",
    "signer_address",
    "fee_granter_address",
  ] as const) {
    const raw = value[key];
    if (raw !== undefined && raw !== null && typeof raw !== "string") {
      throw RpcError.params(`options.${key} must be a string`);
    }
  }
};
