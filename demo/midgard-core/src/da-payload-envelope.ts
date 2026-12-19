import { createHash } from "node:crypto";

import {
  asArray,
  asBigInt,
  asBytes,
  decodeSingleCbor,
  encodeCbor,
} from "./codec/cbor.js";
import {
  compressDaPayloadZstd,
  decompressDaPayloadZstd,
} from "./da-compression.js";
import {
  DA_PAYLOAD_ENVELOPE_VERSION,
  DA_PAYLOAD_INNER_SCHEMA_VERSION,
  DaPayloadContentEncoding,
} from "./da-payload-envelope.constants.js";

export {
  DA_PAYLOAD_ENVELOPE_VERSION,
  DA_PAYLOAD_INNER_SCHEMA_VERSION,
  DaPayloadContentEncoding,
} from "./da-payload-envelope.constants.js";

export type DaPayloadEnvelope = {
  readonly version: typeof DA_PAYLOAD_ENVELOPE_VERSION;
  readonly contentEncoding: DaPayloadContentEncoding;
  readonly innerBytes: number;
  readonly innerSha256: Buffer;
  readonly body: Buffer;
};

type DaPayloadEnvelopeMode = "identity" | "zstd";

export type UnwrappedDaPayload = {
  readonly schemaVersion: typeof DA_PAYLOAD_INNER_SCHEMA_VERSION;
  readonly innerBytes: Buffer;
  readonly storedBytes: Buffer;
  readonly contentEncoding: DaPayloadContentEncoding;
};

type DaPayloadEnvelopeReasonCode =
  | "payload_too_large"
  | "empty_payload"
  | "malformed_envelope"
  | "wrong_envelope_version"
  | "unknown_content_encoding"
  | "declared_inner_too_large"
  | "decompression_failed"
  | "inner_length_mismatch"
  | "inner_hash_mismatch";

export class DaPayloadEnvelopeError extends Error {
  readonly reasonCode: DaPayloadEnvelopeReasonCode;
  readonly cause?: unknown;

  constructor(
    reasonCode: DaPayloadEnvelopeReasonCode,
    message: string,
    options?: { readonly cause?: unknown },
  ) {
    super(message);
    this.name = "DaPayloadEnvelopeError";
    this.reasonCode = reasonCode;
    if (options?.cause !== undefined) {
      this.cause = options.cause;
    }
  }
}

const fail = (
  reasonCode: DaPayloadEnvelopeReasonCode,
  message: string,
  options?: { readonly cause?: unknown },
): never => {
  throw new DaPayloadEnvelopeError(reasonCode, message, options);
};

const exactSafePositiveNumber = (value: unknown, fieldName: string): number => {
  const parsed = asBigInt(value, fieldName);
  if (parsed <= 0n || parsed > BigInt(Number.MAX_SAFE_INTEGER)) {
    return fail(
      "declared_inner_too_large",
      `${fieldName} must be a positive safe integer`,
    );
  }
  return Number(parsed);
};

const hash = (bytes: Uint8Array): Buffer =>
  createHash("sha256").update(bytes).digest();

const asBufferView = (bytes: Uint8Array): Buffer =>
  Buffer.isBuffer(bytes)
    ? bytes
    : Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

export const encodeDaPayloadEnvelope = (envelope: DaPayloadEnvelope): Buffer =>
  encodeCbor([
    BigInt(envelope.version),
    BigInt(envelope.contentEncoding),
    BigInt(envelope.innerBytes),
    envelope.innerSha256,
    envelope.body,
  ]);

export const decodeDaPayloadEnvelope = (
  bytes: Uint8Array,
): DaPayloadEnvelope => {
  let decoded: unknown;
  try {
    decoded = decodeSingleCbor(bytes);
  } catch (cause) {
    return fail("malformed_envelope", "failed to decode DA payload envelope", {
      cause,
    });
  }
  let fields: unknown[];
  try {
    fields = asArray(decoded, "DaPayloadEnvelopeV1");
  } catch (cause) {
    return fail("malformed_envelope", "DA payload envelope must be an array", {
      cause,
    });
  }
  if (fields.length !== 5) {
    return fail(
      "malformed_envelope",
      `DA payload envelope must contain 5 fields, got ${fields.length.toString()}`,
    );
  }
  try {
    const version = Number(asBigInt(fields[0], "envelope.version"));
    if (version !== DA_PAYLOAD_ENVELOPE_VERSION) {
      return fail(
        "wrong_envelope_version",
        `expected DA payload envelope version 1, got ${version.toString()}`,
      );
    }
    const contentEncoding = Number(
      asBigInt(fields[1], "envelope.content_encoding"),
    );
    if (
      contentEncoding !== DaPayloadContentEncoding.identity &&
      contentEncoding !== DaPayloadContentEncoding.zstd
    ) {
      return fail(
        "unknown_content_encoding",
        `unknown DA payload content encoding ${contentEncoding.toString()}`,
      );
    }
    const innerBytes = exactSafePositiveNumber(
      fields[2],
      "envelope.inner_bytes",
    );
    const innerSha256 = asBufferView(
      asBytes(fields[3], "envelope.inner_sha256"),
    );
    if (innerSha256.length !== 32) {
      return fail(
        "malformed_envelope",
        `envelope.inner_sha256 must be 32 bytes, got ${innerSha256.length.toString()}`,
      );
    }
    const body = asBufferView(asBytes(fields[4], "envelope.body"));
    return {
      version: DA_PAYLOAD_ENVELOPE_VERSION,
      contentEncoding,
      innerBytes,
      innerSha256,
      body,
    };
  } catch (cause) {
    if (cause instanceof DaPayloadEnvelopeError) {
      throw cause;
    }
    return fail("malformed_envelope", "DA payload envelope is not canonical", {
      cause,
    });
  }
};

export const wrapDaPayload = async (
  innerBytes: Uint8Array,
  {
    mode,
    zstdLevel = 3,
  }: {
    readonly mode: DaPayloadEnvelopeMode;
    readonly zstdLevel?: number;
  },
): Promise<Buffer> => {
  const inner = asBufferView(innerBytes);
  if (inner.length === 0) {
    return fail("empty_payload", "cannot wrap an empty DA payload");
  }
  const contentEncoding =
    mode === "identity"
      ? DaPayloadContentEncoding.identity
      : DaPayloadContentEncoding.zstd;
  const body =
    mode === "identity" ? inner : await compressDaPayloadZstd(inner, zstdLevel);
  return encodeDaPayloadEnvelope({
    version: DA_PAYLOAD_ENVELOPE_VERSION,
    contentEncoding,
    innerBytes: inner.length,
    innerSha256: hash(inner),
    body,
  });
};

export const unwrapDaPayload = async (
  bytes: Uint8Array,
  {
    maxPayloadBytes,
    decompress = decompressDaPayloadZstd,
  }: {
    readonly maxPayloadBytes: number;
    readonly decompress?: (
      bytes: Uint8Array,
      maxOutputLength: number,
    ) => Promise<Buffer>;
  },
): Promise<UnwrappedDaPayload> => {
  const storedBytes = asBufferView(bytes);
  if (storedBytes.length === 0) {
    return fail("empty_payload", "DA payload is empty");
  }
  if (storedBytes.length > maxPayloadBytes) {
    return fail(
      "payload_too_large",
      `DA payload bytes ${storedBytes.length.toString()} exceed ${maxPayloadBytes.toString()}`,
    );
  }
  const envelope = decodeDaPayloadEnvelope(storedBytes);
  if (envelope.innerBytes > maxPayloadBytes) {
    return fail(
      "declared_inner_too_large",
      `declared inner bytes ${envelope.innerBytes.toString()} exceed ${maxPayloadBytes.toString()}`,
    );
  }
  let innerBytes: Buffer;
  if (envelope.contentEncoding === DaPayloadContentEncoding.identity) {
    innerBytes = envelope.body;
  } else {
    try {
      innerBytes = await decompress(envelope.body, envelope.innerBytes);
    } catch (cause) {
      return fail(
        "decompression_failed",
        "zstd DA payload decompression failed within declared output limit",
        { cause },
      );
    }
  }
  if (innerBytes.length !== envelope.innerBytes) {
    return fail(
      "inner_length_mismatch",
      `DA payload inner length ${innerBytes.length.toString()} does not match declared ${envelope.innerBytes.toString()}`,
    );
  }
  if (!hash(innerBytes).equals(envelope.innerSha256)) {
    return fail("inner_hash_mismatch", "DA payload inner SHA-256 mismatch");
  }
  return {
    schemaVersion: DA_PAYLOAD_INNER_SCHEMA_VERSION,
    innerBytes,
    storedBytes,
    contentEncoding: envelope.contentEncoding,
  };
};
