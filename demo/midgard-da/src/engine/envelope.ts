import {
  DaPayloadEnvelopeError,
  unwrapDaPayload,
} from "@al-ft/midgard-core/da-payload-envelope";
import {
  type DaPayloadEmissionMode,
  daPayloadEnvelopeEncodedSize,
  maxDaPayloadInnerBytes,
  zstdCompressBound,
} from "@al-ft/midgard-core/da-payload-sizing";
import { blake2b } from "@noble/hashes/blake2.js";

import { DaError } from "../errors.js";
import { enterPlutusConstr0, skipCborItem } from "./plutus-data.js";

const HASH_28_HEX = /^[0-9a-f]{56}$/u;

export const normalizeHeaderHash = (headerHash: string): string => {
  const lowered = headerHash.toLowerCase();
  if (!HASH_28_HEX.test(lowered)) {
    throw new DaError(
      "invalid_input",
      `Expected 28-byte hex headerHash, got "${headerHash}"`,
    );
  }
  return lowered;
};

export const normalizeOptionalAuthorityKeyHash = (
  authorityKeyHash: string | undefined,
): string | undefined => {
  if (authorityKeyHash === undefined) return undefined;
  const normalized = authorityKeyHash.trim().toLowerCase();
  if (!HASH_28_HEX.test(normalized)) {
    throw new DaError(
      "config",
      `Celestia authorityKeyHash must be 28-byte (56-hex) PKH, got "${authorityKeyHash}"`,
    );
  }
  return normalized;
};

/**
 * Extract the blake2b-224 header hash directly from canonical inner `DaPayloadV1`
 * Plutus Data CBOR (`Constr(0, [version=1, Constr(0, [header_hash, header, ...])])`),
 * verifying that `block_body.header_hash` matches `blake2b-224(block_body.header)`
 * with zero Lucid dependency, zero hex round-trips, and O(header size) work.
 */
export const extractEmbeddedHeaderHash = (innerBytes: Uint8Array): string => {
  let declaredHashBytes: Uint8Array;
  let headerSlice: Uint8Array;
  try {
    const outer = enterPlutusConstr0(innerBytes, 0);
    if (outer.length !== null && outer.length < 2) {
      throw new RangeError("DaPayloadV1 has fewer than 2 fields");
    }
    const versionEnd = skipCborItem(innerBytes, outer.fieldsOffset);
    if (
      versionEnd !== outer.fieldsOffset + 1 ||
      innerBytes[outer.fieldsOffset] !== 0x01
    ) {
      throw new DaError(
        "envelope_invalid",
        `Unsupported DaPayload inner schema version field`,
      );
    }
    const body = enterPlutusConstr0(innerBytes, versionEnd);
    if (body.length !== null && body.length < 2) {
      throw new RangeError("DaPayloadV1 block_body has fewer than 2 fields");
    }
    const hashStart = body.fieldsOffset;
    const hashEnd = skipCborItem(innerBytes, hashStart);
    if (
      hashEnd - hashStart !== 30 ||
      innerBytes[hashStart] !== 0x58 ||
      innerBytes[hashStart + 1] !== 0x1c
    ) {
      throw new DaError(
        "envelope_invalid",
        "DaPayload block_body.header_hash is not a 28-byte CBOR byte string",
      );
    }
    declaredHashBytes = innerBytes.subarray(hashStart + 2, hashEnd);
    const headerStart = hashEnd;
    const headerEnd = skipCborItem(innerBytes, headerStart);
    headerSlice = innerBytes.subarray(headerStart, headerEnd);
  } catch (cause) {
    if (cause instanceof DaError) throw cause;
    throw new DaError(
      "envelope_invalid",
      `Malformed DaPayloadV1 inner Plutus Data CBOR: ${cause instanceof Error ? cause.message : String(cause)}`,
      { cause },
    );
  }
  const computedHash = Buffer.from(blake2b(headerSlice, { dkLen: 28 }));
  if (!computedHash.equals(declaredHashBytes)) {
    throw new DaError(
      "envelope_invalid",
      `DaPayload block_body.header_hash (${Buffer.from(declaredHashBytes).toString("hex")}) does not match blake2b-224(block_body.header) (${computedHash.toString("hex")})`,
    );
  }
  return computedHash.toString("hex");
};

type VerifiedEnvelope = {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Buffer;
  readonly payloadInnerCbor: Buffer;
};

/**
 * Fail-closed DA envelope verification shared by every DA backend (`publish`
 * and `fetch`). Unwraps `DaPayloadEnvelopeV1`, enforces `maxEnvelopeBytes` and
 * SHA-256 inner integrity, and optionally binds the embedded `HeaderV1` hash
 * to `expectedHeaderHash`.
 */
export const verifyCandidateEnvelope = async (input: {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Uint8Array;
  readonly maxEnvelopeBytes: number;
  readonly verifyEmbeddedHeader?: boolean;
}): Promise<VerifiedEnvelope> => {
  const expectedHeaderHash = normalizeHeaderHash(input.headerHash);
  const envelopeBuf = Buffer.isBuffer(input.payloadEnvelopeCbor)
    ? input.payloadEnvelopeCbor
    : Buffer.from(
        input.payloadEnvelopeCbor.buffer,
        input.payloadEnvelopeCbor.byteOffset,
        input.payloadEnvelopeCbor.byteLength,
      );
  if (envelopeBuf.length === 0) {
    throw new DaError("envelope_invalid", "DA payload envelope is empty");
  }
  if (envelopeBuf.length > input.maxEnvelopeBytes) {
    throw new DaError(
      "payload_too_large",
      `DA payload envelope (${envelopeBuf.length.toString()} bytes) exceeds backend maxEnvelopeBytes (${input.maxEnvelopeBytes.toString()})`,
    );
  }
  let unwrapped: Awaited<ReturnType<typeof unwrapDaPayload>>;
  try {
    unwrapped = await unwrapDaPayload(envelopeBuf, {
      maxPayloadBytes: input.maxEnvelopeBytes,
    });
  } catch (cause) {
    if (cause instanceof DaPayloadEnvelopeError) {
      throw new DaError(
        cause.reasonCode === "payload_too_large" ||
        cause.reasonCode === "declared_inner_too_large"
          ? "payload_too_large"
          : "envelope_invalid",
        `DA payload envelope verification failed (${cause.reasonCode}): ${cause.message}`,
        { cause },
      );
    }
    throw new DaError(
      "envelope_invalid",
      `DA payload envelope verification failed: ${cause instanceof Error ? cause.message : String(cause)}`,
      { cause },
    );
  }
  if (input.verifyEmbeddedHeader !== false) {
    let embeddedHeaderHash: string;
    try {
      embeddedHeaderHash = extractEmbeddedHeaderHash(unwrapped.innerBytes);
    } catch (cause) {
      if (cause instanceof DaError) throw cause;
      throw new DaError(
        "envelope_invalid",
        `DA payload inner bytes do not carry a valid DaPayloadV1 header: ${cause instanceof Error ? cause.message : String(cause)}`,
        { cause },
      );
    }
    if (embeddedHeaderHash !== expectedHeaderHash) {
      throw new DaError(
        "envelope_invalid",
        `DA payload embedded header hash ${embeddedHeaderHash} does not match expected ${expectedHeaderHash}`,
      );
    }
  }
  return {
    headerHash: expectedHeaderHash,
    payloadEnvelopeCbor: envelopeBuf,
    payloadInnerCbor: unwrapped.innerBytes,
  };
};

/**
 * Maximum inner `DaPayloadV1` byte length whose worst-case wrapped envelope
 * fits within `maxEnvelopeBytes` for a given emission mode.
 */
export const maxPayloadInnerBytesForEnvelopeLimit = (
  maxEnvelopeBytes: number,
  mode: DaPayloadEmissionMode = "zstd",
  includeCommitteeInlineFrameOverhead = false,
): number => {
  if (includeCommitteeInlineFrameOverhead) {
    return maxDaPayloadInnerBytes(mode, maxEnvelopeBytes);
  }
  if (!Number.isSafeInteger(maxEnvelopeBytes) || maxEnvelopeBytes <= 0) {
    throw new DaError(
      "config",
      `maxEnvelopeBytes must be a positive safe integer, got ${String(maxEnvelopeBytes)}`,
    );
  }
  let low = 0;
  let high = maxEnvelopeBytes;
  while (low < high) {
    const candidate = Math.ceil((low + high) / 2);
    const bodyBytes =
      mode === "identity" ? candidate : zstdCompressBound(candidate);
    const envelopeSize = daPayloadEnvelopeEncodedSize({
      innerBytes: candidate,
      bodyBytes,
    });
    if (envelopeSize <= maxEnvelopeBytes) {
      low = candidate;
    } else {
      high = candidate - 1;
    }
  }
  return low;
};
