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
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { blake2b } from "@noble/hashes/blake2.js";

import { DaError } from "../errors.js";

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

/**
 * Extract the blake2b-224 header hash directly from canonical inner `DaPayloadV1`
 * Plutus Data CBOR (`Constr(0, [version=1, Constr(0, [header_hash, header, ...])])`),
 * verifying that `block_body.header_hash` matches `blake2b-224(block_body.header)`
 * with zero Lucid dependency and without decoding block events.
 */
export const extractEmbeddedHeaderHash = (innerBytes: Uint8Array): string => {
  const innerHex = Buffer.from(innerBytes).toString("hex");
  const versionField = plutusConstrFieldCbor(innerHex, [0]);
  if (versionField !== "01") {
    throw new DaError(
      "envelope_invalid",
      `Unsupported DaPayload inner schema version field: ${versionField}`,
    );
  }
  const declaredHashCbor = plutusConstrFieldCbor(innerHex, [1, 0]);
  const headerHex = plutusConstrFieldCbor(innerHex, [1, 1]);
  const headerBytes = Buffer.from(headerHex, "hex");
  const computedHash = Buffer.from(
    blake2b(headerBytes, { dkLen: 28 }),
  ).toString("hex");
  if (declaredHashCbor !== `581c${computedHash}`) {
    throw new DaError(
      "envelope_invalid",
      `DaPayload block_body.header_hash (${declaredHashCbor}) does not match blake2b-224(block_body.header) (${computedHash})`,
    );
  }
  return computedHash;
};

export type VerifiedEnvelope = {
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
    : Buffer.from(input.payloadEnvelopeCbor);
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
    payloadEnvelopeCbor: Buffer.from(envelopeBuf),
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
    if (candidate <= maxEnvelopeBytes && envelopeSize <= maxEnvelopeBytes) {
      low = candidate;
    } else {
      high = candidate - 1;
    }
  }
  return low;
};
