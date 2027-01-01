import { decodeDaBlob, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";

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

type VerifiedEnvelope = {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Buffer;
};

/** Validate the exact bytes published and fetched. The header is separate
 * from the blobs, bound by the L1 commitment, and checked during replay. */
export const verifyCandidateEnvelope = async (input: {
  readonly headerHash: string;
  readonly payloadEnvelopeCbor: Uint8Array;
  readonly maxEnvelopeBytes: number;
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
  try {
    for (const blob of splitDaBlockBytes(envelopeBuf)) await decodeDaBlob(blob);
  } catch (cause) {
    throw new DaError(
      "envelope_invalid",
      `Invalid DA block bytes: ${String(cause)}`,
      { cause },
    );
  }
  return { headerHash: expectedHeaderHash, payloadEnvelopeCbor: envelopeBuf };
};
