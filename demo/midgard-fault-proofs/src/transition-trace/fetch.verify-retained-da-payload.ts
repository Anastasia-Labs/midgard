import * as SDKDa from "@al-ft/midgard-sdk/da";

import type { RetainedDaPayloadVerifier } from "./fetch.admit-retained-da-provenance.js";

/**
 * Accepts a copy only when it decodes into a block view.
 *
 * Every consumer of a fetched payload decodes it first, including the
 * raw-leaf fault-proof families, so no consumer could have used a copy this
 * refuses. It does not tell which block a copy is of: a caller that must
 * know passes a verifier that binds the copy to the block
 * (`retainedDaPayloadCommitmentVerifier`). Root and entry checks stay with
 * the consumers, because the raw-leaf fault-proof families must still receive
 * the honest published copy of a block that is fraudulent in a root.
 */
export const retainedDaBlockViewVerifier: RetainedDaPayloadVerifier = async (
  payloadEnvelopeCbor,
) => {
  // Decoding is a pure function of the served bytes, so any throw is a
  // defect of this copy rather than of the fetch.
  try {
    await SDKDa.decodeDaBlockView(payloadEnvelopeCbor);
  } catch (cause) {
    if (cause instanceof SDKDa.DaPayloadNonCanonicalError) {
      return refuse("payload CBOR is not canonical DaPayloadV1");
    }
    return refuse(`malformed payload: ${String(cause)}`);
  }
  return { ok: true };
};

const refuse = (reason: string) => ({ ok: false as const, reason });

/**
 * Wraps a verifier so a buffer it already accepted is accepted again without
 * re-verifying. A source that ran the verifier returns the very buffer it
 * checked, so the caller's own check of the result costs nothing.
 */
export const rememberingRetainedDaPayloadVerifier = (
  verifier: RetainedDaPayloadVerifier,
): RetainedDaPayloadVerifier => {
  const accepted = new WeakSet<Buffer>();
  return async (payloadEnvelopeCbor) => {
    if (accepted.has(payloadEnvelopeCbor)) return { ok: true };
    const verdict = await verifier(payloadEnvelopeCbor);
    if (verdict.ok) accepted.add(payloadEnvelopeCbor);
    return verdict;
  };
};

/**
 * Accepts exactly the payload an attested availability commitment binds. It
 * remembers what it accepted, so a caller can re-check a source's result for
 * free, which it must: a source may ignore the verifier it was handed.
 */
export const retainedDaPayloadCommitmentVerifier = (
  commitment: SDKDa.DaAvailabilityCommitment,
): RetainedDaPayloadVerifier =>
  rememberingRetainedDaPayloadVerifier(async (payload) =>
    SDKDa.verifyDaAvailabilityPayloadCommitment({ commitment, payload })
      ? { ok: true }
      : refuse("payload does not match the attested commitment"),
  );
