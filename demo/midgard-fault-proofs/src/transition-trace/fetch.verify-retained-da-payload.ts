import { createHash } from "node:crypto";

import * as SDKDa from "@al-ft/midgard-sdk/da";

import type {
  RetainedDaPayloadVerdict,
  RetainedDaPayloadVerifier,
} from "./fetch.admit-retained-da-provenance.js";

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
export const retainedDaBlockViewVerifier = async (
  payloadEnvelopeCbor: Buffer,
  retain?: Parameters<typeof SDKDa.decodeDaBlockView>[1],
): Promise<RetainedDaPayloadVerdict> => {
  // Decoding is a pure function of the served bytes, so any throw is a
  // defect of this copy rather than of the fetch.
  try {
    await SDKDa.decodeDaBlockView(payloadEnvelopeCbor, retain);
  } catch (cause) {
    return refuse(`malformed payload: ${String(cause)}`);
  }
  return { ok: true };
};

const refuse = (reason: string) => ({ ok: false as const, reason });

/** Both callers read or take ownership of the bytes before their first
 * await. Bind the result to that content when a source hands its buffer
 * back. A second hash avoids another commitment build and DA decode. */
export const rememberingRetainedDaPayloadVerifier = (
  verifier: RetainedDaPayloadVerifier,
): RetainedDaPayloadVerifier => {
  const accepted = new WeakMap<Buffer, Buffer>();
  return async (payload) => {
    const digest = createHash("sha256").update(payload).digest();
    if (accepted.get(payload)?.equals(digest)) return { ok: true };
    const verdict = await verifier(payload);
    if (verdict.ok) accepted.set(payload, digest);
    return verdict;
  };
};

/** The caller rechecks the result even if the source ignored the verifier. */
export const retainedDaPayloadCommitmentVerifier = (
  commitment: SDKDa.DaAvailabilityCommitment,
): RetainedDaPayloadVerifier =>
  rememberingRetainedDaPayloadVerifier(async (payload) =>
    SDKDa.verifyDaAvailabilityPayloadCommitment({ commitment, payload })
      ? { ok: true }
      : refuse("payload does not match the attested commitment"),
  );
