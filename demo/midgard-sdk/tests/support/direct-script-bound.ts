import type { DirectScriptBound } from "../../src/fraud-proof/direct-script-derivation.js";
import {
  PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE,
  PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
  PROOF_THREAD_SOURCE_KIND_ACCEPTED,
  PROOF_THREAD_SOURCE_KIND_FORCED,
} from "../../src/fraud-proof/proof-thread-substrate.js";
import type { RejectionReason } from "../../src/rejection-reason.js";

export const hex = (byte: number, length: number) =>
  byte.toString(16).padStart(2, "0").repeat(length);

export const directScriptBound = (
  reason: RejectionReason | null,
): DirectScriptBound => ({
  subject: {
    version: 1n,
    direction:
      reason === null
        ? PROOF_THREAD_DIRECTION_WRONGFUL_ACCEPTANCE
        : PROOF_THREAD_DIRECTION_WRONGFUL_REJECTION,
    source_kind:
      reason === null
        ? PROOF_THREAD_SOURCE_KIND_ACCEPTED
        : PROOF_THREAD_SOURCE_KIND_FORCED,
    transaction_id: hex(4, 32),
    source_key: reason === null ? "" : hex(5, 36),
    rejection_reason: reason,
  },
  compact_cbor: hex(8, 5),
  network_order_context: { body_network_mismatch: false },
  event_pre_root: hex(9, 32),
});
