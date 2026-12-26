/**
 * The `missing-signature` finding record: the typed
 * CONTRACT between detection and proving. It is the sole input the proving
 * core accepts, and it is deliberately self-contained — everything
 * needed to start (or resume) a thread is derivable from it plus chain
 * state, so the same record drives the watcher's autonomous path and an
 * operator's manual CLI invocation alike.
 */
import type { EventKey } from "@al-ft/midgard-sdk/core";

import { missingSignatureSubmitError } from "./submit-common.js";

/**
 * The provability classification. Both `MissingWitness` and
 * `PresentButInvalid` are provable directly by `step_04` (which verifies
 * Ed25519 signatures for any matching key hash without requiring a vkey
 * preimage); `NotAFault` is refused at the proving core's API boundary.
 */
export const MissingSignatureProvability = Object.freeze({
  /**
   * A required signer has no witness in field 7: provable end-to-end without
   * any verification-key preimage.
   */
  MissingWitness: "missingWitness",
  /**
   * A witness matches the required signer hash but its Ed25519 signature fails
   * verification: also provable directly by `step_04` (as well as
   * `invalidSignature`).
   */
  PresentButInvalid: "presentButInvalid",
  /** Every required signer is validly witnessed — the commitment is honest. */
  NotAFault: "notAFault",
} as const);
export type MissingSignatureProvability =
  (typeof MissingSignatureProvability)[keyof typeof MissingSignatureProvability];

/** The provability classes the proving core accepts. */
export const MISSING_SIGNATURE_PROVABLE_CLASSES: readonly MissingSignatureProvability[] =
  [
    MissingSignatureProvability.MissingWitness,
    MissingSignatureProvability.PresentButInvalid,
  ];

export type MissingSignatureFinding = {
  /** The faulted block's 28-byte header hash, lowercase hex. */
  readonly headerHash: string;
  /** The authenticated block event whose accepted transaction diverged. */
  readonly eventKey: EventKey;
  /** `txHash#index` of the faulted block's state-queue UTxO. */
  readonly fraudulentBlockOutRef: string;
  /** The committed accepted transaction's 32-byte native id, lowercase hex. */
  readonly txId: string;
  /** Canonical compact transaction bytes authenticated by the counted root. */
  readonly nativeTxCompactCbor: string;
  /**
   * The accused required signer's ordinal in body field 4 (fixed 28-byte
   * stride; any one absent signer suffices — detection chooses the first).
   */
  readonly accusedRequiredSignerIndex: bigint;
  /** The accused required signer hash (28 bytes, lowercase hex). */
  readonly accusedRequiredSignerHash: string;
  /**
   * The `witness_set_hash` read off the committed compact structure — the
   * second half of the §2.5 anchor step-01 writes into thread state.
   */
  readonly committedWitnessSetHash: string;
  readonly provability: MissingSignatureProvability;
  /** §6 plan-time estimate of the thread's total L1 transaction count. */
  readonly estimatedThreadTxCount: number;
};

/**
 * The boundary gate plus the record's own structural coherence.
 * Refusals here are classification refusals — no policy can override them.
 */
export const assertMissingSignatureFindingProvable = (
  finding: MissingSignatureFinding,
): void => {
  if (!MISSING_SIGNATURE_PROVABLE_CLASSES.includes(finding.provability)) {
    throw missingSignatureSubmitError(
      `finding class "${finding.provability}" is not provable by this family — it is journaled or routed, never proven here.`,
    );
  }
  if (!/^[0-9a-f]{64}$/u.test(finding.txId)) {
    throw missingSignatureSubmitError(
      "finding txId must be 32 bytes of lowercase hex.",
    );
  }
  if (
    !/^[0-9a-f]+$/u.test(finding.nativeTxCompactCbor) ||
    finding.nativeTxCompactCbor.length % 2 !== 0
  ) {
    throw missingSignatureSubmitError(
      "finding nativeTxCompactCbor must be non-empty lowercase hex.",
    );
  }
  if (!/^[0-9a-f]{56}$/u.test(finding.headerHash)) {
    throw missingSignatureSubmitError(
      "finding headerHash must be 28 bytes of lowercase hex.",
    );
  }
  if (!/^[0-9a-f]{56}$/u.test(finding.accusedRequiredSignerHash)) {
    throw missingSignatureSubmitError(
      "finding accusedRequiredSignerHash must be 28 bytes of lowercase hex.",
    );
  }
  if (!/^[0-9a-f]{64}$/u.test(finding.committedWitnessSetHash)) {
    throw missingSignatureSubmitError(
      "finding committedWitnessSetHash must be 32 bytes of lowercase hex.",
    );
  }
  if (finding.accusedRequiredSignerIndex < 0n) {
    throw missingSignatureSubmitError(
      `accused required-signer ordinal ${finding.accusedRequiredSignerIndex.toString()} is negative — field 4 ordinals abort on-chain outside the domain.`,
    );
  }
};
