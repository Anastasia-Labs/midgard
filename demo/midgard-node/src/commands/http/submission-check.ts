/**
 * The check of one `/submit` body: the V1 proof-submission envelope, then
 * `checkSubmittedTransaction` on the transaction it carries; and the same
 * check of a bare transaction, as a peer sends it (`/peer/txs`). Pure
 * functions of the bytes, `SubmissionCheckConfig` (plain data) and the
 * clock, so the submit check workers (`workers/submit-check.ts`) import and
 * run this module as it is, each reading its own clock.
 */
import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import type { PhaseAValidatedTx } from "@al-ft/midgard-validation/types";

import {
  checkSubmittedTransactionWithCandidate,
  type SubmittedTxCheck,
  type SubmittedTxRules,
} from "./transaction-admission.js";

export type SubmissionRefusalReason =
  | "malformed_envelope"
  | "invalid_transaction"
  | "signature_verifier_unavailable";

export type SubmissionCheck =
  | Extract<SubmittedTxCheck, { readonly ok: true }>
  | (Extract<SubmittedTxCheck, { readonly ok: false }> & {
      readonly reason: SubmissionRefusalReason;
    });

export type SubmissionCheckWithCandidate = {
  readonly check: SubmissionCheck;
  readonly phaseACandidate?: PhaseAValidatedTx;
};

/**
 * What the check reads besides the body. Plain data: it is handed to every
 * submit check worker when the worker starts.
 */
export type SubmissionCheckConfig = {
  readonly maxSubmitTxCborBytes: number;
  /** Network, fee rule, consensus profile and L1 slot mapping (`submittedTxRules`),
   * read on the main thread: a worker holds no Lucid. */
  readonly rules: SubmittedTxRules;
};

/** The check configuration of a node configuration and its rules. */
export const submissionCheckConfig = (
  config: { readonly MAX_SUBMIT_TX_CBOR_BYTES: number },
  rules: SubmittedTxRules,
): SubmissionCheckConfig => ({
  maxSubmitTxCborBytes: config.MAX_SUBMIT_TX_CBOR_BYTES,
  rules,
});

/** `checkSubmittedTransactionWithCandidate` on bare transaction bytes, with its reason. */
export const checkTransactionBytesWithCandidate = (
  transactionCbor: Uint8Array,
  config: SubmissionCheckConfig,
  nowMs: number,
): SubmissionCheckWithCandidate => {
  const { check, phaseACandidate } = checkSubmittedTransactionWithCandidate(
    transactionCbor,
    config.maxSubmitTxCborBytes,
    config.rules,
    nowMs,
  );
  if (check.ok)
    return {
      check,
      ...(phaseACandidate === undefined ? {} : { phaseACandidate }),
    };
  // A 503 is the only verdict that is not about the tx: the signature
  // verifier could not answer, and the sender retries.
  return {
    check: {
      ...check,
      reason:
        check.status === 503
          ? "signature_verifier_unavailable"
          : "invalid_transaction",
    },
  };
};

/** `checkSubmittedTransaction` on bare transaction bytes, with its reason. */
export const checkTransactionBytes = (
  transactionCbor: Uint8Array,
  config: SubmissionCheckConfig,
  nowMs: number,
): SubmissionCheck =>
  checkTransactionBytesWithCandidate(transactionCbor, config, nowMs).check;

export const checkSubmissionBodyWithCandidate = (
  body: Uint8Array,
  config: SubmissionCheckConfig,
  nowMs: number,
): SubmissionCheckWithCandidate => {
  let transactionCbor: Uint8Array;
  try {
    transactionCbor = decodeMidgardProofSubmission(body).transactionCbor;
  } catch {
    return {
      check: {
        ok: false,
        reason: "malformed_envelope",
        status: 400,
        body: { error: "Invalid canonical V1 submission envelope" },
        log: ["malformed V1 submission envelope"],
      },
    };
  }
  return checkTransactionBytesWithCandidate(transactionCbor, config, nowMs);
};

export const checkSubmissionBody = (
  body: Uint8Array,
  config: SubmissionCheckConfig,
  nowMs: number,
): SubmissionCheck =>
  checkSubmissionBodyWithCandidate(body, config, nowMs).check;
