/**
 * Canonical-evidence proof builders.
 *
 * These are the builder entry points of family output 7
 * (`docs/spec/protocol-decisions.md#family-outputs`): they take
 * verified DA block evidence bound to an authenticated L1 observation and
 * nothing else. Each one is fail-closed twice:
 *
 * 1. `assertSecurityGradeEvidenceV1` — no diagnostic or operator-private record
 *    can reach a submittable proof; and
 * 2. `assertTransactionSourceInclusionRootAuthenticated` — the exact
 *    `L2TransactionSourceV1` MPF root the inclusion argument carries must re-commit to the
 *    L1-committed `transactions_root` under `TransactionsV1RootDomain`.
 *
 * The source leaf binds the compact transaction, witness compact, and field
 * length material. Compact-only membership is not admitted as an alternate
 * convention.
 */
import { assertTransactionSourceInclusionRootAuthenticated } from "@al-ft/midgard-sdk/fraud-proof";

import type { Ledger } from "../ledger-store/index.js";
import type { PreparedDoubleSpendOutput } from "../prepare-double-spend.encode-l2-transaction-source-value.js";
import { prepareDoubleSpendFromTransactions } from "../prepare-double-spend.prepare-double-spend-from-transactions.js";
import { prepareInputNoIdxFromCanonicalEvidence } from "../prepare-input-no-idx.prepare-input-no-idx-from-canonical-evidence.js";
import {
  type PreparedInvalidRangeOutput,
  prepareInvalidRangeFromTransactions,
} from "../prepare-invalid-range.js";
import {
  type PreparedInvalidSignatureOutput,
  prepareInvalidSignatureFromTransactions,
} from "../prepare-invalid-signature.js";
import {
  type PreparedMinFeeOutput,
  prepareMinFeeFromTransactions,
} from "../prepare-min-fee.js";
import {
  type PreparedNoReferenceInputOutput,
  prepareNoReferenceInputFromTransactions,
} from "../prepare-no-reference-input.js";
import {
  type PreparedNonExistentInputOutput,
  prepareNonExistentInputFromTransactions,
} from "../prepare-non-existent-input.js";
import {
  type PreparedZeroInputOutput,
  prepareZeroInputFromTransactions,
} from "../prepare-zero-input.js";
import { replayBlockSlot, replayFees } from "./canonical-block-evidence.js";
import {
  blockTransactionsFromCanonicalEvidence,
  type CanonicalBlockEvidence,
} from "./canonical-block-evidence.js";

export type CanonicalEvidenceBuilderInput = {
  readonly evidence: CanonicalBlockEvidence;
  readonly outputDir?: string;
};

/**
 * Shared admission for every canonical-evidence builder. Returns the
 * authenticated transaction material and the L1-committed transactions root the
 * prepared proof must match.
 */
export const admitCanonicalEvidenceForProofBuild = (
  evidence: CanonicalBlockEvidence,
) => {
  const transactions = blockTransactionsFromCanonicalEvidence(evidence);
  assertTransactionSourceInclusionRootAuthenticated(
    evidence.inclusionRootAuthentication,
  );
  return {
    transactions,
    headerHash: evidence.headerHash,
    expectedTransactionsRoot: evidence.header.transactionsRoot,
  };
};

export const prepareDoubleSpendFromCanonicalEvidence = async ({
  evidence,
  tx1Id,
  tx2Id,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly tx1Id?: string;
  readonly tx2Id?: string;
}): Promise<PreparedDoubleSpendOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareDoubleSpendFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(tx1Id === undefined ? {} : { tx1Id }),
    ...(tx2Id === undefined ? {} : { tx2Id }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

export const prepareZeroInputFromCanonicalEvidence = async ({
  evidence,
  txId,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly txId?: string;
}): Promise<PreparedZeroInputOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareZeroInputFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(txId === undefined ? {} : { txId }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

export const prepareInvalidRangeFromCanonicalEvidence = async ({
  evidence,
  txId,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly txId?: string;
}): Promise<PreparedInvalidRangeOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  // Phase B's evaluation slot is header-bound evidence, never an operator
  // parameter: it comes from the same authenticated header the roots do.
  return await prepareInvalidRangeFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    blockSlot: replayBlockSlot(evidence),
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(txId === undefined ? {} : { txId }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

export const prepareInvalidSignatureFromCanonicalEvidence = async ({
  evidence,
  txId,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly txId?: string;
}): Promise<PreparedInvalidSignatureOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareInvalidSignatureFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(txId === undefined ? {} : { txId }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

export const prepareMinFeeFromCanonicalEvidence = async ({
  evidence,
  txId,
  categoryId,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly txId?: string;
  readonly categoryId?: string;
}): Promise<PreparedMinFeeOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareMinFeeFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    minFeeA: replayFees(evidence).minFeeA,
    minFeeB: replayFees(evidence).minFeeB,
    ...(txId === undefined ? {} : { txId }),
    ...(categoryId === undefined ? {} : { categoryId }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

/**
 * Builds a non-existent-input proof solely from admitted block evidence. A
 * non-genesis predecessor ledger is a store ledger, bound to the admitted
 * header's `prev_utxos_root` before any proof is built.
 */
export const prepareNonExistentInputFromCanonicalEvidence = async ({
  evidence,
  prevLedger,
  badTxId,
  badInputIndex,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly prevLedger?: Ledger;
  readonly badTxId?: string;
  readonly badInputIndex?: string | number;
}): Promise<PreparedNonExistentInputOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareNonExistentInputFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    prevUtxosRoot: evidence.header.prevUtxosRoot,
    ...(prevLedger === undefined ? {} : { prevLedger }),
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(badTxId === undefined ? {} : { badTxId }),
    ...(badInputIndex === undefined ? {} : { badInputIndex }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

/**
 * Builds a no-reference-input proof from the same admitted current evidence
 * and predecessor ledger as non-existent-input.
 */
export const prepareNoReferenceInputFromCanonicalEvidence = async ({
  evidence,
  prevLedger,
  badTxId,
  badReferenceInputIndex,
  outputDir,
}: CanonicalEvidenceBuilderInput & {
  readonly prevLedger?: Ledger;
  readonly badTxId?: string;
  readonly badReferenceInputIndex?: string | number;
}): Promise<PreparedNoReferenceInputOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareNoReferenceInputFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    prevUtxosRoot: evidence.header.prevUtxosRoot,
    ...(prevLedger === undefined ? {} : { prevLedger }),
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(badTxId === undefined ? {} : { badTxId }),
    ...(badReferenceInputIndex === undefined ? {} : { badReferenceInputIndex }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};

export { prepareInputNoIdxFromCanonicalEvidence };
