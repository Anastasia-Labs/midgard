import type { CanonicalBlockEvidence } from "./evidence/canonical-block-evidence.js";
import { admitCanonicalEvidenceForProofBuild } from "./evidence/prepare-from-evidence.js";
import { type PreparedReferenceInputNoIdxOutput } from "./prepare-reference-input-no-idx.decode-tx.js";
import { prepareReferenceInputNoIdxFromTransactions } from "./prepare-reference-input-no-idx.prepare-reference-input-no-idx-from-transactions.js";

/** Security-grade builder over one authenticated header/public-DA block. */
export const prepareReferenceInputNoIdxFromCanonicalEvidence = async ({
  evidence,
  badTxId,
  badReferenceInputIndex,
  outputDir,
}: {
  readonly evidence: CanonicalBlockEvidence;
  readonly badTxId?: string;
  readonly badReferenceInputIndex?: string | number;
  readonly outputDir?: string;
}): Promise<PreparedReferenceInputNoIdxOutput> => {
  const admitted = admitCanonicalEvidenceForProofBuild(evidence);
  return await prepareReferenceInputNoIdxFromTransactions({
    headerHash: admitted.headerHash,
    transactions: admitted.transactions,
    expectedTransactionsRoot: admitted.expectedTransactionsRoot,
    ...(badTxId === undefined ? {} : { badTxId }),
    ...(badReferenceInputIndex === undefined ? {} : { badReferenceInputIndex }),
    ...(outputDir === undefined ? {} : { outputDir }),
  });
};
