/**
 * `reference-input-no-idx` evidence builder.
 *
 * It locates a committed transaction that *reads*
 * a reference input whose producing transaction IS committed in the same block,
 * but whose `output_index` is out of range of that producer's outputs, and emits
 * the four submit-step arguments the on-chain chain consumes.
 *
 * The security-grade entry point is
 * {@link prepareReferenceInputNoIdxFromCanonicalEvidence}; each submit step
 * re-derives its commitments from the on-chain header and step datum.
 */

export {
  detectReferenceInputNoIdxViolationsFromTransactions,
  type PreparedReferenceInputNoIdxOutput,
  type PreparedReferenceInputNoIdxTxInclusionJson,
  type ReferenceInputNoIdxDetectedViolation,
  type ReferenceInputNoIdxPreimageEntry,
} from "./prepare-reference-input-no-idx.decode-tx.js";
export { prepareReferenceInputNoIdxFromCanonicalEvidence } from "./prepare-reference-input-no-idx.prepare-reference-input-no-idx-from-node.js";
export { prepareReferenceInputNoIdxFromTransactions } from "./prepare-reference-input-no-idx.prepare-reference-input-no-idx-from-transactions.js";
