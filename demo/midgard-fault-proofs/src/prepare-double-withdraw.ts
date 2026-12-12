/**
 * Security-grade evidence preparation for the same-block `double-withdraw`
 * family. The bare same-outref predicate is deliberately insufficient: a
 * pair is submittable only when both distinct committed leaves are payable.
 */

export { prepareDoubleWithdrawFromCommittedLeaves } from "./prepare-double-withdraw.prepare-double-withdraw-from-committed-leaves.js";
export {
  DOUBLE_WITHDRAW_EVIDENCE_SCHEMA_VERSION,
  type DoubleWithdrawCommittedLeaf,
  DoubleWithdrawRejection,
  type DoubleWithdrawRejectionCode,
  type PreparedDoubleWithdrawInclusion,
  type PreparedDoubleWithdrawOutput,
} from "./prepare-double-withdraw.require-selected-pair.js";
