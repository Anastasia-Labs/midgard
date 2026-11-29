/**
 * `double-spend` evidence builder.
 *
 * This module emits *evidence* — canonical item lists, compact structures and
 * inclusion proofs — and constructs no datum or redeemer. The submitters that
 * consume it also take the disputed transaction's compact CBOR, which this
 * module emits as part of its inclusion argument.
 */

export {
  type DecodedTransactionMaterial,
  deriveL2TransactionSourceCbor,
  encodeL2TransactionSourceValue,
  type FetchLike,
  fetchNodeBlockTransactions,
  type NodeTransactionPayload,
  type PreparedDoubleSpendOutput,
  type PreparedDoubleSpendTx,
  type PrepareDoubleSpendFromFileConfig,
  type PreparedTxInclusionJson,
  type PrepareSampleDoubleSpendConfig,
  readNodeTransactionPayloadsFile,
  type TrieView,
} from "./prepare-double-spend.encode-l2-transaction-source-value.js";
export {
  prepareDoubleSpendFromFile,
  prepareDoubleSpendFromTransactions,
  prepareSampleDoubleSpend,
  requireTransactionsRootMatch,
} from "./prepare-double-spend.prepare-double-spend-from-transactions.js";
export {
  buildTrieView,
  decodeTransactionMaterial,
  makeSampleDoubleSpendTransactions,
  requireProof,
  transactionSourceTrieItem,
} from "./prepare-double-spend.resolve-double-spend-pair.js";
