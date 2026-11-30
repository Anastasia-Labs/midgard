/**
 * `da-hash-preimage` step-01 submitter.
 *
 * Nothing in the prepared JSON is trusted. Before a transaction is built this module re-derives, from the
 * **on-chain** state-queue block header:
 *
 * - the counted `transactions_root` over the supplied raw PHAS root and the
 *   header's own `l2TransactionCount`, which must equal the committed
 *   `transactionsRoot`; and
 * - the violation itself, by re-running the da-hash-preimage rule over the committed leaf
 *   bytes.
 *
 * A prepared file that claims a violation the chain does not support is
 * therefore rejected locally, before any submission.
 */

export {
  type DaHashPreimageStep01Build,
  parseSubmitDaHashPreimageTxInclusion,
  type SubmitDaHashPreimageStep01CliConfig,
  type SubmitDaHashPreimageStep01Result,
  type SubmitDaHashPreimageTxInclusion,
} from "./submit-da-hash-preimage-step-01.parse-submit-da-hash-preimage-tx-inclusion.js";
export { buildDaHashPreimageStep01 } from "./submit-da-hash-preimage-step-01.submit-da-hash-preimage-step01.js";
export { submitDaHashPreimageStep01FromFiles } from "./submit-da-hash-preimage-step-01.submit-da-hash-preimage-step01-from-files.js";
