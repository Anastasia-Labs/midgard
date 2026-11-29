/**
 * `input-no-idx` step-04 submitter.
 *
 * Finalizes the proof: burns the computation thread, mints the permanent
 * fraud-proof token and locks it at the always-fails fraud-proof address.
 *
 * The redeemer carries a `FieldOpening` over §2.5 field **2**, and the door's
 * authenticated item count is the output count the out-of-range verdict rests
 * on (§5.2). Thread state carries that transaction's `producing_tx_id`, which
 * is why this builder takes the producing transaction's compact CBOR.
 *
 * Nothing in the prepared file is trusted. The complete outputs preimage is
 * re-encoded with the canonical `encode_midgard_tx_output` twin and checked
 * against the commitment the producing transaction carries *at field 2*; the rule
 * itself is then re-run locally (`bad_input_output_index >= |outputs|`), so a
 * thread whose challenged index exists in its producing transaction cannot be
 * finalized off-chain either.
 */

export {
  parseSubmitInputNoIdxOutputsPreimage,
  type SubmitInputNoIdxOutputsPreimage,
  type SubmitInputNoIdxStep04CliConfig,
  type SubmitInputNoIdxStep04Result,
} from "./submit-input-no-idx-step-04.make-input-no-idx-step04-spend-redeemer.js";
export { buildInputNoIdxStep04 } from "./submit-input-no-idx-step-04.submit-input-no-idx-step04.js";
export { submitInputNoIdxStep04FromFiles } from "./submit-input-no-idx-step-04.submit-input-no-idx-step04-from-files.js";
