/**
 * `double-spend` step-04 submitter — opens tx2's spend-input field and concludes
 * the proof.
 *
 * Like step-03, the redeemer carries `tx2_spend_inputs_opening`, and §8's
 * carriage ladder decides whether anything is published at all. Thread state
 * carries `verified_tx2_id`, the §2.5 anchor.
 */

export { buildStep04 } from "./submit-step-04.submit-step04.js";
