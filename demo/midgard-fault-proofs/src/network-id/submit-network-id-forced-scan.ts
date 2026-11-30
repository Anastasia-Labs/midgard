/**
 * The §10 resumable forced outputs scan — one builder for every `forced_scan`
 * action, from the forced door's `Ready` state to step 02's terminal state.
 *
 * Every action re-supplies the same authenticated field-2 opening and the
 * checkpoint bytes whose hash the thread state committed; nothing about the
 * position is asserted by the prover. Each refusal below names the exact check
 * the validator would otherwise abort on, because a fault-proof builder that
 * discovers a mismatch from a `Spend[0] the validator crashed` trace has
 * already burned an unrepeatable computation thread.
 */

export { type SubmitNetworkIdForcedScanParams } from "./submit-network-id-forced-scan.require-scan-state.js";
export { buildNetworkIdForcedScanAction } from "./submit-network-id-forced-scan.submit-network-id-forced-scan-action.js";
