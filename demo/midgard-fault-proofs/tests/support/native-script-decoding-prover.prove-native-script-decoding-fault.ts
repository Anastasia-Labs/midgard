/**
 * The `native-script-decoding` proving core: a driver over the per-step
 * submitters.
 *
 * The core drives Init → step-01 → step-02 → OpenSubject → BindDescriptor →
 * (AdvanceOrClose)* → step-04, feeding `nextThreadOutRef` forward.
 *
 * - **Capability-injected.** `deps` carries everything environmental —
 *   signer, chain provider, evidence sources, observations, journal sink,
 *   policy.
 * - **Resumable and idempotent-by-reconstruction** (§7.1). Invoked against
 *   a header whose thread already exists, it locates the thread by asset
 *   name across the six validator addresses, reads the on-chain `StepDatum`,
 *   recovers the position (including mid-loop via the `machine_state_hash`
 *   boundary search against the re-derived plan), and continues.
 * - **Policy as data.** The core enforces whatever
 *   `NativeScriptDecodingProverPolicy` it is handed and hard-codes none
 *   of it. Only the provability classification is non-negotiable:
 *   unprovable corners are refused at the API boundary regardless of
 *   policy.
 * - **Outcome as data:** proven, refused (classification/policy, with the
 *   reason), or stalled (unexpected abort — surfaced loudly, never
 *   silently cancelled; cancellation is its own explicit call,
 *   `buildLinearFaultCancel`).
 */
import { Effect } from "effect";

import { type NativeScriptDecodingFinding } from "../../src/native-script-decoding/finding.js";
import {
  type NativeScriptDecodingProofOutcome,
  type NativeScriptDecodingProverDeps,
} from "./native-script-decoding-prover.locate-native-script-decoding-thread.js";
import { toError } from "./native-script-decoding-prover.remaining-tx-count.js";
import { runNativeScriptDecodingProver } from "./native-script-decoding-prover.run-native-script-decoding-prover.js";

/** The proving core as an Effect, for consumers composing in that idiom. */
export const proveNativeScriptDecodingFault = (
  finding: NativeScriptDecodingFinding,
  deps: NativeScriptDecodingProverDeps,
): Effect.Effect<NativeScriptDecodingProofOutcome, Error> =>
  Effect.tryPromise({
    try: () => runNativeScriptDecodingProver(finding, deps),
    catch: toError,
  });
