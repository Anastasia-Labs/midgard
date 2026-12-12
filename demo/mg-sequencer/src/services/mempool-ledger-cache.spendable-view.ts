/**
 * The admission input check's view of the mempool ledger state,
 * read without the Phase B lock.
 */
import { Effect } from "effect";

import {
  RELOADING_SPENDABLE_VIEW,
  type SpendableView,
  UNKNOWN_SPENDABLE_VIEW,
} from "./admission-input-claims.js";
import type { MempoolLedgerStale } from "./globals.js";
import type { MempoolLedgerState } from "./mempool-ledger-cache.mempool-ledger-cache-service.js";

/**
 * Membership in the cache's working ledger (`state`, the durable ledger with
 * the live patches over it). `state` changes only inside synchronous
 * sections, so a caller that uses the view synchronously never sees half a
 * patch or half a load.
 *
 * - Before `state` is first loaded (`!loaded`): returns `undefined` (cold
 *   test harness only; startup recompute loads the cache before `/submit` is
 *   published on a live node).
 * - While a full reload is queued or in flight (`marked.all || inFlight.all`):
 *   returns `"reloading"` so `/submit` answers retryable 503 for non-pending
 *   inputs instead of failing open into bogus 202 cascades.
 * - While canonical recovery runs (`canonicalSuspended`): keeps the last known
 *   snapshot queryable for present outrefs (`true`) so steady-state L2 traffic
 *   does not take a 503 blackout, while answering `"reloading"` (503) for
 *   absent or stale outrefs — stopping nonexistent/already-rejected inputs from
 *   poisoning `producer` without issuing false 409s for newly landed outputs.
 * - Otherwise: answers `"reloading"` at keys marked stale or being re-read,
 *   and `true` / `false` from `state` elsewhere.
 */
export const makeSpendableView = ({
  pipeline,
  stale,
  current,
}: {
  readonly pipeline: Effect.Effect<{ readonly canonicalSuspended: boolean }>;
  /** The keys writers have marked and the cache has not taken yet. */
  readonly stale: Effect.Effect<MempoolLedgerStale>;
  readonly current: () => {
    readonly state: MempoolLedgerState;
    readonly loaded: boolean;
    /** The marks the cache has taken and is reading again. */
    readonly inFlight: MempoolLedgerStale;
  };
}): Effect.Effect<SpendableView> =>
  Effect.gen(function* () {
    const { canonicalSuspended } = yield* pipeline;
    const marked = yield* stale;
    const { state, loaded, inFlight } = current();
    if (!loaded) return UNKNOWN_SPENDABLE_VIEW;
    if (marked.all || inFlight.all) return RELOADING_SPENDABLE_VIEW;
    if (canonicalSuspended)
      return (outRefHex) =>
        marked.keys.has(outRefHex) ||
        inFlight.keys.has(outRefHex) ||
        state.get(outRefHex) === undefined
          ? "reloading"
          : true;
    return (outRefHex) =>
      marked.keys.has(outRefHex) || inFlight.keys.has(outRefHex)
        ? "reloading"
        : state.get(outRefHex) !== undefined;
  });
