/**
 * The node's heads: its L1 "now".
 *
 * `l1SlotNow(api)` is the only "now" for an L1 validity decision in the node:
 * the newest tip slot plus the slots elapsed since that tip
 * arrived, never decreasing, from `@al-ft/midgard-l1-follower/heads`, with
 * the elapsed time read from a monotonic clock. A wall clock that runs fast
 * or jumps cannot move it, and a monotonic clock that runs fast only
 * extrapolates across one gap between blocks. The
 * wall clock may still pick `valid_to` for a new tx, never declare anything
 * due, expired or mature.
 *
 * The tip comes from the L1 access the client was built over
 * (`l1-access.ts`): the follower's covered tip in a role process, the
 * node's ledger tip or the external provider's tip in a tool. A client
 * built over no access has no "now"; an emulator client answers with its
 * own exact chain slot.
 */
import {
  isEmulatorProvider,
  type LucidEvolution,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { l1AccessOf, L1SlotUnknownError } from "./l1-access.js";
import { slotToUnixTimeForLucidOrEmulatorFallback } from "./lucid-time.js";

export { L1_TIP_REFRESH_MS, L1SlotUnknownError } from "./l1-access.js";

/**
 * The client's L1 `slotNow`, from the access it was built over. Fails only
 * while that access has read no tip yet. An emulator client answers with its
 * own chain slot; any other client without an access has no "now".
 */
export const l1SlotNow = (
  api: LucidEvolution,
): Effect.Effect<number, L1SlotUnknownError> => {
  const access = l1AccessOf(api);
  if (access !== undefined) return access.slotNow();
  if (isEmulatorProvider(api.config().provider))
    return Effect.sync(() => api.currentSlot());
  return Effect.fail(
    new L1SlotUnknownError({
      message:
        "L1 slot unknown: this Lucid client is not built over an L1 access adapter",
    }),
  );
};

/** The POSIX time (ms) at the start of `l1SlotNow`, for ms-domain bounds. */
export const l1NowUnixTimeMs = (
  api: LucidEvolution,
): Effect.Effect<number, L1SlotUnknownError> =>
  Effect.map(l1SlotNow(api), (slot) =>
    slotToUnixTimeForLucidOrEmulatorFallback(api, slot),
  );
