import { Clock, Effect } from "effect";

/** A clock that reads `time.ms` and never sleeps. */
export const clockOver = (time: { readonly ms: number }): Clock.Clock => ({
  [Clock.ClockTypeId]: Clock.ClockTypeId,
  unsafeCurrentTimeMillis: () => time.ms,
  currentTimeMillis: Effect.sync(() => time.ms),
  unsafeCurrentTimeNanos: () => BigInt(time.ms) * 1_000_000n,
  currentTimeNanos: Effect.sync(() => BigInt(time.ms) * 1_000_000n),
  sleep: () => Effect.void,
});
