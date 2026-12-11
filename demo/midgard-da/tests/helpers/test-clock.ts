import type { DaTimer } from "../../src/blob-net.js";

type Due = { readonly at: number; readonly fire: () => void };

/** A clock only the test moves. `advance` fires every timer due by then, in
 * the order they fall due, timers set for the same moment in the order they
 * were set. */
export const testClock = () => {
  let now = 0;
  let sequence = 0;
  const due = new Map<number, Due>();
  const onSet = new Set<() => void>();

  const timer: DaTimer = (callback, delayMs) => {
    const id = sequence;
    sequence += 1;
    due.set(id, { at: now + delayMs, fire: callback });
    for (const listener of [...onSet]) {
      listener();
    }
    return () => {
      due.delete(id);
    };
  };

  /** Delays of the timers waiting, from now, in the order they were set. */
  const pending = (): number[] =>
    [...due.values()].map((entry) => entry.at - now);

  return {
    timer,
    pending,
    get now(): number {
      return now;
    },
    advance(ms: number): void {
      const until = now + ms;
      for (;;) {
        let next: [number, Due] | undefined;
        for (const entry of due) {
          if (
            entry[1].at <= until &&
            (next === undefined || entry[1].at < next[1].at)
          ) {
            next = entry;
          }
        }
        if (next === undefined) {
          break;
        }
        due.delete(next[0]);
        now = next[1].at;
        next[1].fire();
      }
      now = until;
    },
    /** Resolves once `count` timers `delayMs` from now are waiting. */
    untilWaiting: (delayMs: number, count = 1) =>
      new Promise<void>((resolve) => {
        const check = () => {
          if (pending().filter((delay) => delay === delayMs).length >= count) {
            onSet.delete(check);
            resolve();
          }
        };
        onSet.add(check);
        check();
      }),
  };
};

export type TestClock = ReturnType<typeof testClock>;
