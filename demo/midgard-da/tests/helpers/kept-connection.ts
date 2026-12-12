import type { Connection } from "@libp2p/interface";

import type { DaKeptConnectionEvent, DaTimer } from "../../src/blob-net.js";

/** A timer the test fires by hand. */
export const handTimer = () => {
  const set: { delayMs: number; fire: () => void; cancelled: boolean }[] = [];
  let onSet: (() => void) | undefined;
  const timer: DaTimer = (callback, delayMs) => {
    const entry = { delayMs, fire: callback, cancelled: false };
    set.push(entry);
    onSet?.();
    return () => {
      entry.cancelled = true;
    };
  };
  /** The `count`th timer set, once it is. */
  const nth = async (count: number) => {
    while (set.length < count) {
      await new Promise<void>((resolve) => {
        onSet = resolve;
      });
    }
    return set[count - 1];
  };
  return { timer, set, nth };
};

/** Records the keeper's reports and lets a test wait for the next ones. */
export const eventLog = () => {
  const events: DaKeptConnectionEvent["status"][] = [];
  const connections: Connection[] = [];
  let onEvent: (() => void) | undefined;
  return {
    events,
    connections,
    onChange: (event: DaKeptConnectionEvent) => {
      events.push(event.status);
      if (event.status === "connected") {
        connections.push(event.connection);
      }
      onEvent?.();
    },
    until: async (count: number) => {
      while (events.length < count) {
        await new Promise<void>((resolve) => {
          onEvent = resolve;
        });
      }
    },
  };
};
