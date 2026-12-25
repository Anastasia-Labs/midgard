import { createHash } from "node:crypto";

import type * as SDK from "@al-ft/midgard-sdk/core";

import {
  readFreshTransitionTraceL1Events,
  type TransitionTraceL1Events,
} from "./l1-events.js";
import { readEventFacts } from "./replay-authority.js";

/** The only L1 inputs of a healthy verdict that can move: the hub's event
 * policies and the content of every event due in the block's (start, end].
 * Index one freshly authenticated capture across a queue of such windows.
 * Undefined when the due events are not exactly the ones the block counts. */
export const replayEventWindow = (handle: TransitionTraceL1Events) => {
  const { hub, events } = readEventFacts(
    handle,
    readFreshTransitionTraceL1Events(handle),
  );
  const policies = [hub.deposit, hub.withdrawal, hub.tx_order].join("/");
  const ordered = [...events].sort((a, b) =>
    a.time < b.time ? -1 : a.time > b.time ? 1 : 0,
  );
  const firstAfter = (time: bigint): number => {
    let first = 0;
    let end = ordered.length;
    while (first < end) {
      const mid = first + Math.floor((end - first) / 2);
      if (ordered[mid]!.time <= time) first = mid + 1;
      else end = mid;
    }
    return first;
  };
  return (header: SDK.Header): string | undefined => {
    const due = ordered.slice(
      firstAfter(header.startTime),
      firstAfter(header.endTime),
    );
    const counts = { deposit: 0n, withdrawal: 0n, forcedTransaction: 0n };
    for (const { entry } of due) counts[entry.kind] += 1n;
    if (
      counts.deposit !== header.depositCount ||
      counts.withdrawal !== header.withdrawalCount ||
      counts.forcedTransaction !== header.forcedTransactionCount
    )
      return undefined;
    const contents = due
      .map(({ entry }) =>
        [
          entry.kind,
          entry.assetName,
          ...(entry.kind === "forcedTransaction"
            ? [entry.utxo.datum!]
            : [entry.history.commitmentCbor, entry.history.openingCbor]),
        ].join(":"),
      )
      .sort();
    return createHash("sha256")
      .update([policies, ...contents].join("\n"))
      .digest("hex");
  };
};
