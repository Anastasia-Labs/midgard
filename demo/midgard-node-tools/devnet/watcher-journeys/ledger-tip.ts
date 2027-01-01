import { setTimeout as pause } from "node:timers/promises";

import { readThroughTransportFailures } from "./transport-failure.js";

/** How long one Ogmios state query may take before it counts as a blip. */
const OGMIOS_QUERY_TIMEOUT_MS = 10_000;

/** How long Ogmios may stay unreachable before a read gives up. */
export const OGMIOS_MAX_TRANSPORT_OUTAGE_MS = 120_000;

/**
 * The node validates a transaction's lower validity bound against the slot of
 * its ledger tip, not against the wall clock: after a block gap a transaction
 * whose `invalidBefore` has already passed by the clock is still rejected as
 * "before its validity interval" until the next block lands.  Waits until the
 * tip has reached the target slot, polling the tip reader. A transport blip
 * is read through (`readThroughTransportFailures`) for up to
 * `maxTransportOutageMs`; any other read error fails the wait.
 */
export const awaitLedgerTipSlot = async ({
  targetSlot,
  readTipSlot,
  timeoutMs,
  pollMs = 1_000,
  maxTransportOutageMs = OGMIOS_MAX_TRANSPORT_OUTAGE_MS,
  now = Date.now,
  sleep = pause,
}: {
  readonly targetSlot: number;
  readonly readTipSlot: () => Promise<number>;
  readonly timeoutMs: number;
  readonly pollMs?: number;
  readonly maxTransportOutageMs?: number;
  readonly now?: () => number;
  readonly sleep?: (milliseconds: number) => Promise<unknown>;
}): Promise<number> => {
  const deadline = now() + timeoutMs;
  for (;;) {
    const tipSlot = await readThroughTransportFailures(readTipSlot, {
      boundMs: maxTransportOutageMs,
      pause: () => sleep(pollMs),
      now,
    });
    if (tipSlot >= targetSlot) return tipSlot;
    if (now() >= deadline) {
      throw new Error(
        `Ledger tip stalled at slot ${tipSlot.toString()} before reaching slot ${targetSlot.toString()} within ${timeoutMs.toString()}ms`,
      );
    }
    await sleep(pollMs);
  }
};

/**
 * The `result` of one Ogmios JSON-RPC query over HTTP, aborted after
 * `timeoutMs` so a hung connection surfaces as a transport error.
 */
export const postOgmiosQuery = async (
  ogmiosUrl: string,
  method: string,
  timeoutMs: number = OGMIOS_QUERY_TIMEOUT_MS,
): Promise<unknown> => {
  const response = await fetch(ogmiosUrl, {
    method: "POST",
    headers: { "content-type": "application/json" },
    body: JSON.stringify({ jsonrpc: "2.0", method, id: null }),
    signal: AbortSignal.timeout(timeoutMs),
  });
  const { result } = (await response.json()) as { result?: unknown };
  return result;
};

/** Slot of the node's ledger tip as Ogmios reports it. */
export const readOgmiosTipSlot = async (
  ogmiosUrl: string,
  { timeoutMs = OGMIOS_QUERY_TIMEOUT_MS }: { readonly timeoutMs?: number } = {},
): Promise<number> => {
  const result = (await postOgmiosQuery(
    ogmiosUrl,
    "queryNetwork/tip",
    timeoutMs,
  )) as { slot?: unknown } | undefined;
  const slot = result?.slot;
  if (typeof slot !== "number" || !Number.isSafeInteger(slot))
    throw new Error("Ogmios did not report a tip slot");
  return slot;
};
