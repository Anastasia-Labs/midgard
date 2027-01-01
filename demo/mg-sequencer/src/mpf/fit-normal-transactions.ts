import { daBlobId, encodeDaEntryList } from "@al-ft/midgard-core/da-blob";
import type { DaTransactionCut } from "@al-ft/midgard-da/blob-client";

import { Columns, type EntryWithTimeStamp } from "../database/utils/tx.js";
import { daTransactionEntryBytes } from "../workers/utils/commit-da-entries.js";
import { L2_EVENT_TRACE_BYTES } from "../workers/utils/commit-da-material.encoding.js";
import type { TransitionTraceSourceEvent } from "./trace-events.js";

/** Normal transactions execute after forced transactions and withdrawals,
 * before deposits. Keep a prefix in actual execution order, including all
 * dependencies, within the remaining ledger work. */
export const ledgerPrefixLength = (
  ordinary: readonly TransitionTraceSourceEvent[],
  mandatory: readonly (readonly TransitionTraceSourceEvent[])[],
  maxOps: number,
  maxSteps: number,
): number => {
  for (const phase of mandatory) {
    maxSteps -= phase.length;
    for (const event of phase) maxOps -= event.ledgerOps.length;
  }
  for (const [index, event] of ordinary.entries()) {
    maxOps -= event.ledgerOps.length;
    if (maxOps < 0 || index >= maxSteps) return index;
  }
  return ordinary.length;
};

/** Only closed blobs matching a contiguous prefix byte for byte earn
 * compression credit. Mark failures, backpressure and a partial last cut
 * leave the uncovered suffix at its uncompressed upper bound. */
export const fitNormalDa = (
  rows: readonly EntryWithTimeStamp[],
  limit: number,
  cuts: readonly DaTransactionCut[],
) => {
  const trace = Number(L2_EVENT_TRACE_BYTES);
  let count = 0;
  let bytes = 0;
  let saved = 0;
  for (const cut of cuts) {
    const end = count + cut.count;
    const cost = cut.byteLength + cut.count * trace;
    if (end > rows.length || bytes + cost > limit) break;
    let raw = 0;
    const entries = rows.slice(count, end).map((row) => {
      const tx = row[Columns.TX];
      raw += daTransactionEntryBytes(tx.length);
      return { kind: "transaction" as const, tx };
    });
    if (!daBlobId(encodeDaEntryList(entries)).equals(cut.digest)) break;
    const saving = Math.max(0, raw - cut.byteLength);
    bytes += raw - saving + cut.count * trace;
    saved += saving;
    count = end;
  }
  for (; count < rows.length; count++) {
    const next =
      daTransactionEntryBytes(rows[count]![Columns.TX].length) + trace;
    if (bytes + next > limit) break;
    bytes += next;
  }
  return { count, saved };
};
