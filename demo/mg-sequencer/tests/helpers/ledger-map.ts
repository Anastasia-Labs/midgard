/**
 * A whole ledger as a map by hex outref, for tests that model or compare a
 * ledger in memory. The node keeps no such map: it reads and writes its
 * ledger by key.
 */
import * as Ledger from "../../src/database/utils/ledger.js";

/** A ledger by hex outref. */
export type LedgerMap = Map<string, Buffer>;

export const ledgerMap = (entries: readonly Ledger.MinimalEntry[]): LedgerMap =>
  new Map(
    entries.map((entry) => [
      Buffer.from(entry[Ledger.Columns.OUTREF]).toString("hex"),
      Buffer.from(entry[Ledger.Columns.OUTPUT]),
    ]),
  );
