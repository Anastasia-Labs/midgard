/**
 * The working-ledger recompute: `mempool_ledger` rebuilt
 * at the keys it can change, from the ledger at the frontier, in this order:
 *
 * 1. the base: `confirmed_ledger`, then each step's delta in order (the
 *    processed landed chain and this node's live own block, the caller's);
 * 2. the deposits projected into the working ledger outside any block;
 * 3. every pending transaction, in admission order, re-simulated on what
 *    came before it. A transaction an input or reference input of which is
 *    gone is rejected ("direct"), with every transaction that spends or
 *    reads a rejected one's output ("dependent"), transitively; the
 *    rejections commit with the rebuild or not at all.
 *
 * Pending means unmarked: a row a processed base block includes is marked
 * by it (`mempoolInclusions.ts`) and stays in its table until the block
 * folds, so it is not replayed; the live own block's members are excluded
 * by id. A projected deposit whose output a surviving
 * transaction spends is `consumed`, any other `projected`.
 *
 * Only the keys `K` are read and written: the caller's keys (every output
 * the working ledger may hold that the target does not: a removed block's,
 * a dead journal's, a transaction a processed block included), each step's
 * delta, the base deposits, every loaded pending transaction's spends,
 * reads and outputs, and the deposits projected outside any block. Outside
 * `K`, the working ledger already matches the applied prefix.
 *
 * Runs inside the caller's transaction.
 */
import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
} from "@al-ft/midgard-core/codec";
import type { SoftFeedRejection } from "@al-ft/midgard-core/soft-feed";
import {
  type Ledger as NativeLedger,
  LedgerOutputMissing,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import { DepositsDB, MempoolLedgerDB } from "../database/index.js";
import type * as Ledger from "../database/utils/ledger.js";
import { byteaArray } from "../database/utils/statement-size.js";
import { readLedgerOutputs } from "../landed-blocks/ledger-outputs.js";
import {
  failure,
  hex,
  type LedgerRow,
  loadPendingTxs,
  type PendingTx,
  readsOf,
} from "./working-ledger-recompute.pending-txs.js";
import {
  recordRejections,
  type Rejection,
  type RejectionCodes,
  txIdHex,
} from "./working-ledger-recompute.reject-closure.js";

const Columns = MempoolLedgerDB.Columns;

type Provenance = Readonly<{ txId: Buffer; sourceEventId: Buffer | null }>;

/** Pending producers precede their consumers in replay order. Only a
 * surviving transaction changes the ledger, so a single pass propagates
 * rejection to all dependent spends and reference reads. */
const replayPending = (
  ledger: Map<string, Buffer>,
  pending: readonly PendingTx[],
) => {
  const rejected = new Map<string, Rejection>();
  const rejectedOutputs = new Map<string, string>();
  for (const tx of pending) {
    const missing = readsOf(tx)
      .map(hex)
      .filter((key) => !ledger.has(key));
    if (missing.length > 0) {
      const id = txIdHex(tx);
      const causes = [
        ...new Set(
          missing
            .map((key) => rejectedOutputs.get(key))
            .filter((producer): producer is string => producer !== undefined),
        ),
      ];
      rejected.set(
        id,
        causes.length === 0
          ? { tx, reason: "direct" }
          : { tx, reason: "dependent", causes },
      );
      for (const row of tx.produced)
        rejectedOutputs.set(hex(row[Columns.OUTREF]), id);
      continue;
    }
    for (const key of tx.spent) ledger.delete(hex(key));
    for (const row of tx.produced)
      ledger.set(hex(row[Columns.OUTREF]), row[Columns.OUTPUT]);
  }
  return rejected;
};

type WorkingRow = Readonly<{
  outref: Buffer;
  tx_id: Buffer;
  output: Buffer;
  source_event_id: Buffer | null;
}>;

/** The rows `read` returns at the hex outrefs `keys`, by hex outref. */
const rowsAt = <A extends { readonly outref: Buffer }>(
  read: (outRefs: readonly Buffer[]) => Effect.Effect<readonly A[], unknown>,
  keys: Iterable<string>,
) =>
  Effect.gen(function* () {
    const outRefs = [...keys];
    const rows = new Map<string, A>();
    for (let start = 0; start < outRefs.length; start += 1_000)
      for (const row of yield* read(
        outRefs
          .slice(start, start + 1_000)
          .map((key) => Buffer.from(key, "hex")),
      ))
        rows.set(hex(row.outref), row);
    return rows;
  });

// Address text is a pure projection of the output. A kept row already
// had its canonical address decoded when it entered the working ledger.
const unchanged = (row: WorkingRow, output: Buffer, known: Provenance) =>
  output.equals(row.output) &&
  known.txId.equals(row.tx_id) &&
  (known.sourceEventId === null
    ? row.source_event_id === null
    : row.source_event_id !== null &&
      known.sourceEventId.equals(row.source_event_id));

const ledgerRow = (
  outRef: string,
  output: Buffer,
  known: Provenance | undefined,
): Effect.Effect<LedgerRow, ReturnType<typeof failure>> =>
  Effect.try({
    try: () => {
      const key = Buffer.from(outRef, "hex");
      return {
        [Columns.TX_ID]:
          known?.txId ?? Buffer.from(decodeMidgardSpendInputItem(key).txId),
        [Columns.OUTREF]: key,
        [Columns.OUTPUT]: output,
        [Columns.ADDRESS]: encodeMidgardAddressText(
          decodeMidgardTxOutput(output).address,
        ),
        [Columns.SOURCE_EVENT_ID]: known?.sourceEventId ?? null,
      };
    },
    catch: (cause) =>
      failure("A recomputed ledger output is not canonical", {
        outRef,
        cause,
      }),
  });

export type WorkingLedgerRebuild = Readonly<{
  /** The rebuilt working ledger at the keys it read, by hex outref. */
  ledger: Map<string, Buffer>;
  /** Surviving outrefs whose spendability still depends on the deposit. */
  depositOutRefs: readonly string[];
  /** The keys it read and wrote (hex outrefs): `K`. */
  keys: Set<string>;
  /** The pending transactions it rejected. */
  rejected: readonly SoftFeedRejection[];
}>;

/** A step's delta: the outputs it spends and the ones it produces. */
export type StepDelta = Readonly<{
  /** A landed step has its immutable, ordered outputs in SQL. */
  row?: { readonly headerHash: string };
  spent: readonly Buffer[];
  produced: readonly Ledger.MinimalEntry[];
}>;

export const rebuildWorkingLedger = (input: {
  /** The steps after the frontier, in order: the processed landed chain
   * and this node's live own block. */
  readonly steps: readonly StepDelta[];
  /** Further outputs (hex outrefs) the working ledger may hold that the
   * target does not. */
  readonly keys: ReadonlySet<string>;
  /** Deposit outputs the steps hold, with their ledger ids and event ids. */
  readonly baseDeposits: ReadonlyMap<string, Provenance>;
  /** Membership of the applied prefix, when the rebuild extends it. */
  readonly held?: NativeLedger["held"];
  /** Landed members are marked in SQL. Only live journal members are pending. */
  readonly liveTxIds: ReadonlySet<string>;
  readonly codes: RejectionCodes;
}) =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    const all = yield* loadPendingTxs;
    const pending = all.filter((tx) => !input.liveTxIds.has(txIdHex(tx)));
    const keys = new Set(input.keys);
    for (const key of input.baseDeposits.keys()) keys.add(key);
    for (const tx of all) {
      for (const outRef of readsOf(tx)) keys.add(hex(outRef));
      for (const row of tx.produced) keys.add(hex(row[Columns.OUTREF]));
    }
    const deposits = new Map(input.baseDeposits);
    const projected = yield* sql<DepositsDB.Entry>`SELECT * FROM deposits_utxos
      WHERE projected_header_hash IS NULL
        AND status IN ('projected', 'consumed')`;
    const outside: Buffer[] = [];
    const outsideOutputs = new Map<string, Buffer>();
    for (const row of projected) {
      const entry = yield* DepositsDB.toMempoolLedgerEntry(row);
      const key = hex(entry[Columns.OUTREF]);
      keys.add(key);
      outsideOutputs.set(key, Buffer.from(entry[Columns.OUTPUT]));
      deposits.set(key, {
        txId: entry[Columns.TX_ID],
        sourceEventId: entry.source_event_id,
      });
      outside.push(entry.source_event_id);
    }
    // A step settles every key it edits. Only keys unchanged by the steps
    // need a point read at the preceding root.
    const prior = new Set(keys);
    const landed = input.steps.flatMap((step) =>
      step.row === undefined ? [] : [Buffer.from(step.row.headerHash, "hex")],
    );
    // Deposits, pending suffix, removed rows and live journal outputs can
    // override a landed value. Keep their full provenance comparison.
    const compare = new Set(keys);
    const ledger = new Map<string, Buffer>();
    for (const step of input.steps) {
      for (const outRef of step.spent) {
        const key = hex(outRef);
        prior.delete(key);
        keys.add(key);
        ledger.delete(key);
      }
      for (const entry of step.produced) {
        const key = hex(entry.outref);
        prior.delete(key);
        keys.add(key);
        if (step.row === undefined) compare.add(key);
        ledger.set(key, entry.output);
      }
    }
    const held = input.held;
    const priorKeys =
      held === undefined || prior.size === 0
        ? prior
        : new Set(yield* Effect.tryPromise(() => held([...prior])));
    const confirmed = yield* rowsAt(
      (outRefs) => sql<{ outref: Buffer; output: Buffer; tx_id: Buffer }>`
        SELECT outref, output, tx_id FROM confirmed_ledger
        WHERE outref = ANY(${byteaArray(outRefs)}::bytea[])`,
      priorKeys,
    );
    for (const [key, row] of confirmed) ledger.set(key, row.output);
    if (held !== undefined && priorKeys.size > confirmed.size) {
      const missing = [...priorKeys].filter((key) => !confirmed.has(key));
      for (let start = 0; start < missing.length; start += 2048) {
        const part = missing.slice(start, start + 2048);
        const outputs = yield* readLedgerOutputs(part);
        for (const [i, key] of part.entries()) {
          const output = outputs[i];
          if (output === undefined)
            return yield* Effect.fail(new LedgerOutputMissing(key));
          ledger.set(key, output);
        }
      }
    }
    for (const [key, output] of outsideOutputs) ledger.set(key, output);
    const rejected = replayPending(ledger, pending);
    // A surviving landed output needs no write when its working value
    // already matches and has no event provenance. Any disagreement
    // across steps puts the key on the normal path with its final value.
    if (landed.length > 0) {
      const differences = yield* sql<{ outref: Buffer }>`
        SELECT o.outref FROM node_landed_outputs o
        LEFT JOIN mempool_ledger w USING (outref)
        WHERE o.header_hash = ANY(${byteaArray(landed)}::bytea[])
          AND (w.output IS DISTINCT FROM o.output OR w.source_event_id IS NOT NULL)`;
      for (const { outref } of differences) compare.add(hex(outref));
    }
    const working = yield* rowsAt(
      (outRefs) => sql<WorkingRow>`
        SELECT outref, tx_id, output, source_event_id
        FROM mempool_ledger WHERE outref = ANY(${byteaArray(outRefs)}::bytea[])`,
      [...compare].filter((key) => ledger.has(key)),
    );
    // An output's ledger ids: its deposit's, else its pending producer's,
    // else the working row's it keeps, else the confirmed row's.
    const known = new Map<string, Provenance>();
    for (const [key, row] of confirmed)
      known.set(key, { txId: row.tx_id, sourceEventId: null });
    for (const [key, row] of working)
      known.set(key, { txId: row.tx_id, sourceEventId: row.source_event_id });
    for (const tx of pending)
      for (const row of tx.produced)
        known.set(hex(row[Columns.OUTREF]), {
          txId: row[Columns.TX_ID],
          sourceEventId: null,
        });
    for (const [key, value] of deposits) known.set(key, value);
    const changed: LedgerRow[] = [];
    const present = new Map<string, string>();
    for (const [outRef, output] of ledger) {
      if (!compare.has(outRef)) continue;
      const provenance = known.get(outRef);
      if (provenance?.sourceEventId != null)
        present.set(hex(provenance.sourceEventId), outRef);
      const current = working.get(outRef);
      if (
        current !== undefined &&
        provenance !== undefined &&
        unchanged(current, output, provenance)
      )
        continue;
      changed.push(yield* ledgerRow(outRef, output, provenance));
    }
    // A key absent after replay is deleted whether or not the working
    // ledger still holds it. Avoid fetching spent payloads just to drop them.
    const dropped = [...keys].filter((key) => !ledger.has(key));
    for (let start = 0; start < dropped.length; start += 50_000) {
      const refs = dropped
        .slice(start, start + 50_000)
        .map((key) => Buffer.from(key, "hex"));
      yield* sql`DELETE FROM mempool_ledger
        WHERE outref = ANY(${byteaArray(refs)}::bytea[])`;
    }
    // A row the rebuild keeps unchanged is not written, and a changed one is
    // updated in place: both keep their time_stamp_tz; a row new to the
    // ledger takes the column default.
    for (let start = 0; start < changed.length; start += 1_000)
      yield* sql`INSERT INTO mempool_ledger ${sql.insert(changed.slice(start, start + 1_000))}
        ON CONFLICT (outref) DO UPDATE SET tx_id = EXCLUDED.tx_id,
          output = EXCLUDED.output, address = EXCLUDED.address,
          source_event_id = EXCLUDED.source_event_id`;
    const recorded = yield* recordRejections(rejected, input.codes);
    // A deposit outside any block is consumed exactly when a surviving
    // transaction spent its output.
    yield* DepositsDB.unconsumeByEventIds(
      outside.filter((id) => present.has(hex(id))),
    );
    yield* DepositsDB.markConsumedByEventIds(
      outside.filter((id) => !present.has(hex(id))),
    );
    return {
      ledger,
      keys,
      depositOutRefs: [...present.values()],
      rejected: recorded,
    } satisfies WorkingLedgerRebuild;
  });
