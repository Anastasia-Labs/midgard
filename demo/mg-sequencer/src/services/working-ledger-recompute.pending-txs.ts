import {
  decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence,
  decodeMidgardTxOutput,
  EMPTY_CBOR_LIST,
  validateMidgardAddressTextNetwork,
} from "@al-ft/midgard-core/codec";
import { decodeMidgardSubmittedTxFromCanonicalCbor } from "@al-ft/midgard-validation/ledger-tx/codec";
import { midgardOutRefToCbor } from "@al-ft/midgard-validation/validation-candidate";
import { SqlClient } from "@effect/sql";
import { Effect } from "effect";

import {
  MempoolDB,
  MempoolInclusionsDB,
  MempoolLedgerDB,
  MempoolTxDeltasDB,
  ProcessedMempoolDB,
} from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import * as Ledger from "../database/utils/ledger.js";
import { byteaArray } from "../database/utils/statement-size.js";
import * as Tx from "../database/utils/tx.js";
import { resolveTxDeltaForCommit } from "../mpf/commit-rejection.js";

/**
 * The pending working ledger: every admitted transaction not yet in a
 * processed block, with its exact spends and outputs, and the helpers that
 * read and write `mempool_ledger` rows. Shared by every path that recomputes
 * the working ledger after its base changed (a landed-block rebase, a
 * state-queue correction).
 */

export const table = MempoolLedgerDB.tableName;

export const failure = (message: string, cause?: unknown) =>
  new DatabaseError({ table, message, cause });

export const hex = (value: Buffer) => value.toString("hex");

export type LedgerRow = MempoolLedgerDB.EntryNoTimeStamp;

type PendingOutput = Ledger.MinimalEntry & { tx_id: Buffer };

export type PendingTx = Readonly<{
  entry: Tx.EntryWithTimeStamp;
  source: "mempool" | "processed";
  acceptSeq?: bigint;
  spent: readonly Buffer[];
  /** The outputs it reads by reference without spending them (outref CBOR). */
  referenced: readonly Buffer[];
  produced: readonly PendingOutput[];
}>;

/** What `tx` needs in the ledger to apply: what it spends and what it reads
 * by reference. */
export const readsOf = (tx: PendingTx): readonly Buffer[] =>
  tx.referenced.length === 0 ? tx.spent : [...tx.spent, ...tx.referenced];

/** The reference inputs of a pending transaction's bytes (outref CBOR). The
 * spends and outputs come from its cached delta (`mempool_tx_deltas`); the
 * reference inputs are read from the bytes, and bytes that do not decode
 * name none. */
export const referencedOutRefs = (txCbor: Buffer): readonly Buffer[] => {
  try {
    // An empty list cannot name dependencies. Keep the full decode for
    // nonempty lists so malformed transactions still name none.
    const { body } =
      decodeMidgardNativeTxCanonicalEnvelopeForFaultEvidence(txCbor);
    if (body.referenceInputsPreimageCbor.equals(EMPTY_CBOR_LIST)) return [];
    return decodeMidgardSubmittedTxFromCanonicalCbor(
      txCbor,
    ).ledgerTx.referenceInputs.map((outRef) => midgardOutRefToCbor(outRef));
  } catch {
    return [];
  }
};

const producedRows = (
  txId: Buffer,
  entries: readonly Ledger.MinimalEntry[],
): Effect.Effect<readonly PendingOutput[], DatabaseError> =>
  Effect.try({
    // Validate every output now. Only the rebuilt ledger needs address text.
    try: () =>
      entries.map(({ outref, output }) => {
        validateMidgardAddressTextNetwork(
          decodeMidgardTxOutput(output).address,
        );
        return { tx_id: txId, outref, output };
      }),
    catch: (cause) =>
      failure("Pending transaction output is not a canonical ledger output", {
        txId: hex(txId),
        cause,
      }),
  });

/**
 * `pending` in replay order. A transaction never comes before a pending
 * transaction whose output it spends or reads by reference; beyond that, the order is the time
 * stamp, then accept order (`accept_seq`, a transaction with none
 * after those with one), then tx id. Each transaction, in that base order,
 * is placed after every pending producer of an output it spends or reads
 * that is not placed yet.
 */
export const replayOrder = (pending: readonly PendingTx[]): PendingTx[] => {
  const base = [...pending].sort((left, right) => {
    const byTime =
      left.entry[Tx.Columns.TIMESTAMPTZ].getTime() -
      right.entry[Tx.Columns.TIMESTAMPTZ].getTime();
    if (byTime !== 0) return byTime;
    const l = left.acceptSeq;
    const r = right.acceptSeq;
    if (l !== r) {
      if (l === undefined) return 1;
      if (r === undefined) return -1;
      return l < r ? -1 : 1;
    }
    return Buffer.compare(
      left.entry[Tx.Columns.TX_ID],
      right.entry[Tx.Columns.TX_ID],
    );
  });
  const producerOf = new Map<string, PendingTx>();
  for (const tx of base)
    for (const row of tx.produced)
      producerOf.set(hex(row[MempoolLedgerDB.Columns.OUTREF]), tx);
  const placed = new Set<PendingTx>();
  const visiting = new Set<PendingTx>();
  const ordered: PendingTx[] = [];
  const place = (root: PendingTx) => {
    // Iterative depth-first: a transaction is placed once every pending
    // producer of what it spends is. A cycle cannot occur between valid
    // transactions (an output names its producer's id); `visiting` only
    // keeps the walk finite if one did.
    const stack: { tx: PendingTx; next: number }[] = [{ tx: root, next: 0 }];
    visiting.add(root);
    while (stack.length > 0) {
      const top = stack[stack.length - 1]!;
      const { spent, referenced } = top.tx;
      if (top.next < spent.length + referenced.length) {
        const read = spent[top.next] ?? referenced[top.next - spent.length]!;
        const producer = producerOf.get(hex(read));
        top.next += 1;
        if (
          producer !== undefined &&
          !placed.has(producer) &&
          !visiting.has(producer)
        ) {
          visiting.add(producer);
          stack.push({ tx: producer, next: 0 });
        }
        continue;
      }
      stack.pop();
      visiting.delete(top.tx);
      placed.add(top.tx);
      ordered.push(top.tx);
    }
  };
  for (const tx of base) if (!placed.has(tx)) place(tx);
  return ordered;
};

type Admission =
  | { tx_id: Buffer; spent_cbor: Buffer; produced_cbor: Buffer }
  | (Tx.EntryWithTimeStamp & { spent_cbor: null });

export const admissionDelta = (row: Admission) =>
  row.spent_cbor === null
    ? resolveTxDeltaForCommit(row, undefined).pipe(
        Effect.map((resolved) =>
          resolved._tag === "Rejected" ? undefined : resolved,
        ),
      )
    : Effect.try({
        try: () => MempoolTxDeltasDB.decodeTxDelta(row),
        catch: (cause) => failure("Failed to decode tx deltas", cause),
      });

type PendingRow = Admission &
  Tx.EntryWithTimeStamp & {
    source: PendingTx["source"];
    accept_seq: string | bigint;
  };

const loadPending = (undecodable: "fail" | "inert") =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    // When both tables carry an id, prefer the pending mempool bytes
    // and the processed accept order. replayOrder sorts the result.
    const rows = yield* sql<PendingRow>`
      SELECT a.*, d.spent_cbor, d.produced_cbor
      FROM (
        SELECT m.tx_id, m.tx, m.time_stamp_tz, 'mempool' AS source,
               COALESCE(p.accept_seq, m.accept_seq) AS accept_seq
        FROM ${sql(MempoolDB.tableName)} m
        LEFT JOIN ${sql(ProcessedMempoolDB.tableName)} p USING (tx_id)
        WHERE m.included_by IS NULL
        UNION ALL
        SELECT p.tx_id, p.tx, p.time_stamp_tz, 'processed', p.accept_seq
        FROM ${sql(ProcessedMempoolDB.tableName)} p
        WHERE p.included_by IS NULL AND NOT EXISTS (
          SELECT 1 FROM ${sql(MempoolDB.tableName)} m
          WHERE m.tx_id = p.tx_id AND m.included_by IS NULL
        )
      ) a LEFT JOIN ${sql(MempoolTxDeltasDB.tableName)} d USING (tx_id)
    `.pipe(
      Effect.mapError((cause) =>
        failure("Pending transactions cannot be read", cause),
      ),
    );
    const pending: PendingTx[] = [];
    for (const row of rows) {
      const { tx_id: txId, tx, time_stamp_tz, source } = row;
      const entry = { tx_id: txId, tx, time_stamp_tz };
      const acceptSeq = BigInt(row.accept_seq);
      const resolved = yield* admissionDelta(row);
      if (resolved === undefined) {
        if (undecodable === "inert") {
          pending.push({
            entry,
            source,
            acceptSeq,
            spent: [],
            referenced: [],
            produced: [],
          });
          continue;
        }
        return yield* Effect.fail(
          failure(
            "A pending transaction cannot be decoded, so its dependence on reopened state cannot be decided",
            hex(txId),
          ),
        );
      }
      pending.push({
        entry,
        source,
        acceptSeq,
        spent: resolved.spent,
        referenced: referencedOutRefs(entry[Tx.Columns.TX]),
        produced: yield* producedRows(txId, resolved.produced),
      });
    }
    return replayOrder(pending);
  });

/** Every pending (unmarked) transaction whose ledger effects are in
 * `mempool_ledger`, in replay order (`replayOrder`), with its exact spends
 * and outputs. A
 * row a block's inclusion mark holds is in that block, not pending. Fails on
 * a transaction that cannot be decoded. */
export const loadPendingTxs = loadPending("fail");

/** `loadPendingTxs`, with a transaction that cannot be decoded kept as one
 * that spends and produces nothing. */
export const loadPendingTxsKeepingUndecodable = loadPending("inert");

const KEY_BATCH_SIZE = 50_000;

/** The outrefs (hex) the transactions `txIds` of the pending tables, marked
 * or not, spend and produce: the working-ledger keys their admission wrote.
 * A transaction that cannot be decoded names none. */
export const admittedTxKeys = (txIds: readonly Buffer[]) =>
  Effect.gen(function* () {
    const keys = new Set<string>();
    if (txIds.length === 0) return keys;
    const sql = yield* SqlClient.SqlClient;
    // A delta can outlive its admission row. Drive the join from the
    // admissions, reading transaction bytes only when the delta is gone.
    for (let start = 0; start < txIds.length; start += KEY_BATCH_SIZE) {
      const ids = byteaArray(txIds.slice(start, start + KEY_BATCH_SIZE));
      for (const table of MempoolInclusionsDB.PENDING_TABLES) {
        const rows = yield* sql<Admission>`SELECT p.tx_id, p.time_stamp_tz,
            CASE WHEN d.tx_id IS NULL THEN p.tx END AS tx,
            d.spent_cbor, d.produced_cbor
          FROM ${sql(table)} p
          LEFT JOIN ${sql(MempoolTxDeltasDB.tableName)} d USING (tx_id)
          WHERE p.tx_id = ANY(${ids}::bytea[])`;
        for (const row of rows) {
          const delta = yield* admissionDelta(row);
          if (delta === undefined) continue;
          for (const outRef of delta.spent) keys.add(hex(outRef));
          for (const output of delta.produced)
            keys.add(hex(output[Ledger.Columns.OUTREF]));
        }
      }
    }
    return keys;
  }).pipe(
    Effect.mapError((cause) =>
      failure("The admitted transactions' ledger keys cannot be read", cause),
    ),
  );
