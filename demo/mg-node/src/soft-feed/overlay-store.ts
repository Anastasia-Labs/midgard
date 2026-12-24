import { DatabaseSync } from "node:sqlite";

import type { OutputExclusion } from "../projection/l1-events.js";
import { toLiveUtxoRow } from "../projection/queries.js";
import type { LiveUtxoRow } from "../projection/schema.js";
import { toBuffer } from "../projection/types.js";
import {
  type DecodedTxDelta,
  type LandedBlockRebaseInput,
  landedOutputsCover,
  producedRowBytes,
  type SoftFeedRejectReason,
  SPENT_OUTREF_OVERHEAD_BYTES,
} from "./overlay.helpers.js";

/**
 * SQLite's empty filename opens a private temporary database, removed on close
 * or process exit. Keep the page cache bounded independently of the backlog.
 * Positions follow acceptance order. Moving the head hides a landed prefix
 * immediately, including from address reads, before reclaiming its pages.
 */
export class SoftOverlayStore {
  private readonly db = new DatabaseSync("");
  private head = 0;
  private tail = 0;
  private trimmed = 0;
  private trimTask?: NodeJS.Immediate;
  outputs = 0;
  spent = 0;
  bytes = 0;

  constructor() {
    this.db.exec(`
      PRAGMA cache_size = -131072;
      PRAGMA journal_mode = MEMORY;
      PRAGMA synchronous = OFF;
      CREATE TABLE tx(pos INTEGER PRIMARY KEY, id BLOB UNIQUE, body BLOB, cost INTEGER);
      CREATE TABLE live(pos INTEGER, ref BLOB UNIQUE, address TEXT, output_cbor BLOB, cost INTEGER);
      CREATE INDEX live_position ON live(pos);
      CREATE INDEX live_address ON live(address,ref);
      CREATE TABLE spends(pos INTEGER, ref BLOB UNIQUE, source INTEGER);
      CREATE INDEX spend_position ON spends(pos);
      CREATE INDEX spend_source ON spends(source) WHERE source > 0;
      CREATE TABLE paid(address TEXT, pos INTEGER, PRIMARY KEY(address,pos)) WITHOUT ROWID;
      CREATE INDEX paid_position ON paid(pos);
    `);
  }

  private readonly statements = new Map<
    string,
    ReturnType<DatabaseSync["prepare"]>
  >();
  private sql(query: string) {
    let statement = this.statements.get(query);
    if (!statement) {
      statement = this.db.prepare(query);
      this.statements.set(query, statement);
    }
    return statement;
  }

  get count() {
    return this.tail - this.head;
  }

  close() {
    if (this.trimTask) clearImmediate(this.trimTask);
    this.db.close();
  }

  append(
    txs: readonly DecodedTxDelta[],
    maxOutputs: number,
    maxBytes: number,
  ): SoftFeedRejectReason | null {
    let { tail, outputs, spent, bytes } = this;
    const insert = this.sql("INSERT INTO tx VALUES (?,?,?,?)");
    const consume = this.sql(
      "DELETE FROM live WHERE ref = ? AND pos > ? RETURNING pos,cost",
    );
    const spend = this.sql("INSERT INTO spends VALUES (?,?,?)");
    const produce = this.sql("INSERT INTO live VALUES (?,?,?,?,?)");
    const pay = this.sql("INSERT OR IGNORE INTO paid VALUES (?,?)");
    this.db.exec("BEGIN");
    try {
      for (const tx of txs) {
        insert.run(++tail, tx.txId, tx.txCbor, tx.txBytes);
        bytes += tx.txBytes;
        for (const ref of tx.spent) {
          const prev = consume.get(ref, this.head);
          if (prev) {
            outputs--;
            bytes -= Number(prev.cost);
          } else {
            spent++;
            bytes += SPENT_OUTREF_OVERHEAD_BYTES;
          }
          // A spend of a soft output hides a landed output only once its
          // producer lands. Remember that position even after freeing the row.
          spend.run(tail, ref, prev?.pos ?? 0);
        }
        for (const row of tx.producedRows) {
          const cost = producedRowBytes(row);
          produce.run(tail, row.outref, row.address, row.outputCbor, cost);
          pay.run(row.address, tail);
          bytes += cost;
          outputs++;
        }
      }
      if (outputs > maxOutputs || bytes > maxBytes) {
        this.db.exec("ROLLBACK");
        return outputs > maxOutputs
          ? "overlay_capacity_exceeded"
          : "overlay_memory_budget_exceeded";
      }
      this.db.exec("COMMIT");
    } catch (error) {
      if (this.db.isTransaction) this.db.exec("ROLLBACK");
      if (
        error instanceof Error &&
        /UNIQUE constraint failed/.test(error.message)
      )
        return "invalid_tx_delta";
      throw error;
    }
    this.tail = tail;
    this.outputs = outputs;
    this.spent = spent;
    this.bytes = bytes;
    return null;
  }

  rebase(block: LandedBlockRebaseInput): boolean {
    const end = this.head + block.txIds.length;
    // Most blocks arrive in admission order. Only allocate a set if the
    // builder reordered the remaining transactions.
    let ids: Set<string> | undefined;
    let index = 0;
    let removedBytes = 0;
    for (const row of this.sql(
      "SELECT lower(hex(id)) AS id,cost FROM tx WHERE pos > ? AND pos <= ? ORDER BY pos",
    ).iterate(this.head, end)) {
      const id = row.id as string;
      if (!ids && block.txIds[index] !== id)
        ids = new Set(block.txIds.slice(index));
      if (ids && !ids.delete(id)) return false;
      index++;
      removedBytes += Number(row.cost);
    }
    const extraSpends = new Set(block.spent);
    let removedSpends = 0;
    for (const row of this.sql(
      "SELECT lower(hex(ref)) AS ref FROM spends WHERE pos > ? AND pos <= ? AND source <= ?",
    ).iterate(this.head, end, this.head)) {
      extraSpends.delete(row.ref as string);
      removedSpends++;
    }
    for (const ref of extraSpends)
      if (this.isSpent(Buffer.from(ref, "hex"))) return false;
    const cross = new Set<string>();
    for (const row of this.sql(
      "SELECT ref FROM spends WHERE source > 0 AND source > ? AND source <= ? AND pos > ?",
    ).iterate(this.head, end, end)) {
      cross.add(toBuffer(row.ref).toString("hex"));
    }
    const newlySpent = cross.size;
    if (newlySpent && !landedOutputsCover(block.producedOutRefs, cross))
      return false;
    const removed = this.sql(
      "SELECT COUNT(*) AS n, SUM(cost) AS bytes FROM live WHERE pos > ? AND pos <= ?",
    ).get(this.head, end)!;
    this.outputs -= Number(removed.n);
    this.spent += newlySpent - removedSpends;
    this.bytes +=
      (newlySpent - removedSpends) * SPENT_OUTREF_OVERHEAD_BYTES -
      removedBytes -
      Number(removed.bytes);
    this.head = end;
    if (!this.trimTask) this.trimTask = setImmediate(this.trim);
    return true;
  }

  // Yield to RPC and gossip between chunks, even when twenty headers land together.
  private readonly trim = () => {
    const end = Math.min(this.head, this.trimmed + 1_000);
    for (const table of ["tx", "live", "spends", "paid"])
      this.sql(`DELETE FROM ${table} WHERE pos <= ?`).run(end);
    this.trimmed = end;
    this.trimTask = end < this.head ? setImmediate(this.trim) : undefined;
  };

  isSpent(ref: Buffer) {
    return (
      this.sql(
        "SELECT 1 FROM spends WHERE ref = ? AND pos > ? AND source <= ?",
      ).get(ref, this.head, this.head) !== undefined
    );
  }

  getProduced(ref: Buffer): Buffer | undefined {
    const row = this.sql(
      "SELECT output_cbor FROM live WHERE ref = ? AND pos > ?",
    ).get(ref, this.head);
    return row && toBuffer(row.output_cbor);
  }

  hasTx(txId: Buffer) {
    return (
      this.sql("SELECT 1 FROM tx WHERE id = ? AND pos > ?").get(
        txId,
        this.head,
      ) !== undefined
    );
  }

  getTx(txId: Buffer): Buffer | undefined {
    const row = this.sql("SELECT body FROM tx WHERE id = ? AND pos > ?").get(
      txId,
      this.head,
    );
    return row && toBuffer(row.body);
  }

  /**
   * The newest accepted transactions, those that pay `address` when it is
   * given; `seq` is their acceptance position.
   */
  latestTxs(before: number | undefined, limit: number, address?: string) {
    const page = [this.head, before ?? this.tail + 1, limit];
    const rows =
      address === undefined
        ? this.sql(
            "SELECT pos,id,body FROM tx WHERE pos > ? AND pos < ? ORDER BY pos DESC LIMIT ?",
          ).all(...page)
        : this.sql(
            "SELECT pos,id,body FROM paid JOIN tx USING (pos) WHERE address = ? AND pos > ? AND pos < ? ORDER BY pos DESC LIMIT ?",
          ).all(address, ...page);
    return rows.map((row) => ({
      seq: Number(row.pos),
      txId: toBuffer(row.id),
      txCbor: toBuffer(row.body),
    }));
  }

  byAddress(
    address: string,
    cursor: Buffer,
    limit: number,
    exclude?: OutputExclusion,
  ) {
    const rows: LiveUtxoRow[] = [];
    for (const raw of this.sql(
      "SELECT ref AS outref,address,output_cbor FROM live WHERE address = ? AND ref > ? AND pos > ? ORDER BY ref",
    ).iterate(address, cursor, this.head)) {
      const row = toLiveUtxoRow(raw);
      if (exclude?.excludes(row.outref.toString("hex"), row.outputCbor))
        continue;
      rows.push(row);
      if (rows.length >= limit) break;
    }
    return rows;
  }
}
