import type { DatabaseSync, SQLInputValue, StatementSync } from "node:sqlite";

import type { EventKind } from "@al-ft/midgard-l1-follower/events";

import { BLOCK_PLACE } from "./read-stmts.js";
import {
  type EventsPage,
  type IncludedEvent,
  toBlockPlace,
  toBuffer,
} from "./types.js";

export type ListedEventKind = EventKind | "forcedTransaction";

const EVENT_TABLES: Readonly<
  Record<
    ListedEventKind,
    Readonly<{ table: string; content: string; withdrawnFrom: string }>
  >
> = {
  deposit: {
    table: "block_deposits",
    content: "e.output_cbor",
    withdrawnFrom: "NULL",
  },
  withdrawal: {
    table: "block_withdrawals",
    content: "e.withdrawal_info_cbor",
    withdrawnFrom: "e.owner_address",
  },
  forcedTransaction: {
    table: "block_forced_transactions",
    content: "e.inclusion_cbor",
    withdrawnFrom: "NULL",
  },
};

/**
 * The events that are in blocks, newest block first: every one, or those of
 * one owner, one block or both.
 */
export const createEventListReader = (db: DatabaseSync) => {
  const statements = new Map<string, StatementSync>();
  return (
    kind: ListedEventKind,
    {
      owner,
      headerHash,
      before,
      limit,
    }: EventsPage & Readonly<{ headerHash?: Buffer }>,
  ): readonly IncludedEvent[] => {
    const { table, content, withdrawnFrom } = EVENT_TABLES[kind];
    const filters: string[] = [];
    const values: SQLInputValue[] = [];
    if (headerHash !== undefined) {
      filters.push("e.header_hash = ? AND");
      values.push(headerHash);
    }
    if (owner !== undefined) {
      // One block's events are fewer than one owner's: `+` keeps SQLite on
      // the block's index.
      filters.push(`${headerHash === undefined ? "" : "+"}e.owner = ? AND`);
      values.push(owner);
    }
    const sql = `SELECT e.event_id, e.end_time_ms, ${content} AS content,
        ${withdrawnFrom} AS withdrawn_from, ${BLOCK_PLACE}
      FROM ${table} e CROSS JOIN landed_blocks b ON b.seq = e.seq
      WHERE ${filters.join(" ")} (e.end_time_ms, e.event_id) < (?, ?)
      ORDER BY e.end_time_ms DESC, e.event_id DESC LIMIT ?`;
    let statement = statements.get(sql);
    if (statement === undefined) {
      statement = db.prepare(sql);
      statements.set(sql, statement);
    }
    return statement
      .all(
        ...values,
        before?.timeMs ?? Number.MAX_SAFE_INTEGER,
        before?.eventId ?? Buffer.alloc(0),
        limit + 1,
      )
      .map((row) => ({
        block: toBlockPlace(row),
        timeMs: Number(row.end_time_ms),
        eventId: toBuffer(row.event_id),
        content: row.content === null ? null : toBuffer(row.content),
        withdrawnFrom: row.withdrawn_from as string | null,
      }));
  };
};
