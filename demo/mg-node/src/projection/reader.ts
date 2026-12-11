import {
  DatabaseSync,
  type SQLInputValue,
  type StatementSync,
} from "node:sqlite";

import {
  buildSqliteCachePragmaSql,
  DEFAULT_SQLITE_READER_CACHE_SIZE_BYTES,
} from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import type {
  Cursor,
  FactStore,
  SqlRow,
  SqlTx,
} from "@al-ft/midgard-l1-follower";
import type { ReplicaHeadLevel } from "@al-ft/midgard-replica";
import type { Network } from "@lucid-evolution/lucid";

import {
  createFollowerL1EventsReader,
  type L1EventsReader,
} from "./l1-events.js";
import { MgNodeProjectionQueries } from "./queries.js";
import type { MgNodeProjectionStore } from "./store.js";
import { toBuffer } from "./types.js";

/** Minimal ledger-store surface required by read-only historical UTxO lookups. */
export type HistoricalLedgerStore = Readonly<{
  at(root: string): Promise<
    Readonly<{
      root: string;
      read(
        outRefs: readonly Buffer[],
      ): Promise<ReadonlyMap<string, Readonly<{ output?: Uint8Array }>>>;
    }>
  >;
}>;

/** Read-only query surface shared by `MgNodeProjectionStore` and `MgNodeProjectionReader`. */
export type MgNodeProjectionReadView = Pick<
  MgNodeProjectionStore,
  | "indexHistory"
  | "tip"
  | "persistedChain"
  | "headAt"
  | "querySpendableUtxosByAddress"
  | "querySpendableUtxosByOutRefs"
  | "queryRecentBlocks"
  | "queryBlockTxHashes"
  | "queryTxByHash"
  | "queryTxStatuses"
  | "queryDepositProjection"
  | "queryWithdrawalProjection"
  | "queryBlockWithdrawalEntries"
  | "queryMergedEventBlockProof"
  | "queryAddressHistory"
  | "queryRetainedDaPayload"
  | "queryRetainedDaPayloadMeta"
  | "queryRetainedDaPayloadSha256"
  | "readOutputsMap"
>;

/**
 * Concurrent SQLite WAL read-only projection handle for the HTTP thread while
 * `MgNodeProjectionStore` writes blocks on the dedicated sync worker thread.
 */
export class MgNodeProjectionReader implements MgNodeProjectionReadView {
  readonly indexHistory: boolean;
  private readonly db: DatabaseSync;
  private readonly queries: MgNodeProjectionQueries;

  constructor(
    options: Readonly<{
      path: string;
      indexHistory?: boolean;
      cacheSizeBytes?: number;
      mmapSizeBytes?: number;
    }>,
  ) {
    this.indexHistory = options.indexHistory === true;
    const cachePragmas = buildSqliteCachePragmaSql({
      cacheSizeBytes: options.cacheSizeBytes,
      mmapSizeBytes: options.mmapSizeBytes,
      defaultCacheSizeBytes: DEFAULT_SQLITE_READER_CACHE_SIZE_BYTES,
      inMemory: options.path === ":memory:",
    });
    this.db = new DatabaseSync(options.path);
    this.db.exec(
      `PRAGMA busy_timeout = 5000; PRAGMA query_only = ON; ${cachePragmas}`,
    );
    this.queries = new MgNodeProjectionQueries(this.db, {
      indexHistory: this.indexHistory,
    });
  }

  refreshMeta(): void {
    this.queries.reloadMeta();
  }

  close(): void {
    this.db.close();
  }

  tip = () => this.queries.tip();
  persistedChain = () => this.queries.persistedChain();
  headAt = (minHeadLevel: ReplicaHeadLevel) =>
    this.queries.headAt(minHeadLevel);
  querySpendableUtxosByAddress = (
    input: Parameters<
      MgNodeProjectionQueries["querySpendableUtxosByAddress"]
    >[0],
  ) => this.queries.querySpendableUtxosByAddress(input);
  querySpendableUtxosByOutRefs = (
    input: Parameters<
      MgNodeProjectionQueries["querySpendableUtxosByOutRefs"]
    >[0],
  ) => this.queries.querySpendableUtxosByOutRefs(input);
  queryRecentBlocks = (
    input: Parameters<MgNodeProjectionQueries["queryRecentBlocks"]>[0],
  ) => this.queries.queryRecentBlocks(input);
  queryBlockTxHashes = (
    input: Parameters<MgNodeProjectionQueries["queryBlockTxHashes"]>[0],
  ) => this.queries.queryBlockTxHashes(input);
  queryTxByHash = (txId: Buffer) => this.queries.queryTxByHash(txId);
  queryTxStatuses = (
    txIds: readonly Buffer[],
    minHeadLevel?: ReplicaHeadLevel,
  ) => this.queries.queryTxStatuses(txIds, minHeadLevel);
  queryDepositProjection = (eventId: Buffer) =>
    this.queries.queryDepositProjection(eventId);
  queryWithdrawalProjection = (eventId: Buffer) =>
    this.queries.queryWithdrawalProjection(eventId);
  queryBlockWithdrawalEntries = (headerHash: Buffer) =>
    this.queries.queryBlockWithdrawalEntries(headerHash);
  queryMergedEventBlockProof = (headerHashHex: string) =>
    this.queries.queryMergedEventBlockProof(headerHashHex);
  queryAddressHistory = (
    input: Parameters<MgNodeProjectionQueries["queryAddressHistory"]>[0],
  ) => this.queries.queryAddressHistory(input);
  queryRetainedDaPayload = (headerHash: Buffer) =>
    this.queries.queryRetainedDaPayload(headerHash);
  queryRetainedDaPayloadMeta = (headerHash: Buffer) =>
    this.queries.queryRetainedDaPayloadMeta(headerHash);
  queryRetainedDaPayloadSha256 = (headerHash: Buffer) =>
    this.queries.queryRetainedDaPayloadSha256(headerHash);

  async readOutputsMap(
    outRefHexes: readonly string[],
    head?: ReplicaHeadLevel,
    ledgerStore?: HistoricalLedgerStore,
  ): Promise<ReadonlyMap<string, Buffer>> {
    const { rows } = await this.queries.querySpendableUtxosByOutRefs({
      outRefs: outRefHexes.map((hex) => Buffer.from(hex, "hex")),
      head,
      ledgerStore,
    });
    const map = new Map<string, Buffer>();
    for (const row of rows) map.set(row.outref.toString("hex"), row.output);
    return map;
  }
}

const toSqliteInput = (value: unknown): SQLInputValue => {
  if (value === null || value === undefined) return null;
  if (typeof value === "boolean") return value ? 1 : 0;
  if (
    typeof value === "string" ||
    typeof value === "number" ||
    typeof value === "bigint" ||
    value instanceof Uint8Array
  ) {
    return value;
  }
  throw new Error(`Unsupported SQLite read parameter type: ${typeof value}`);
};

const CURSOR_SQL =
  "SELECT slot, hash, height, generation, origin_slot, origin_hash, pruned_through_slot FROM l1_follower_cursor";

/**
 * Opens a read-only SQLite WAL handle against `follower.sqlite` so HTTP UTxO
 * and deposit/withdrawal status queries never contend with the sync worker.
 */
export const openReadOnlyFollowerEventsReader = (
  input: Readonly<{
    followerPath: string;
    network: Network;
  }>,
): Readonly<{ l1Events: L1EventsReader; close: () => void }> => {
  const db = new DatabaseSync(input.followerPath);
  db.exec(
    "PRAGMA busy_timeout = 5000; PRAGMA query_only = ON; PRAGMA temp_store = MEMORY;",
  );
  const statements = new Map<string, StatementSync>();
  const prepare = (sql: string): StatementSync => {
    let stmt = statements.get(sql);
    if (stmt === undefined) {
      stmt = db.prepare(sql);
      statements.set(sql, stmt);
    }
    return stmt;
  };
  const isMissingTableError = (error: unknown): boolean =>
    error instanceof Error && /no such table/iu.test(error.message);
  const tx: SqlTx = {
    query: async (sql, params = []) => {
      try {
        return prepare(sql).all(...params.map(toSqliteInput)) as SqlRow[];
      } catch (error) {
        if (isMissingTableError(error)) return [];
        throw error;
      }
    },
    exec: async () => {
      throw new Error("Read-only follower handle does not permit exec()");
    },
  };
  // Serialize `BEGIN ... COMMIT` on this single SQLite connection so concurrent
  // async HTTP reads never overlap into nested `BEGIN` statements.
  let txLane: Promise<void> = Promise.resolve();
  const readOnlyStore: Pick<FactStore, "transaction" | "cursor"> = {
    cursor: async (): Promise<Cursor | null> => {
      let rows: SqlRow[];
      try {
        rows = prepare(CURSOR_SQL).all() as SqlRow[];
      } catch (error) {
        if (isMissingTableError(error)) return null;
        throw error;
      }
      const row = rows[0];
      if (row === undefined) return null;
      return {
        point: { slot: Number(row.slot), hash: toBuffer(row.hash) },
        height: Number(row.height),
        generation: Number(row.generation),
        origin: {
          slot: Number(row.origin_slot),
          hash: toBuffer(row.origin_hash),
        },
        prunedThroughSlot: Number(row.pruned_through_slot),
      };
    },
    transaction: <T>(
      mode: "read" | "write",
      run: (sqlTx: SqlTx) => Promise<T>,
    ): Promise<T> => {
      if (mode !== "read") {
        return Promise.reject(
          new Error("Read-only follower handle refuses write transactions"),
        );
      }
      const next = txLane.then(async () => {
        db.exec("BEGIN");
        try {
          const result = await run(tx);
          db.exec("COMMIT");
          return result;
        } catch (error) {
          if (db.isTransaction) db.exec("ROLLBACK");
          throw error;
        }
      });
      txLane = next.then(
        () => undefined,
        () => undefined,
      );
      return next;
    },
  };
  return Object.freeze({
    l1Events: createFollowerL1EventsReader({
      store: readOnlyStore,
      network: input.network,
    }),
    close: () => {
      statements.clear();
      db.close();
    },
  });
};
