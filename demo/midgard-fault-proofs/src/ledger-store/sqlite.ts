/**
 * The SQLite storage adapter, for `mg-node` and `mg-challenger`. A separate
 * entry point (`./ledger-store/sqlite`) so that loading the ledger store never
 * loads `node:sqlite`.
 *
 * Nodes are stored in compact binary form (`@al-ft/midgard-mpf-native/node-codec`),
 * keyed by their 32 hash bytes, and outputs keyed by their out-ref bytes; each
 * row carries its reference count. The dead queue is a table of node hashes.
 * Every change to them is one IMMEDIATE transaction.
 *
 * The same database keeps the verified confirmed head
 * (`replayed-ledger.confirmed.ts`), one header hash, beside the ledgers it
 * speaks of; a write of it is one statement.
 */
import { DatabaseSync } from "node:sqlite";

import {
  isSqliteMutexBusy,
  SqliteProcessMutex,
} from "@al-ft/midgard-core/sqlite-process-mutex";
import {
  decodeStoredNodeBody,
  encodeStoredNodeBody,
} from "@al-ft/midgard-mpf-native/node-codec";

import type {
  LedgerStorage,
  LedgerStorageChange,
  NodeHash,
  OutRefHex,
} from "./storage.js";

export type SqliteLedgerStorage = LedgerStorage & {
  /** The verified confirmed head: `undefined` until first written, and
   * durable once `write` resolves. */
  readonly verifiedHead: {
    read(): Promise<string | undefined>;
    write(headerHash: string): Promise<void>;
  };
  /** Closes the database and releases the writer lease. */
  close(): void;
};

const SCHEMA = `
  CREATE TABLE IF NOT EXISTS ledger_nodes (
    hash BLOB PRIMARY KEY,
    refs INTEGER NOT NULL,
    node BLOB NOT NULL
  ) WITHOUT ROWID;
  CREATE TABLE IF NOT EXISTS ledger_outputs (
    out_ref BLOB PRIMARY KEY,
    refs INTEGER NOT NULL,
    output BLOB NOT NULL
  ) WITHOUT ROWID;
  CREATE TABLE IF NOT EXISTS ledger_roots (
    root BLOB PRIMARY KEY
  ) WITHOUT ROWID;
  CREATE TABLE IF NOT EXISTS ledger_dead (
    hash BLOB PRIMARY KEY
  ) WITHOUT ROWID;
  CREATE TABLE IF NOT EXISTS ledger_verified_head (
    id INTEGER PRIMARY KEY CHECK (id = 0),
    header_hash BLOB NOT NULL
  );
`;

const bytes = (hex: string): Buffer => Buffer.from(hex, "hex");
const bufferView = (value: Uint8Array): Buffer =>
  Buffer.isBuffer(value)
    ? value
    : Buffer.from(value.buffer, value.byteOffset, value.byteLength);
const hex = (value: Uint8Array): string => bufferView(value).toString("hex");

export const DEFAULT_SQLITE_CACHE_SIZE_BYTES = 128 * 1024 * 1024;
export const DEFAULT_SQLITE_READER_CACHE_SIZE_BYTES = 64 * 1024 * 1024;
export const DEFAULT_SQLITE_MMAP_SIZE_BYTES = 256 * 1024 * 1024;

export type SqliteCachePragmaOptions = Readonly<{
  cacheSizeBytes?: number | undefined;
  mmapSizeBytes?: number | undefined;
  defaultCacheSizeBytes?: number | undefined;
  env?: NodeJS.ProcessEnv | undefined;
  inMemory?: boolean | undefined;
}>;

const parseOptionalByteEnv = (
  env: NodeJS.ProcessEnv,
  name: string,
  minValue: number,
): number | undefined => {
  const raw = env[name]?.trim();
  if (raw === undefined || raw.length === 0) return undefined;
  if (!/^[0-9]+$/u.test(raw)) {
    throw new Error(`${name} must be an integer byte count >= ${minValue}`);
  }
  const parsed = Number(raw);
  if (!Number.isSafeInteger(parsed) || parsed < minValue) {
    throw new Error(`${name} must be a safe integer >= ${minValue}`);
  }
  return parsed;
};

/**
 * Resolves SQLite page-cache and mmap byte budgets from explicit options or
 * `MIDGARD_SQLITE_CACHE_BYTES` / `MIDGARD_SQLITE_MMAP_BYTES` env overrides.
 */
export const resolveSqliteCachePragmas = (
  options: SqliteCachePragmaOptions = {},
): Readonly<{ cacheSizeKib: number; mmapSizeBytes: number }> => {
  const env = options.env ?? process.env;
  const cacheBytes =
    options.cacheSizeBytes ??
    parseOptionalByteEnv(env, "MIDGARD_SQLITE_CACHE_BYTES", 1024) ??
    options.defaultCacheSizeBytes ??
    DEFAULT_SQLITE_CACHE_SIZE_BYTES;
  if (!Number.isSafeInteger(cacheBytes) || cacheBytes < 1024) {
    throw new Error("SQLite cacheSizeBytes must be a safe integer >= 1024");
  }
  const mmapBytes =
    options.inMemory === true
      ? 0
      : (options.mmapSizeBytes ??
        parseOptionalByteEnv(env, "MIDGARD_SQLITE_MMAP_BYTES", 0) ??
        DEFAULT_SQLITE_MMAP_SIZE_BYTES);
  if (!Number.isSafeInteger(mmapBytes) || mmapBytes < 0) {
    throw new Error("SQLite mmapSizeBytes must be a non-negative safe integer");
  }
  return {
    cacheSizeKib: -Math.floor(cacheBytes / 1024),
    mmapSizeBytes: mmapBytes,
  };
};

/** Builds the SQLite `PRAGMA` statements for cache size, temp store, and mmap. */
export const buildSqliteCachePragmaSql = (
  options: SqliteCachePragmaOptions = {},
): string => {
  const { cacheSizeKib, mmapSizeBytes } = resolveSqliteCachePragmas(options);
  return mmapSizeBytes > 0
    ? `PRAGMA cache_size = ${cacheSizeKib}; PRAGMA temp_store = MEMORY; PRAGMA mmap_size = ${mmapSizeBytes};`
    : `PRAGMA cache_size = ${cacheSizeKib}; PRAGMA temp_store = MEMORY;`;
};

export type OpenSqliteLedgerStorageOptions = Readonly<{
  cacheSizeBytes?: number;
  mmapSizeBytes?: number;
}>;

/**
 * Opens (creating when absent) the ledger database at `path`. The process
 * holds a writer lease on `<path>.writer-lease` until `close`; a second
 * opener is refused while it is held.
 */
export const openSqliteLedgerStorage = (
  path: string,
  options?: OpenSqliteLedgerStorageOptions,
): SqliteLedgerStorage => {
  const cachePragmas = buildSqliteCachePragmaSql({
    ...options,
    inMemory: path === ":memory:",
  });
  let lease: SqliteProcessMutex;
  try {
    lease = SqliteProcessMutex.acquire(`${path}.writer-lease`);
  } catch (error) {
    if (isSqliteMutexBusy(error))
      throw new Error(`ledger database ${path} is open in another process`);
    throw error;
  }
  const database = new DatabaseSync(path, {
    enableForeignKeyConstraints: true,
  });
  try {
    database.exec(`
      PRAGMA journal_mode = WAL;
      PRAGMA synchronous = FULL;
      PRAGMA busy_timeout = 5000;
      ${cachePragmas}
      ${SCHEMA}
    `);
  } catch (error) {
    database.close();
    lease.close();
    throw error;
  }

  const statement = {
    node: database.prepare("SELECT node FROM ledger_nodes WHERE hash = ?"),
    nodeRefs: database.prepare("SELECT refs FROM ledger_nodes WHERE hash = ?"),
    putNode: database.prepare(
      "INSERT INTO ledger_nodes (hash, refs, node) VALUES (?, ?, ?)",
    ),
    setNodeRefs: database.prepare(
      "UPDATE ledger_nodes SET refs = ? WHERE hash = ?",
    ),
    deleteNode: database.prepare("DELETE FROM ledger_nodes WHERE hash = ?"),
    output: database.prepare(
      "SELECT output FROM ledger_outputs WHERE out_ref = ?",
    ),
    outputRefs: database.prepare(
      "SELECT refs FROM ledger_outputs WHERE out_ref = ?",
    ),
    putOutput: database.prepare(
      "INSERT INTO ledger_outputs (out_ref, refs, output) VALUES (?, ?, ?)",
    ),
    setOutputRefs: database.prepare(
      "UPDATE ledger_outputs SET refs = ? WHERE out_ref = ?",
    ),
    deleteOutput: database.prepare(
      "DELETE FROM ledger_outputs WHERE out_ref = ?",
    ),
    roots: database.prepare("SELECT root FROM ledger_roots"),
    putRoot: database.prepare(
      "INSERT OR IGNORE INTO ledger_roots (root) VALUES (?)",
    ),
    deleteRoot: database.prepare("DELETE FROM ledger_roots WHERE root = ?"),
    dead: database.prepare("SELECT hash FROM ledger_dead LIMIT ?"),
    queueDead: database.prepare(
      "INSERT OR IGNORE INTO ledger_dead (hash) VALUES (?)",
    ),
    unqueueDead: database.prepare("DELETE FROM ledger_dead WHERE hash = ?"),
    verifiedHead: database.prepare(
      "SELECT header_hash FROM ledger_verified_head WHERE id = 0",
    ),
    setVerifiedHead: database.prepare(
      "INSERT INTO ledger_verified_head (id, header_hash) VALUES (0, ?) ON CONFLICT (id) DO UPDATE SET header_hash = excluded.header_hash",
    ),
    countNodes: database.prepare(
      "SELECT COUNT(*) AS n, COALESCE(SUM(refs), 0) AS refs FROM ledger_nodes",
    ),
    countOutputs: database.prepare(
      "SELECT COUNT(*) AS n, COALESCE(SUM(refs), 0) AS refs FROM ledger_outputs",
    ),
    countRoots: database.prepare(
      "SELECT COUNT(*) AS n, 0 AS refs FROM ledger_roots",
    ),
    countDead: database.prepare(
      "SELECT COUNT(*) AS n, 0 AS refs FROM ledger_dead",
    ),
  };

  const refsOf = (query: typeof statement.nodeRefs, keys: readonly string[]) =>
    keys.map((key) => {
      const row = query.get(bytes(key)) as
        | { refs: number | bigint }
        | undefined;
      return row === undefined ? undefined : Number(row.refs);
    });

  const apply = (change: LedgerStorageChange) => {
    for (const [hash, { node, refs }] of change.putNodes)
      statement.putNode.run(bytes(hash), refs, encodeStoredNodeBody(node));
    for (const [hash, refs] of change.nodeRefs)
      statement.setNodeRefs.run(refs, bytes(hash));
    for (const hash of change.deleteNodes)
      statement.deleteNode.run(bytes(hash));
    for (const [outRef, { output, refs }] of change.putOutputs)
      statement.putOutput.run(bytes(outRef), refs, output);
    for (const [outRef, refs] of change.outputRefs)
      statement.setOutputRefs.run(refs, bytes(outRef));
    for (const outRef of change.deleteOutputs)
      statement.deleteOutput.run(bytes(outRef));
    for (const root of change.addRoots) statement.putRoot.run(bytes(root));
    for (const root of change.removeRoots)
      statement.deleteRoot.run(bytes(root));
    for (const hash of change.queueDead) statement.queueDead.run(bytes(hash));
    for (const hash of change.unqueueDead)
      statement.unqueueDead.run(bytes(hash));
  };

  const count = (query: typeof statement.countNodes) => {
    const row = query.get() as { n: number | bigint; refs: number | bigint };
    return { n: Number(row.n), refs: Number(row.refs) };
  };

  return {
    readNodes: async (hashes: readonly NodeHash[]) =>
      hashes.map((hash) => {
        const row = statement.node.get(bytes(hash)) as
          | { node: Uint8Array }
          | undefined;
        return row === undefined ? undefined : decodeStoredNodeBody(row.node);
      }),
    readOutputs: async (outRefs: readonly OutRefHex[]) =>
      outRefs.map((outRef) => {
        const row = statement.output.get(bytes(outRef)) as
          | { output: Uint8Array }
          | undefined;
        return row === undefined ? undefined : bufferView(row.output);
      }),
    nodeRefs: async (hashes) => refsOf(statement.nodeRefs, hashes),
    outputRefs: async (outRefs) => refsOf(statement.outputRefs, outRefs),
    retainedRoots: async () =>
      (statement.roots.all() as { root: Uint8Array }[]).map(({ root }) =>
        hex(root),
      ),
    deadNodes: async (limit) =>
      (statement.dead.all(limit) as { hash: Uint8Array }[]).map(({ hash }) =>
        hex(hash),
      ),
    write: async (change) => {
      database.exec("BEGIN IMMEDIATE");
      try {
        apply(change);
        database.exec("COMMIT");
      } catch (error) {
        database.exec("ROLLBACK");
        throw error;
      }
    },
    counts: async () => {
      const nodes = count(statement.countNodes);
      const outputs = count(statement.countOutputs);
      return {
        nodes: nodes.n,
        outputs: outputs.n,
        roots: count(statement.countRoots).n,
        nodeRefs: nodes.refs,
        outputRefs: outputs.refs,
        dead: count(statement.countDead).n,
      };
    },
    verifiedHead: {
      read: async () => {
        const row = statement.verifiedHead.get() as
          | { header_hash: Uint8Array }
          | undefined;
        return row === undefined ? undefined : hex(row.header_hash);
      },
      write: async (headerHash) => {
        statement.setVerifiedHead.run(bytes(headerHash));
      },
    },
    close: () => {
      try {
        database.close();
      } finally {
        lease.close();
      }
    },
  };
};
