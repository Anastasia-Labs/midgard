import { copyFileSync, mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync, type StatementSync } from "node:sqlite";

import {
  RollbackWith,
  type SqlBackend,
  type SqlRow,
  type SqlTx,
  type SqlValue,
  type TransactionOptions,
} from "../sql/backend.js";
import { sqliteDialect } from "../sql/sqlite-backend.js";
import {
  type ApplyResult,
  createFactStore,
  type FactStore,
  type FactStoreOptions,
  internalLiveSets,
} from "../store/fact-store.js";
import type { BlockSummary } from "../types.js";

type SqliteParam = null | number | bigint | string | Uint8Array;

const toSqliteParam = (value: SqlValue): SqliteParam => {
  if (typeof value === "boolean") return value ? 1 : 0;
  if (Array.isArray(value))
    throw new Error("SQLite has no array parameters; use the dialect encoder");
  return value;
};

class Mutex {
  private tail: Promise<void> = Promise.resolve();
  run<T>(task: () => Promise<T>): Promise<T> {
    const result = this.tail.then(task);
    this.tail = result.then(
      () => undefined,
      () => undefined,
    );
    return result;
  }
}

type SavepointBackend = Readonly<{
  backend: SqlBackend;
  pushSavepoint(name: string): Promise<void>;
  rollbackSavepoint(name: string, popCount: number): Promise<void>;
}>;

/**
 * Test-only SQLite backend for forward-only reference replay stores.
 * Uses `journal_mode = MEMORY` + `synchronous = OFF` and nested SQLite
 * `SAVEPOINT`s so rollbacks restore exact B-tree state in microseconds
 * without invoking the follower's `rewind()` SQL or replaying from height 0.
 */
const openSavepointSqliteBackend = (path: string): SavepointBackend => {
  const database = new DatabaseSync(path);
  database.exec(`
    PRAGMA journal_mode = MEMORY;
    PRAGMA synchronous = OFF;
    PRAGMA temp_store = MEMORY;
    PRAGMA foreign_keys = ON;
  `);
  const statements = new Map<string, StatementSync>();
  const prepare = (sql: string): StatementSync => {
    let statement = statements.get(sql);
    if (statement === undefined) {
      statement = database.prepare(sql);
      statements.set(sql, statement);
    }
    return statement;
  };
  const tx: SqlTx = {
    query: async (sql, params = []) =>
      prepare(sql).all(...params.map(toSqliteParam)) as SqlRow[],
    exec: async (sql) => {
      database.exec(sql);
    },
  };
  const mutex = new Mutex();
  let depth = 0;
  let txSeq = 0;
  return {
    pushSavepoint: (name) =>
      mutex.run(async () => {
        database.exec(`SAVEPOINT ${name}`);
        depth += 1;
      }),
    rollbackSavepoint: (name, popCount) =>
      mutex.run(async () => {
        database.exec(`ROLLBACK TO SAVEPOINT ${name}`);
        database.exec(`RELEASE SAVEPOINT ${name}`);
        depth = Math.max(0, depth - popCount);
      }),
    backend: {
      dialect: sqliteDialect,
      transaction: <T>(
        mode: "write" | "read",
        run: (tx: SqlTx) => Promise<T>,
        options?: TransactionOptions,
      ) =>
        mutex.run(async () => {
          options?.signal?.throwIfAborted();
          if (depth === 0) {
            database.exec(mode === "write" ? "BEGIN IMMEDIATE" : "BEGIN");
            try {
              const value = await run(tx);
              database.exec("COMMIT");
              return value;
            } catch (error) {
              if (database.isTransaction) database.exec("ROLLBACK");
              if (error instanceof RollbackWith) return error.value as T;
              throw error;
            }
          }
          if (mode === "read") {
            try {
              return await run(tx);
            } catch (error) {
              if (error instanceof RollbackWith) return error.value as T;
              throw error;
            }
          }
          const sp = `tx_${++txSeq}`;
          database.exec(`SAVEPOINT ${sp}`);
          try {
            const value = await run(tx);
            database.exec(`RELEASE SAVEPOINT ${sp}`);
            return value;
          } catch (error) {
            database.exec(`ROLLBACK TO SAVEPOINT ${sp}`);
            database.exec(`RELEASE SAVEPOINT ${sp}`);
            if (error instanceof RollbackWith) return error.value as T;
            throw error;
          }
        }),
      acquireWriterLease: async () => ({
        lost: () => false,
        release: async () => undefined,
      }),
      close: async () => {
        await mutex.run(async () => {
          if (database.isTransaction) database.exec("ROLLBACK");
          statements.clear();
          database.close();
        });
      },
    },
  };
};

type SavepointEntry = Readonly<{
  name: string;
  added: readonly string[];
  removed: readonly string[];
  trackedBefore: ReturnType<FactStore["trackedSet"]>;
  bumpedEpoch: boolean;
}>;

export type RollingReferenceOptions = Readonly<{
  optionsFor: (dialect: "sqlite") => FactStoreOptions;
  /** Bootstraps an empty SQLite reference store at height 0 (start + init + initial seeds). */
  bootstrap: (store: FactStore) => Promise<void>;
  /** Optional replay hook called after applying each block at `height`. */
  afterHeight?: (store: FactStore, height: number) => Promise<void>;
  /** True when rollbacks never go below `maxHeight - k` (e.g. pruned runs). */
  monotonicFloor?: boolean;
  k: number;
}>;

export type RollingSqliteReference = Readonly<{
  readonly store: FactStore;
  applyBlock(
    block: BlockSummary,
    canonical: readonly BlockSummary[],
  ): Promise<ApplyResult>;
  rollbackTo(
    targetLength: number,
    canonical: readonly BlockSummary[],
  ): Promise<void>;
  rebuild(canonical: readonly BlockSummary[]): Promise<void>;
  close(): Promise<void>;
}>;

/**
 * Forward-only SQLite reference store backed by bounded SQLite `SAVEPOINT`s
 * over a lazily materialized rolling committed base checkpoint (`<= tip - lag`).
 * Never invokes `rewind()`: every restored state is byte-for-byte identical to
 * a fresh forward-only replay of `canonical`.
 */
export const createRollingSqliteReference = async (
  options: RollingReferenceOptions,
): Promise<RollingSqliteReference> => {
  const lag = options.monotonicFloor
    ? Math.max(options.k * 2, 16)
    : Math.max(options.k * 64, 512);
  const window = lag + Math.max(options.k * 64, 512);

  let baseDir: string | null = null;
  let basePath: string | null = null;
  let baseStore: FactStore | null = null;
  let baseLength = 0;

  let refPath: string | null = null;
  let refSeq = 0;
  let spSeq = 0;
  let savepoints: SavepointEntry[] = [];

  const openMemoryRef = async (): Promise<{
    backend: SavepointBackend;
    store: FactStore;
  }> => {
    const backend = openSavepointSqliteBackend(":memory:");
    const store = createFactStore(
      backend.backend,
      options.optionsFor("sqlite"),
    );
    await options.bootstrap(store);
    return { backend, store };
  };

  let { backend: refBackend, store: refStore } = await openMemoryRef();

  const applyWithSavepoint = async (
    block: BlockSummary,
  ): Promise<ApplyResult> => {
    const spName = `blk_${++spSeq}`;
    await refBackend.pushSavepoint(spName);
    const live = internalLiveSets.get(refStore);
    if (live === undefined)
      throw new Error("missing internal live set for reference store");
    // Snapshot exact pre-block live set so outputs created and spent within
    // the same block (present in `result.spent` but never in pre-block `live`)
    // are never re-added on savepoint rollback.
    const beforeLive = new Set(live);
    const trackedBefore = refStore.trackedSet();
    const result = await refStore.applyBlock(block);
    if (result.kind !== "applied") {
      await refBackend.rollbackSavepoint(spName, 1);
      return result;
    }
    let bumpedEpoch = false;
    if (options.afterHeight !== undefined) {
      const readEpoch = async (): Promise<number> => {
        const rows = await refStore.transaction("read", (tx) =>
          tx.query("SELECT writer_epoch FROM l1_follower_writer"),
        );
        return Number(rows[0]?.writer_epoch ?? 0);
      };
      const epochBefore = await readEpoch();
      await options.afterHeight(refStore, block.height);
      bumpedEpoch = (await readEpoch()) !== epochBefore;
    }
    const added: string[] = [];
    const removed: string[] = [];
    for (const key of live) if (!beforeLive.has(key)) added.push(key);
    for (const key of beforeLive) if (!live.has(key)) removed.push(key);
    savepoints.push({
      name: spName,
      added,
      removed,
      trackedBefore,
      bumpedEpoch,
    });
    return result;
  };

  const closeRef = async (): Promise<void> => {
    await refStore.close();
    if (refPath !== null) {
      rmSync(refPath, { force: true });
      refPath = null;
    }
  };

  const closeBase = async (): Promise<void> => {
    if (baseStore !== null) {
      await baseStore.close();
      baseStore = null;
    }
    baseLength = 0;
    basePath = null;
    if (baseDir !== null) {
      rmSync(baseDir, { recursive: true, force: true });
      baseDir = null;
    }
  };

  const compact = async (canonical: readonly BlockSummary[]): Promise<void> => {
    const targetBase = canonical.length - lag;
    if (targetBase <= baseLength) return;
    if (baseStore === null) {
      baseDir = mkdtempSync(join(tmpdir(), "midgard-l1-ref-"));
      basePath = join(baseDir, "base.db");
      const baseBackend = openSavepointSqliteBackend(basePath);
      baseStore = createFactStore(
        baseBackend.backend,
        options.optionsFor("sqlite"),
      );
      await options.bootstrap(baseStore);
      baseLength = 0;
    }
    for (let i = baseLength; i < targetBase; i += 1) {
      const block = canonical[i]!;
      const applied = await baseStore.applyBlock(block);
      if (applied.kind !== "applied")
        throw new Error(`reference base replay: ${applied.kind}`);
      await options.afterHeight?.(baseStore, block.height);
    }
    baseLength = targetBase;
    await closeRef();
    const nextPath = join(baseDir!, `ref-${++refSeq}.db`);
    copyFileSync(basePath!, nextPath);
    refPath = nextPath;
    const nextBackend = openSavepointSqliteBackend(nextPath);
    const nextStore = createFactStore(
      nextBackend.backend,
      options.optionsFor("sqlite"),
    );
    nextStore.setTrackedSet(baseStore.trackedSet());
    const started = await nextStore.start();
    if (started.kind !== "ready")
      throw new Error(`reference clone start: ${started.kind}`);
    refBackend = nextBackend;
    refStore = nextStore;
    savepoints = [];
    for (let i = baseLength; i < canonical.length; i += 1) {
      const applied = await applyWithSavepoint(canonical[i]!);
      if (applied.kind !== "applied")
        throw new Error(`reference suffix replay: ${applied.kind}`);
    }
  };

  const rebuild = async (canonical: readonly BlockSummary[]): Promise<void> => {
    await closeRef();
    await closeBase();
    savepoints = [];
    if (canonical.length >= window) {
      baseDir = mkdtempSync(join(tmpdir(), "midgard-l1-ref-"));
      basePath = join(baseDir, "base.db");
      const baseBackend = openSavepointSqliteBackend(basePath);
      baseStore = createFactStore(
        baseBackend.backend,
        options.optionsFor("sqlite"),
      );
      await options.bootstrap(baseStore);
      const targetBase = canonical.length - lag;
      for (let i = 0; i < targetBase; i += 1) {
        const block = canonical[i]!;
        const applied = await baseStore.applyBlock(block);
        if (applied.kind !== "applied")
          throw new Error(`reference base rebuild: ${applied.kind}`);
        await options.afterHeight?.(baseStore, block.height);
      }
      baseLength = targetBase;
      const nextPath = join(baseDir, `ref-${++refSeq}.db`);
      copyFileSync(basePath, nextPath);
      refPath = nextPath;
      const nextBackend = openSavepointSqliteBackend(nextPath);
      const nextStore = createFactStore(
        nextBackend.backend,
        options.optionsFor("sqlite"),
      );
      nextStore.setTrackedSet(baseStore.trackedSet());
      const started = await nextStore.start();
      if (started.kind !== "ready")
        throw new Error(`reference clone start: ${started.kind}`);
      refBackend = nextBackend;
      refStore = nextStore;
      for (let i = baseLength; i < canonical.length; i += 1) {
        const applied = await applyWithSavepoint(canonical[i]!);
        if (applied.kind !== "applied")
          throw new Error(`reference suffix rebuild: ${applied.kind}`);
      }
      return;
    }
    const fresh = await openMemoryRef();
    refBackend = fresh.backend;
    refStore = fresh.store;
    for (const block of canonical) {
      const applied = await applyWithSavepoint(block);
      if (applied.kind !== "applied")
        throw new Error(`reference rebuild: ${applied.kind}`);
    }
  };

  return {
    get store() {
      return refStore;
    },
    applyBlock: async (block, canonical) => {
      const result = await applyWithSavepoint(block);
      if (result.kind === "applied" && savepoints.length >= window)
        await compact(canonical);
      return result;
    },
    rollbackTo: async (targetLength, canonical) => {
      if (targetLength < baseLength) {
        await rebuild(canonical);
        return;
      }
      const targetSpCount = targetLength - baseLength;
      if (targetSpCount >= savepoints.length) return;
      const sp = savepoints[targetSpCount]!;
      const popCount = savepoints.length - targetSpCount;
      await refBackend.rollbackSavepoint(sp.name, popCount);
      const live = internalLiveSets.get(refStore);
      if (live === undefined)
        throw new Error("missing internal live set for reference store");
      let needsEpochResync = false;
      let restoredTracked = sp.trackedBefore;
      while (savepoints.length > targetSpCount) {
        const entry = savepoints.pop()!;
        restoredTracked = entry.trackedBefore;
        if (entry.bumpedEpoch) needsEpochResync = true;
        for (const key of entry.added) live.delete(key);
        for (const key of entry.removed) live.add(key);
      }
      refStore.setTrackedSet(restoredTracked);
      // If `afterHeight` called `start()` on a rolled-back block, SQLite rolled
      // back `l1_follower_writer.writer_epoch` while `refStore`'s closure kept
      // the newer epoch; re-calling `start()` resyncs the writer epoch cleanly.
      if (needsEpochResync) {
        const restarted = await refStore.start();
        if (restarted.kind !== "ready")
          throw new Error(`reference rollback restart: ${restarted.kind}`);
      }
    },
    rebuild,
    close: async () => {
      await closeRef();
      await closeBase();
    },
  };
};
