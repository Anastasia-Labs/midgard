import { mkdirSync, readFileSync, rmdirSync, writeFileSync } from "node:fs";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";

import { afterEach, describe, expect, it } from "vitest";

import {
  closeWatcherJournalDatabase,
  isWatcherJournalConfigurationError,
  isWatcherJournalIntegrityError,
  isWatcherJournalUnavailableError,
  openWatcherJournalDatabase,
  WATCHER_JOURNAL_DATABASE_FILE,
  type WatcherJournalDatabase,
  watcherJournalIntegrityFailure,
  watcherJournalUnavailable,
} from "../../src/fault-proofs/watcher-journal-database.js";
import {
  journalDirectory,
  removeJournalDirectories,
  TEST_JOURNAL_KEY,
  TEST_JOURNAL_POLICY_ID,
} from "../support/watcher-journal-fixture.js";

afterEach(removeJournalDirectories);

const DECISIONS = "watcher_fault_decisions";
const open = (
  journalRoot: string,
  hubOraclePolicyId: string = TEST_JOURNAL_POLICY_ID,
): WatcherJournalDatabase =>
  openWatcherJournalDatabase({
    journalRoot,
    hubOraclePolicyId,
    authenticationKey: TEST_JOURNAL_KEY,
  });

const put = (database: WatcherJournalDatabase, key: string, state: string) =>
  database.transaction((tx) =>
    tx.put("fault_decisions", {
      key,
      scope: `doubleSpend:${key}`,
      state,
      body: { key, state },
    }),
  );

/** Three rows over four revisions; the database is closed afterwards, as a
 * process exit would leave it. */
const seeded = async (): Promise<string> => {
  const root = await journalDirectory("midgard-journal-integrity");
  const database = open(root);
  put(database, "a", "queued");
  put(database, "b", "queued");
  put(database, "c", "queued");
  put(database, "a", "active");
  closeWatcherJournalDatabase(root);
  return root;
};

/** Changes the file with a raw connection, as disk corruption SQLite does
 * not detect (a flipped bit inside a record) would. */
const edit = (root: string, sql: string, ...params: string[]): void => {
  const raw = new DatabaseSync(join(root, WATCHER_JOURNAL_DATABASE_FILE));
  try {
    raw.prepare(sql).run(...params);
  } finally {
    raw.close();
  }
};

const restart = (root: string) => () => open(root);

const thrown = (run: () => unknown): unknown => {
  try {
    run();
  } catch (error) {
    return error;
  }
  throw new Error("expected a failure");
};

describe("watcher journal database integrity at startup", () => {
  it("opens an untouched journal and serves its rows", async () => {
    const root = await seeded();
    const database = open(root);
    expect(database.head("fault_decisions")).toEqual({
      revision: 4,
      liveRows: 3,
    });
    expect(database.row("fault_decisions", "a")?.state).toBe("active");
  });

  it("refuses a row body the disk corrupted", async () => {
    const root = await seeded();
    edit(
      root,
      `UPDATE ${DECISIONS} SET body = ? WHERE row_key = 'b'`,
      JSON.stringify({ key: "b", state: "finished" }),
    );
    expect(restart(root)).toThrow("row b MAC differs");
  });

  it("refuses a row state the disk corrupted", async () => {
    const root = await seeded();
    edit(
      root,
      `UPDATE ${DECISIONS} SET state = 'finished' WHERE row_key = 'b'`,
    );
    expect(restart(root)).toThrow("row b MAC differs");
  });

  it("refuses a head counter corrupted behind its rows", async () => {
    const root = await seeded();
    edit(
      root,
      "UPDATE watcher_journal_heads SET revision = 3 WHERE journal = 'fault_decisions'",
    );
    expect(restart(root)).toThrow("row a is newer than the head");
  });

  it("refuses a key the journals were not written under as configuration, not corruption", async () => {
    const root = await seeded();
    const failure = thrown(() =>
      openWatcherJournalDatabase({
        journalRoot: root,
        hubOraclePolicyId: TEST_JOURNAL_POLICY_ID,
        authenticationKey: Uint8Array.from({ length: 32 }, () => 0x5a),
      }),
    );
    expect(isWatcherJournalConfigurationError(failure)).toBe(true);
    expect(String(failure)).toContain(
      "the journals were written under another authentication key",
    );
    expect(watcherJournalIntegrityFailure(root)).toBeNull();
    // The right key still opens them.
    expect(open(root).head("fault_decisions").liveRows).toBe(3);
  });

  it("refuses another deployment's hub-oracle policy id at open, even when empty, without latching corruption", async () => {
    const root = await journalDirectory("midgard-journal-deployment");
    open(root);
    closeWatcherJournalDatabase(root);
    const other = "22".repeat(28);
    const failure = thrown(() => open(root, other));
    expect(isWatcherJournalConfigurationError(failure)).toBe(true);
    expect(String(failure)).toContain(
      `the journals belong to deployment ${TEST_JOURNAL_POLICY_ID}, not ${other}`,
    );
    expect(watcherJournalIntegrityFailure(root)).toBeNull();
    // The original deployment still opens them; a second deployment cannot share the open handle.
    open(root);
    const second = thrown(() => open(root, other));
    expect(isWatcherJournalConfigurationError(second)).toBe(true);
    expect(String(second)).toContain("already open under another deployment");
  });

  it("refuses a malformed key and a second key for an open root as configuration", async () => {
    const root = await seeded();
    expect(
      isWatcherJournalConfigurationError(
        thrown(() =>
          openWatcherJournalDatabase({
            journalRoot: root,
            hubOraclePolicyId: TEST_JOURNAL_POLICY_ID,
            authenticationKey: new Uint8Array(31),
          }),
        ),
      ),
    ).toBe(true);
    open(root);
    const second = thrown(() =>
      openWatcherJournalDatabase({
        journalRoot: root,
        hubOraclePolicyId: TEST_JOURNAL_POLICY_ID,
        authenticationKey: Uint8Array.from({ length: 32 }, () => 0x5a),
      }),
    );
    expect(isWatcherJournalConfigurationError(second)).toBe(true);
    expect(String(second)).toContain("already open under another key");
  });

  it("refuses a journal directory that is not canonical and durable as configuration", () => {
    for (const journalRoot of ["relative/journals", "/tmp/journals", "/"])
      expect(
        isWatcherJournalConfigurationError(
          thrown(() =>
            openWatcherJournalDatabase({
              journalRoot,
              hubOraclePolicyId: TEST_JOURNAL_POLICY_ID,
              authenticationKey: TEST_JOURNAL_KEY,
            }),
          ),
        ),
      ).toBe(true);
  });

  it("latches a file that is not a database (SQLITE_NOTADB)", async () => {
    const root = await journalDirectory("midgard-journal-integrity");
    writeFileSync(
      join(root, WATCHER_JOURNAL_DATABASE_FILE),
      Buffer.alloc(8_192, 0x5a),
    );
    const failure = thrown(restart(root));
    expect(isWatcherJournalIntegrityError(failure)).toBe(true);
    expect(String(failure)).toContain("file is not a database");
    expect(watcherJournalIntegrityFailure(root)).toContain(
      "file is not a database",
    );
  });

  it("latches a database whose pages are damaged (SQLITE_CORRUPT)", async () => {
    const root = await seeded();
    const path = join(root, WATCHER_JOURNAL_DATABASE_FILE);
    const bytes = readFileSync(path);
    // Keep the header page; overwrite every later page.
    writeFileSync(
      path,
      Buffer.concat([
        bytes.subarray(0, 4_096),
        Buffer.alloc(bytes.length - 4_096, 0xff),
      ]),
    );
    const failure = thrown(restart(root));
    expect(isWatcherJournalIntegrityError(failure)).toBe(true);
    expect(String(failure)).toContain("malformed");
    expect(watcherJournalIntegrityFailure(root)).toContain("malformed");
  });

  it("throws the latched failure from every later call, even one that would succeed", async () => {
    const root = await seeded();
    const database = open(root);
    // A row edited under the open connection fails its MAC when read.
    edit(
      root,
      `UPDATE ${DECISIONS} SET state = 'finished' WHERE row_key = 'b'`,
    );
    expect(() => database.row("fault_decisions", "b")).toThrow(
      "row b MAC differs",
    );
    // Row a is untouched, yet the refused journals throw the first failure.
    expect(() => database.row("fault_decisions", "a")).toThrow(
      "row b MAC differs",
    );
    expect(() => open(root)).toThrow("row b MAC differs");
  });
});

describe("watcher journal counts", () => {
  it("authenticates the stored row a staged write replaces", async () => {
    const root = await seeded();
    const database = open(root);
    edit(
      root,
      `UPDATE ${DECISIONS} SET state = 'finished' WHERE row_key = 'b'`,
    );
    // The count itself must refuse, before any commit reads the row.
    let counted: unknown;
    thrown(() =>
      database.transaction((tx) => {
        tx.put("fault_decisions", {
          key: "b",
          scope: "doubleSpend:b",
          state: "active",
          body: { key: "b", state: "active" },
        });
        counted = thrown(() => tx.count("fault_decisions", "active"));
        throw new Error("rolled back");
      }),
    );
    expect(counted).toSatisfy(isWatcherJournalIntegrityError);
    expect(watcherJournalIntegrityFailure(root)).toContain("row b MAC differs");
  });
});

describe("watcher journal database open failures", () => {
  it("retries an open that could not complete, without latching it", async () => {
    const root = await journalDirectory("midgard-journal-unavailable");
    // A directory where the database file belongs: SQLite cannot open it.
    const path = join(root, WATCHER_JOURNAL_DATABASE_FILE);
    mkdirSync(path);
    const failure = thrown(() => open(root));
    expect(isWatcherJournalUnavailableError(failure)).toBe(true);
    expect(watcherJournalUnavailable(root)).toContain(
      "unable to open database file",
    );
    expect(watcherJournalIntegrityFailure(root)).toBeNull();
    // Once the cause clears, the next open succeeds: no restart.
    rmdirSync(path);
    expect(open(root).head("fault_decisions").revision).toBe(0);
    expect(watcherJournalUnavailable(root)).toBeNull();
  });
});
