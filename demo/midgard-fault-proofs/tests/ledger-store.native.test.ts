import { existsSync } from "node:fs";
import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  createNativeMpfBatchEngine,
  defaultNativeMpfOwnerBinaryPath,
} from "@al-ft/midgard-mpf-native";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import {
  createLedgerStore,
  EMPTY_LEDGER_ROOT,
  LedgerEntryNotCanonical,
  LedgerMutationRefused,
} from "../src/ledger-store/index.js";
import { openSqliteLedgerStorage } from "../src/ledger-store/sqlite.js";
import { oracleLedgerRoot } from "./support/ledger-root-oracle.js";
import {
  appliedEntries,
  event,
  expectLedgerMatches,
  testLedgerEntries,
  testOutRef,
} from "./support/ledger-store-conformance.js";

const binaryPath = defaultNativeMpfOwnerBinaryPath();
const hasNativeBinary = existsSync(binaryPath);

const directories: string[] = [];
const freshPath = async () => {
  const directory = await mkdtemp(join(tmpdir(), "ledger-store-native-"));
  directories.push(directory);
  return join(directory, "ledger.sqlite");
};

afterEach(async () => {
  await Promise.all(
    directories
      .splice(0)
      .map((directory) => rm(directory, { recursive: true, force: true })),
  );
});

describe.skipIf(!hasNativeBinary)(
  "native Rust MPF LedgerStore + binary SQLite",
  () => {
    const engine = createNativeMpfBatchEngine({
      binaryPath,
      nodeCacheBytes: 64 * 1024 * 1024,
    });

    afterAll(async () => {
      await engine.close();
    });

    it("matches JS oracle roots, MPF proofs, entries, reopens, and retain counts", async () => {
      const path = await freshPath();
      const base = testLedgerEntries(0, 60);
      const baseRoot = await oracleLedgerRoot(base);

      const first = openSqliteLedgerStorage(path);
      const store = createLedgerStore(first, { engine });
      const a = await store.admit(base, baseRoot);
      await expectLedgerMatches(a, base);

      const step1 = event([0, 5, 17], [100, 101, 102]);
      const b = await a.apply(step1);
      await store.persist(b);
      const bEntries = appliedEntries(base, step1);
      await expectLedgerMatches(b, bEntries);

      const step2 = event([100, 12], [200, 201]);
      const c = await b.apply(step2);
      await store.persist(c);
      const cEntries = appliedEntries(bEntries, step2);
      await expectLedgerMatches(c, cEntries);

      // Exact refusal semantics: duplicate insert, absent delete, non-canonical entry.
      await expect(c.apply(event([], [200]))).rejects.toSatisfy(
        (error: unknown) =>
          error instanceof LedgerMutationRefused &&
          error.reason === "present" &&
          error.index === 0,
      );
      await expect(c.apply(event([9999], []))).rejects.toSatisfy(
        (error: unknown) =>
          error instanceof LedgerMutationRefused &&
          error.reason === "absent" &&
          error.index === 0,
      );
      await expect(
        c.apply([
          {
            type: "insert",
            outRef: testOutRef(500),
            output: Buffer.from("ff", "hex"),
          },
        ]),
      ).rejects.toBeInstanceOf(LedgerEntryNotCanonical);

      first.close();

      // Reopen and verify persisted binary SQLite nodes + MPF proofs + retain cleanup.
      const second = openSqliteLedgerStorage(path);
      try {
        const reopened = createLedgerStore(second, { engine });
        await expectLedgerMatches(await reopened.at(a.root), base);
        await expectLedgerMatches(await reopened.at(b.root), bEntries);
        await expectLedgerMatches(await reopened.at(c.root), cEntries);
        await reopened.retain(new Set([c.root]));
        await expectLedgerMatches(await reopened.at(c.root), cEntries);
      } finally {
        second.close();
      }
    });

    it("applies a 2,000-tx block (4,000 ops) with exact parity to pure-JS LedgerStore", async () => {
      const initial = testLedgerEntries(0, 4_000);
      const initialRoot = await oracleLedgerRoot(initial);
      const deletes = Array.from({ length: 2_000 }, (_, i) => i);
      const inserts = Array.from({ length: 2_000 }, (_, i) => 10_000 + i);
      const blockMutations = event(deletes, inserts);

      const jsStorage = openSqliteLedgerStorage(await freshPath());
      const nativeStorage = openSqliteLedgerStorage(await freshPath());
      try {
        const jsStore = createLedgerStore(jsStorage);
        const nativeStore = createLedgerStore(nativeStorage, { engine });

        const jsBase = await jsStore.admit(initial, initialRoot);
        const nativeBase = await nativeStore.admit(initial, initialRoot);
        expect(nativeBase.root).toBe(jsBase.root);

        const jsStarted = performance.now();
        const jsAfter = await jsBase.apply(blockMutations);
        await jsStore.persist(jsAfter);
        const jsMs = performance.now() - jsStarted;

        const nativeStarted = performance.now();
        const nativeAfter = await nativeBase.apply(blockMutations);
        await nativeStore.persist(nativeAfter);
        const nativeMs = performance.now() - nativeStarted;

        expect(nativeAfter.root).toBe(jsAfter.root);
        expect(await nativeStorage.counts()).toEqual(await jsStorage.counts());

        // Verify empty rollback & delete back to empty root works too.
        const tiny = await (
          await nativeStore.at(EMPTY_LEDGER_ROOT)
        ).apply(event([], [42]));
        const emptyAgain = await tiny.apply(event([42], []));
        expect(emptyAgain.root).toBe(EMPTY_LEDGER_ROOT);

        console.log(
          `[native-ledger-store] 4,000-op block apply+persist: pure-JS=${jsMs.toFixed(1)}ms native-Rust=${nativeMs.toFixed(1)}ms speedup=${(jsMs / Math.max(1, nativeMs)).toFixed(2)}x`,
        );
      } finally {
        jsStorage.close();
        nativeStorage.close();
      }
    }, 120_000);
  },
);
