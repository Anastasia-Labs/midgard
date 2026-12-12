import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  createLedgerStore,
  EMPTY_LEDGER_ROOT,
  LedgerEntryNotCanonical,
  LedgerMutationRefused,
  ledgerProof,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import { openSqliteLedgerStorage } from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import { oracleLedgerRoot } from "@al-ft/midgard-fault-proofs/test-support/ledger-root-oracle";
import {
  appliedEntries,
  event,
  expectLedgerMatches,
  testLedgerEntries,
  testOutRef,
} from "@al-ft/midgard-fault-proofs/test-support/ledger-store-conformance";
import {
  createNativeMpfBatchEngine,
  defaultNativeMpfOwnerBinaryPath,
} from "@al-ft/midgard-mpf-native";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { openReplicaLedgerStore } from "../src/native-ledger-store.js";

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

describe("native Rust MPF LedgerStore + binary SQLite", () => {
  const engine = createNativeMpfBatchEngine({
    binaryPath: defaultNativeMpfOwnerBinaryPath(),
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

    // Exact refusal semantics (including non-zero index resolution): duplicate insert, absent delete, non-canonical entry.
    await expect(c.apply(event([], [300, 200]))).rejects.toSatisfy(
      (error: unknown) =>
        error instanceof LedgerMutationRefused &&
        error.reason === "present" &&
        error.index === 1,
    );
    await expect(c.apply(event([200, 9999], []))).rejects.toSatisfy(
      (error: unknown) =>
        error instanceof LedgerMutationRefused &&
        error.reason === "absent" &&
        error.index === 1,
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

  it("matches pure-JS LedgerStore roots, refcounts, and empty-root transitions on a multi-level block", async () => {
    const initial = testLedgerEntries(0, 250);
    const initialRoot = await oracleLedgerRoot(initial);
    const deletes = Array.from({ length: 125 }, (_, i) => i);
    const inserts = Array.from({ length: 125 }, (_, i) => 1_000 + i);
    const blockMutations = event(deletes, inserts);

    const jsStorage = openSqliteLedgerStorage(await freshPath());
    const nativeStorage = openSqliteLedgerStorage(await freshPath());
    try {
      const jsStore = createLedgerStore(jsStorage);
      const nativeStore = createLedgerStore(nativeStorage, { engine });

      const jsBase = await jsStore.admit(initial, initialRoot);
      const nativeBase = await nativeStore.admit(initial, initialRoot);
      expect(nativeBase.root).toBe(jsBase.root);

      const jsAfter = await jsBase.apply(blockMutations);
      await jsStore.persist(jsAfter);

      const nativeAfter = await nativeBase.apply(blockMutations);
      await nativeStore.persist(nativeAfter);

      expect(nativeAfter.root).toBe(jsAfter.root);
      expect(await nativeStorage.counts()).toEqual(await jsStorage.counts());

      const tiny = await (
        await nativeStore.at(EMPTY_LEDGER_ROOT)
      ).apply(event([], [42]));
      const emptyAgain = await tiny.apply(event([42], []));
      expect(emptyAgain.root).toBe(EMPTY_LEDGER_ROOT);
    } finally {
      jsStorage.close();
      nativeStorage.close();
    }
  });

  it("opens disk-backed NativeKvLedgerStore via openReplicaLedgerStore with reopen, proofs, and UTxO GC", async () => {
    const path = await freshPath();
    const base = testLedgerEntries(0, 50);
    const baseRoot = await oracleLedgerRoot(base);
    const step1 = event([0, 1, 2], [200, 201]);
    const step2 = event([200, 10], [300, 301]);
    const after1 = appliedEntries(base, step1);
    const after2 = appliedEntries(after1, step2);
    const after2Root = await oracleLedgerRoot(after2);
    const headHex = "cd".repeat(32);

    const first = openReplicaLedgerStore({
      path,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      expect(first.nativeEnabled).toBe(true);
      const admitted = await first.store.admit(base, baseRoot);
      const { ledger: post, roots } = await admitted.applySteps!([
        step1,
        step2,
      ]);
      expect(roots[0]).toBe(await oracleLedgerRoot(after1));
      expect(roots[1]).toBe(after2Root);

      // Unpersisted staged ledgerProof works cleanly
      expect((await ledgerProof(post, testOutRef(300))).length).toBeGreaterThan(
        0,
      );

      await first.store.persist(post);
      await first.storage.verifiedHead.write(headHex);
      expect(await first.storage.verifiedHead.read()).toBe(headHex);
    } finally {
      await first.close();
    }

    // Reopen cold from disk and verify persisted roots, proofs, and retain UTxO GC
    const reopened = openReplicaLedgerStore({
      path,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      expect(reopened.nativeEnabled).toBe(true);
      expect(await reopened.storage.verifiedHead.read()).toBe(headHex);
      const tip = await reopened.store.at(after2Root);
      await expectLedgerMatches(tip, after2);
      expect((await ledgerProof(tip, testOutRef(301))).length).toBeGreaterThan(
        0,
      );

      const retained = await reopened.store.retain(new Set([after2Root]));
      expect(retained.notRetained.size).toBe(0);
      const counts = await reopened.storage.counts();
      expect(counts.roots).toBe(1);
      expect(counts.outputs).toBe(after2.length);
    } finally {
      await reopened.close();
    }
  });
});
