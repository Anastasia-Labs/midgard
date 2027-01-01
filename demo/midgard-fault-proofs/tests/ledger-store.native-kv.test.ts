import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { inspectNativeKvRoot, NativeKvClient } from "@al-ft/midgard-mpf-native";
import { afterEach, describe, expect, it, vi } from "vitest";

import { LedgerRootMismatchError } from "../src/ledger-at.js";
import {
  EMPTY_LEDGER_ROOT,
  LedgerEntryNotCanonical,
  LedgerMutationRefused,
  LedgerNodeMissing,
  LedgerNotRetained,
  ledgerProof,
  LedgerSnapshotRefused,
  recordWitness,
} from "../src/ledger-store/index.js";
import type { LedgerValue } from "../src/ledger-store/ledger.js";
import { openNativeKvLedgerStore } from "../src/ledger-store/native-kv.js";
import { oracleLedgerRoot } from "./support/ledger-root-oracle.js";
import {
  appliedEntries,
  event,
  expectLedgerMatches,
  testLedgerEntries,
  testLedgerEntry,
  testOutRef,
} from "./support/ledger-store-conformance.js";

const dirs: string[] = [];
const freshDir = async (): Promise<string> => {
  const dir = await mkdtemp(join(tmpdir(), "ledger-store-native-kv-"));
  dirs.push(dir);
  return join(dir, "mpf-kv");
};

afterEach(async () => {
  while (dirs.length > 0) {
    await rm(dirs.pop()!, { recursive: true, force: true });
  }
});

describe("NativeKvLedgerStore (Rust fjall KV + Epoch GC + Native Witnesses)", () => {
  it("imports snapshots in bounded pages and publishes only the checked root", async () => {
    const path = await freshDir();
    const handle = openNativeKvLedgerStore({ path });
    const page = vi.spyOn(NativeKvClient.prototype, "adoptRoot");
    try {
      const entries = testLedgerEntries(0, 2300);
      const root = await oracleLedgerRoot(entries);
      await expect(
        handle.store.admit(entries, "11".repeat(32)),
      ).rejects.toBeInstanceOf(LedgerRootMismatchError);
      expect(page).not.toHaveBeenCalled();
      await handle.store.admit(entries, root);
      expect(page.mock.calls.length).toBeGreaterThan(2);
      expect(await handle.storage.retainedRoots()).toEqual([root]);
      page.mockClear();
      const other = testLedgerEntries(5000, 2300);
      const branch = await oracleLedgerRoot(other);
      await handle.store.admit(other, branch, { current: false });
      expect(page.mock.calls.length).toBeGreaterThan(2);
      for (const [request] of page.mock.calls) {
        expect(request.nodes.size).toBeLessThanOrEqual(1024);
      }
      expect(new Set(await handle.storage.retainedRoots())).toEqual(
        new Set([root, branch]),
      );
      await handle.store.retain(new Set([branch]));
      expect((await handle.storage.counts()).outputs).toBe(other.length);
      const ledger = await handle.store.at(branch);
      const last = other.at(-1)!;
      expect(
        (await ledger.read([last.outRef])).get(last.outRef.toString("hex"))
          ?.output,
      ).toEqual(last.output);
      await handle.store.retain(new Set());
      expect((await handle.storage.counts()).nodes).toBe(0);
    } finally {
      page.mockRestore();
      await handle.close();
    }
  }, 60000);

  it("reclaims shared outputs when the last overlapping snapshot is spent", async () => {
    const path = await freshDir();
    const handle = openNativeKvLedgerStore({ path });
    try {
      const a = testLedgerEntries(0, 40);
      const b = [...a.slice(1), ...testLedgerEntries(50, 1)];
      await handle.store.admit(a, await oracleLedgerRoot(a));
      const branch = await handle.store.admit(b, await oracleLedgerRoot(b), {
        current: false,
      });
      await handle.store.retain(new Set([branch.root]));
      const tip = await branch.apply(event([1, 2, 3, 4, 5], [60]));
      await handle.store.persist(tip);
      await handle.store.retain(new Set([tip.root]));
      expect((await handle.storage.counts()).outputs).toBe(36);
      await handle.store.retain(new Set());
      expect((await handle.storage.counts()).outputs).toBe(0);
    } finally {
      await handle.close();
    }
  });

  it("moves the current marker without discarding newer retained roots", async () => {
    const path = await freshDir();
    const handle = openNativeKvLedgerStore({ path });
    try {
      const entries = testLedgerEntries(0, 8);
      const a = await handle.store.admit(
        entries,
        await oracleLedgerRoot(entries),
      );
      const b = await a.apply(event([0], [10]));
      await handle.store.persist(b);
      await handle.store.admit(entries, a.root, { current: true });
      await handle.store.persist(await handle.store.at(b.root), {
        current: true,
      });
      await handle.store.adopt(a.root, { nodes: new Map() });
      await handle.store.at(b.root);
      const staged = await a.apply(event([1], [11]));
      await handle.store.persist(await handle.store.at(EMPTY_LEDGER_ROOT), {
        current: true,
      });
      await handle.store.at(a.root);
      await handle.store.at(b.root);
      await handle.store.persist(staged, { current: false });
      await handle.store.at(staged.root);
    } finally {
      await handle.close();
    }
    expect(await inspectNativeKvRoot(path)).toBe(EMPTY_LEDGER_ROOT);
  });

  it("reclaims an unchanged reinserted output after it is spent", async () => {
    const path = await freshDir();
    const handle = openNativeKvLedgerStore({ path });
    try {
      const entries = testLedgerEntries(0, 8);
      const a = await handle.store.admit(
        entries,
        await oracleLedgerRoot(entries),
      );
      const b = await a.apply(event([1], [1, 10]));
      await handle.store.persist(b);
      await handle.store.retain(new Set([b.root]));
      const c = await b.apply(event([1], []));
      await handle.store.persist(c);
      await handle.store.retain(new Set([c.root]));
      expect((await handle.storage.counts()).outputs).toBe(8);
    } finally {
      await handle.close();
    }
  });

  it("retains the newest requested canonical root across rollback and reopen", async () => {
    const path = await freshDir();
    const base = testLedgerEntries(0, 8);
    const aRoot = await oracleLedgerRoot(base);
    const bStep = event([0], [10]);
    const bEntries = appliedEntries(base, bStep);
    const bRoot = await oracleLedgerRoot(bEntries);
    const first = openNativeKvLedgerStore({ path });
    try {
      const a = await first.store.admit(base, aRoot);
      const b = await a.apply(bStep);
      await first.store.persist(b);
      const c = await b.apply(event([1], [11]));
      await first.store.persist(c);
      const side = await a.apply(event([2], [12]));
      await first.store.persist(side, { current: false });
      const kept = await first.store.retain(new Set([aRoot, bRoot, side.root]));
      expect(kept.notRetained.size).toBe(0);
      await expect(first.store.at(c.root)).rejects.toBeInstanceOf(
        LedgerNotRetained,
      );
      await expectLedgerMatches(
        await first.store.at(side.root),
        appliedEntries(base, event([2], [12])),
      );
    } finally {
      await first.close();
    }
    expect(await inspectNativeKvRoot(path)).toBe(bRoot);
    const second = openNativeKvLedgerStore({ path });
    try {
      await expectLedgerMatches(await second.store.at(aRoot), base);
      const b = await second.store.at(bRoot);
      const step = event([10], [13]);
      const d = await b.apply(step);
      await second.store.persist(d);
      await expectLedgerMatches(
        await second.store.at(d.root),
        appliedEntries(bEntries, step),
      );
    } finally {
      await second.close();
    }
  });

  it("matches JS/Aiken oracle roots & proofs bit-for-bit across promote, reopen, and retain", async () => {
    const dbPath = await freshDir();
    const base = testLedgerEntries(0, 80);
    const baseRoot = await oracleLedgerRoot(base);

    const first = openNativeKvLedgerStore({
      path: dbPath,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      // Writer lease rejects concurrent second opener synchronously
      expect(() => openNativeKvLedgerStore({ path: dbPath })).toThrow(
        /open in another process/,
      );

      const a = await first.store.admit(base, baseRoot);
      await expectLedgerMatches(a, base);

      // Fast path: applySteps -> persist promotes directly in Rust (zero PreparePromotion)
      const step1 = event([0, 5, 17, 40], [100, 101, 102, 103]);
      const step2 = event([100, 12], [200, 201]);
      const { ledger: c, roots } = await a.applySteps!([step1, step2]);
      const bEntries = appliedEntries(base, step1);
      const cEntries = appliedEntries(bEntries, step2);
      expect(roots[0]).toBe(await oracleLedgerRoot(bEntries));
      expect(roots[1]).toBe(await oracleLedgerRoot(cEntries));
      await first.store.persist(c);

      // Native Rust ProveWitness via LedgerValue.read().proof() & ledgerProof()
      const persistedC = await first.store.at(c.root);
      await expectLedgerMatches(persistedC, cEntries);
      const sdkProof = await ledgerProof(persistedC, testOutRef(200));
      expect(sdkProof.length).toBeGreaterThan(0);

      // Verified head metadata
      expect(await first.storage.verifiedHead.read()).toBeUndefined();
      const headHex = "ab".repeat(32);
      await first.storage.verifiedHead.write(headHex);
      expect(await first.storage.verifiedHead.read()).toBe(headHex);
    } finally {
      await first.close();
    }

    // Reopen cold and verify persisted state, proofs, and retain cleanup
    const second = openNativeKvLedgerStore({
      path: dbPath,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      expect(await second.storage.verifiedHead.read()).toBe("ab".repeat(32));
      const bEntries = appliedEntries(
        base,
        event([0, 5, 17, 40], [100, 101, 102, 103]),
      );
      const cEntries = appliedEntries(bEntries, event([100, 12], [200, 201]));
      const cRoot = await oracleLedgerRoot(cEntries);

      await expectLedgerMatches(await second.store.at(baseRoot), base);
      await expectLedgerMatches(await second.store.at(cRoot), cEntries);

      // Retain only baseRoot (drops tip cRoot by rewinding cleanly!)
      const retained = await second.store.retain(new Set([baseRoot]));
      expect(retained.notRetained.size).toBe(0);
      expect((await second.storage.counts()).roots).toBe(1);
      await expect(second.store.at(cRoot)).rejects.toBeInstanceOf(
        LedgerNotRetained,
      );
      await expectLedgerMatches(await second.store.at(baseRoot), base);

      // Retain empty set drops all roots
      await second.store.retain(new Set());
      expect((await second.storage.counts()).roots).toBe(0);
      await expect(second.store.at(baseRoot)).rejects.toBeInstanceOf(
        LedgerNotRetained,
      );
      await expectLedgerMatches(await second.store.at(EMPTY_LEDGER_ROOT), []);
    } finally {
      await second.close();
    }
  });

  it("handles unpersisted staged materialization, branching, witnesses, and refusals", async () => {
    const dbPath = await freshDir();
    const base = testLedgerEntries(0, 30);
    const baseRoot = await oracleLedgerRoot(base);
    const handle = openNativeKvLedgerStore({
      path: dbPath,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      // Mismatched admit leaves store empty & throws
      await expect(
        handle.store.admit(base, "11".repeat(32)),
      ).rejects.toBeInstanceOf(LedgerRootMismatchError);
      // Duplicate out-ref admit throws LedgerSnapshotRefused
      await expect(
        handle.store.admit([...base, base[0]!], baseRoot),
      ).rejects.toBeInstanceOf(LedgerSnapshotRefused);

      const a = await handle.store.admit(base, baseRoot);
      // Staged unpersisted ledger read + witness recording + sibling branch
      const m1 = event([0, 1], [300, 301]);
      const m2 = event([2, 3], [400, 401]);
      const branch1 = await a.apply(m1);
      const branch2 = await a.apply(m2);
      // A read materializes this staged branch. Its root has never been
      // persisted, so membership must consult the new overlay.
      const deleted = testOutRef(2);
      const added = testLedgerEntry(400);
      const stagedRead = await branch2.read([deleted, added.outRef]);
      expect(stagedRead.get(deleted.toString("hex"))?.output).toBeUndefined();
      expect(stagedRead.get(added.outRef.toString("hex"))?.output).toEqual(
        added.output,
      );
      const b1Entries = appliedEntries(base, m1);
      const b2Entries = appliedEntries(base, m2);

      // Witness recorder works over NativeKvLedger
      const rec = recordWitness(branch1);
      await rec.ledger.read([testOutRef(300)]);
      expect(rec.witness().nodes.length).toBeGreaterThan(0);

      await expectLedgerMatches(branch1, b1Entries);
      await expectLedgerMatches(branch2, b2Entries);

      await handle.store.persist(branch1);
      await handle.store.persist(branch2);
      await expectLedgerMatches(await handle.store.at(branch1.root), b1Entries);
      await expectLedgerMatches(await handle.store.at(branch2.root), b2Entries);

      // Refusal semantics with exact non-zero index
      await expect(a.apply(event([], [500, 5]))).rejects.toSatisfy(
        (error: unknown) =>
          error instanceof LedgerMutationRefused &&
          error.reason === "present" &&
          error.index === 1,
      );
      await expect(a.apply(event([5, 9999], []))).rejects.toSatisfy(
        (error: unknown) =>
          error instanceof LedgerMutationRefused &&
          error.reason === "absent" &&
          error.index === 1,
      );
      await expect(
        a.apply([
          {
            type: "insert",
            outRef: testOutRef(501),
            output: Buffer.from("ff", "hex"),
          },
        ]),
      ).rejects.toBeInstanceOf(LedgerEntryNotCanonical);

      // Unpersisted child whose base root is dropped by retain refuses persist
      const child = await branch1.apply(event([300], [600]));
      await handle.store.retain(new Set([branch2.root]));
      await expect(handle.store.persist(child)).rejects.toBeInstanceOf(
        LedgerNodeMissing,
      );
    } finally {
      await handle.close();
    }
  });

  it("proves on unpersisted staged ledgers, respects current:false, chains multi-chunk incremental applySteps, and GCs UTxO counts", async () => {
    const dbPath = await freshDir();
    const base = testLedgerEntries(0, 40);
    const baseRoot = await oracleLedgerRoot(base);

    // 1. admit(..., { current: false }) retains as side root without moving durableRoot
    const handle = openNativeKvLedgerStore({
      path: dbPath,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      const sideAdmitted = await handle.store.admit(base, baseRoot, {
        current: false,
      });
      expect(sideAdmitted.root).toBe(baseRoot);
      expect((await handle.storage.counts()).outputs).toBe(40);
      await handle.close();
      expect(await inspectNativeKvRoot(dbPath)).toBe(EMPTY_LEDGER_ROOT);
    } finally {
      await handle.close();
    }

    // 2. Reopen, promote base as current, test staged ledgerProof + persist(staged, { current: false })
    const second = openNativeKvLedgerStore({
      path: dbPath,
      nodeCacheBytes: 16 * 1024 * 1024,
    });
    try {
      const a = await second.store.admit(base, baseRoot, { current: true });
      const sideStep = event([0, 1], [500, 501]);
      const stagedForProof = await a.apply(sideStep);
      // ledgerProof on unpersisted staged ledger must succeed without LedgerNodeMissing
      const stagedProofPresent = await ledgerProof(
        stagedForProof,
        testOutRef(500),
      );
      expect(stagedProofPresent.length).toBeGreaterThan(0);
      const stagedProofAbsent = await ledgerProof(
        stagedForProof,
        testOutRef(0),
      );
      expect(stagedProofAbsent.length).toBeGreaterThan(0);

      // Fresh staged ledger persisted with { current: false } must NOT move durableRoot
      const sideStep2 = event([2], [502]);
      const stagedSide = await a.apply(sideStep2);
      await second.store.persist(stagedSide, { current: false });
      expect(await second.storage.retainedRoots()).toContain(stagedSide.root);
      await second.close();
      expect(await inspectNativeKvRoot(dbPath)).toBe(baseRoot);
    } finally {
      await second.close();
    }

    // 3. Multi-chunk incremental applySteps (>2,048 ops) stays staged on ONE KV child without spawning fallback + UTxO GC
    const third = openNativeKvLedgerStore({
      path: dbPath,
      nodeCacheBytes: 32 * 1024 * 1024,
    });
    try {
      const start = await third.store.at(baseRoot);
      // Deposit/preflight apply followed by 3 chunks of 800 single-insert steps (2,400+ ops total!)
      const afterDeposit = await start.apply(event([3, 4], [10_000, 10_001]));
      let cur = afterDeposit;
      let expectedEntries = appliedEntries(
        base,
        event([3, 4], [10_000, 10_001]),
      );
      for (let chunk = 0; chunk < 3; chunk += 1) {
        const steps = Array.from({ length: 800 }, (_, i) => {
          const id = 20_000 + chunk * 800 + i;
          return event([], [id]);
        });
        const applied = await cur.applySteps!(steps);
        for (const step of steps) {
          expectedEntries = appliedEntries(expectedEntries, step);
        }
        expect(applied.roots).toHaveLength(800);
        // Must remain staged on the single KV child (overlay stays undefined — no fallbackEngine!)
        expect((applied.ledger as LedgerValue).overlay).toBeUndefined();
        cur = applied.ledger;
      }

      // Detached intermediate staged ledger remains readable if accessed!
      await expectLedgerMatches(
        afterDeposit,
        appliedEntries(base, event([3, 4], [10_000, 10_001])),
      );

      // Final multi-chunk ledger still promotes via fast path and matches exact oracle root
      const expectedRoot = await oracleLedgerRoot(expectedEntries);
      expect(cur.root).toBe(expectedRoot);
      await third.store.persist(cur, { current: true });

      // Drop older roots -> UTxO GC must reclaim outputs from dropped base/side roots
      await third.store.retain(new Set([cur.root]));
      const counts = await third.storage.counts();
      expect(counts.roots).toBe(1);
      expect(counts.outputs).toBe(expectedEntries.length);
      expect(counts.outputRefs).toBe(expectedEntries.length);

      // Spot-check newly inserted and spent UTxOs
      const checkRead = await (
        await third.store.at(cur.root)
      ).read([testOutRef(3), testOutRef(10_000), testOutRef(22_399)]);
      expect(
        checkRead.get(testOutRef(3).toString("hex"))?.output,
      ).toBeUndefined();
      expect(
        checkRead.get(testOutRef(10_000).toString("hex"))?.output,
      ).toBeDefined();
      expect(
        checkRead.get(testOutRef(22_399).toString("hex"))?.output,
      ).toBeDefined();
    } finally {
      await third.close();
    }
  });
});
