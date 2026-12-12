import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { ledgerEd25519SignatureReady } from "@al-ft/midgard-core";
import { DaLedgerSnapshotUnserved } from "@al-ft/midgard-core/da-transport";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { RETENTION_MS_PER_DAY } from "@al-ft/midgard-core/retention-window";
import { EMPTY_LEDGER_ROOT } from "@al-ft/midgard-fault-proofs/ledger-store";
import * as SDK from "@al-ft/midgard-sdk/core";
import {
  FUNDED_OUTPUT_LOVELACE,
  makeNativeTx,
  makeOutput,
  outRefFromByte,
  outRefFromTxId,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { afterEach, beforeAll, describe, expect, it, vi } from "vitest";

import { type WatcherLedgerSnapshotPeer } from "../src/da/ledger-snapshot-fetch.js";
import { createEagerLandedTipDriver } from "../src/landed-tip-driver.js";
import {
  type ReplicaAppliedBlock,
  type ReplicaCanonicalChainState,
  type ReplicaChainSource,
  type ReplicaHeadLevelChange,
  type ReplicaRollbackEvent,
} from "../src/landed-tip-replay.js";
import { openReplicaLedgerStore } from "../src/native-ledger-store.js";
import {
  createProjectedState,
  retainedPreprodPayloads,
  sortedHexMap,
} from "./support/replica-test-chain.js";
import {
  ALICE_ADDR_BYTES,
  ALICE_KEY,
  buildTestBlock,
  type BuiltTestBlock,
  queuedFrom,
} from "./support/test-block-builder.js";

const tempDirs: string[] = [];
const freshDb = async (): Promise<string> => {
  const dir = await mkdtemp(join(tmpdir(), "midgard-replica-test-"));
  tempDirs.push(dir);
  return join(dir, "ledger.sqlite");
};

beforeAll(() => ledgerEd25519SignatureReady());

afterEach(async () => {
  await Promise.all(
    tempDirs.splice(0).map((dir) => rm(dir, { recursive: true, force: true })),
  );
});

describe("createEagerLandedTipDriver + openReplicaLedgerStore", () => {
  it("advances eagerly with intra-block delta cancellation, head-level promotions, and full vs optimistic parity", async () => {
    const depA = outRefFromByte(0x01);
    const depB = outRefFromByte(0x02);
    const tx1 = makeNativeTx({
      spendInputs: [depA],
      referenceInputs: [],
      outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE, ALICE_ADDR_BYTES)],
      privateKey: ALICE_KEY,
    });
    const out1 = outRefFromTxId(tx1.txId, 0n);

    // Block 1 deposits depA; Block 2 chains tx1 (depA -> out1) + tx2 (out1 -> out2)
    // followed by deposit depB in canonical phase order (L2Transaction before Deposit).
    // Intra-block create+spend of out1 must cancel cleanly in Block 2's net delta!
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 100_000n,
      actions: [{ kind: "deposit", outRef: depA }],
    });
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 120_000n,
      actions: [
        { kind: "tx", spend: [depA] },
        { kind: "tx", spend: [out1] },
        { kind: "deposit", outRef: depB },
      ],
    });

    const blocks = new Map<string, BuiltTestBlock>([
      [b1.headerHash, b1],
      [b2.headerHash, b2],
    ]);
    let canonical: ReplicaCanonicalChainState = {
      tipHeight: 10,
      tipSlot: 200,
      confirmed: {
        headerHash: SDK.GENESIS_HEADER_HASH,
        utxosRoot: EMPTY_LEDGER_ROOT,
        endTimeMs: 0n,
        isFinal: true,
      },
      queue: [queuedFrom(b1, "landed", 200, 10)],
    };

    const source: ReplicaChainSource = {
      epoch: () => 0,
      readCanonicalState: async () => canonical,
      headerAt: async (hash) => blocks.get(hash)?.header,
      payloadAt: async (hash) => blocks.get(hash)?.payloadEnvelopeCbor,
      materialFor: async ({ headerHash }) => blocks.get(headerHash)!.material,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    };

    const fullStore = openReplicaLedgerStore({ path: await freshDb() });
    const optStore = openReplicaLedgerStore({ path: await freshDb() });
    try {
      const fullApplied: ReplicaAppliedBlock[] = [];
      const levelChanges: ReplicaHeadLevelChange[][] = [];
      const fullProj = createProjectedState();
      const fullDriver = createEagerLandedTipDriver({
        store: fullStore.store,
        source,
        verifyScripts: "full",
        handlers: {
          onBlockApplied: (block) => {
            fullApplied.push(block);
            fullProj.onBlockApplied(block);
          },
          onHeadLevelsChanged: (changes) => {
            levelChanges.push([...changes]);
          },
        },
      });

      const optProj = createProjectedState();
      const optDriver = createEagerLandedTipDriver({
        store: optStore.store,
        source,
        verifyScripts: "optimistic",
        handlers: { onBlockApplied: optProj.onBlockApplied },
      });

      const r1 = await fullDriver.sync();
      expect(r1.status).toBe("synced");
      if (r1.status === "synced") {
        expect(r1.tip.headerHash).toBe(b1.headerHash);
        expect(r1.tip.headLevel).toBe("landed");
        expect(r1.appliedCount).toBe(1);
      }
      expect(fullApplied[0]!.spent).toEqual([]);
      expect(fullApplied[0]!.produced.size).toBe(1);
      expect(sortedHexMap(fullProj.liveUtxos)).toEqual(
        sortedHexMap(b1.postLedger),
      );

      canonical = {
        ...canonical,
        tipHeight: 25,
        queue: [
          queuedFrom(b1, "safe", 200, 10),
          queuedFrom(b2, "landed", 500, 25),
        ],
      };
      expect((await fullDriver.sync()).status).toBe("synced");
      // Intra-block cancellation in B2: out1 was created by tx1 and spent by tx2,
      // so B2's net delta spends only depA and produces only out2 + depB (size 2).
      expect(fullApplied[1]!.spent).toEqual([depA.toString("hex")]);
      expect(fullApplied[1]!.produced.size).toBe(2);
      expect(fullApplied[1]!.produced.has(out1.toString("hex"))).toBe(false);
      expect(fullApplied[1]!.txIds).toEqual(b2.txIds);
      expect(levelChanges).toEqual([
        [{ headerHash: b1.headerHash, headLevel: "safe" }],
      ]);

      canonical = {
        tipHeight: 50,
        tipSlot: 1000,
        confirmed: {
          headerHash: b1.headerHash,
          utxosRoot: b1.header.utxosRoot,
          endTimeMs: b1.header.endTime,
          isFinal: false,
        },
        queue: [queuedFrom(b2, "safe", 500, 25)],
      };
      await fullDriver.sync();
      canonical = {
        ...canonical,
        tipHeight: 2500,
        confirmed: { ...canonical.confirmed, isFinal: true },
      };
      await fullDriver.sync();

      expect(levelChanges.slice(1)).toEqual([
        [
          { headerHash: b1.headerHash, headLevel: "merged" },
          { headerHash: b2.headerHash, headLevel: "safe" },
        ],
        [{ headerHash: b1.headerHash, headLevel: "final" }],
      ]);
      // Once B1 reaches final, tracked history trims below B1 and LedgerStore
      // retains only active roots (B1 + B2).
      expect(fullDriver.chain().map((b) => b.headerHash)).toEqual([
        b1.headerHash,
        b2.headerHash,
      ]);
      expect((await fullStore.storage.counts()).roots).toBe(2);

      // Optimistic mode syncing directly to the same final state matches byte-for-byte
      // (including catch-up replay through merged B1 -> queued B2).
      const optRes = await optDriver.sync();
      expect(optRes.status).toBe("synced");
      if (optRes.status === "synced") {
        expect(optRes.rolledBackCount).toBe(0);
      }
      expect(optDriver.tip()?.utxosRoot).toBe(fullDriver.tip()?.utxosRoot);
      expect(sortedHexMap(optProj.liveUtxos)).toEqual(
        sortedHexMap(fullProj.liveUtxos),
      );
      expect(sortedHexMap(fullProj.liveUtxos)).toEqual(
        sortedHexMap(b2.postLedger),
      );
    } finally {
      await fullStore.close();
      await optStore.close();
    }
  });

  it("unwinds identically on fraud-proof header removals and L1 reorgs vs fresh genesis replay", async () => {
    const dep1 = outRefFromByte(0x11);
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 100_000n,
      actions: [{ kind: "deposit", outRef: dep1 }],
    });
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 120_000n,
      actions: [
        { kind: "tx", spend: [dep1] },
        { kind: "deposit", outRef: outRefFromByte(0x12) },
      ],
    });
    const b3 = await buildTestBlock({
      prevHeaderHash: b2.headerHash,
      preLedger: b2.postLedger,
      endTime: 140_000n,
      actions: [{ kind: "deposit", outRef: outRefFromByte(0x13) }],
    });
    const b2Alt = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 125_000n,
      actions: [{ kind: "deposit", outRef: outRefFromByte(0x22) }],
    });
    const b3Alt = await buildTestBlock({
      prevHeaderHash: b2Alt.headerHash,
      preLedger: b2Alt.postLedger,
      endTime: 145_000n,
      actions: [{ kind: "deposit", outRef: outRefFromByte(0x23) }],
    });
    const b3Reorg = await buildTestBlock({
      prevHeaderHash: b2Alt.headerHash,
      preLedger: b2Alt.postLedger,
      endTime: 150_000n,
      actions: [
        { kind: "tx", spend: [dep1] },
        { kind: "deposit", outRef: outRefFromByte(0x33) },
      ],
    });

    const blocks = new Map(
      [b1, b2, b3, b2Alt, b3Alt, b3Reorg].map((b) => [b.headerHash, b]),
    );
    let epoch = 0;
    let canonical: ReplicaCanonicalChainState = {
      tipHeight: 30,
      tipSlot: 600,
      confirmed: {
        headerHash: SDK.GENESIS_HEADER_HASH,
        utxosRoot: EMPTY_LEDGER_ROOT,
        endTimeMs: 0n,
        isFinal: true,
      },
      queue: [
        queuedFrom(b1, "safe", 200, 10),
        queuedFrom(b2, "landed", 400, 20),
        queuedFrom(b3, "landed", 600, 30),
      ],
    };

    const source: ReplicaChainSource = {
      epoch: () => epoch,
      readCanonicalState: async () => canonical,
      headerAt: async (hash) => blocks.get(hash)?.header,
      payloadAt: async (hash) => blocks.get(hash)?.payloadEnvelopeCbor,
      materialFor: async ({ headerHash }) => blocks.get(headerHash)!.material,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    };

    const mainStore = openReplicaLedgerStore({ path: await freshDb() });
    const freshStore = openReplicaLedgerStore({ path: await freshDb() });
    try {
      const rollbacks: ReplicaRollbackEvent[] = [];
      const mainProj = createProjectedState();
      const driver = createEagerLandedTipDriver({
        store: mainStore.store,
        source,
        handlers: {
          onBlockApplied: mainProj.onBlockApplied,
          onRollback: (event) => {
            rollbacks.push(event);
            mainProj.onRollback(event);
          },
        },
      });

      await driver.sync();
      expect(driver.tip()?.headerHash).toBe(b3.headerHash);

      // Fraud-proof removal (same L1 epoch).
      canonical = {
        ...canonical,
        tipHeight: 35,
        queue: [
          queuedFrom(b1, "safe", 200, 10),
          queuedFrom(b2Alt, "landed", 640, 32),
          queuedFrom(b3Alt, "landed", 700, 35),
        ],
      };
      await driver.sync();
      expect(rollbacks[0]).toEqual({
        toHeaderHash: b1.headerHash,
        toUtxosRoot: b1.header.utxosRoot,
        rolledBackHeaders: [b3.headerHash, b2.headerHash],
        reason: "header_removed",
      });
      expect(sortedHexMap(mainProj.liveUtxos)).toEqual(
        sortedHexMap(b3Alt.postLedger),
      );

      // L1 chain reorg (epoch advances).
      epoch += 1;
      canonical = {
        ...canonical,
        tipHeight: 36,
        queue: [
          queuedFrom(b1, "safe", 200, 10),
          queuedFrom(b2Alt, "landed", 640, 32),
          queuedFrom(b3Reorg, "landed", 720, 36),
        ],
      };
      await driver.sync();
      expect(rollbacks[1]).toEqual({
        toHeaderHash: b2Alt.headerHash,
        toUtxosRoot: b2Alt.header.utxosRoot,
        rolledBackHeaders: [b3Alt.headerHash],
        reason: "reorg",
      });

      const freshProj = createProjectedState();
      const freshDriver = createEagerLandedTipDriver({
        store: freshStore.store,
        source,
        handlers: { onBlockApplied: freshProj.onBlockApplied },
      });
      await freshDriver.sync();

      expect(driver.tip()?.utxosRoot).toBe(freshDriver.tip()?.utxosRoot);
      expect(sortedHexMap(mainProj.liveUtxos)).toEqual(
        sortedHexMap(freshProj.liveUtxos),
      );
      expect(sortedHexMap(mainProj.liveUtxos)).toEqual(
        sortedHexMap(b3Reorg.postLedger),
      );
    } finally {
      await mainStore.close();
      await freshStore.close();
    }
  });

  it("bootstraps from a verified snapshot after 120 days of public Preprod retention", async () => {
    const b1 = await buildTestBlock({
      prevHeaderHash: SDK.GENESIS_HEADER_HASH,
      preLedger: new Map(),
      endTime: 100_000n,
      actions: [{ kind: "deposit", outRef: outRefFromByte(0x41) }],
    });
    const b2 = await buildTestBlock({
      prevHeaderHash: b1.headerHash,
      preLedger: b1.postLedger,
      endTime: 120_000n,
      actions: [
        { kind: "tx", spend: [outRefFromByte(0x41)] },
        { kind: "deposit", outRef: outRefFromByte(0x42) },
      ],
    });
    const b3 = await buildTestBlock({
      prevHeaderHash: b2.headerHash,
      preLedger: b2.postLedger,
      endTime: 140_000n,
      actions: [{ kind: "tx", spend: [outRefFromByte(0x42)] }],
    });

    const unservedPeer: WatcherLedgerSnapshotPeer = {
      identity: "unserved-peer",
      entries: async function* () {
        throw new DaLedgerSnapshotUnserved(
          "unserved-peer",
          b2.header.utxosRoot,
        );
      },
    };
    const corruptPeer: WatcherLedgerSnapshotPeer = {
      identity: "corrupt-peer",
      entries: async function* () {
        yield {
          outRef: outRefFromByte(0x99),
          output: makeOutput(FUNDED_OUTPUT_LOVELACE, ALICE_ADDR_BYTES),
        };
      },
    };
    const honestPeer: WatcherLedgerSnapshotPeer = {
      identity: "honest-peer",
      entries: async function* (root) {
        expect(root).toBe(b2.header.utxosRoot);
        for (const [key, output] of b2.postLedger) {
          yield { outRef: Buffer.from(key, "hex"), output };
        }
      },
    };

    const canonical: ReplicaCanonicalChainState = {
      tipHeight: 100,
      tipSlot: 2000,
      confirmed: {
        headerHash: b2.headerHash,
        utxosRoot: b2.header.utxosRoot,
        endTimeMs: b2.header.endTime,
        isFinal: true,
      },
      queue: [queuedFrom(b3, "landed", 2000, 100)],
    };

    const payloads = retainedPreprodPayloads(
      Number(b3.header.endTime) + 120 * RETENTION_MS_PER_DAY + 1,
      [b1, "none"],
      [b2, "confirmed_head"],
      [b3, "live_in_queue"],
    );
    expect([...payloads.keys()]).toEqual([b2.headerHash, b3.headerHash]);
    const requested: string[] = [];
    const bootstrapSource: ReplicaChainSource = {
      epoch: () => 0,
      readCanonicalState: async () => canonical,
      headerAt: async () => undefined,
      payloadAt: async (hash) => {
        requested.push(hash);
        return payloads.get(hash);
      },
      materialFor: async ({ headerHash }) => {
        expect(headerHash).toBe(b3.headerHash);
        return b3.material;
      },
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      snapshotPeers: () => [unservedPeer, corruptPeer, honestPeer],
    };

    const bootStore = openReplicaLedgerStore({ path: await freshDb() });
    try {
      const bootProj = createProjectedState();
      const installed = vi.fn(bootProj.onSnapshotBootstrapped);
      const logs: string[] = [];
      const driver = createEagerLandedTipDriver({
        store: bootStore.store,
        source: bootstrapSource,
        log: (line) => logs.push(line),
        handlers: { ...bootProj, onSnapshotBootstrapped: installed },
      });

      const res = await driver.sync();
      expect(res.status).toBe("synced");
      expect(installed.mock.calls[0]?.[0].utxosRoot).toBe(b2.header.utxosRoot);
      expect(requested).toEqual([b3.headerHash]);
      expect(driver.tip()?.headerHash).toBe(b3.headerHash);
      expect(driver.tip()?.utxosRoot).toBe(b3.header.utxosRoot);
      expect(sortedHexMap(bootProj.liveUtxos)).toEqual(
        sortedHexMap(b3.postLedger),
      );
      expect(logs.some((line) => line.includes("corrupt-peer"))).toBe(true);
    } finally {
      await bootStore.close();
    }
  });
});
