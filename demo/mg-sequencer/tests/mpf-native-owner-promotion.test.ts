import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import type { LedgerMutation } from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  NATIVE_MPF_EMPTY_ROOT,
  type NativeChildRpc,
  rpcStoreStats,
} from "@al-ft/midgard-mpf-native";
import { Effect } from "effect";
import { afterEach, beforeEach, describe, expect, it, vi } from "vitest";

import { moveNativeRoot } from "../src/landed-blocks/rebase.js";
import { replayDelta } from "../src/landed-blocks/replay-delta.js";
import type { LandedBlockRow } from "../src/landed-blocks/store.js";
import type { ProductionNativeMpfOwnerService } from "../src/services/mpf-native-owner/service.production-native-mpf-owner-service.js";
import { simDigest, simOutput } from "./helpers/landed-blocks-sim.universe.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinaryPresent,
  nativeOwnerBinarySha256,
  warnNativeOwnerBinaryAbsent,
} from "./helpers/native-owner-binary.js";
import {
  createOwnerService,
  ledgerStoreRecords,
  reachableNodes,
  seedOwnerLedger,
} from "./helpers/native-owner-ledger.js";
import { makeOutRefCbor } from "./midgard-output-helpers.js";

const binaryPresent = nativeOwnerBinaryPresent();
if (!binaryPresent) warnNativeOwnerBinaryAbsent("mpf-native-owner-promotion");

describe.skipIf(!binaryPresent)("foreign replay promotion", () => {
  let directory: string;
  let service: ProductionNativeMpfOwnerService;

  beforeEach(async () => {
    directory = await mkdtemp(join(tmpdir(), "midgard-native-promote-"));
    const dbPath = join(directory, "ledger");
    await seedOwnerLedger(dbPath, NATIVE_MPF_EMPTY_ROOT);
    service = await createOwnerService(dbPath, {
      binaryPath: nativeOwnerBinaryPath,
      binarySha256: nativeOwnerBinarySha256(),
    });
  });

  afterEach(async () => {
    await service?.close();
    await rm(directory, { recursive: true, force: true });
  });

  const rpc = () => (service as unknown as { rpc: NativeChildRpc }).rpc;
  const insert = (index: number, amount = 4_000_000n) => ({
    type: "insert" as const,
    outRef: makeOutRefCbor(simDigest("retained-rebase"), index),
    output: simOutput(amount),
  });

  const foreignStep = async (
    index: number,
    parent?: LandedBlockRow,
    hidden: readonly LedgerMutation[] = [],
  ) => {
    const base = parent?.utxosRoot ?? service.currentDurableRoot();
    const output = insert(index);
    let ledger = await service.ledger(base);
    if (hidden.length > 0) ledger = await ledger.apply(hidden);
    ledger = await ledger.apply([output]);
    const row: LandedBlockRow = {
      headerHash: simDigest("header-" + index.toString())
        .subarray(0, 28)
        .toString("hex"),
      parentHeaderHash: parent?.headerHash ?? "bb".repeat(28),
      parentUtxosRoot: base,
      utxosRoot: ledger.root,
      kind: "foreign",
      state: "processed",
      applied: false,
      spent: [],
      produced: [{ outref: output.outRef, output: output.output }],
      txIds: [],
      depositIds: [],
      withdrawals: [],
      forcedIds: [],
    };
    await service.persistLedger(
      ledger,
      await Effect.runPromise(replayDelta(base, row)),
    );
    return row;
  };

  const queue = async (length = 4) => {
    const rows: LandedBlockRow[] = [];
    for (let i = 0; i < length; i++)
      rows.push(await foreignStep(i, rows.at(-1)));
    return rows;
  };

  const move = (
    rows: readonly LandedBlockRow[],
    assertCurrent: Effect.Effect<void, unknown> = Effect.void,
  ) => {
    const first = rows[0]!;
    return Effect.runPromise(
      moveNativeRoot(
        service,
        {
          rows,
          removed: [],
          tip: rows.at(-1)!,
          live: [],
          landed: {
            frontier: {
              headerHash: first.parentHeaderHash,
              utxosRoot: first.parentUtxosRoot,
            },
            chain: rows,
          },
          steps: rows.map((row) => ({ ...row, row })),
          journals: { dispose: [], dead: [], deadCommits: new Set() },
        },
        { assertCurrent },
      ),
    );
  };

  it("finishes twenty SQL rows in order without another apply or reusing reserved epochs", async () => {
    const rows = await queue(20);
    const { tipEpoch, nextEpoch } = await rpcStoreStats(rpc());
    expect(nextEpoch).toBe(tipEpoch + rows.length + 1);
    const fork = vi.spyOn(service, "fork");
    const markers: string[] = [];
    await move(
      rows,
      Effect.promise(async () => {
        const stats = await rpcStoreStats(rpc());
        expect(stats.nextEpoch).toBe(nextEpoch);
        expect(stats.tipEpoch).toBe(tipEpoch + markers.length);
        markers.push(stats.durableRoot!);
      }),
    );
    expect(markers).toEqual(rows.map((row) => row.parentUtxosRoot));
    expect(fork).not.toHaveBeenCalled();
    const end = await rpcStoreStats(rpc());
    expect(end.durableRoot).toBe(rows.at(-1)!.utxosRoot);
    expect(end.tipEpoch + 1).toBe(nextEpoch);
    expect(end.nextEpoch).toBe(nextEpoch);
  });

  it("commits only the verified prefix when a later SQL row differs", async () => {
    const rows = await queue();
    const second = rows[1]!;
    const changed = { ...second.produced[0]!, output: simOutput(4_000_001n) };
    const altered = rows.slice();
    altered[1] = { ...second, produced: [changed] };
    await expect(move(altered)).rejects.toThrow(/delta reaches native root/);
    await expect(
      move(rows, Effect.fail(new Error("superseded"))),
    ).rejects.toThrow(/superseded/);
    expect((await rpcStoreStats(rpc())).durableRoot).toBe(rows[0]!.utxosRoot);
    const fork = vi.spyOn(service, "fork");
    await move(rows);
    expect(fork).not.toHaveBeenCalled();
    expect((await rpcStoreStats(rpc())).durableRoot).toBe(
      rows.at(-1)!.utxosRoot,
    );
  });

  it.each(["restart", "prune", "gap", "other branch"])(
    "reapplies only the uncommitted suffix after %s displaces the remaining reservations",
    async (reason) => {
      const rows = await queue();
      await move(rows.slice(0, 1));
      if (reason === "restart") await rpc().close();
      if (reason === "prune")
        await service.retain(new Set(), rows[0]!.utxosRoot);
      if (reason === "gap")
        await service.retain(
          new Set([rows[1]!.utxosRoot, rows[3]!.utxosRoot]),
          rows[0]!.utxosRoot,
        );
      if (reason === "other branch") await foreignStep(5);
      const fork = vi.spyOn(service, "fork");
      await move(rows);
      expect(fork).toHaveBeenCalledTimes(reason === "gap" ? 2 : 3);
      await service.retain(new Set(), rows.at(-1)!.utxosRoot);
      await service.close();
      const held = await ledgerStoreRecords(join(directory, "ledger"));
      expect(held.marker).toBe(rows.at(-1)!.utxosRoot);
      expect(held.nodeCount).toBe(reachableNodes(held, held.marker).size);
    },
  );

  it("drops the shortcut when a batch exceeds the native queue", async () => {
    const rows = await queue(21);
    const fork = vi.spyOn(service, "fork");
    await move(rows);
    expect(fork).toHaveBeenCalledTimes(21);
    expect(service.currentDurableRoot()).toBe(rows.at(-1)!.utxosRoot);
  });

  it.each(["cancellation", "replacement"])(
    "cannot promote an insert hidden by a %s",
    async (reason) => {
      if (reason === "replacement") await move(await queue(1));
      const base = service.currentDurableRoot();
      const remove = { type: "delete" as const, outRef: insert(0).outRef };
      const hidden =
        reason === "replacement"
          ? [remove, insert(0, 4_000_001n)]
          : [insert(0), remove];
      const row = await foreignStep(1, undefined, hidden);
      const fork = vi.spyOn(service, "fork");
      if (reason === "replacement") {
        await expect(move([row])).rejects.toThrow(/delta reaches native root/);
        expect(service.currentDurableRoot()).toBe(base);
      } else {
        await move([row]);
        expect(service.currentDurableRoot()).toBe(row.utxosRoot);
      }
      expect(fork).toHaveBeenCalledTimes(1);
    },
  );
});
