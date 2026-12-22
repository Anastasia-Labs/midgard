import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";

import {
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import { ALICE_ADDR_BYTES } from "@al-ft/midgard-replica/tests/test-block-builder";
import { expect, it } from "vitest";

import type { ProjectionBlock } from "../src/projection/bulk-write.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import { bulkProjectionBlock } from "./support/bulk-projection.js";
import { ALICE_ADDR, BOB_ADDR_BYTES } from "./support/chain-fixture.js";

const output = (address: Buffer) =>
  encodeMidgardTxOutput({
    address,
    value: { lovelace: 2_000_000n, assets: new Map() },
  });
const alice = output(ALICE_ADDR_BYTES);
const bob = output(BOB_ADDR_BYTES);

const pages = (
  store: MgNodeProjectionStore,
  head: "landed" | "merged" | "final",
  excluded: ReadonlySet<string> = new Set(),
): string[] => {
  const all: string[] = [];
  let cursor: Buffer | undefined;
  do {
    const { rows } = store.querySpendableUtxosByAddress({
      address: ALICE_ADDR,
      limit: 3,
      head,
      cursor,
      exclude: { size: excluded.size, excludes: (ref) => excluded.has(ref) },
    });
    all.push(...rows.slice(0, 3).map((row) => row.outref.toString("hex")));
    cursor = rows.length > 3 ? rows[2]!.outref : undefined;
  } while (cursor !== undefined);
  return all;
};

it("pages an address at an older head through later spends, rollback and finality", async () => {
  const seeds = Array.from({ length: 20 }, (_, i) => ({
    outRef: encodeMidgardSpendInputItem({
      txId: Buffer.alloc(32, (i * 37) % 251),
      outputIndex: 0,
    }),
    output: i % 4 === 3 ? bob : alice,
  }));
  const root = "11".repeat(32);
  const store = new MgNodeProjectionStore({ path: ":memory:" });
  try {
    await store.applySnapshotBootstrap({
      headerHash: "aa".repeat(28),
      utxosRoot: root,
      headLevel: "final",
      ledger: {
        root,
        entries: async function* () {
          yield* seeds;
        },
      } as unknown as Parameters<
        MgNodeProjectionStore["applySnapshotBootstrap"]
      >[0]["ledger"],
    });
    const alicesOf = (entries: Iterable<readonly [string, Buffer]>) =>
      [...entries]
        .filter(([, bytes]) => bytes.equals(alice))
        .map(([outRef]) => outRef)
        .sort();
    const live = new Map(
      seeds.map((seed) => [seed.outRef.toString("hex"), seed.output] as const),
    );
    const apply = async (spent: readonly string[], to: readonly Buffer[]) => {
      const block: ProjectionBlock = {
        ...(await bulkProjectionBlock(
          spent.map((outRef) => Buffer.from(outRef, "hex")),
          to,
        )),
      };
      store.applyBlock(block);
      for (const outRef of spent) live.delete(outRef);
      for (const [outRef, bytes] of block.produced) live.set(outRef, bytes);
      return { block, alices: alicesOf(live) };
    };
    const atAnchor = alicesOf(live);
    const first = await apply([...live.keys()].slice(0, 8), [
      alice,
      alice,
      bob,
      alice,
      alice,
    ]);
    // Spends seeds and outputs of the first block, and leaves one of each.
    const second = await apply(
      [...live.keys()].slice(2, 16),
      Array.from({ length: 9 }, () => alice),
    );

    expect(pages(store, "final")).toEqual(atAnchor);
    expect(pages(store, "landed")).toEqual(second.alices);
    expect(pages(store, "final", new Set(atAnchor.slice(1, 6)))).toEqual([
      atAnchor[0],
      ...atAnchor.slice(6),
    ]);

    store.applyHeadLevelChanges([
      { headerHash: first.block.headerHash, headLevel: "merged" },
    ]);
    expect(pages(store, "merged")).toEqual(first.alices);
    store.applyHeadLevelChanges([
      { headerHash: first.block.headerHash, headLevel: "final" },
    ]);
    expect(pages(store, "final")).toEqual(first.alices);

    store.applyRollback({
      reason: "reorg",
      rolledBackHeaders: [second.block.headerHash],
      toHeaderHash: first.block.headerHash,
      toUtxosRoot: first.block.header.utxosRoot,
    });
    expect(pages(store, "landed")).toEqual(first.alices);
    const spendable = await store.querySpendableUtxosByOutRefs({
      outRefs: [first.alices[0]!, first.block.spent[0]!].map((outRef) =>
        Buffer.from(outRef, "hex"),
      ),
    });
    expect(spendable.rows.map((row) => row.outref.toString("hex"))).toEqual([
      first.alices[0],
    ]);

    // Once a block is final, the outputs that earlier blocks spent are dropped.
    store.applyBlock(second.block);
    store.applyHeadLevelChanges([
      { headerHash: second.block.headerHash, headLevel: "final" },
    ]);
    expect(pages(store, "final")).toEqual(second.alices);
    const stored = store.db
      .prepare("SELECT outref FROM live_utxos")
      .all()
      .map((row) => Buffer.from(row.outref as Uint8Array).toString("hex"));
    expect(stored).not.toEqual(expect.arrayContaining([first.block.spent[0]]));
    expect(stored).toHaveLength(live.size + second.block.spent.length);
  } finally {
    store.close();
  }
});

it("refuses a projection written with another schema", () => {
  const dir = mkdtempSync(join(tmpdir(), "mg-node-schema-"));
  const path = join(dir, "projection.sqlite");
  try {
    new MgNodeProjectionStore({ path }).close();
    new MgNodeProjectionStore({ path }).close();
    const db = new DatabaseSync(path);
    db.exec(
      "UPDATE projection_meta SET value = '3' WHERE key = 'schema_version'",
    );
    db.close();
    expect(() => new MgNodeProjectionStore({ path })).toThrow(
      /has projection schema 3.*Delete the whole mg-node data directory/u,
    );
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});
