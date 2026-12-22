import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import type { ReplicaConfirmedAnchor } from "@al-ft/midgard-replica";
import {
  buildTestBlock,
  type BuiltTestBlock,
  queuedFrom,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";
import { expect, it } from "vitest";

import { startMgNodeMetricsServer } from "../src/http/metrics-server.js";
import { type MgNodeRuntime, startMgNodeRuntime } from "../src/runtime.js";
import { MgNodeSoftOverlay } from "../src/soft-feed/overlay.js";
import {
  createSyncHealth,
  MAX_LANDED_LAG_MS,
  type MgNodeDispute,
} from "../src/sync-health.js";
import {
  ALICE_ADDR,
  makeOutRef,
  MutableTestChainSource,
} from "./support/chain-fixture.js";
import {
  CONFIRMED_GENESIS,
  SOFT_FEED_PROTOCOL_INFO,
} from "./support/soft-feed-fixture.js";

const DEPOSIT_TX = "d7".repeat(32);

const metric = async (port: number, name: string): Promise<number> => {
  const text = await (
    await fetch(`http://127.0.0.1:${port.toString()}/metrics`)
  ).text();
  return Number(new RegExp(`^${name} (.+)$`, "m").exec(text)?.[1]);
};

it("keeps serving the last valid state, marked disputed, while a refused block is landed", async () => {
  const good = await buildTestBlock({
    prevHeaderHash: SDK.GENESIS_HEADER_HASH,
    preLedger: new Map(),
    endTime: 10_000n,
    actions: [
      {
        kind: "deposit",
        outRef: makeOutRef(DEPOSIT_TX),
        txHashHex: DEPOSIT_TX,
      },
    ],
  });
  const next = await buildTestBlock({
    prevHeaderHash: good.headerHash,
    preLedger: good.postLedger,
    endTime: 20_000n,
    actions: [{ kind: "tx", spend: [makeOutRef(DEPOSIT_TX, 0)] }],
  });
  // The operator commits a ledger root its own transactions do not produce.
  const header = { ...next.header, utxosRoot: "ee".repeat(32) };
  const bad: BuiltTestBlock = {
    ...next,
    header,
    headerHash: await Effect.runPromise(SDK.hashBlockHeader(header)),
  };
  const chain = new MutableTestChainSource();
  for (const block of [good, bad]) chain.addBlock(block);
  const canonical = (
    queue: ReturnType<typeof queuedFrom>[],
    confirmed: ReplicaConfirmedAnchor = CONFIRMED_GENESIS,
  ) => ({ tipHeight: 100, tipSlot: 1_000, confirmed, queue });
  const goodQueued = queuedFrom(good, "landed", 900, 90);
  chain.setCanonical(canonical([goodQueued]));

  const dataDir = mkdtempSync(join(tmpdir(), "mg-node-disputed-"));
  let followerReasons = ["l1_follower_catching_up"];
  const start = (directory: string) =>
    startMgNodeRuntime({
      dataDir: directory,
      source: chain.source(),
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: SOFT_FEED_PROTOCOL_INFO,
      http: { port: 0 },
      followerReasons: () => followerReasons,
    });
  const read = async ({ httpAddress }: MgNodeRuntime) => {
    const url = `http://127.0.0.1:${httpAddress!.port}`;
    const ready = await fetch(`${url}/readyz`);
    // What a page reads, which must get an answer while the node is behind.
    const syncStatus = await fetch(`${url}/sync-status`);
    expect(syncStatus.status).toBe(200);
    const utxos = await fetch(
      `${url}/utxos?address=${encodeURIComponent(ALICE_ADDR)}`,
    );
    return {
      ready: ready.status,
      disputed: ((await syncStatus.json()) as { disputed?: MgNodeDispute })
        .disputed,
      outrefs: (
        (await utxos.json()) as { utxos: { outref: string }[] }
      ).utxos.map(({ outref }) => outref),
      landedHead: utxos.headers.get("x-midgard-landed-head"),
    };
  };
  const runtime = await start(dataDir);
  let joining: MgNodeRuntime | undefined;
  try {
    const outrefs = [makeOutRef(DEPOSIT_TX, 0).toString("hex")];

    // A follower that is still catching up may show an old landed tip.
    expect((await runtime.sync()).status).toBe("synced");
    followerReasons = [];
    expect(await read(runtime)).toMatchObject({
      ready: 503,
      landedHead: "lag=unknown",
    });
    await runtime.sync();
    expect(await read(runtime)).toEqual({
      ready: 200,
      disputed: undefined,
      outrefs,
      landedHead: "lag=0",
    });

    chain.setCanonical(
      canonical([goodQueued, queuedFrom(bad, "landed", 950, 95)]),
    );
    await runtime.sync();
    const disputed = await read(runtime);
    expect(disputed).toMatchObject({
      ready: 200,
      disputed: { headerHash: bad.headerHash },
      outrefs,
    });
    expect(disputed.landedHead).toContain(`disputed=${bad.headerHash}`);

    // Nobody challenges it and L1 merges it: this node, and one that starts
    // now, still serve the block before it.
    chain.setCanonical(
      canonical([], {
        headerHash: bad.headerHash,
        utxosRoot: bad.header.utxosRoot,
        endTimeMs: bad.header.endTime,
        isFinal: false,
      }),
    );
    joining = await start(join(dataDir, "joining"));
    for (const node of [runtime, joining]) {
      await node.sync();
      expect(await read(node)).toEqual(disputed);
    }

    // An L1 rollback undoes the merge and fraud removal takes the block off
    // the queue. The payload of the one that replaces it is not served yet.
    chain.setCanonical(
      canonical([goodQueued, queuedFrom(next, "landed", 990, 99)]),
      true,
    );
    expect((await runtime.sync()).status).toBe("pending");
    expect(await read(runtime)).toMatchObject({
      ready: 200,
      disputed: undefined,
    });
  } finally {
    await joining?.close();
    await runtime.close();
    rmSync(dataDir, { recursive: true, force: true });
  }
});

it("stops being ready only when it falls behind for a reason other than a refused block", async () => {
  let now = 0;
  const alerts: string[] = [];
  const health = createSyncHealth({
    nowMs: () => now,
    onDisputed: ({ headerHash }) => alerts.push(headerHash),
  });
  const refuse = (headerHash: string) =>
    health.observe({
      kind: "refused",
      dispute: { headerHash, kind: "utxos_root_mismatch", detail: "" },
    });
  const metrics = await startMgNodeMetricsServer({
    host: "127.0.0.1",
    port: 0,
    syncHealth: health,
    softOverlay: new MgNodeSoftOverlay(),
  });
  try {
    expect(await metric(metrics.address.port, "mg_node_ready")).toBe(0);
    // No head has arrived: the feed's alert needs the series to be there.
    expect(await metric(metrics.address.port, "mg_node_soft_feed_live")).toBe(
      0,
    );
    refuse("aa");
    now += MAX_LANDED_LAG_MS;
    refuse("aa");
    now += MAX_LANDED_LAG_MS;
    expect(health.readiness()).toEqual({ ready: true, reasons: [] });
    expect(alerts).toEqual(["aa"]);
    const port = metrics.address.port;
    expect(await metric(port, "mg_node_disputed")).toBe(1);

    now += 1_000;
    health.observe({ kind: "behind" });
    expect(health.readiness().reasons).toEqual([
      expect.stringMatching(/^landed_lag/),
    ]);
    expect(await metric(port, "mg_node_ready")).toBe(0);
    expect(await metric(port, "mg_node_landed_lag_seconds")).toBe(601);

    health.observe({ kind: "current" });
    expect(await metric(port, "mg_node_ready")).toBe(1);
    expect(await metric(port, "mg_node_disputed")).toBe(0);
  } finally {
    await metrics.close();
  }
});
