import { once } from "node:events";
import { existsSync, mkdtempSync, rmSync } from "node:fs";
import http from "node:http";
import type { AddressInfo } from "node:net";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { Worker } from "node:worker_threads";

import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { resolveSqliteCachePragmas } from "@al-ft/midgard-fault-proofs/ledger-store/sqlite";
import { afterEach, describe, expect, it } from "vitest";

import {
  parseMgNodeTrustedProxyPeers,
  resolveMgNodeClientIp,
} from "../src/http/client-ip.js";
import { createMgNodeHttpServer } from "../src/http/server.js";
import {
  MgNodeProjectionReader,
  openReadOnlyFollowerEventsReader,
} from "../src/projection/reader.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import {
  createMultiOperatorSubmitRouter,
  V1_SUBMISSION_MEDIA_TYPE,
} from "../src/submit/router.js";
import { createSyncHealth } from "../src/sync-health.js";

const cleanups: (() => Promise<void> | void)[] = [];

afterEach(async () => {
  while (cleanups.length > 0) {
    const fn = cleanups.pop()!;
    await fn();
  }
});

const startMockSequencer = async (
  handler: (
    req: http.IncomingMessage,
    body: Buffer,
    res: http.ServerResponse,
  ) => void,
) => {
  let connections = 0;
  const server = http.createServer((req, res) => {
    const chunks: Buffer[] = [];
    req.on("data", (chunk: Buffer) => chunks.push(chunk));
    req.once("end", () => handler(req, Buffer.concat(chunks), res));
  });
  server.on("connection", () => {
    connections += 1;
  });
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  const port = (server.address() as AddressInfo).port;
  cleanups.push(
    () =>
      new Promise<void>((resolve, reject) =>
        server.close((err) => (err ? reject(err) : resolve())),
      ),
  );
  return {
    url: `http://127.0.0.1:${port.toString()}`,
    connections: () => connections,
  };
};

describe("mg-node persistent undici.Pool submit router", () => {
  it("reuses keep-alive sockets, caches activeOperatorKey, binds localAddress on Linux, and fails over on 503", async () => {
    const observedIps: (string | undefined)[] = [];
    const observedPeers: (string | undefined)[] = [];
    let primaryFail = false;

    const primary = await startMockSequencer((req, body, res) => {
      observedIps.push(
        req.headers["x-midgard-client-ip"] as string | undefined,
      );
      observedPeers.push(req.socket.remoteAddress);
      if (primaryFail) {
        res.writeHead(503, { "content-type": "application/json" });
        res.end('{"error":"overloaded"}');
        return;
      }
      expect(Number(req.headers["content-length"])).toBe(body.length);
      res.writeHead(202, { "content-type": "application/json" });
      res.end('{"status":"accepted","backend":"primary"}');
    });
    const backup = await startMockSequencer((_req, _body, res) => {
      res.writeHead(202, { "content-type": "application/json" });
      res.end('{"status":"accepted","backend":"backup"}');
    });

    let activeCalls = 0;
    const router = createMultiOperatorSubmitRouter({
      endpoints: [
        { operatorKey: "aa".repeat(28), url: backup.url },
        { operatorKey: "bb".repeat(28), url: primary.url },
      ],
      activeOperatorKey: async () => {
        activeCalls += 1;
        return "bb".repeat(28);
      },
      activeOperatorCacheTtlMs: 5_000,
      forwardClientIp: true,
      batching: false,
      poolConnections: 8,
      ...(process.platform === "linux" ? { localAddress: "127.0.0.2" } : {}),
    });
    cleanups.push(() => router.close());

    const payload = Buffer.from([0x82, 0x01, 0x40]);
    const results = await Promise.all(
      Array.from({ length: 40 }, (_, i) =>
        router.forward({
          body: payload,
          contentType: V1_SUBMISSION_MEDIA_TYPE,
          clientIp: `198.51.100.${(i + 1).toString()}`,
        }),
      ),
    );
    expect(results.every((r) => r.status === 202)).toBe(true);
    expect(results.every((r) => r.bodyText.includes("primary"))).toBe(true);
    // Persistent keep-alive pool uses at most 8 connections for 40 requests.
    expect(primary.connections()).toBeLessThanOrEqual(8);
    // activeOperatorKey is singleflight-coalesced and cached within TTL.
    expect(activeCalls).toBe(1);
    expect(observedIps).toContain("198.51.100.1");
    expect(observedIps).toContain("198.51.100.40");
    if (process.platform === "linux") {
      expect(observedPeers.every((p) => p === "127.0.0.2")).toBe(true);
    }

    // Primary returning 503 fails over transparently to backup.
    primaryFail = true;
    const failover = await router.forward({
      body: payload,
      contentType: V1_SUBMISSION_MEDIA_TYPE,
      clientIp: "203.0.113.7",
    });
    expect(failover.status).toBe(202);
    expect(failover.bodyText).toContain("backup");
  });
});

describe("mg-node trusted-proxy client IP resolution", () => {
  it("ignores spoofed forwarding headers from untrusted peers and walks X-Forwarded-For right-to-left for trusted proxies", () => {
    const trusted = parseMgNodeTrustedProxyPeers("10.0.0.0/8, 127.0.0.1");
    // Untrusted peer cannot spoof any forwarding header.
    expect(
      resolveMgNodeClientIp({
        remoteAddress: "::ffff:198.51.100.7",
        headers: {
          "x-midgard-client-ip": "1.2.3.4",
          "x-forwarded-for": "5.6.7.8",
          "x-real-ip": "9.9.9.9",
        },
        trustedProxyPeers: trusted,
      }),
    ).toBe("198.51.100.7");

    // Trusted proxy: right-to-left X-Forwarded-For skips trusted proxy hops.
    expect(
      resolveMgNodeClientIp({
        remoteAddress: "10.0.0.5",
        headers: {
          "x-forwarded-for": "203.0.113.50, 198.51.100.9, 10.0.0.2",
        },
        trustedProxyPeers: trusted,
      }),
    ).toBe("198.51.100.9");

    // Trusted proxy: X-Midgard-Client-IP takes precedence, X-Real-IP works as fallback.
    expect(
      resolveMgNodeClientIp({
        remoteAddress: "127.0.0.1",
        headers: {
          "x-midgard-client-ip": "2001:db8::9",
          "x-forwarded-for": "198.51.100.9",
        },
        trustedProxyPeers: trusted,
      }),
    ).toBe("2001:db8::9");
    expect(
      resolveMgNodeClientIp({
        remoteAddress: "127.0.0.1",
        headers: { "x-real-ip": "::ffff:203.0.113.44" },
        trustedProxyPeers: trusted,
      }),
    ).toBe("203.0.113.44");

    // Empty env/array entries mixed with configured CIDRs are ignored cleanly.
    expect(parseMgNodeTrustedProxyPeers(["10.0.0.0/8", "", "  "])).toEqual([
      "10.0.0.0/8",
    ]);

    // Malformed X-Forwarded-For from a trusted proxy fails closed (undefined).
    expect(
      resolveMgNodeClientIp({
        remoteAddress: "10.0.0.5",
        headers: { "x-forwarded-for": "203.0.113.50, not-an-ip" },
        trustedProxyPeers: trusted,
      }),
    ).toBeUndefined();
  });

  it("forwards resolved X-Forwarded-For client IP end-to-end through createMgNodeHttpServer", async () => {
    const dir = mkdtempSync(join(tmpdir(), "mg-node-proxy-test-"));
    cleanups.push(() => rmSync(dir, { recursive: true, force: true }));
    const projection = new MgNodeProjectionStore({
      path: join(dir, "projection.sqlite"),
    });
    cleanups.push(() => projection.close());

    let seenHeader: string | undefined;
    const upstream = await startMockSequencer((req, _body, res) => {
      seenHeader = req.headers["x-midgard-client-ip"] as string | undefined;
      res.writeHead(202, { "content-type": "application/json" });
      res.end('{"status":"accepted"}');
    });
    const submitRouter = createMultiOperatorSubmitRouter({
      endpoints: [{ url: upstream.url }],
      forwardClientIp: true,
      batching: false,
    });
    cleanups.push(() => submitRouter.close());

    const httpServer = createMgNodeHttpServer({
      syncHealth: createSyncHealth(),
      projection,
      protocolInfo: {
        hubOraclePolicyId: "aa".repeat(28),
        network: "Preprod",
        protocolParams: async () => ({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          minFeeA: 44n,
          minFeeB: 155_381n,
        }),
        maxSubmitTxCborBytes: 16_384,
      },
      submitRouter,
      trustedProxyPeers: ["127.0.0.1"],
      edgePreCheck: false,
    });
    const addr = await httpServer.listen(0, "127.0.0.1");
    cleanups.push(() => httpServer.close());

    const resp = await fetch(
      `http://127.0.0.1:${addr.port.toString()}/submit`,
      {
        method: "POST",
        headers: {
          "content-type": V1_SUBMISSION_MEDIA_TYPE,
          "x-forwarded-for": "198.51.100.77, 127.0.0.1",
        },
        body: Buffer.from([0x82, 0x01, 0x40]),
      },
    );
    expect(resp.status).toBe(202);
    expect(seenHeader).toBe("198.51.100.77");
  });
});

describe("SQLite WAL projection reader under concurrent worker writes", () => {
  it("keeps POST /submit and GET /utxos responsive with zero SQLITE_BUSY while a writer worker commits a 2,000-UTxO transaction", async () => {
    const dir = mkdtempSync(join(tmpdir(), "mg-node-wal-test-"));
    cleanups.push(() => rmSync(dir, { recursive: true, force: true }));
    const projectionPath = join(dir, "projection.sqlite");

    // Initialize schema & WAL mode once on the writer store, then close before handing to writer worker.
    const initStore = new MgNodeProjectionStore({ path: projectionPath });
    const seedOutRef = encodeMidgardSpendInputItem({
      txId: Buffer.alloc(32, 0x11),
      outputIndex: 0,
    });
    const seedOutput = Buffer.from("a10040", "hex");
    initStore.db.exec("BEGIN IMMEDIATE");
    initStore.db
      .prepare(
        "INSERT INTO live_utxos (outref, address, output_cbor) VALUES (?, ?, ?)",
      )
      .run(seedOutRef, "addr_test1_seed", seedOutput);
    const setMeta = initStore.db.prepare(
      "INSERT OR REPLACE INTO projection_meta (key, value) VALUES (?, ?)",
    );
    setMeta.run("anchor_header_hash", "aa".repeat(28));
    setMeta.run("anchor_utxos_root", "11".repeat(32));
    setMeta.run("anchor_head_level", "final");
    setMeta.run("tip_header_hash", "aa".repeat(28));
    setMeta.run("tip_utxos_root", "11".repeat(32));
    setMeta.run("tip_head_level", "final");
    setMeta.run("tip_seq", "0");
    initStore.db.exec("COMMIT");
    initStore.close();

    const reader = new MgNodeProjectionReader({ path: projectionPath });
    cleanups.push(() => reader.close());
    expect(reader.tip()?.headerHash).toBe("aa".repeat(28));

    const upstream = await startMockSequencer((_req, _body, res) => {
      res.writeHead(202, { "content-type": "application/json" });
      res.end('{"status":"accepted"}');
    });
    const submitRouter = createMultiOperatorSubmitRouter({
      endpoints: [{ url: upstream.url }],
      batching: false,
    });
    cleanups.push(() => submitRouter.close());

    const httpServer = createMgNodeHttpServer({
      syncHealth: createSyncHealth(),
      projection: reader,
      protocolInfo: {
        hubOraclePolicyId: "aa".repeat(28),
        network: "Preprod",
        protocolParams: async () => ({
          l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
          minFeeA: 44n,
          minFeeB: 155_381n,
        }),
        maxSubmitTxCborBytes: 16_384,
      },
      submitRouter,
      edgePreCheck: false,
    });
    const addr = await httpServer.listen(0, "127.0.0.1");
    cleanups.push(() => httpServer.close());

    // Spawn a writer worker that runs a synchronous 2,000-row BEGIN IMMEDIATE ... COMMIT
    // transaction plus CPU work simulating block replay + projection write.
    const sampleOutputHex = "a10040";
    const writerWorker = new Worker(
      `
        const { DatabaseSync } = require("node:sqlite");
        const { parentPort, workerData } = require("node:worker_threads");
        const db = new DatabaseSync(workerData.projectionPath);
        db.exec("PRAGMA busy_timeout = 5000;");
        const ins = db.prepare("INSERT OR REPLACE INTO live_utxos (outref, address, output_cbor) VALUES (?, ?, ?)");
        const setMeta = db.prepare("INSERT OR REPLACE INTO projection_meta (key, value) VALUES (?, ?)");
        const outBuf = Buffer.from(workerData.sampleOutputHex, "hex");
        parentPort.postMessage("started");
        db.exec("BEGIN IMMEDIATE");
        for (let i = 0; i < 2000; i += 1) {
          const ref = Buffer.alloc(38, 0x30);
          ref.writeUInt32BE(i, 34);
          ins.run(ref, "addr_test1_worker_write", outBuf);
        }
        // Hold write lock briefly to ensure concurrent HTTP reads overlap with active writer txn.
        const end = performance.now() + 80;
        while (performance.now() < end) {}
        setMeta.run("tip_header_hash", "bb".repeat(28));
        setMeta.run("tip_utxos_root", "22".repeat(32));
        setMeta.run("tip_head_level", "landed");
        setMeta.run("tip_seq", "1");
        db.exec("COMMIT");
        db.close();
        parentPort.postMessage("done");
      `,
      {
        eval: true,
        execArgv: [],
        workerData: { projectionPath, sampleOutputHex },
      },
    );

    await new Promise<void>((resolve) => {
      writerWorker.once("message", (m) => {
        if (m === "started") resolve();
      });
    });

    const writerDone = new Promise<void>((resolve, reject) => {
      writerWorker.once("message", (m) => {
        if (m === "done") resolve();
      });
      writerWorker.once("error", reject);
    });

    // Hammer main HTTP thread with concurrent POST /submit + GET /utxo while writer worker is busy.
    const submitLatencies: number[] = [];
    const readStatuses: number[] = [];
    const baseUrl = `http://127.0.0.1:${addr.port.toString()}`;
    await Promise.all([
      writerDone,
      (async () => {
        for (let i = 0; i < 30; i += 1) {
          const t0 = performance.now();
          const [submitResp, readResp] = await Promise.all([
            fetch(`${baseUrl}/submit`, {
              method: "POST",
              headers: { "content-type": V1_SUBMISSION_MEDIA_TYPE },
              body: Buffer.from([0x82, 0x01, 0x40]),
            }),
            fetch(`${baseUrl}/utxo?txOutRef=${seedOutRef.toString("hex")}`),
          ]);
          submitLatencies.push(performance.now() - t0);
          expect(submitResp.status).toBe(202);
          readStatuses.push(readResp.status);
        }
      })(),
    ]);
    await writerWorker.terminate();

    expect(readStatuses.every((s) => s === 200)).toBe(true);
    expect(Math.max(...submitLatencies)).toBeLessThan(150);

    // Refreshing reader meta reflects the worker's newly committed tip immediately.
    reader.refreshMeta();
    expect(reader.tip()?.headerHash).toBe("bb".repeat(28));
    expect(
      reader.querySpendableUtxosByAddress({
        address: "addr_test1_worker_write",
        limit: 10,
      }).rows.length,
    ).toBeGreaterThan(0);

    // Concurrent read-only follower transactions serialize cleanly without nested-BEGIN errors.
    const followerPath = join(dir, "follower.sqlite");
    const followerEvents = openReadOnlyFollowerEventsReader({
      followerPath,
      network: "Preprod",
      forcedOrderPolicyId: "f0".repeat(28),
      projection: reader,
    });
    cleanups.push(() => followerEvents.close());
    const concurrentReads = await Promise.all(
      Array.from({ length: 20 }, (_, i) =>
        i % 2 === 0
          ? followerEvents.l1Events.pendingWithdrawals()
          : followerEvents.l1Events.bridgedPolicies(["aa".repeat(28)]),
      ),
    );
    expect(concurrentReads).toHaveLength(20);
  });

  it("applies tuned SQLite cache/mmap/temp_store pragmas and fails fast on invalid values", () => {
    const dir = mkdtempSync(join(tmpdir(), "mg-node-sqlite-pragmas-"));
    cleanups.push(() => rmSync(dir, { recursive: true, force: true }));
    const projectionPath = join(dir, "projection.sqlite");
    const store = new MgNodeProjectionStore({
      path: projectionPath,
      cacheSizeBytes: 128 * 1024 * 1024,
      mmapSizeBytes: 256 * 1024 * 1024,
    });
    cleanups.push(() => store.close());
    const cacheSize = (
      store.db.prepare("PRAGMA cache_size").get() as { cache_size: number }
    ).cache_size;
    const tempStore = (
      store.db.prepare("PRAGMA temp_store").get() as { temp_store: number }
    ).temp_store;
    const mmapSize = (
      store.db.prepare("PRAGMA mmap_size").get() as { mmap_size: number }
    ).mmap_size;
    expect(cacheSize).toBe(-131_072);
    expect(tempStore).toBe(1); // Disk-backed snapshot index sort
    expect(mmapSize).toBe(256 * 1024 * 1024);

    // Invalid SQLite cache env fails before creating/leaking handles.
    const untouchedPath = join(dir, "never-created.sqlite");
    expect(
      () =>
        new MgNodeProjectionStore({
          path: untouchedPath,
          cacheSizeBytes: 512,
        }),
    ).toThrow(/cacheSizeBytes/);
    expect(
      () =>
        new MgNodeProjectionReader({
          path: untouchedPath,
          mmapSizeBytes: -1,
        }),
    ).toThrow(/mmapSizeBytes/);
    expect(existsSync(untouchedPath)).toBe(false);

    expect(
      resolveSqliteCachePragmas({
        env: {
          MIDGARD_SQLITE_CACHE_BYTES: String(256 * 1024 * 1024),
          MIDGARD_SQLITE_MMAP_BYTES: "0",
        },
      }),
    ).toEqual({ cacheSizeKib: -262_144, mmapSizeBytes: 0 });
    expect(() =>
      resolveSqliteCachePragmas({
        env: { MIDGARD_SQLITE_CACHE_BYTES: "bogus" },
      }),
    ).toThrow(/MIDGARD_SQLITE_CACHE_BYTES/);
  });
});
