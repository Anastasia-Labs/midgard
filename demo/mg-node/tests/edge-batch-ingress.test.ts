import { once } from "node:events";
import http from "node:http";
import type { AddressInfo } from "node:net";

import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { encodeMidgardSpendInputItem } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  compressSubmitBatchZstd,
  decodeProxySubmitBatch,
  decompressSubmitBatchZstd,
  encodeSubmitBatch,
  type SubmitBatchItemResult,
  type SubmitBatchResponse,
  V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";
import {
  ALICE_ADDR_BYTES,
  ALICE_KEY,
} from "@al-ft/midgard-replica/tests/test-block-builder";
import {
  makeNativeTx,
  makeOutput,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { afterEach, describe, expect, it } from "vitest";

import { createMgNodeHttpServer } from "../src/http/server.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import { wrapBatchStatelessPreCheck } from "../src/submit/edge-precheck.js";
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

const buildSignedTx = (seed: number, fee = 200_000n) => {
  const txHash = Buffer.alloc(32, 0);
  txHash.writeUInt32BE(seed, 0);
  const outRef = encodeMidgardSpendInputItem({ txId: txHash, outputIndex: 0 });
  return makeNativeTx({
    spendInputs: [outRef],
    referenceInputs: [],
    outputs: [makeOutput(1_000_000n, ALICE_ADDR_BYTES)],
    fee,
    privateKey: ALICE_KEY,
  });
};

const startBatchSequencerStub = async (options?: {
  readonly perIpBurst?: number;
  readonly perIpPerSecond?: number;
  readonly failWith503?: () => boolean;
}) => {
  let batchRequests = 0;
  let totalTxsReceived = 0;
  let zstdRequests = 0;
  const seenClientIps = new Map<string, number>();
  const buckets = new Map<string, { tokens: number; updatedAt: number }>();
  const burst = options?.perIpBurst ?? 200;
  const perSec = options?.perIpPerSecond ?? 50;

  const consumeToken = (ip: string): boolean => {
    const now = performance.now();
    const bucket = buckets.get(ip) ?? { tokens: burst, updatedAt: now };
    const elapsedSec = Math.max(0, (now - bucket.updatedAt) / 1_000);
    bucket.tokens = Math.min(burst, bucket.tokens + elapsedSec * perSec);
    bucket.updatedAt = now;
    if (bucket.tokens < 1) {
      buckets.set(ip, bucket);
      return false;
    }
    bucket.tokens -= 1;
    buckets.set(ip, bucket);
    return true;
  };

  const server = http.createServer((req, res) => {
    const chunks: Buffer[] = [];
    req.on("data", (c: Buffer) => chunks.push(c));
    req.once("end", () => {
      void (async () => {
        if (options?.failWith503?.() === true) {
          res.writeHead(503, {
            "content-type": "application/json",
            "retry-after": "5",
          });
          res.end('{"error":"sequencer overloaded"}');
          return;
        }
        batchRequests += 1;
        const raw = Buffer.concat(chunks);
        const enc = req.headers["content-encoding"];
        if (enc === "zstd") zstdRequests += 1;
        const uncompressed =
          enc === "zstd" ? await decompressSubmitBatchZstd(raw) : raw;
        expect(req.headers["content-type"]).toBe(
          V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
        );
        const decoded = decodeProxySubmitBatch(uncompressed);
        totalTxsReceived += decoded.entries.length;
        const results: SubmitBatchItemResult[] = decoded.entries.map(
          (entry, index) => {
            seenClientIps.set(
              entry.clientIp,
              (seenClientIps.get(entry.clientIp) ?? 0) + 1,
            );
            if (!consumeToken(entry.clientIp)) {
              return {
                index,
                status: 429,
                body: {
                  error: "Request rate exceeded",
                  error_code: "E_HTTP_RATE_LIMITED",
                },
                retryAfter: "1",
              };
            }
            return {
              index,
              status: 202,
              txId: `${index.toString(16).padStart(8, "0")}${"aa".repeat(28)}`,
              body: {
                txId: `${index.toString(16).padStart(8, "0")}${"aa".repeat(28)}`,
                status: "queued",
                duplicate: false,
              },
            };
          },
        );
        const acceptedCount = results.filter((r) => r.status === 202).length;
        const payload: SubmitBatchResponse = {
          results,
          acceptedCount,
          rejectedCount: results.length - acceptedCount,
        };
        res.writeHead(acceptedCount === results.length ? 200 : 207, {
          "content-type": "application/json",
        });
        res.end(JSON.stringify(payload));
      })();
    });
  });

  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  const port = (server.address() as AddressInfo).port;
  const close = () =>
    new Promise<void>((resolve) => {
      server.closeAllConnections();
      server.close(() => resolve());
    });
  cleanups.push(close);
  return {
    url: `http://127.0.0.1:${port.toString()}`,
    close,
    stats: () => ({
      batchRequests,
      totalTxsReceived,
      zstdRequests,
      seenClientIps,
    }),
  };
};

describe("mg-node edge stateless pre-check, coalesced batching & failover", () => {
  it("sheds 100% of malformed, bad-signature, low-fee, and oversized spam at mg-node with 0 requests forwarded", async () => {
    const upstream = await startBatchSequencerStub();
    const projection = new MgNodeProjectionStore({ path: ":memory:" });
    cleanups.push(() => projection.close());
    const router = createMultiOperatorSubmitRouter({
      endpoints: [{ url: upstream.url }],
      forwardClientIp: true,
      batching: { flushWindowMs: 2, maxBatchTxs: 64 },
    });
    cleanups.push(() => router.close());

    const server = createMgNodeHttpServer({
      syncHealth: createSyncHealth(),
      projection,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: {
        hubOraclePolicyId: "aa".repeat(28),
        network: "Preprod",
        minFeeA: 44n,
        minFeeB: 155_381n,
        maxSubmitTxCborBytes: 2_048,
      },
      submitRouter: router,
    });
    const addr = await server.listen(0, "127.0.0.1");
    cleanups.push(() => server.close());
    const baseUrl = `http://127.0.0.1:${addr.port.toString()}`;

    const validTx = buildSignedTx(1, 250_000n);
    // Corrupt last byte of signed tx (inside witness signature).
    const badSigTx = Buffer.from(validTx.txCbor);
    badSigTx[badSigTx.length - 1] = badSigTx[badSigTx.length - 1]! ^ 0xff;
    // Fee below minFeeA * size + minFeeB.
    const lowFeeTx = buildSignedTx(2, 100n);
    const malformedCbor = Buffer.from("ff00ff", "hex");
    const oversizedTx = Buffer.alloc(3_000, 0xaa);

    // 1. Flood 120 invalid single /submit requests (malformed, bad sig, low fee, oversized).
    const singleSpam = [
      malformedCbor,
      encodeMidgardProofSubmission({ transactionCbor: badSigTx }),
      encodeMidgardProofSubmission({ transactionCbor: lowFeeTx.txCbor }),
      encodeMidgardProofSubmission({ transactionCbor: oversizedTx }),
    ];
    const singleReplies = await Promise.all(
      Array.from({ length: 120 }, (_, i) =>
        fetch(`${baseUrl}/submit`, {
          method: "POST",
          headers: { "content-type": V1_SUBMISSION_MEDIA_TYPE },
          body: singleSpam[i % singleSpam.length]!,
        }),
      ),
    );
    expect(
      singleReplies.every((r) => r.status === 400 || r.status === 413),
    ).toBe(true);

    // 2. Flood all-spam POST /submit/batch (zstd-compressed, 200 bad-sig + malformed txs).
    const spamBatch = await compressSubmitBatchZstd(
      encodeSubmitBatch(
        Array.from({ length: 200 }, (_, i) =>
          i % 2 === 0 ? badSigTx : malformedCbor,
        ),
      ),
    );
    const spamBatchResp = await fetch(`${baseUrl}/submit/batch`, {
      method: "POST",
      headers: {
        "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "zstd",
      },
      body: spamBatch,
    });
    expect(spamBatchResp.status).toBe(207);
    const spamBatchJson = (await spamBatchResp.json()) as SubmitBatchResponse;
    expect(spamBatchJson.acceptedCount).toBe(0);
    expect(spamBatchJson.rejectedCount).toBe(200);

    // ZERO spam ever reached mg-sequencer!
    expect(upstream.stats().batchRequests).toBe(0);
    expect(upstream.stats().totalTxsReceived).toBe(0);

    // 3. Mixed batch (valid + bad-sig + low-fee): ONLY valid tx forwarded, indices preserved.
    const mixedBatch = encodeSubmitBatch([
      badSigTx,
      validTx.txCbor,
      lowFeeTx.txCbor,
    ]);
    const mixedResp = await fetch(`${baseUrl}/submit/batch`, {
      method: "POST",
      headers: { "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE },
      body: mixedBatch,
    });
    expect(mixedResp.status).toBe(207);
    const mixedJson = (await mixedResp.json()) as SubmitBatchResponse;
    expect(mixedJson.results.map((r) => [r.index, r.status])).toEqual([
      [0, 400],
      [1, 202],
      [2, 400],
    ]);
    expect(upstream.stats().totalTxsReceived).toBe(1);
  });

  it("preserves pre-check results and forwards an ordered group only if it fits", async () => {
    const upstream = await startBatchSequencerStub();
    const projection = new MgNodeProjectionStore({ path: ":memory:" });
    cleanups.push(() => projection.close());
    const router = createMultiOperatorSubmitRouter({
      endpoints: [{ url: upstream.url }],
      forwardClientIp: true,
      batching: { flushWindowMs: 1, maxBatchTxs: 2 },
    });
    cleanups.push(() => router.close());

    let customCalls = 0;
    const customPreCheck = wrapBatchStatelessPreCheck(async (txs) => {
      customCalls += 1;
      return txs.map((tx) =>
        tx[0] === 0x99
          ? {
              ok: false,
              status: 400,
              reason: "custom_reject",
              body: { error: "E_CUSTOM_REJECT" },
            }
          : { ok: true },
      );
    });
    const server = createMgNodeHttpServer({
      syncHealth: createSyncHealth(),
      projection,
      l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
      protocolInfo: {
        hubOraclePolicyId: "aa".repeat(28),
        network: "Preprod",
        minFeeA: 0n,
        minFeeB: 0n,
        maxSubmitTxCborBytes: MIDGARD_CONSENSUS_LIMITS.maxTxCanonicalCborBytes,
      },
      submitRouter: router,
      edgePreCheck: customPreCheck,
    });
    const addr = await server.listen(0, "127.0.0.1");
    cleanups.push(() => server.close());
    const url = `http://127.0.0.1:${addr.port.toString()}/submit/batch`;
    const post = (query: string, entries: number[]) =>
      fetch(url + query, {
        method: "POST",
        headers: { "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE },
        body: encodeSubmitBatch(entries.map((value) => Buffer.from([value]))),
      });
    const res = await post("?ordered=true", [1, 0x99, 2]);
    expect(customCalls).toBe(1);
    expect(res.status).toBe(207);
    const json = (await res.json()) as SubmitBatchResponse;
    expect(json.results.map((r) => r.status)).toEqual([202, 400, 202]);
    expect(upstream.stats().totalTxsReceived).toBe(2);

    const over = await post("?ordered=true", [1, 2, 3]);
    expect(over.status).toBe(207);
    const refused = (await over.json()) as SubmitBatchResponse;
    expect(refused.results.map((r) => r.status)).toEqual([413, 413, 413]);
    expect(upstream.stats().totalTxsReceived).toBe(2);

    expect((await post("", [1, 2, 3])).status).toBe(200);
    expect(upstream.stats().totalTxsReceived).toBe(5);
    expect((await post("?ordered=typo", [1])).status).toBe(400);
    expect(upstream.stats().totalTxsReceived).toBe(5);
  });

  it("coalesces traffic across 3 mg-node replicas with zstd, zero proxy 503s, and fair 50 tx/s per-IP rate limits", async () => {
    const upstream = await startBatchSequencerStub({
      perIpBurst: 200,
      perIpPerSecond: 50,
    });
    const routers = Array.from({ length: 3 }, () =>
      createMultiOperatorSubmitRouter({
        endpoints: [{ url: upstream.url }],
        forwardClientIp: true,
        poolConnections: 32,
        batching: { flushWindowMs: 5, maxBatchTxs: 128, compressZstd: true },
      }),
    );
    for (const r of routers) cleanups.push(() => r.close());

    // Pre-build 600 real signed txs (350 across 35 honest client IPs + 250 from 1 abusive IP).
    const sampleTx = buildSignedTx(10, 200_000n).txCbor;
    const sampleEnv = encodeMidgardProofSubmission({
      transactionCbor: sampleTx,
    });

    const t0 = performance.now();
    const honestPromises = Array.from({ length: 350 }, (_, i) => {
      const router = routers[i % 3]!;
      const clientIp = `198.51.${(Math.floor(i / 10) + 1).toString()}.1`;
      return router.forward({
        body: sampleEnv,
        txCbor: sampleTx,
        contentType: V1_SUBMISSION_MEDIA_TYPE,
        clientIp,
      });
    });
    const abusivePromises = Array.from({ length: 250 }, (_, i) =>
      routers[i % 3]!.forward({
        body: sampleEnv,
        txCbor: sampleTx,
        contentType: V1_SUBMISSION_MEDIA_TYPE,
        clientIp: "203.0.113.99",
      }),
    );
    const [honestResults, abusiveResults] = await Promise.all([
      Promise.all(honestPromises),
      Promise.all(abusivePromises),
    ]);
    const elapsedMs = performance.now() - t0;

    // Zero proxy-level 503s; every honest client gets 202.
    expect(honestResults.every((r) => r.status === 202)).toBe(true);
    expect(abusiveResults.some((r) => r.status === 503)).toBe(false);

    // Abusive client is accurately rate-limited past its 200-tx burst at 50 tx/s.
    const abusiveAccepted = abusiveResults.filter(
      (r) => r.status === 202,
    ).length;
    const abusive429 = abusiveResults.filter((r) => r.status === 429).length;
    expect(abusiveAccepted).toBeGreaterThanOrEqual(200);
    expect(abusiveAccepted).toBeLessThanOrEqual(205);
    expect(abusive429).toBeGreaterThanOrEqual(45);

    // Coalescing reduced 600 txs into a handful of zstd-compressed HTTP requests!
    const upStats = upstream.stats();
    expect(upStats.totalTxsReceived).toBe(600);
    expect(upStats.batchRequests).toBeLessThan(20);
    expect(upStats.zstdRequests).toBe(upStats.batchRequests);

    const totalUncompressed = routers.reduce(
      (sum, r) => sum + r.batchStats().uncompressedBytes,
      0,
    );
    const totalCompressed = routers.reduce(
      (sum, r) => sum + r.batchStats().compressedBytes,
      0,
    );
    expect(totalCompressed).toBeLessThan(totalUncompressed);
    const tps = Math.round((600 / Math.max(1, elapsedMs)) * 1_000);
    console.info(
      `[edge-batch-coalescer] 600 txs across 3 mg-node routers in ${elapsedMs.toFixed(1)}ms (~${tps} tx/s), batches=${upStats.batchRequests}, zstd=${totalCompressed}/${totalUncompressed}B`,
    );
  });

  it("fails over cleanly to standby operator when active sequencer dies mid-load", async () => {
    const active = await startBatchSequencerStub();
    const standby = await startBatchSequencerStub();
    const router = createMultiOperatorSubmitRouter({
      endpoints: [
        { operatorKey: "op-standby", url: standby.url },
        { operatorKey: "op-active", url: active.url },
      ],
      activeOperatorKey: async () => "op-active",
      forwardClientIp: true,
      batching: { flushWindowMs: 2, maxBatchTxs: 32 },
    });
    cleanups.push(() => router.close());

    const tx = buildSignedTx(42, 200_000n).txCbor;
    const env = encodeMidgardProofSubmission({ transactionCbor: tx });

    // First wave hits active operator.
    const wave1 = await Promise.all(
      Array.from({ length: 16 }, (_, i) =>
        router.forward({
          body: env,
          txCbor: tx,
          contentType: V1_SUBMISSION_MEDIA_TYPE,
          clientIp: `198.51.100.${(i + 1).toString()}`,
        }),
      ),
    );
    expect(wave1.every((r) => r.status === 202)).toBe(true);
    expect(active.stats().totalTxsReceived).toBe(16);
    expect(standby.stats().totalTxsReceived).toBe(0);

    // Kill active sequencer endpoint mid-load!
    await active.close();

    // Second wave + batch seamlessly fail over to standby with zero dropped txs.
    const wave2 = await Promise.all([
      ...Array.from({ length: 24 }, (_, i) =>
        router.forward({
          body: env,
          txCbor: tx,
          contentType: V1_SUBMISSION_MEDIA_TYPE,
          clientIp: `203.0.113.${(i + 1).toString()}`,
        }),
      ),
      router.forwardBatch({
        transactions: Array.from({ length: 16 }, () => tx),
        clientIp: "198.51.100.200",
      }),
    ]);
    const flatWave2 = wave2.flat();
    expect(flatWave2).toHaveLength(40);
    expect(flatWave2.every((r) => r.status === 202)).toBe(true);
    expect(standby.stats().totalTxsReceived).toBe(40);
  });
});
