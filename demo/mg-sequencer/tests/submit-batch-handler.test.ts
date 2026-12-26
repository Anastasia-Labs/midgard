import { Agent, request as httpRequest } from "node:http";

import {
  compressSubmitBatchZstd,
  encodeProxySubmitBatch,
  encodeSubmitBatch,
  SUBMIT_BATCH_HTTP_BODY_MAX_BYTES,
  type SubmitBatchResponse,
  V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";
import { ConfigProvider, Effect, Option } from "effect";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { admitHttpRequest } from "../src/commands/listen-http-ingress.js";
import {
  defaultSubmitIngressWorkerPoolSize,
  ingressConfig,
  SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES,
} from "../src/services/config.ingress.js";
import { DEFAULT_HTTP_RATE_LIMITS } from "../src/services/http-rate-limits.js";
import { makeNativeSubmitTx } from "./database.test/fixtures.submission.js";
import {
  cleanups,
  closeSharedPool,
  fixtureWorker,
  noLimits,
  runCleanups,
  serveSubmit,
  startPool,
} from "./helpers/submit-request-server.js";
import { makeTestNodeConfig } from "./helpers/test-node-config.js";

afterEach(runCleanups);
afterAll(closeSharedPool);

describe("raw POST /submit/batch handler", () => {
  it("admits public zstd-compressed batches and isolates invalid items with 207", async () => {
    const node = await serveSubmit();
    const tx1 = makeNativeSubmitTx();
    const tx2 = makeNativeSubmitTx();
    const rawAllValid = encodeSubmitBatch([
      tx1.txCanonicalCbor,
      tx2.txCanonicalCbor,
    ]);
    const compressedAllValid = await compressSubmitBatchZstd(rawAllValid, 1);

    const ok = await node.call({
      path: "/submit/batch",
      body: compressedAllValid,
      headers: {
        "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "zstd",
      },
    });
    expect(ok.status).toBe(200);
    const okBody = ok.body as unknown as SubmitBatchResponse;
    expect(okBody.acceptedCount).toBe(2);
    expect(okBody.rejectedCount).toBe(0);
    expect(okBody.results.map((r) => [r.index, r.status, r.txId])).toEqual([
      [0, 202, tx1.txIdHex],
      [1, 202, tx2.txIdHex],
    ]);

    // Mixed valid + invalid CBOR tx returns 207 with exact per-index verdicts.
    const tx3 = makeNativeSubmitTx();
    const mixedRaw = encodeSubmitBatch([
      tx3.txCanonicalCbor,
      Buffer.from("8200", "hex"),
    ]);
    const mixed = await node.call({
      path: "/submit/batch",
      body: mixedRaw,
      headers: { "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE },
    });
    expect(mixed.status).toBe(207);
    const mixedBody = mixed.body as unknown as SubmitBatchResponse;
    expect(mixedBody.acceptedCount).toBe(1);
    expect(mixedBody.rejectedCount).toBe(1);
    expect(mixedBody.results[0]).toMatchObject({
      index: 0,
      status: 202,
      txId: tx3.txIdHex,
    });
    expect(mixedBody.results[1]).toMatchObject({
      index: 1,
      status: 400,
    });
  });

  it("blocks decompression bombs, corrupt zstd, and unsupported encodings", async () => {
    const node = await serveSubmit();
    const bomb = await compressSubmitBatchZstd(
      Buffer.alloc(3 * 1024 * 1024),
      3,
    );
    const bombReply = await node.call({
      path: "/submit/batch",
      body: bomb,
      headers: {
        "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "zstd",
      },
    });
    expect(bombReply.status).toBe(413);

    const corruptReply = await node.call({
      path: "/submit/batch",
      body: Buffer.from([0xde, 0xad, 0xbe, 0xef]),
      headers: {
        "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "zstd",
      },
    });
    expect(corruptReply.status).toBe(400);

    const gzipReply = await node.call({
      path: "/submit/batch",
      body: Buffer.from([0x01]),
      headers: {
        "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "gzip",
      },
    });
    expect(gzipReply.status).toBe(415);
  });

  it("enforces per-end-client IP and /24 rate limits on trusted proxy batches without tripping proxy cap", async () => {
    const node = await serveSubmit({
      enabled: true,
      classes: {
        ...DEFAULT_HTTP_RATE_LIMITS.classes,
        write: {
          peer: { burst: 3, perSecond: 0.001 },
          prefix: { burst: 5, perSecond: 0.001 },
        },
      },
    });

    // 5 txs from abusive IP 198.51.100.9 + 2 txs from honest sibling 198.51.100.10 (same /24)
    // + 2 txs from unrelated honest IP 203.0.113.5 in one coalesced proxy batch.
    const txs = Array.from({ length: 9 }, () => makeNativeSubmitTx());
    const proxyPayload = encodeProxySubmitBatch([
      { clientIp: "198.51.100.9", txCbor: txs[0]!.txCanonicalCbor },
      { clientIp: "198.51.100.9", txCbor: txs[1]!.txCanonicalCbor },
      { clientIp: "198.51.100.9", txCbor: txs[2]!.txCanonicalCbor },
      { clientIp: "198.51.100.9", txCbor: txs[3]!.txCanonicalCbor }, // 4th -> peer 429
      { clientIp: "198.51.100.9", txCbor: txs[4]!.txCanonicalCbor }, // 5th -> peer 429
      { clientIp: "198.51.100.10", txCbor: txs[5]!.txCanonicalCbor }, // /24 4th -> 202
      { clientIp: "198.51.100.10", txCbor: txs[6]!.txCanonicalCbor }, // /24 5th -> 202
      { clientIp: "198.51.100.11", txCbor: txs[7]!.txCanonicalCbor }, // /24 6th -> prefix 429
      { clientIp: "203.0.113.5", txCbor: txs[8]!.txCanonicalCbor }, // other /24 -> 202
    ]);
    const compressed = await compressSubmitBatchZstd(proxyPayload, 1);

    const reply = await node.call({
      path: "/submit/batch",
      client: null, // trusted proxy batch carries per-tx IPs in body, no outer x-midgard-client-ip needed
      body: compressed,
      headers: {
        "content-type": V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "zstd",
      },
    });
    expect(reply.status).toBe(207);
    const body = reply.body as unknown as SubmitBatchResponse;
    expect(body.results.map((r) => r.status)).toEqual([
      202, 202, 202, 429, 429, 202, 202, 429, 202,
    ]);
    expect(body.results[3]?.retryAfter).toBeTruthy();
    expect(body.acceptedCount).toBe(6);
    expect(body.rejectedCount).toBe(3);
  });

  it("refuses proxy-batch submissions from untrusted peers (TCP and Unix socket) with 403", () => {
    const tcpConfig = makeTestNodeConfig({
      HTTP_TRUSTED_PROXY_PEERS: ["10.0.0.2"],
      HTTP_SOCKET_PATH: undefined,
    });
    const untrustedTcp = admitHttpRequest(
      {
        method: "POST",
        url: "/submit/batch",
        remoteAddress: Option.some("198.51.100.99"),
        headers: {
          "content-type": V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
          "content-length": "64",
        },
      },
      tcpConfig,
    );
    expect(untrustedTcp).toMatchObject({
      admitted: false,
      status: 403,
      reason: "trusted_proxy_required",
    });

    const unixConfig = makeTestNodeConfig({
      HTTP_TRUSTED_PROXY_PEERS: [],
      HTTP_SOCKET_PATH: "/run/midgard-http/node.sock",
    });
    const untrustedUnix = admitHttpRequest(
      {
        method: "POST",
        url: "/submit/batch",
        remoteAddress: Option.none(),
        headers: {
          "content-type": V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
          "content-length": "64",
          "x-midgard-trusted-proxy": "0",
        },
      },
      unixConfig,
    );
    expect(untrustedUnix).toMatchObject({
      admitted: false,
      status: 403,
      reason: "trusted_proxy_required",
    });

    const trustedUnix = admitHttpRequest(
      {
        method: "POST",
        url: "/submit/batch",
        remoteAddress: Option.none(),
        headers: {
          "content-type": V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
          "content-length": "64",
          "x-midgard-trusted-proxy": "1",
        },
      },
      unixConfig,
    );
    expect(trustedUnix).toMatchObject({
      admitted: true,
      trustedProxyBatch: true,
    });
    if (trustedUnix.admitted) trustedUnix.release();
  });

  it("handles 24+ concurrent trusted-proxy batches (> CLIENT_ACTIVE_MAX=16) with 0 proxy 503s while rate-limiting an abusive IP past its burst of 200", async () => {
    // The per-client refill is slowed to almost nothing, so the count the
    // burst admits does not depend on how long the runner takes.
    const write = DEFAULT_HTTP_RATE_LIMITS.classes.write;
    const node = await serveSubmit({
      ...DEFAULT_HTTP_RATE_LIMITS,
      classes: {
        ...DEFAULT_HTTP_RATE_LIMITS.classes,
        write: {
          ...write,
          peer: { burst: write.peer.burst, perSecond: 0.001 },
        },
      },
    });

    // 24 concurrent trusted-proxy batches (exceeding CLIENT_ACTIVE_MAX = 16) with
    // 480 distinct signed transactions (240 honest + 240 from 1 abusive IP > 200 burst).
    const batches = Array.from({ length: 24 }, (_, b) => {
      const entries = [
        ...Array.from({ length: 10 }, (_, j) => ({
          clientIp: `198.51.${((b + 1) % 200).toString()}.${(j + 1).toString()}`,
          txCbor: makeNativeSubmitTx().txCanonicalCbor,
        })),
        ...Array.from({ length: 10 }, () => ({
          clientIp: "203.0.113.77",
          txCbor: makeNativeSubmitTx().txCanonicalCbor,
        })),
      ];
      return compressSubmitBatchZstd(encodeProxySubmitBatch(entries), 1);
    });
    const compressedBatches = await Promise.all(batches);

    const proxyAgent = new Agent({ keepAlive: true, maxSockets: 32 });
    const sendConcurrent = (body: Buffer) =>
      new Promise<{ status: number; body: SubmitBatchResponse }>(
        (resolve, reject) => {
          const req = httpRequest(
            {
              host: "127.0.0.1",
              port: node.port,
              path: "/submit/batch",
              method: "POST",
              agent: proxyAgent,
              headers: {
                "content-type": V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
                "content-encoding": "zstd",
                "content-length": body.byteLength.toString(),
              },
            },
            (res) => {
              const chunks: Buffer[] = [];
              res.on("data", (c: Buffer) => chunks.push(c));
              res.once("end", () =>
                resolve({
                  status: res.statusCode!,
                  body: JSON.parse(
                    Buffer.concat(chunks).toString("utf8"),
                  ) as SubmitBatchResponse,
                }),
              );
            },
          );
          req.once("error", reject);
          req.end(body);
        },
      );

    let replies: { status: number; body: SubmitBatchResponse }[];
    try {
      replies = await Promise.all(compressedBatches.map(sendConcurrent));
    } finally {
      proxyAgent.destroy();
    }

    // Zero proxy-level 503s despite 24 concurrent proxy batches > CLIENT_ACTIVE_MAX=16.
    expect(replies.every((r) => r.status === 200 || r.status === 207)).toBe(
      true,
    );
    let honestAccepted = 0;
    let abusiveAccepted = 0;
    let abusive429 = 0;
    const acceptedTxIds = new Set<string>();
    for (const reply of replies) {
      const parsed = reply.body;
      expect(parsed.results).toHaveLength(20);
      for (let i = 0; i < 10; i += 1) {
        if (parsed.results[i]!.status === 202) {
          honestAccepted += 1;
          acceptedTxIds.add(parsed.results[i]!.txId!);
        }
      }
      for (let i = 10; i < 20; i += 1) {
        const st = parsed.results[i]!.status;
        if (st === 202) {
          abusiveAccepted += 1;
          acceptedTxIds.add(parsed.results[i]!.txId!);
        } else if (st === 429) abusive429 += 1;
      }
    }
    expect(honestAccepted).toBe(240);
    // Every admitted tx across all 24 batches is genuinely distinct.
    expect(acceptedTxIds.size).toBe(honestAccepted + abusiveAccepted);
    // The burst admits 200 of the abusive client's 240; the rest get 429.
    expect(abusiveAccepted).toBe(200);
    expect(abusive429).toBe(40);
  });

  it("enforces per-tx SubmitCheckPool slot/byte reservations on /submit/batch and holds slots while workers execute", async () => {
    const txs = Array.from({ length: 5 }, () => makeNativeSubmitTx());
    const batchPayload = encodeSubmitBatch(txs.map((tx) => tx.txCanonicalCbor));

    // Pool with maxQueued=3 must refuse a 5-tx /submit/batch with 503.
    const smallSlotPool = startPool({ maxQueued: 3 });
    cleanups.push(() => smallSlotPool.close());
    const smallSlotNode = await serveSubmit(noLimits, smallSlotPool);
    const overSlots = await smallSlotNode.call({
      path: "/submit/batch",
      body: batchPayload,
      headers: { "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE },
    });
    expect(overSlots.status).toBe(503);
    expect(smallSlotPool.stats()).toMatchObject({ held: 0, heldBytes: 0 });

    // Pool with tight maxQueuedBytes refuses when decoded batch tx bytes exceed budget.
    const compressedPayload = await compressSubmitBatchZstd(batchPayload, 3);
    const totalDecodedBytes = txs.reduce(
      (sum, tx) => sum + tx.txCanonicalCbor.byteLength,
      0,
    );
    const smallBytePool = startPool({
      maxQueued: 16,
      maxQueuedBytes: Math.max(
        compressedPayload.byteLength + 16,
        totalDecodedBytes - 1,
      ),
    });
    cleanups.push(() => smallBytePool.close());
    const smallByteNode = await serveSubmit(noLimits, smallBytePool);
    const overBytes = await smallByteNode.call({
      path: "/submit/batch",
      body: compressedPayload,
      headers: {
        "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE,
        "content-encoding": "zstd",
      },
    });
    expect(overBytes.status).toBe(503);
    expect(smallBytePool.stats()).toMatchObject({ held: 0, heldBytes: 0 });

    // Once checkBatch posts work, calling release() early cannot free slots while workers run.
    const hangPool = startPool({
      size: 1,
      maxQueued: 4,
      maxQueuedBytes: 1_024,
      batchTimeoutMs: 250,
      entry: fixtureWorker("submit-check-canned-worker.mjs"),
    });
    cleanups.push(() => hangPool.close());
    const ticket = hangPool.reserveBatch(2, 8)!;
    expect(ticket).toBeDefined();
    expect(hangPool.stats()).toMatchObject({ held: 2, heldBytes: 8 });
    const pending = ticket.checkBatch([
      Buffer.from("hang"),
      Buffer.from("hang"),
    ]);
    ticket.release();
    expect(hangPool.stats()).toMatchObject({ held: 2, heldBytes: 8 });
    const outcomes = await pending;
    expect(outcomes.every((o) => o.kind === "unavailable")).toBe(true);
    expect(hangPool.stats()).toMatchObject({ held: 0, heldBytes: 0 });
  });

  it("scales SUBMIT_INGRESS_WORKER_POOL_SIZE across CPU counts up to 32 and enforces 2 MiB SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES floor", async () => {
    expect(defaultSubmitIngressWorkerPoolSize(2)).toBe(4);
    expect(defaultSubmitIngressWorkerPoolSize(6)).toBe(4);
    expect(defaultSubmitIngressWorkerPoolSize(16)).toBe(14);
    expect(defaultSubmitIngressWorkerPoolSize(64)).toBe(32);

    const loaded = await Effect.runPromise(
      ingressConfig.pipe(
        Effect.withConfigProvider(
          ConfigProvider.fromMap(
            new Map([
              ["SUBMIT_INGRESS_WORKER_POOL_SIZE", "24"],
              [
                "SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES",
                String(SUBMIT_BATCH_HTTP_BODY_MAX_BYTES),
              ],
            ]),
          ),
        ),
      ),
    );
    expect(loaded.SUBMIT_INGRESS_WORKER_POOL_SIZE).toBe(24);
    expect(loaded.SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES).toBe(
      SUBMIT_INGRESS_MIN_IN_FLIGHT_BYTES,
    );

    await expect(
      Effect.runPromise(
        ingressConfig.pipe(
          Effect.withConfigProvider(
            ConfigProvider.fromMap(
              new Map([
                [
                  "SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES",
                  String(SUBMIT_BATCH_HTTP_BODY_MAX_BYTES - 1),
                ],
              ]),
            ),
          ),
        ),
      ),
    ).rejects.toThrow(
      /SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES must be a safe integer at least/u,
    );
  });
});
