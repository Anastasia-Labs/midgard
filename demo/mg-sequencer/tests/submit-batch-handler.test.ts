import { Agent, request as httpRequest } from "node:http";
import { availableParallelism } from "node:os";

import {
  compressSubmitBatchZstd,
  encodeProxySubmitBatch,
  encodeSubmitBatch,
  type SubmitBatchResponse,
  V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";
import { ConfigProvider, Effect, Option } from "effect";
import { afterAll, afterEach, describe, expect, it } from "vitest";

import { admitHttpRequest } from "../src/commands/listen-http-ingress.js";
import { ingressConfig } from "../src/services/config.ingress.js";
import { DEFAULT_HTTP_RATE_LIMITS } from "../src/services/http-rate-limits.js";
import { makeNativeSubmitTx } from "./database.test/fixtures.submission.js";
import {
  closeSharedPool,
  runCleanups,
  serveSubmit,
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

  it("handles 24+ concurrent trusted-proxy batches (> CLIENT_ACTIVE_MAX=16) with 0 proxy 503s while accurately rate-limiting an abusive IP at 50 tx/s", async () => {
    const node = await serveSubmit(DEFAULT_HTTP_RATE_LIMITS);
    const sampleTx = makeNativeSubmitTx().txCanonicalCbor;

    // 24 concurrent trusted-proxy batches (exceeding CLIENT_ACTIVE_MAX = 16) from 3 simulated
    // mg-node replicas: 12 honest client IPs (240 txs) + 1 abusive client IP (240 txs > 200 burst).
    const batches = Array.from({ length: 24 }, (_, b) => {
      const entries = [
        ...Array.from({ length: 10 }, (_, j) => ({
          clientIp: `198.51.${((b + 1) % 200).toString()}.${(j + 1).toString()}`,
          txCbor: sampleTx,
        })),
        ...Array.from({ length: 10 }, () => ({
          clientIp: "203.0.113.77",
          txCbor: sampleTx,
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
    for (const reply of replies) {
      const parsed = reply.body;
      expect(parsed.results).toHaveLength(20);
      for (let i = 0; i < 10; i += 1) {
        if (parsed.results[i]!.status === 202) honestAccepted += 1;
      }
      for (let i = 10; i < 20; i += 1) {
        const st = parsed.results[i]!.status;
        if (st === 202) abusiveAccepted += 1;
        else if (st === 429) abusive429 += 1;
      }
    }
    expect(honestAccepted).toBe(240);
    // Burst is 200 at 50 tx/s; ~200 accepted, ~40 accurately rate-limited with 429.
    expect(abusiveAccepted).toBeGreaterThanOrEqual(200);
    expect(abusiveAccepted).toBeLessThanOrEqual(210);
    expect(abusive429).toBeGreaterThanOrEqual(30);
  });

  it("scales SUBMIT_INGRESS_WORKER_POOL_SIZE default up to 32 instead of capping at 8", async () => {
    const loaded = await Effect.runPromise(
      ingressConfig.pipe(
        Effect.withConfigProvider(ConfigProvider.fromMap(new Map())),
      ),
    );
    const expected = Math.max(4, Math.min(32, availableParallelism() - 2));
    expect(loaded.SUBMIT_INGRESS_WORKER_POOL_SIZE).toBe(expected);
  });
});
