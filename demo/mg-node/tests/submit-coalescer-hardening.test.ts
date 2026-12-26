import { once } from "node:events";
import http from "node:http";
import type { AddressInfo } from "node:net";

import { encodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import {
  decodeProxySubmitBatch,
  decompressSubmitBatchZstd,
  encodeSubmitBatch,
  type SubmitBatchResponse,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";
import { afterEach, describe, expect, it } from "vitest";

import { createMgNodeHttpServer } from "../src/http/server.js";
import { MgNodeProjectionStore } from "../src/projection/store.js";
import { createSubmitBatchCoalescer } from "../src/submit/batch-coalescer.js";
import {
  createMultiOperatorSubmitRouter,
  V1_SUBMISSION_MEDIA_TYPE,
} from "../src/submit/router.js";
import { createSyncHealth } from "../src/sync-health.js";

const cleanups: (() => Promise<void> | void)[] = [];

afterEach(async () => {
  while (cleanups.length > 0) {
    await cleanups.pop()!();
  }
});

describe("mg-node submit coalescer & unbatched router hardening", () => {
  it("demultiplexes 503 SubmitBatchResponse per-tx without cross-client txId leakage or nested JSON blowup", async () => {
    let generic503 = false;
    const upstream = http.createServer((req, res) => {
      const chunks: Buffer[] = [];
      req.on("data", (c: Buffer) => chunks.push(c));
      req.once("end", () => {
        void (async () => {
          if (generic503) {
            res.writeHead(503, {
              "content-type": "application/json",
              "retry-after": "7",
            });
            res.end(JSON.stringify({ error: "sequencer overloaded" }));
            return;
          }
          const raw = Buffer.concat(chunks);
          const payload =
            req.headers["content-encoding"] === "zstd"
              ? await decompressSubmitBatchZstd(raw)
              : raw;
          const decoded = decodeProxySubmitBatch(payload);
          const batchResp: SubmitBatchResponse = {
            results: decoded.entries.map((entry, idx) => ({
              index: idx,
              status: 503,
              txId: `tx-secret-${idx.toString()}-${entry.clientIp}`,
              body: {
                error: "E_LEDGER_VIEW_RELOADING",
                txId: `tx-secret-${idx.toString()}-${entry.clientIp}`,
              },
              retryAfter: "1",
            })),
            acceptedCount: 0,
            rejectedCount: decoded.entries.length,
          };
          res.writeHead(503, {
            "content-type": "application/json",
            "retry-after": "1",
          });
          res.end(JSON.stringify(batchResp));
        })();
      });
    });
    upstream.listen(0, "127.0.0.1");
    await once(upstream, "listening");
    cleanups.push(
      () =>
        new Promise<void>((resolve) => {
          upstream.closeAllConnections();
          upstream.close(() => resolve());
        }),
    );
    const upstreamUrl = `http://127.0.0.1:${(upstream.address() as AddressInfo).port.toString()}`;

    const router = createMultiOperatorSubmitRouter({
      endpoints: [{ url: upstreamUrl }],
      forwardClientIp: true,
      batching: { flushWindowMs: 5, maxBatchTxs: 16 },
    });
    cleanups.push(() => router.close());

    // 1. Coalesced single /submit callers from distinct clients each receive ONLY their own txId on 503.
    const txA = Buffer.from([0xa1, 0x00, 0x01]);
    const txB = Buffer.from([0xa1, 0x00, 0x02]);
    const [resA, resB] = await Promise.all([
      router.forward({
        body: encodeMidgardProofSubmission({ transactionCbor: txA }),
        txCbor: txA,
        contentType: V1_SUBMISSION_MEDIA_TYPE,
        clientIp: "198.51.100.1",
      }),
      router.forward({
        body: encodeMidgardProofSubmission({ transactionCbor: txB }),
        txCbor: txB,
        contentType: V1_SUBMISSION_MEDIA_TYPE,
        clientIp: "203.0.113.2",
      }),
    ]);
    expect(resA.status).toBe(503);
    expect(resB.status).toBe(503);
    expect(resA.retryAfter).toBe("1");
    expect(JSON.parse(resA.bodyText)).toEqual({
      error: "E_LEDGER_VIEW_RELOADING",
      txId: "tx-secret-0-198.51.100.1",
    });
    expect(JSON.parse(resB.bodyText)).toEqual({
      error: "E_LEDGER_VIEW_RELOADING",
      txId: "tx-secret-1-203.0.113.2",
    });
    expect(resA.bodyText).not.toContain("203.0.113.2");
    expect(resB.bodyText).not.toContain("198.51.100.1");

    // 2. Through POST /submit/batch, forwardBatch passes bodyObject directly (no nested results array).
    const projection = new MgNodeProjectionStore({ path: ":memory:" });
    cleanups.push(() => projection.close());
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
      edgePreCheck: false,
    });
    const addr = await server.listen(0, "127.0.0.1");
    cleanups.push(() => server.close());

    const batchRes = await fetch(
      `http://127.0.0.1:${addr.port.toString()}/submit/batch`,
      {
        method: "POST",
        headers: { "content-type": V1_SUBMISSION_BATCH_MEDIA_TYPE },
        body: encodeSubmitBatch([txA, txB]),
      },
    );
    expect(batchRes.status).toBe(503);
    expect(batchRes.headers.get("retry-after")).toBe("1");
    const batchJson = (await batchRes.json()) as SubmitBatchResponse;
    expect(batchJson.results).toHaveLength(2);
    expect(batchJson.results[0]!.body).not.toHaveProperty("results");
    expect(batchJson.results[0]!.body).toMatchObject({
      error: "E_LEDGER_VIEW_RELOADING",
    });

    // 3. Non-batch generic 503 falls back cleanly to broadcasting the upstream error.
    generic503 = true;
    const fallbackRes = await router.forward({
      body: encodeMidgardProofSubmission({ transactionCbor: txA }),
      txCbor: txA,
      contentType: V1_SUBMISSION_MEDIA_TYPE,
      clientIp: "198.51.100.9",
    });
    expect(fallbackRes.status).toBe(503);
    expect(fallbackRes.retryAfter).toBe("7");
    expect(JSON.parse(fallbackRes.bodyText)).toEqual({
      error: "sequencer overloaded",
    });
  });

  const forwardPair = async (status: number, response: unknown) => {
    const coalescer = createSubmitBatchCoalescer({
      forwardClientIp: true,
      batching: { maxBatchTxs: 2, compressZstd: false },
      retryAfterSeconds: 5,
      sendUpstreamBatch: async () => ({
        status,
        bodyText: JSON.stringify(response),
        contentType: "application/json",
      }),
    });
    cleanups.push(() => coalescer.close());
    return Promise.all([
      coalescer.enqueue(Buffer.from([1]), "198.51.100.1"),
      coalescer.enqueue(Buffer.from([2]), "203.0.113.2"),
    ]);
  };

  const accepted = {
    index: 0,
    status: 202,
    txId: "aa".repeat(32),
    body: { txId: "aa".repeat(32), duplicate: false },
  };
  const refused = {
    index: 1,
    status: 429,
    body: { error: "Request rate exceeded" },
    retryAfter: "1",
  };

  const mixed = {
    results: [refused, accepted],
    acceptedCount: 1,
    rejectedCount: 1,
  } satisfies SubmitBatchResponse;

  it("routes a mixed batch by item index even if results arrive in reverse order", async () => {
    expect(await forwardPair(207, mixed)).toMatchObject([
      { status: 202, bodyObject: accepted.body },
      { status: 429, bodyObject: refused.body, retryAfter: "1" },
    ]);
  });

  it.each([
    [true, 2, 2048, [[1], [2, 3]]],
    [true, 3, 1024, [[1], [2, 3]]],
    [true, 3, 2048, [[1, 2, 3]]],
    [false, 2, 2048, [[1, 2], [3]]],
    [false, 3, 1024, [[1, 2], [3]]],
  ] as const)(
    "packs batches with ordered=%s and limits of %i transactions and %i bytes",
    async (ordered, maxBatchTxs, maxBatchBytes, expected) => {
      const frames: number[][] = [];
      const coalescer = createSubmitBatchCoalescer({
        forwardClientIp: true,
        batching: { maxBatchTxs, maxBatchBytes, compressZstd: false },
        retryAfterSeconds: 5,
        sendUpstreamBatch: async (_, body) => {
          const { entries } = decodeProxySubmitBatch(body);
          frames.push(entries.map(({ txCbor }) => txCbor[0]!));
          return {
            status: 200,
            contentType: "application/json",
            bodyText: JSON.stringify({
              results: entries.map((_, index) => ({ ...accepted, index })),
              acceptedCount: entries.length,
              rejectedCount: 0,
            }),
          };
        },
      });
      cleanups.push(() => coalescer.close());
      const other = coalescer.enqueue(Buffer.alloc(400, 1), "198.51.100.1");
      const chain = coalescer.enqueueMany(
        [Buffer.alloc(400, 2), Buffer.alloc(400, 3)],
        "203.0.113.2",
        ordered,
      );
      coalescer.flush();
      const [single, group] = await Promise.all([other, chain]);
      expect([single, ...group].map(({ status }) => status)).toEqual([
        202, 202, 202,
      ]);
      expect(frames).toEqual(expected);
    },
  );

  it.each([
    [undefined, 507],
    ["203.0.113.2", 501],
    ["2001:db8::1", 489],
  ] as const)(
    "uses the encoded size at the ordered byte limit with client IP %s",
    async (clientIp, size) => {
      const frames: number[] = [];
      const coalescer = createSubmitBatchCoalescer({
        forwardClientIp: clientIp !== undefined,
        batching: { maxBatchBytes: 1024, compressZstd: false },
        retryAfterSeconds: 5,
        sendUpstreamBatch: async (_, body) => {
          frames.push(body.length);
          return {
            status: 207,
            bodyText: JSON.stringify(mixed),
            contentType: "application/json",
          };
        },
      });
      cleanups.push(() => coalescer.close());
      const send = async (extra: number) => {
        const group = coalescer.enqueueMany(
          [Buffer.alloc(size), Buffer.alloc(size + extra)],
          clientIp,
          true,
        );
        coalescer.flush();
        return (await group).map(({ status }) => status);
      };
      expect(await send(1)).toEqual([202, 429]);
      expect(await send(2)).toEqual([413, 413]);
      expect(frames).toEqual([1024]);
      expect(coalescer.stats().batchesDispatched).toBe(1);
    },
  );

  it("returns oversized requests in client order when the last chunk finishes first", async () => {
    let calls = 0;
    const coalescer = createSubmitBatchCoalescer({
      forwardClientIp: false,
      batching: { maxBatchTxs: 2, compressZstd: false },
      retryAfterSeconds: 5,
      sendUpstreamBatch: async () => {
        const first = calls++ === 0;
        if (first) await Promise.resolve();
        return {
          status: first ? 400 : 429,
          bodyText: "{}",
          contentType: "application/json",
        };
      },
    });
    cleanups.push(() => coalescer.close());
    expect(await coalescer.enqueueMany([], undefined)).toEqual([]);
    const response = coalescer.enqueueMany(
      [Buffer.from([1]), Buffer.from([2]), Buffer.from([3])],
      undefined,
    );
    coalescer.flush();
    expect(calls).toBe(2);
    expect((await response).map(({ status }) => status)).toEqual([
      400, 400, 429,
    ]);
  });

  it("does not flush pending transactions for a batch without a client IP", async () => {
    const coalescer = createSubmitBatchCoalescer({
      forwardClientIp: true,
      batching: { maxBatchTxs: 2 },
      retryAfterSeconds: 5,
      sendUpstreamBatch: async () => ({
        status: 503,
        bodyText: "{}",
        contentType: "application/json",
      }),
    });
    cleanups.push(() => coalescer.close());
    const other = coalescer.enqueue(Buffer.from([1]), "198.51.100.1");
    const refused = await coalescer.enqueueMany(
      [Buffer.from([2]), Buffer.from([3])],
      undefined,
      true,
    );
    expect(refused.map(({ status }) => status)).toEqual([503, 503]);
    expect(coalescer.stats().batchesDispatched).toBe(0);
    coalescer.flush();
    await other;
  });

  it.each([
    ["missing results", 200, {}],
    [
      "duplicate index",
      207,
      { ...mixed, results: [accepted, { ...refused, index: 0 }] },
    ],
    [
      "missing acknowledgement ID",
      207,
      { ...mixed, results: [{ ...accepted, body: {} }, refused] },
    ],
    [
      "truncated retry response",
      503,
      {
        results: [{ ...refused, status: 503 }],
        acceptedCount: 0,
        rejectedCount: 1,
      },
    ],
  ] as const)(
    "does not broadcast a malformed upstream response (%s)",
    async (_label, status, response) => {
      const results = await forwardPair(status, response);
      for (const item of results) {
        expect(item.status).toBe(503);
        expect(item.retryAfter).toBe("5");
        expect(item.bodyObject).toEqual({
          error: "Invalid sequencer batch response",
        });
        expect(item.bodyText).toBeUndefined();
      }
    },
  );

  it("validates zstdLevel at construction, catches compression errors without hanging, and passes bodyObject without JSON.stringify on batches", async () => {
    for (const badLevel of [0, 20, -1, 1.5, Number.NaN]) {
      expect(() =>
        createSubmitBatchCoalescer({
          forwardClientIp: false,
          batching: { zstdLevel: badLevel },
          retryAfterSeconds: 5,
          sendUpstreamBatch: async () => ({
            status: 200,
            bodyText: "{}",
            contentType: "application/json",
          }),
        }),
      ).toThrow(RangeError);
    }

    const failingCoalescer = createSubmitBatchCoalescer({
      forwardClientIp: false,
      batching: {
        flushWindowMs: 0,
        compressZstd: true,
        compressThresholdBytes: 1,
      },
      retryAfterSeconds: 5,
      compressBatch: async () => {
        throw new Error("simulated zstd failure");
      },
      sendUpstreamBatch: async () => ({
        status: 200,
        bodyText: "{}",
        contentType: "application/json",
      }),
    });
    cleanups.push(() => failingCoalescer.close());

    const results = await failingCoalescer.enqueueMany(
      [Buffer.from([0x01, 0x02]), Buffer.from([0x03, 0x04])],
      undefined,
    );
    expect(results).toHaveLength(2);
    expect(results.every((r) => r.status === 500)).toBe(true);
    expect(results[0]!.bodyObject).toEqual({ error: "simulated zstd failure" });

    // Demultiplexed batch items carry bodyObject without pre-stringifying bodyText.
    const okCoalescer = createSubmitBatchCoalescer({
      forwardClientIp: false,
      batching: { flushWindowMs: 0, compressZstd: false },
      retryAfterSeconds: 5,
      sendUpstreamBatch: async () => ({
        status: 200,
        contentType: "application/json",
        bodyText: JSON.stringify({
          results: [{ index: 0, status: 202, body: { txId: "aa".repeat(32) } }],
          acceptedCount: 1,
          rejectedCount: 0,
        } satisfies SubmitBatchResponse),
      }),
    });
    cleanups.push(() => okCoalescer.close());
    const [item] = await okCoalescer.enqueueMany(
      [Buffer.from([0x01])],
      undefined,
    );
    expect(item!.status).toBe(202);
    expect(item!.bodyObject).toEqual({ txId: "aa".repeat(32) });
    expect(item!.bodyText).toBeUndefined();
  });

  it("fails closed with 503 E_HTTP_CLIENT_IDENTITY_UNAVAILABLE in unbatched mode when forwardClientIp is true and clientIp is undefined", async () => {
    let upstreamCalls = 0;
    const router = createMultiOperatorSubmitRouter({
      endpoints: [{ url: "http://127.0.0.1:9" }],
      forwardClientIp: true,
      batching: false,
      fetch: async () => {
        upstreamCalls += 1;
        return new Response('{"ok":true}', { status: 202 });
      },
    });
    cleanups.push(() => router.close());

    const res = await router.forward({
      body: Buffer.from([0x82, 0x01, 0x40]),
      contentType: V1_SUBMISSION_MEDIA_TYPE,
      clientIp: undefined,
    });
    expect(upstreamCalls).toBe(0);
    expect(res.status).toBe(503);
    expect(res.retryAfter).toBe("5");
    expect(JSON.parse(res.bodyText)).toEqual({
      error: "Socket peer identity is unavailable",
      error_code: "E_HTTP_CLIENT_IDENTITY_UNAVAILABLE",
    });
  });
});
