import { randomBytes } from "node:crypto";
import { gunzipSync, zstdDecompressSync } from "node:zlib";

import { HttpBody, HttpServerResponse } from "@effect/platform";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  compressHttpJsonResponse,
  negotiateHttpEncoding,
} from "../src/commands/listen-http-compression.js";

describe("HTTP JSON response compression", () => {
  it("negotiates zstd and gzip while respecting quality weights, q=0, and malformed params", () => {
    expect(negotiateHttpEncoding(undefined)).toBeUndefined();
    expect(negotiateHttpEncoding("gzip, deflate, br, zstd")).toBe("zstd");
    expect(negotiateHttpEncoding("gzip, deflate")).toBe("gzip");
    expect(negotiateHttpEncoding("zstd;q=0, gzip;q=0.5")).toBe("gzip");
    expect(negotiateHttpEncoding("zstd;q=0, gzip;q=0")).toBeUndefined();
    expect(negotiateHttpEncoding("gzip;q=0.9, zstd;q=0.5")).toBe("gzip");
    expect(negotiateHttpEncoding("zstd;q=bogus, gzip;q=0.5")).toBe("gzip");
    expect(negotiateHttpEncoding("zstd;q=1.5, gzip;q=0.5")).toBe("gzip");
  });

  it("compresses large JSON responses with zstd or gzip, merges Vary, and skips ineligible responses", async () => {
    const payload = {
      items: Array.from({ length: 80 }, (_, index) => ({
        txId: "aa".repeat(32),
        index,
        status: "confirmed",
      })),
    };
    const rawResponse = HttpServerResponse.setHeader(
      HttpServerResponse.unsafeJson(payload),
      "vary",
      "Origin",
    );

    const zstdResp = await Effect.runPromise(
      compressHttpJsonResponse(
        { method: "GET", headers: { "accept-encoding": "gzip, zstd" } },
        rawResponse,
      ),
    );
    expect(zstdResp.headers["content-encoding"]).toBe("zstd");
    expect(zstdResp.headers.vary).toBe("Origin, Accept-Encoding");
    expect(zstdResp.body._tag).toBe("Uint8Array");
    if (zstdResp.body._tag === "Uint8Array") {
      expect(
        JSON.parse(zstdDecompressSync(zstdResp.body.body).toString("utf8")),
      ).toEqual(payload);
    }

    const gzipResp = await Effect.runPromise(
      compressHttpJsonResponse(
        { method: "GET", headers: { "accept-encoding": "gzip" } },
        rawResponse,
      ),
    );
    expect(gzipResp.headers["content-encoding"]).toBe("gzip");
    expect(gzipResp.body._tag).toBe("Uint8Array");
    if (gzipResp.body._tag === "Uint8Array") {
      expect(
        JSON.parse(gunzipSync(gzipResp.body.body).toString("utf8")),
      ).toEqual(payload);
    }

    // Uncompressed large JSON still emits Vary: Accept-Encoding (RFC 9110 §12.5.5).
    const plainLarge = await Effect.runPromise(
      compressHttpJsonResponse({ method: "GET", headers: {} }, rawResponse),
    );
    expect(plainLarge.headers["content-encoding"]).toBeUndefined();
    expect(plainLarge.headers.vary).toBe("Origin, Accept-Encoding");

    // Truly incompressible 8-bit-entropy body does not inflate.
    const randomJson = HttpServerResponse.setBody(
      HttpServerResponse.empty(),
      HttpBody.uint8Array(randomBytes(1_200), "application/json"),
    );
    const incompressible = await Effect.runPromise(
      compressHttpJsonResponse(
        { method: "GET", headers: { "accept-encoding": "zstd" } },
        randomJson,
      ),
    );
    expect(incompressible.headers["content-encoding"]).toBeUndefined();

    // Small JSON, HEAD, non-JSON, and pre-encoded responses stay untouched.
    for (const [req, resp] of [
      [
        { method: "GET", headers: { "accept-encoding": "zstd" } },
        HttpServerResponse.unsafeJson({ ok: true }),
      ],
      [{ method: "HEAD", headers: { "accept-encoding": "zstd" } }, rawResponse],
      [
        { method: "GET", headers: { "accept-encoding": "zstd" } },
        HttpServerResponse.setBody(
          HttpServerResponse.empty(),
          HttpBody.uint8Array(Buffer.alloc(2_048, 0x41), "application/cbor"),
        ),
      ],
      [
        { method: "GET", headers: { "accept-encoding": "zstd" } },
        HttpServerResponse.setHeader(rawResponse, "content-encoding", "br"),
      ],
    ] as const) {
      const out = await Effect.runPromise(compressHttpJsonResponse(req, resp));
      expect(out.headers["content-encoding"]).toBe(
        resp.headers["content-encoding"],
      );
    }
  });
});
