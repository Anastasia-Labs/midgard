import { promisify } from "node:util";
import { gzip, zstdCompress } from "node:zlib";

import { HttpBody, HttpServerResponse } from "@effect/platform";
import { Effect } from "effect";

const gzipAsync = promisify(gzip);
const zstdCompressAsync = promisify(zstdCompress);

/** Smallest JSON body worth compressing; below this framing overhead dominates. */
export const HTTP_COMPRESSION_MIN_BYTES = 1_024;

export type NegotiatedHttpEncoding = "zstd" | "gzip";

/**
 * Selects `zstd` or `gzip` from an `Accept-Encoding` header (RFC 9110 §12.5.3),
 * respecting quality weights (`q=0` refuses an encoding) and preferring `zstd`
 * over `gzip` on equal weights.
 */
export const negotiateHttpEncoding = (
  acceptEncoding: string | undefined,
): NegotiatedHttpEncoding | undefined => {
  if (acceptEncoding === undefined || acceptEncoding.trim() === "")
    return undefined;
  let zstdQ = -1;
  let gzipQ = -1;
  for (const part of acceptEncoding.split(",")) {
    const [rawToken, ...params] = part.split(";");
    const token = rawToken?.trim().toLowerCase();
    if (token !== "zstd" && token !== "gzip" && token !== "x-gzip") continue;
    let q = 1;
    for (const param of params) {
      const [key, value] = param.split("=");
      if (key?.trim().toLowerCase() !== "q") continue;
      const parsed = Number(value?.trim());
      q = Number.isFinite(parsed) && parsed >= 0 && parsed <= 1 ? parsed : 0;
      break;
    }
    if (token === "zstd") zstdQ = Math.max(zstdQ, q);
    else gzipQ = Math.max(gzipQ, q);
  }
  if (zstdQ > 0 && zstdQ >= gzipQ) return "zstd";
  if (gzipQ > 0) return "gzip";
  return undefined;
};

const withVaryAcceptEncoding = (existing: string | undefined): string => {
  if (existing === undefined || existing.trim() === "")
    return "Accept-Encoding";
  const tokens = existing.split(",").map((part) => part.trim().toLowerCase());
  return tokens.includes("*") || tokens.includes("accept-encoding")
    ? existing
    : `${existing}, Accept-Encoding`;
};

/**
 * Compresses large JSON responses when the client accepts `zstd` or `gzip`
 * and compression actually reduces byte length. Preserves all status/headers.
 */
export const compressHttpJsonResponse = (
  request: {
    readonly method: string;
    readonly headers: Readonly<Record<string, string | undefined>>;
  },
  response: HttpServerResponse.HttpServerResponse,
): Effect.Effect<HttpServerResponse.HttpServerResponse> => {
  if (request.method === "HEAD" || response.body._tag !== "Uint8Array")
    return Effect.succeed(response);
  const raw = response.body.body;
  if (raw.byteLength < HTTP_COMPRESSION_MIN_BYTES)
    return Effect.succeed(response);
  if (response.headers["content-encoding"] !== undefined)
    return Effect.succeed(response);
  const contentType =
    response.body.contentType ?? response.headers["content-type"] ?? "";
  if (!contentType.toLowerCase().startsWith("application/json"))
    return Effect.succeed(response);
  const encoding = negotiateHttpEncoding(request.headers["accept-encoding"]);
  const varied = HttpServerResponse.setHeader(
    response,
    "vary",
    withVaryAcceptEncoding(response.headers.vary),
  );
  if (encoding === undefined) return Effect.succeed(varied);

  return Effect.tryPromise(() =>
    encoding === "zstd" ? zstdCompressAsync(raw) : gzipAsync(raw, { level: 1 }),
  ).pipe(
    Effect.map((compressed) => {
      if (compressed.byteLength >= raw.byteLength) return varied;
      const updated = HttpServerResponse.setBody(
        varied,
        HttpBody.uint8Array(compressed, contentType),
      );
      return HttpServerResponse.setHeader(
        updated,
        "content-encoding",
        encoding,
      );
    }),
    Effect.catchAll(() => Effect.succeed(varied)),
  );
};
