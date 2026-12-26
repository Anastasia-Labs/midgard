import type { IncomingMessage, ServerResponse } from "node:http";

import {
  decodeSubmitBatch,
  decompressSubmitBatchZstd,
  parseSubmitBatchContentEncoding,
  SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
  SubmitBatchCodecError,
  type SubmitBatchItemResult,
  type SubmitBatchResponse,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";

import type { EdgeStatelessPreCheck } from "../submit/edge-precheck.js";
import {
  type MultiOperatorSubmitRouter,
  V1_SUBMISSION_MEDIA_TYPE,
} from "../submit/router.js";
import { resolveMgNodeClientIp } from "./client-ip.js";
import { requestMediaType } from "./params.js";

export type SubmitRouteContext = Readonly<{
  maxSubmitBodyBytes: number;
  trustedProxyPeers: readonly string[];
  submitRouter: MultiOperatorSubmitRouter;
  edgePreCheck?: EdgeStatelessPreCheck;
  readBoundedBody: (req: IncomingMessage, maxBytes: number) => Promise<Buffer>;
  isBodyTooLarge: (error: unknown) => boolean;
  sendJson: (
    res: ServerResponse,
    status: number,
    body: unknown,
    extraHeaders?: Readonly<Record<string, string>>,
  ) => void;
  sendRaw: (
    res: ServerResponse,
    status: number,
    bodyText: string,
    contentType: string,
    extraHeaders?: Readonly<Record<string, string>>,
  ) => void;
}>;

const parseJsonObject = (text: string): Readonly<Record<string, unknown>> => {
  try {
    const parsed = JSON.parse(text) as unknown;
    if (
      parsed !== null &&
      typeof parsed === "object" &&
      !Array.isArray(parsed)
    ) {
      return parsed as Record<string, unknown>;
    }
  } catch {
    // Non-JSON upstream error body: wrap cleanly.
  }
  return { error: text };
};

export const handleSingleSubmitRoute = async (
  req: IncomingMessage,
  res: ServerResponse,
  ctx: SubmitRouteContext,
): Promise<void> => {
  if (
    requestMediaType(req.headers["content-type"]) !== V1_SUBMISSION_MEDIA_TYPE
  ) {
    ctx.sendJson(res, 415, {
      error: `V1 requests must be a canonical proof submission envelope with Content-Type ${V1_SUBMISSION_MEDIA_TYPE}`,
    });
    return;
  }
  let body: Buffer;
  try {
    body = await ctx.readBoundedBody(req, ctx.maxSubmitBodyBytes);
  } catch (error) {
    ctx.sendJson(res, ctx.isBodyTooLarge(error) ? 413 : 400, {
      error: ctx.isBodyTooLarge(error)
        ? "V1 submission exceeds maximum size"
        : "Invalid Content-Length",
    });
    return;
  }
  let txCbor: Buffer | undefined;
  if (ctx.edgePreCheck !== undefined) {
    const precheck = await ctx.edgePreCheck.checkSubmissionEnvelopeAsync(body);
    if (!precheck.ok) {
      ctx.sendJson(
        res,
        precheck.status,
        precheck.body,
        precheck.retryAfter === undefined
          ? undefined
          : { "retry-after": precheck.retryAfter },
      );
      return;
    }
    txCbor = precheck.txCbor;
  }
  const forwarded = await ctx.submitRouter.forward({
    body,
    ...(txCbor === undefined ? {} : { txCbor }),
    contentType: V1_SUBMISSION_MEDIA_TYPE,
    clientIp: resolveMgNodeClientIp({
      remoteAddress: req.socket.remoteAddress,
      headers: req.headers,
      trustedProxyPeers: ctx.trustedProxyPeers,
    }),
  });
  ctx.sendRaw(
    res,
    forwarded.status,
    forwarded.bodyText,
    forwarded.contentType,
    forwarded.retryAfter === undefined
      ? undefined
      : { "retry-after": forwarded.retryAfter },
  );
};

export const handleBatchSubmitRoute = async (
  req: IncomingMessage,
  res: ServerResponse,
  ctx: SubmitRouteContext,
  params: URLSearchParams,
): Promise<void> => {
  const ordered = params.get("ordered");
  if (ordered !== null && ordered !== "true" && ordered !== "false") {
    ctx.sendJson(res, 400, { error: "ordered must be true or false" });
    return;
  }
  if (
    requestMediaType(req.headers["content-type"]) !==
    V1_SUBMISSION_BATCH_MEDIA_TYPE
  ) {
    ctx.sendJson(res, 415, {
      error: `Batch requests must use Content-Type ${V1_SUBMISSION_BATCH_MEDIA_TYPE}`,
    });
    return;
  }
  let encoding: "identity" | "zstd";
  try {
    encoding = parseSubmitBatchContentEncoding(req.headers["content-encoding"]);
  } catch (error) {
    const err = error as SubmitBatchCodecError;
    ctx.sendJson(res, err.status, { error: err.message, error_code: err.code });
    return;
  }
  let wireBody: Buffer;
  try {
    wireBody = await ctx.readBoundedBody(
      req,
      SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
    );
  } catch (error) {
    ctx.sendJson(res, ctx.isBodyTooLarge(error) ? 413 : 400, {
      error: ctx.isBodyTooLarge(error)
        ? "Batch submission exceeds maximum size"
        : "Invalid Content-Length",
    });
    return;
  }

  let transactions: readonly Buffer[];
  try {
    const uncompressed =
      encoding === "zstd"
        ? await decompressSubmitBatchZstd(
            wireBody,
            SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
          )
        : wireBody;
    transactions = decodeSubmitBatch(uncompressed, {
      maxBytes: SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
    }).transactions;
  } catch (error) {
    if (error instanceof SubmitBatchCodecError) {
      ctx.sendJson(res, error.status, {
        error: error.message,
        error_code: error.code,
      });
      return;
    }
    ctx.sendJson(res, 400, { error: "Invalid canonical V1 submit batch" });
    return;
  }

  const clientIp = resolveMgNodeClientIp({
    remoteAddress: req.socket.remoteAddress,
    headers: req.headers,
    trustedProxyPeers: ctx.trustedProxyPeers,
  });

  const results = new Array<SubmitBatchItemResult | undefined>(
    transactions.length,
  );
  const validIndices: number[] = [];
  const validTxs: Buffer[] = [];

  if (ctx.edgePreCheck !== undefined) {
    const verdicts =
      await ctx.edgePreCheck.checkBatchStatelessAsync(transactions);
    for (let i = 0; i < transactions.length; i += 1) {
      const verdict = verdicts[i];
      if (verdict !== undefined && verdict.ok) {
        validIndices.push(i);
        validTxs.push(transactions[i]!);
      } else {
        const failed = verdict ?? {
          ok: false as const,
          status: 503 as const,
          reason: "edge_precheck_unavailable",
          body: { error: "Edge stateless pre-check returned no verdict" },
          retryAfter: "5",
        };
        results[i] = {
          index: i,
          status: failed.status,
          body: failed.body,
          ...(failed.retryAfter === undefined
            ? {}
            : { retryAfter: failed.retryAfter }),
        };
      }
    }
  } else {
    for (let i = 0; i < transactions.length; i += 1) {
      validIndices.push(i);
      validTxs.push(transactions[i]!);
    }
  }

  if (validTxs.length > 0) {
    const forwarded = await ctx.submitRouter.forwardBatch({
      transactions: validTxs,
      clientIp,
      ordered: ordered === "true",
    });
    for (let k = 0; k < validIndices.length; k += 1) {
      const idx = validIndices[k]!;
      const item = forwarded[k]!;
      const parsedBody =
        item.bodyObject ?? parseJsonObject(item.bodyText ?? "");
      const txId =
        typeof parsedBody.txId === "string" ? parsedBody.txId : undefined;
      results[idx] = {
        index: idx,
        status: item.status,
        ...(txId === undefined ? {} : { txId }),
        body: parsedBody,
        ...(item.retryAfter === undefined
          ? {}
          : { retryAfter: item.retryAfter }),
      };
    }
  }

  const finalized = results as SubmitBatchItemResult[];
  let acceptedCount = 0;
  let allRetryable503 = finalized.length > 0;
  let firstRetryAfter: string | undefined;
  for (const item of finalized) {
    if (item.status === 200 || item.status === 202) acceptedCount += 1;
    if (item.status !== 503) allRetryable503 = false;
    if (firstRetryAfter === undefined && item.retryAfter !== undefined) {
      firstRetryAfter = item.retryAfter;
    }
  }
  const responseBody: SubmitBatchResponse = {
    results: finalized,
    acceptedCount,
    rejectedCount: finalized.length - acceptedCount,
  };
  const status =
    acceptedCount === finalized.length ? 200 : allRetryable503 ? 503 : 207;
  ctx.sendJson(
    res,
    status,
    responseBody,
    status === 503 ? { "retry-after": firstRetryAfter ?? "5" } : undefined,
  );
};
