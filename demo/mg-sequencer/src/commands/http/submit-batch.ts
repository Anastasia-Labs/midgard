/**
 * Raw `POST /submit/batch` handler for `mg-sequencer`: supports canonical
 * CBOR client batches (`application/vnd.midgard.v1.batch+cbor`) and
 * trusted-proxy coalesced batches with per-tx client IP attribution
 * (`application/vnd.midgard.v1.proxy-batch+cbor`), with optional native zstd
 * compression and strict decompression-bomb bounds.
 */
import type { IncomingMessage, ServerResponse } from "node:http";

import {
  decodeProxySubmitBatch,
  decodeSubmitBatch,
  decompressSubmitBatchZstd,
  parseSubmitBatchContentEncoding,
  SUBMIT_BATCH_HTTP_BODY_MAX_BYTES,
  SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES,
  SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES,
  SubmitBatchCodecError,
  type SubmitBatchItemResult,
  type SubmitBatchResponse,
  V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
  V1_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";
import { Either, Option } from "effect";

import type { NodeConfigDep } from "../../services/config.js";
import type { SubmitCheckPool } from "../../services/submit-check-pool.js";
import {
  admitHttpRequest,
  type createHttpIngress,
  type HttpRequestHeaders,
  keepsConnection,
} from "../listen-http-ingress.js";
import type {
  AdmissionRefusal,
  CheckedTransactionsAdmitter,
} from "./checked-transaction-admission.js";
import { PUBLIC_CORS_HEADERS } from "./routes.js";
import { requestMediaType } from "./submission-capacity.js";
import {
  recordSubmitAdmitted,
  recordSubmitLatency,
  recordSubmitRefusal,
} from "./submission-metrics.js";
import type { CheckedSubmittedTx } from "./transaction-admission.js";

export type SubmitAnswer = {
  readonly status: number;
  readonly body: Readonly<Record<string, unknown>>;
  readonly headers?: Readonly<Record<string, string>>;
};

export type SubmitBatchHandlerDeps = {
  readonly config: NodeConfigDep;
  readonly controller: ReturnType<typeof createHttpIngress>;
  readonly checkPool: SubmitCheckPool;
  readonly admitChecked: CheckedTransactionsAdmitter;
  readonly admissionRefusal: (refusal: AdmissionRefusal) => {
    readonly reason: string;
    readonly answer: SubmitAnswer;
  };
  readonly retryAfterSeconds: number;
  readonly logRefusal: (reason: string, detail: () => string) => void;
  readonly logFailure: (reason: string, detail: () => string) => void;
};

const INTERNAL_ERROR: SubmitAnswer = {
  status: 500,
  body: {
    error: "Request could not be completed",
    error_code: "E_HTTP_INTERNAL",
  },
};

export const isSubmitBatchRequest = (request: IncomingMessage): boolean =>
  request.method === "POST" &&
  (request.url === "/submit/batch" ||
    request.url?.startsWith("/submit/batch?") === true);

export const createSubmitBatchHandler = (deps: SubmitBatchHandlerDeps) => {
  const {
    config,
    controller,
    checkPool,
    admitChecked,
    admissionRefusal,
    retryAfterSeconds,
    logRefusal,
    logFailure,
  } = deps;
  const retryLaterHeader: Readonly<Record<string, string>> = {
    "retry-after": retryAfterSeconds.toString(),
  };

  return (request: IncomingMessage, response: ServerResponse): void => {
    const startedAt = performance.now();
    const releases: (() => void)[] = [];
    const releaseAll = () => {
      for (const release of releases.splice(0)) release();
    };
    response.once("close", releaseAll);
    let declared = 0;
    let bodyRead = false;

    const answer = ({ status, body, headers }: SubmitAnswer) => {
      releaseAll();
      if (response.headersSent || response.destroyed) return;
      const payload = JSON.stringify(body);
      const keepAlive =
        bodyRead &&
        (status < 400 || status === 409 || status === 429 || status === 503)
          ? true
          : keepsConnection(status, declared);
      response.writeHead(status, {
        "content-type": "application/json",
        "content-length": Buffer.byteLength(payload).toString(),
        ...PUBLIC_CORS_HEADERS,
        ...(keepAlive ? {} : { connection: "close" }),
        ...headers,
      });
      response.end(payload);
      recordSubmitLatency(performance.now() - startedAt);
    };
    const refuse = (
      reason: string,
      refusal: SubmitAnswer,
      detail: () => string,
    ) => {
      recordSubmitRefusal(reason);
      logRefusal(reason, detail);
      answer(refusal);
    };
    const fail = (detail: () => string) => {
      recordSubmitRefusal("internal_error");
      logFailure("internal_error", detail);
      answer(INTERNAL_ERROR);
    };

    const decision = admitHttpRequest(
      {
        method: "POST",
        url: request.url ?? "",
        remoteAddress: Option.fromNullable(request.socket.remoteAddress),
        headers: request.headers as HttpRequestHeaders,
      },
      config,
      controller,
    );
    if (!decision.admitted) {
      if (decision.preflight) {
        releaseAll();
        if (!response.headersSent && !response.destroyed) {
          response.writeHead(decision.status, decision.headers);
          response.end();
        }
        return;
      }
      refuse(decision.reason, decision, () => String(decision.body.error));
      return;
    }
    releases.push(decision.release);
    declared = decision.declared;

    const mediaType = requestMediaType(request.headers["content-type"]);
    const isProxyBatch = decision.trustedProxyBatch === true;
    if (
      mediaType !== V1_SUBMISSION_BATCH_MEDIA_TYPE &&
      mediaType !== V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE
    ) {
      refuse(
        "unsupported_media_type",
        {
          status: 415,
          body: {
            error: `Batch requests must use Content-Type ${V1_SUBMISSION_BATCH_MEDIA_TYPE}`,
          },
        },
        () => `expected ${V1_SUBMISSION_BATCH_MEDIA_TYPE}`,
      );
      return;
    }

    let encoding: "identity" | "zstd";
    try {
      encoding = parseSubmitBatchContentEncoding(
        request.headers["content-encoding"],
      );
    } catch (error) {
      const err = error as SubmitBatchCodecError;
      refuse(
        err.code,
        {
          status: err.status,
          body: { error: err.message, error_code: err.code },
        },
        () => err.message,
      );
      return;
    }

    const readTicket = checkPool.reserve(Math.max(1, declared));
    if (readTicket === undefined) {
      refuse(
        "submit_capacity",
        {
          status: 503,
          headers: retryLaterHeader,
          body: { error: "Submit ingress capacity is full; retry later" },
        },
        () => "the submit check queue is full",
      );
      return;
    }
    releases.push(readTicket.release);

    const body = Buffer.allocUnsafeSlow(declared);
    let received = 0;
    let unreadable = false;
    const bodyUnreadable = () => {
      if (unreadable) return;
      unreadable = true;
      refuse(
        "body_unreadable",
        {
          status: 413,
          body: {
            error: `Batch submission exceeds or could not be read within ${SUBMIT_BATCH_HTTP_BODY_MAX_BYTES.toString()} bytes`,
          },
        },
        () => "batch request body exceeded or failed bounded HTTP read",
      );
    };
    request.on("data", (chunk: Buffer) => {
      if (unreadable) return;
      if (received + chunk.length > declared) {
        bodyUnreadable();
        return;
      }
      chunk.copy(body, received);
      received += chunk.length;
    });
    request.once("error", bodyUnreadable);

    const processBatch = async () => {
      const maxUncompressed = isProxyBatch
        ? SUBMIT_PROXY_BATCH_MAX_UNCOMPRESSED_BYTES
        : SUBMIT_BATCH_MAX_UNCOMPRESSED_BYTES;
      let rawPayload: Uint8Array = body;
      if (encoding === "zstd") {
        rawPayload = await decompressSubmitBatchZstd(body, maxUncompressed);
      }
      if (response.destroyed || response.writableEnded) {
        readTicket.release();
        return;
      }

      const items: readonly {
        readonly clientIp?: string;
        readonly txCbor: Buffer;
      }[] = isProxyBatch
        ? decodeProxySubmitBatch(rawPayload, { maxBytes: maxUncompressed })
            .entries
        : decodeSubmitBatch(rawPayload, {
            maxBytes: maxUncompressed,
          }).transactions.map((txCbor) => ({
            clientIp: decision.clientIdentity,
            txCbor,
          }));

      const results = new Array<SubmitBatchItemResult | undefined>(
        items.length,
      );
      const rateAdmitted: {
        readonly index: number;
        readonly txCbor: Buffer;
      }[] = [];
      const chargeBatchWrite = controller.beginWriteBatchCharge();

      for (let i = 0; i < items.length; i += 1) {
        const item = items[i]!;
        // For public batches, item 0 was already billed 1 write token in admitHttpRequest.
        const needsCharge = isProxyBatch || i > 0;
        if (needsCharge && item.clientIp !== undefined) {
          const charged = chargeBatchWrite(item.clientIp, 1);
          if (!charged.accepted) {
            recordSubmitRefusal("rate_limited");
            results[i] = {
              index: i,
              status: 429,
              body: { error: charged.error, error_code: charged.errorCode },
              retryAfter: charged.retryAfterSeconds.toString(),
            };
            continue;
          }
        }
        rateAdmitted.push({ index: i, txCbor: item.txCbor });
      }

      readTicket.release();
      if (rateAdmitted.length > 0) {
        const txCbors = rateAdmitted.map((entry) => entry.txCbor);
        let batchBytes = 0;
        for (const tx of txCbors) batchBytes += tx.byteLength;
        const batchTicket = checkPool.reserveBatch(
          txCbors.length,
          Math.max(1, batchBytes),
        );
        if (batchTicket === undefined) {
          refuse(
            "submit_capacity",
            {
              status: 503,
              headers: retryLaterHeader,
              body: { error: "Submit ingress capacity is full; retry later" },
            },
            () => "the submit check queue is full",
          );
          return;
        }
        releases.push(batchTicket.release);
        const outcomes = await batchTicket.checkBatch(txCbors);

        const checkedOk: {
          readonly index: number;
          readonly normalized: CheckedSubmittedTx;
        }[] = [];
        for (let k = 0; k < rateAdmitted.length; k += 1) {
          const originalIndex = rateAdmitted[k]!.index;
          const outcome = outcomes[k];
          if (outcome === undefined || outcome.kind === "failed") {
            const detail =
              outcome === undefined ? "missing check verdict" : outcome.detail;
            recordSubmitRefusal("internal_error");
            logFailure(
              "internal_error",
              () => `submit batch check failed: ${detail}`,
            );
            results[originalIndex] = {
              index: originalIndex,
              status: 500,
              body: INTERNAL_ERROR.body,
            };
            continue;
          }
          if (outcome.kind === "unavailable") {
            recordSubmitRefusal("submit_check_unavailable");
            logRefusal("submit_check_unavailable", () => outcome.detail);
            results[originalIndex] = {
              index: originalIndex,
              status: 503,
              body: { error: "Submit check is unavailable; retry later" },
              retryAfter: retryAfterSeconds.toString(),
            };
            continue;
          }
          if (!outcome.check.ok) {
            const check = outcome.check;
            recordSubmitRefusal(check.reason);
            logRefusal(check.reason, () =>
              check.log.length > 0
                ? check.log.join("; ")
                : String(check.body.error),
            );
            results[originalIndex] = {
              index: originalIndex,
              status: check.status,
              body: check.body,
              ...(check.status === 503
                ? { retryAfter: retryAfterSeconds.toString() }
                : {}),
            };
            continue;
          }
          checkedOk.push({
            index: originalIndex,
            normalized: outcome.check.normalized,
          });
        }

        if (checkedOk.length > 0) {
          const admissions = admitChecked(
            checkedOk.map((entry) => entry.normalized),
            "native",
          );
          for (let k = 0; k < checkedOk.length; k += 1) {
            const { index, normalized } = checkedOk[k]!;
            const admitted = admissions[k]!;
            if (Either.isRight(admitted)) {
              const ack = admitted.right;
              recordSubmitAdmitted();
              results[index] = {
                index,
                status: ack.kind === "new" ? 202 : 200,
                txId: normalized.txIdHex,
                body: {
                  txId: normalized.txIdHex,
                  status: ack.status,
                  firstSeenAt: ack.firstSeenAt.toISOString(),
                  lastSeenAt: ack.lastSeenAt.toISOString(),
                  duplicate: ack.kind === "duplicate",
                },
              };
            } else {
              const refused = admissionRefusal(admitted.left);
              recordSubmitRefusal(refused.reason);
              logRefusal(refused.reason, () => admitted.left.message);
              const retryAfter = refused.answer.headers?.["retry-after"];
              results[index] = {
                index,
                status: refused.answer.status,
                txId: normalized.txIdHex,
                body: refused.answer.body,
                ...(retryAfter === undefined ? {} : { retryAfter }),
              };
            }
          }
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
      answer({
        status,
        body: responseBody,
        ...(status === 503
          ? {
              headers: {
                "retry-after": firstRetryAfter ?? retryAfterSeconds.toString(),
              },
            }
          : {}),
      });
    };

    request.once("end", () => {
      if (unreadable) return;
      if (received !== declared) {
        refuse(
          "content_length_mismatch",
          {
            status: 400,
            body: { error: "Batch submission Content-Length mismatch" },
          },
          () => "batch body length differs from Content-Length",
        );
        return;
      }
      bodyRead = true;
      void processBatch().catch((error: unknown) => {
        if (error instanceof SubmitBatchCodecError) {
          refuse(
            error.code,
            {
              status: error.status,
              body: { error: error.message, error_code: error.code },
            },
            () => error.message,
          );
          return;
        }
        fail(() => `batch submission failed: ${String(error)}`);
      });
    });
  };
};
