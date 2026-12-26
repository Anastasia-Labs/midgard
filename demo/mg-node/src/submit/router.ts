import { decodeMidgardProofSubmission } from "@al-ft/midgard-core/cek-proof";
import { normalizeHttpIpAddress } from "@al-ft/midgard-core/http-address";
import { buildConnector, Pool } from "undici";

import {
  type CoalescedForwardResult,
  type CoalescerStats,
  createSubmitBatchCoalescer,
  MISSING_CLIENT_IP_RESULT,
  type SubmitBatchingOptions,
} from "./batch-coalescer.js";

export {
  type CoalescedForwardResult,
  type CoalescerStats,
  DEFAULT_SUBMIT_BATCH_COMPRESS_THRESHOLD_BYTES,
  DEFAULT_SUBMIT_BATCH_FLUSH_WINDOW_MS,
  DEFAULT_SUBMIT_BATCH_MAX_TXS,
  type SubmitBatchingOptions,
} from "./batch-coalescer.js";

export const V1_SUBMISSION_MEDIA_TYPE = "application/vnd.midgard.v1+cbor";
export const SUBMIT_RETRY_AFTER_SECONDS = 5;
export const DEFAULT_SUBMIT_POOL_CONNECTIONS = 128;
const DEFAULT_ACTIVE_OPERATOR_CACHE_TTL_MS = 500;

export type SequencerEndpoint = Readonly<{
  /** Base URL of `mg-sequencer` (e.g. `http://127.0.0.1:3000`). */
  url: string;
  /** Optional operator key hash (hex) for active-operator preferred routing. */
  operatorKey?: string;
}>;

export type SubmitFetch = (
  input: string | URL,
  init?: RequestInit,
) => Promise<Response>;

export type SubmitRouterOptions = Readonly<{
  endpoints: readonly SequencerEndpoint[];
  /** Returns the currently scheduled active operator key hash (hex) from L1, if known. */
  activeOperatorKey?: () => Promise<string | undefined>;
  /** Forward `X-Midgard-Client-IP` to trusted sequencer proxies. Default: false. */
  forwardClientIp?: boolean;
  /** Optional source IP to bind outbound sequencer connections (e.g. `127.0.0.2`). */
  localAddress?: string;
  /** Maximum concurrent keep-alive sockets per sequencer origin. Default: 128. */
  poolConnections?: number;
  /** Cache TTL in ms for `activeOperatorKey()` lookups. Default: 500. */
  activeOperatorCacheTtlMs?: number;
  /** Per-upstream request timeout in milliseconds. Default: 10_000. */
  requestTimeoutMs?: number;
  /** Coalescing micro-batch forwarding to upstream `/submit/batch`. Default: true unless custom `fetch` is passed. */
  batching?: boolean | SubmitBatchingOptions;
  fetch?: SubmitFetch;
}>;

export type ForwardedSubmitResult = Readonly<{
  status: number;
  bodyText: string;
  contentType: string;
  retryAfter?: string;
}>;

const RETRYABLE_UPSTREAM_STATUSES = new Set([502, 503, 504]);

const trimTrailingSlash = (url: string): string => url.replace(/\/+$/u, "");

export const parseSequencerEndpointSpec = (spec: string): SequencerEndpoint => {
  const trimmed = spec.trim();
  const eqIndex = trimmed.indexOf("=");
  if (
    eqIndex > 0 &&
    !trimmed.startsWith("http://") &&
    !trimmed.startsWith("https://")
  ) {
    const operatorKey = trimmed.slice(0, eqIndex).trim().toLowerCase();
    const url = trimTrailingSlash(trimmed.slice(eqIndex + 1).trim());
    if (url.length === 0)
      throw new Error(`Invalid sequencer endpoint: ${spec}`);
    return { operatorKey, url };
  }
  const url = trimTrailingSlash(trimmed);
  if (url.length === 0) throw new Error(`Invalid sequencer endpoint: ${spec}`);
  return { url };
};

const firstHeaderString = (
  value: string | string[] | undefined,
): string | undefined => {
  if (typeof value === "string") return value;
  if (Array.isArray(value) && value.length > 0) return value[0];
  return undefined;
};

type ParsedEndpoint = Readonly<{
  url: string;
  origin: string;
  submitPath: string;
  batchPath: string;
  operatorKey?: string;
}>;

const parseEndpointTarget = (entry: SequencerEndpoint): ParsedEndpoint => {
  const url = trimTrailingSlash(entry.url);
  const parsed = new URL(url);
  const basePath = parsed.pathname.replace(/\/+$/u, "");
  return {
    url,
    origin: parsed.origin,
    submitPath: `${basePath}/submit`,
    batchPath: `${basePath}/submit/batch`,
    operatorKey: entry.operatorKey?.toLowerCase(),
  };
};

/**
 * Multi-operator `POST /submit` forwarder for `mg-node`:
 * prefers the currently scheduled active operator (from L1), uses persistent
 * per-origin `undici.Pool` keep-alive connections (with optional source IP
 * binding), fails over automatically on transport failures or 502/503/504,
 * and preserves deterministic upstream responses verbatim.
 * Holds no per-replica ephemeral tx-status cache.
 */
export const createMultiOperatorSubmitRouter = (
  options: SubmitRouterOptions,
) => {
  const endpoints = options.endpoints.map(parseEndpointTarget);
  const fetchImpl = options.fetch;
  const timeoutMs = options.requestTimeoutMs ?? 10_000;
  const forwardClientIp = options.forwardClientIp === true;
  const poolConnections =
    options.poolConnections ?? DEFAULT_SUBMIT_POOL_CONNECTIONS;
  const activeOperatorCacheTtlMs =
    options.activeOperatorCacheTtlMs ?? DEFAULT_ACTIVE_OPERATOR_CACHE_TTL_MS;
  const localAddress =
    options.localAddress === undefined
      ? undefined
      : normalizeHttpIpAddress(options.localAddress);
  if (options.localAddress !== undefined && localAddress === undefined) {
    throw new Error(
      `Invalid submit localAddress IP: ${JSON.stringify(options.localAddress)}`,
    );
  }

  const baseConnector =
    localAddress === undefined ? undefined : buildConnector({});
  const pools = new Map<string, Pool>();
  const getPool = (origin: string): Pool => {
    let pool = pools.get(origin);
    if (pool === undefined) {
      pool = new Pool(origin, {
        connections: poolConnections,
        pipelining: 1,
        keepAliveTimeout: 30_000,
        keepAliveMaxTimeout: 60_000,
        headersTimeout: timeoutMs,
        bodyTimeout: timeoutMs,
        ...(baseConnector === undefined || localAddress === undefined
          ? {}
          : {
              connect: (opts, cb) =>
                baseConnector({ ...opts, localAddress }, cb),
            }),
      });
      pools.set(origin, pool);
    }
    return pool;
  };

  let cachedActiveKey:
    | Readonly<{ value: string | undefined; expiresAtMs: number }>
    | undefined;
  let inFlightActiveKey: Promise<string | undefined> | undefined;

  const readActiveKey = async (): Promise<string | undefined> => {
    const activeOperatorKey = options.activeOperatorKey;
    if (activeOperatorKey === undefined) return undefined;
    const now = performance.now();
    if (
      activeOperatorCacheTtlMs > 0 &&
      cachedActiveKey !== undefined &&
      now < cachedActiveKey.expiresAtMs
    ) {
      return cachedActiveKey.value;
    }
    if (inFlightActiveKey !== undefined) return inFlightActiveKey;
    inFlightActiveKey = activeOperatorKey()
      .then((raw) => {
        const value = raw?.toLowerCase();
        if (activeOperatorCacheTtlMs > 0) {
          cachedActiveKey = {
            value,
            expiresAtMs: performance.now() + activeOperatorCacheTtlMs,
          };
        }
        return value;
      })
      .finally(() => {
        inFlightActiveKey = undefined;
      });
    return inFlightActiveKey;
  };

  let lastOrderedKey: string | undefined;
  let lastOrderedList: readonly ParsedEndpoint[] = endpoints;

  const orderedEndpoints = async (): Promise<readonly ParsedEndpoint[]> => {
    if (endpoints.length <= 1 || options.activeOperatorKey === undefined) {
      return endpoints;
    }
    let activeKey: string | undefined;
    try {
      activeKey = await readActiveKey();
    } catch {
      return endpoints;
    }
    if (activeKey === undefined) return endpoints;
    if (activeKey === lastOrderedKey) return lastOrderedList;
    const preferred: ParsedEndpoint[] = [];
    const fallbacks: ParsedEndpoint[] = [];
    for (const endpoint of endpoints) {
      if (endpoint.operatorKey === activeKey) preferred.push(endpoint);
      else fallbacks.push(endpoint);
    }
    lastOrderedKey = activeKey;
    lastOrderedList =
      preferred.length > 0 ? [...preferred, ...fallbacks] : endpoints;
    return lastOrderedList;
  };

  const sendViaFetch = async (
    fetchFn: SubmitFetch,
    candidate: ParsedEndpoint,
    path: "submit" | "batch",
    headers: Record<string, string>,
    body: Buffer,
  ): Promise<ForwardedSubmitResult> => {
    const controller = new AbortController();
    const timer = setTimeout(() => controller.abort(), timeoutMs);
    timer.unref?.();
    try {
      const targetUrl =
        path === "batch"
          ? `${candidate.url}/submit/batch`
          : `${candidate.url}/submit`;
      const response = await fetchFn(targetUrl, {
        method: "POST",
        headers,
        body,
        signal: controller.signal,
      });
      const bodyText = await response.text();
      return {
        status: response.status,
        bodyText,
        contentType: response.headers.get("content-type") ?? "application/json",
        retryAfter: response.headers.get("retry-after") ?? undefined,
      };
    } finally {
      clearTimeout(timer);
    }
  };

  const sendViaPool = async (
    candidate: ParsedEndpoint,
    path: "submit" | "batch",
    headers: Record<string, string>,
    body: Buffer,
  ): Promise<ForwardedSubmitResult> => {
    const controller = new AbortController();
    const timer = setTimeout(() => controller.abort(), timeoutMs);
    timer.unref?.();
    try {
      const response = await getPool(candidate.origin).request({
        path: path === "batch" ? candidate.batchPath : candidate.submitPath,
        method: "POST",
        headers,
        body,
        headersTimeout: timeoutMs,
        bodyTimeout: timeoutMs,
        signal: controller.signal,
      });
      const bodyText = await response.body.text();
      return {
        status: response.statusCode,
        bodyText,
        contentType:
          firstHeaderString(response.headers["content-type"]) ??
          "application/json",
        retryAfter: firstHeaderString(response.headers["retry-after"]),
      };
    } finally {
      clearTimeout(timer);
    }
  };

  const sendWithFailover = async (
    path: "submit" | "batch",
    headers: Record<string, string>,
    body: Buffer,
  ): Promise<ForwardedSubmitResult> => {
    if (endpoints.length === 0) {
      return {
        status: 503,
        bodyText: JSON.stringify({
          error: "No sequencer submit endpoints are configured",
        }),
        contentType: "application/json",
        retryAfter: SUBMIT_RETRY_AFTER_SECONDS.toString(),
      };
    }
    const candidates = await orderedEndpoints();
    let lastRetryable: ForwardedSubmitResult | undefined;
    for (const candidate of candidates) {
      try {
        const result =
          fetchImpl !== undefined
            ? await sendViaFetch(fetchImpl, candidate, path, headers, body)
            : await sendViaPool(candidate, path, headers, body);
        if (RETRYABLE_UPSTREAM_STATUSES.has(result.status)) {
          lastRetryable = result;
          continue;
        }
        return result;
      } catch {
        // Transport / timeout failure: fail over to next configured sequencer.
        continue;
      }
    }
    if (lastRetryable !== undefined) {
      return {
        ...lastRetryable,
        retryAfter:
          lastRetryable.retryAfter ?? SUBMIT_RETRY_AFTER_SECONDS.toString(),
      };
    }
    return {
      status: 503,
      bodyText: JSON.stringify({
        error: "All configured sequencer submit endpoints are unreachable",
      }),
      contentType: "application/json",
      retryAfter: SUBMIT_RETRY_AFTER_SECONDS.toString(),
    };
  };

  const batchingOption = options.batching;
  const batchingEnabled =
    batchingOption === false
      ? false
      : batchingOption === true
        ? true
        : batchingOption !== undefined
          ? batchingOption.enabled !== false
          : fetchImpl === undefined;
  const batchingConfig =
    typeof batchingOption === "object" ? batchingOption : undefined;
  const coalescer = createSubmitBatchCoalescer({
    forwardClientIp,
    batching: batchingConfig,
    retryAfterSeconds: SUBMIT_RETRY_AFTER_SECONDS,
    sendUpstreamBatch: (headers, body) =>
      sendWithFailover("batch", headers, body),
  });

  const toBuf = (bytes: Uint8Array): Buffer =>
    Buffer.isBuffer(bytes)
      ? bytes
      : Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

  return Object.freeze({
    async forward(
      input: Readonly<{
        body: Uint8Array;
        txCbor?: Uint8Array;
        contentType: string;
        clientIp?: string;
      }>,
    ): Promise<ForwardedSubmitResult> {
      if (endpoints.length === 0) {
        return {
          status: 503,
          bodyText: JSON.stringify({
            error: "No sequencer submit endpoints are configured",
          }),
          contentType: "application/json",
          retryAfter: SUBMIT_RETRY_AFTER_SECONDS.toString(),
        };
      }
      if (batchingEnabled) {
        let txCbor: Buffer;
        if (input.txCbor !== undefined) {
          txCbor = toBuf(input.txCbor);
        } else {
          try {
            txCbor = decodeMidgardProofSubmission(input.body).transactionCbor;
          } catch {
            return {
              status: 400,
              bodyText: JSON.stringify({
                error: "Invalid canonical V1 submission envelope",
              }),
              contentType: "application/json",
            };
          }
        }
        const coalesced = await coalescer.enqueue(txCbor, input.clientIp);
        return {
          status: coalesced.status,
          bodyText:
            coalesced.bodyText ?? JSON.stringify(coalesced.bodyObject ?? {}),
          contentType: coalesced.contentType,
          ...(coalesced.retryAfter === undefined
            ? {}
            : { retryAfter: coalesced.retryAfter }),
        };
      }

      if (forwardClientIp && input.clientIp === undefined) {
        return {
          status: MISSING_CLIENT_IP_RESULT.status,
          bodyText: MISSING_CLIENT_IP_RESULT.bodyText!,
          contentType: MISSING_CLIENT_IP_RESULT.contentType,
          retryAfter: SUBMIT_RETRY_AFTER_SECONDS.toString(),
        };
      }

      const body = toBuf(input.body);
      const headers: Record<string, string> = {
        "content-type": input.contentType,
        "content-length": body.byteLength.toString(),
      };
      if (forwardClientIp && input.clientIp !== undefined) {
        headers["x-midgard-client-ip"] = input.clientIp;
      }
      return sendWithFailover("submit", headers, body);
    },

    async forwardBatch(
      input: Readonly<{
        transactions: readonly Uint8Array[];
        clientIp?: string;
        ordered?: boolean;
      }>,
    ): Promise<readonly CoalescedForwardResult[]> {
      if (input.transactions.length === 0) return [];
      if (endpoints.length === 0) {
        const bodyObject = {
          error: "No sequencer submit endpoints are configured",
        };
        const empty: CoalescedForwardResult = {
          status: 503,
          bodyObject,
          bodyText: JSON.stringify(bodyObject),
          contentType: "application/json",
          retryAfter: SUBMIT_RETRY_AFTER_SECONDS.toString(),
        };
        return input.transactions.map(() => empty);
      }
      return coalescer.enqueueMany(
        input.transactions.map(toBuf),
        input.clientIp,
        input.ordered,
      );
    },

    batchStats(): CoalescerStats {
      return coalescer.stats();
    },

    async close(): Promise<void> {
      await coalescer.close();
      const active = [...pools.values()];
      pools.clear();
      await Promise.all(
        active.map((pool) => pool.close().catch(() => undefined)),
      );
    },
  });
};

export type MultiOperatorSubmitRouter = ReturnType<
  typeof createMultiOperatorSubmitRouter
>;
