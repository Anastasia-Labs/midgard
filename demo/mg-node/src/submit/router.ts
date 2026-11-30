export const V1_SUBMISSION_MEDIA_TYPE = "application/vnd.midgard.v1+cbor";
export const SUBMIT_RETRY_AFTER_SECONDS = 5;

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
  /** Per-upstream request timeout in milliseconds. Default: 10_000. */
  requestTimeoutMs?: number;
  fetch?: SubmitFetch;
}>;

export type ForwardedSubmitResult = Readonly<{
  status: number;
  bodyText: string;
  contentType: string;
  retryAfter?: string;
  targetUrl?: string;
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

/**
 * Multi-operator `POST /submit` forwarder for `mg-node`:
 * prefers the currently scheduled active operator (from L1), fails over
 * automatically on transport failures or 502/503/504, and preserves
 * deterministic upstream responses (200/202/400/409/413/415/422) verbatim.
 * Holds no per-replica ephemeral tx-status cache.
 */
export const createMultiOperatorSubmitRouter = (
  options: SubmitRouterOptions,
) => {
  const endpoints = options.endpoints.map((entry) => ({
    url: trimTrailingSlash(entry.url),
    operatorKey: entry.operatorKey?.toLowerCase(),
  }));
  const fetchImpl = options.fetch ?? fetch;
  const timeoutMs = options.requestTimeoutMs ?? 10_000;
  const forwardClientIp = options.forwardClientIp === true;

  const orderedEndpoints = async (): Promise<readonly SequencerEndpoint[]> => {
    if (endpoints.length <= 1 || options.activeOperatorKey === undefined) {
      return endpoints;
    }
    let activeKey: string | undefined;
    try {
      activeKey = (await options.activeOperatorKey())?.toLowerCase();
    } catch {
      return endpoints;
    }
    if (activeKey === undefined) return endpoints;
    const preferred: SequencerEndpoint[] = [];
    const fallbacks: SequencerEndpoint[] = [];
    for (const endpoint of endpoints) {
      if (endpoint.operatorKey === activeKey) preferred.push(endpoint);
      else fallbacks.push(endpoint);
    }
    return preferred.length > 0 ? [...preferred, ...fallbacks] : endpoints;
  };

  return Object.freeze({
    endpointCount: endpoints.length,
    async forward(
      input: Readonly<{
        body: Uint8Array;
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

      const candidates = await orderedEndpoints();
      let lastRetryable: ForwardedSubmitResult | undefined;

      for (const candidate of candidates) {
        const targetUrl = `${candidate.url}/submit`;
        const headers: Record<string, string> = {
          "content-type": input.contentType,
        };
        if (forwardClientIp && input.clientIp !== undefined) {
          headers["x-midgard-client-ip"] = input.clientIp;
        }
        const controller = new AbortController();
        const timer = setTimeout(() => controller.abort(), timeoutMs);
        try {
          const response = await fetchImpl(targetUrl, {
            method: "POST",
            headers,
            body: Buffer.from(
              input.body.buffer,
              input.body.byteOffset,
              input.body.byteLength,
            ),
            signal: controller.signal,
          });
          const bodyText = await response.text();
          const contentType =
            response.headers.get("content-type") ?? "application/json";
          const retryAfter = response.headers.get("retry-after") ?? undefined;
          const result: ForwardedSubmitResult = {
            status: response.status,
            bodyText,
            contentType,
            retryAfter,
            targetUrl,
          };
          if (RETRYABLE_UPSTREAM_STATUSES.has(response.status)) {
            lastRetryable = result;
            continue;
          }
          return result;
        } catch {
          // Transport / timeout failure: fail over to next configured sequencer.
          continue;
        } finally {
          clearTimeout(timer);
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
    },
  });
};

export type MultiOperatorSubmitRouter = ReturnType<
  typeof createMultiOperatorSubmitRouter
>;
