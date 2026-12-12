import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import {
  SUBMIT_BATCH_HTTP_BODY_MAX_BYTES,
  V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE,
} from "@al-ft/midgard-core/submit-batch";
import {
  HttpIncomingMessage,
  HttpServerRequest,
  HttpServerResponse,
} from "@effect/platform";
import type { HttpBodyError } from "@effect/platform/HttpBody";
import { Effect, Option } from "effect";

import { DEFAULT_SUBMIT_INGRESS_WORKER_QUEUE } from "../services/config.ingress.js";
import { NodeConfig, type NodeConfigDep } from "../services/config.js";
import {
  DEFAULT_HTTP_RATE_LIMITS,
  type HttpRateClass,
  type HttpRateLimitPolicy,
} from "../services/http-rate-limits.js";
import { HTTP_RESPONSE_MAX_BYTES } from "../services/http-resource-limits.js";
import {
  HTTP_ROUTE_ACTIONS,
  httpRateClassOf,
  type HttpRouteKind,
  httpRouteKindOf,
  PUBLIC_CORS_HEADERS,
  publicCorsPreflightHeaders,
} from "./http/routes.js";
import {
  requestMediaType,
  SUBMIT_HTTP_BODY_MAX_BYTES,
} from "./http/submission-capacity.js";
import { compressHttpJsonResponse } from "./listen-http-compression.js";
import {
  httpClientIdentity,
  type HttpRequestHeaders,
  isTrustedProxyRequest,
} from "./listen-http-ingress.identity.js";
import {
  createHttpRateLimiter,
  type HttpRateRefusal,
} from "./listen-http-rate-limit.js";
export { HTTP_RESPONSE_MAX_BYTES } from "../services/http-resource-limits.js";
export {
  httpClientIdentity,
  httpPeerIdentity,
  type HttpRequestHeaders,
  isTrustedProxyRequest,
} from "./listen-http-ingress.identity.js";

export const HTTP_QUERY_MAX_BYTES = 2_048;
const RETRY_AFTER = { "retry-after": "5", connection: "close" };

/**
 * Whether a POST answered with `status` keeps its connection. A client
 * retries a rate or capacity refusal (429, 503) and a conflict (409), so
 * those keep it, unless the unread body is larger than one submission: the
 * server would read such a body to its end before the next request. Every
 * other error closes the connection.
 */
export const keepsConnection = (
  status: number,
  declaredBytes: number,
): boolean =>
  status < 400 ||
  ((status === 409 || status === 429 || status === 503) &&
    declaredBytes <= SUBMIT_HTTP_BODY_MAX_BYTES);

export type IngressReservation =
  | { readonly accepted: true; readonly release: () => void }
  | {
      readonly accepted: false;
      readonly status: 429 | 503;
      readonly error: string;
      readonly errorCode: "E_HTTP_RATE_LIMITED" | "E_HTTP_INGRESS_CAPACITY";
      readonly retryAfterSeconds: number;
    };

const capacityFull = {
  accepted: false,
  status: 503,
  error: "HTTP ingress capacity is full",
  errorCode: "E_HTTP_INGRESS_CAPACITY",
  retryAfterSeconds: 5,
} as const satisfies IngressReservation;

/**
 * Public requests in flight other than `/submit`: `/pipeline-status` (which
 * takes a database connection) and `/protocol-info`. Health and admin
 * requests do not count here.
 */
const PUBLIC_ACTIVE_MAX = 64;
/**
 * `/submit` requests in flight by default, the default
 * `SUBMIT_INGRESS_WORKER_QUEUE`. A `/submit` request holds a submit check
 * pool slot from its body read to its verdict, so the pool's own slot and
 * byte bounds are the real bound; this one only keeps a /submit burst out of
 * the 64 above, where at 5,000 req/s any main-thread pause past 13 ms would
 * refuse it.
 */
const SUBMIT_ACTIVE_MAX = DEFAULT_SUBMIT_INGRESS_WORKER_QUEUE;
/**
 * Health and admin requests in flight. A budget of their own keeps them
 * answering while public requests hold every public slot. Their bodies are
 * JSON-sized (64 KiB at most), so they stay outside the public byte budget.
 */
const LIVENESS_ACTIVE_MAX = 8;

/** Request rates, concurrent requests and in-flight bytes, checked before any body read. */
export const createHttpIngress = ({
  now = () => performance.now(),
  policy = DEFAULT_HTTP_RATE_LIMITS,
  submitActiveMax = SUBMIT_ACTIVE_MAX,
}: {
  readonly now?: () => number;
  readonly policy?: HttpRateLimitPolicy;
  /** `/submit` requests in flight at once (`SUBMIT_INGRESS_WORKER_QUEUE`). */
  readonly submitActiveMax?: number | undefined;
} = {}) => {
  const rates = createHttpRateLimiter(policy, now());
  let active = 0;
  let submitActive = 0;
  let livenessActive = 0;
  let inFlightBytes = 0;
  /**
   * Admits a request from `client` (an IP address) of `cost` rate tokens
   * whose body may hold `bytes`. A submission costs one token per
   * transaction it carries; every other request costs one.
   */
  const reserve = (
    client: string,
    kind: HttpRateClass,
    bytes: number,
    cost = 1,
  ): IngressReservation => {
    const checked = rates.check(client, kind, cost, now());
    if (!checked.accepted) return checked;
    const liveness = kind === "health" || kind === "admin";
    // The `write` class is `/submit` alone.
    const submit = kind === "write";
    if (
      !Number.isSafeInteger(bytes) ||
      bytes < 0 ||
      checked.busy ||
      (liveness
        ? livenessActive >= LIVENESS_ACTIVE_MAX
        : (submit
            ? submitActive >= submitActiveMax
            : active >= PUBLIC_ACTIVE_MAX) ||
          inFlightBytes + bytes >
            2 * MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes)
    )
      return capacityFull;
    rates.admit(checked.client);
    const counted = liveness ? 0 : bytes;
    if (liveness) livenessActive += 1;
    else if (submit) submitActive += 1;
    else active += 1;
    inFlightBytes += counted;
    let released = false;
    return {
      accepted: true,
      release: () => {
        if (released) return;
        released = true;
        rates.release(checked.client);
        if (liveness) livenessActive -= 1;
        else if (submit) submitActive -= 1;
        else active -= 1;
        inFlightBytes -= counted;
      },
    };
  };
  /**
   * Reserves global submit capacity for an authenticated trusted-proxy batch
   * without imposing `CLIENT_ACTIVE_MAX` or rate tokens on the proxy peer
   * itself; each transaction inside the batch is billed individually to its
   * attributed client IP via `chargeWriteClient`.
   */
  const reserveTrustedProxySubmit = (bytes: number): IngressReservation => {
    if (
      !Number.isSafeInteger(bytes) ||
      bytes < 0 ||
      submitActive >= submitActiveMax ||
      inFlightBytes + bytes > 2 * MIDGARD_CONSENSUS_LIMITS.maxDaPayloadBytes
    )
      return capacityFull;
    submitActive += 1;
    inFlightBytes += bytes;
    let released = false;
    return {
      accepted: true,
      release: () => {
        if (released) return;
        released = true;
        submitActive -= 1;
        inFlightBytes -= bytes;
      },
    };
  };
  /** Bills `cost` write-class tokens to `clientIp` (per-IP and per-/24 or /48). */
  const chargeWriteClient = (
    clientIp: string,
    cost = 1,
  ): { readonly accepted: true } | HttpRateRefusal =>
    rates.charge(clientIp, "write", cost, now());
  /** Returns a batch-scoped write-class charger caching IP cell lookups per batch. */
  const beginWriteBatchCharge = () => rates.beginBatchCharge("write", now());
  return {
    reserve,
    reserveTrustedProxySubmit,
    chargeWriteClient,
    beginWriteBatchCharge,
    snapshot: () => ({
      ...rates.snapshot(),
      active,
      submitActive,
      livenessActive,
      inFlightBytes,
    }),
  };
};

const controllers = new WeakMap<object, ReturnType<typeof createHttpIngress>>();
/** The one ingress controller of a node configuration, shared by every route. */
export const httpIngressFor = (
  config: Pick<NodeConfigDep, "HTTP_RATE_LIMITS"> &
    Partial<Pick<NodeConfigDep, "SUBMIT_INGRESS_WORKER_QUEUE">>,
) => {
  let controller = controllers.get(config);
  if (controller === undefined) {
    controller = createHttpIngress({
      policy: config.HTTP_RATE_LIMITS,
      submitActiveMax: config.SUBMIT_INGRESS_WORKER_QUEUE,
    });
    controllers.set(config, controller);
  }
  return controller;
};

/** What the ingress reads of a request, before any body byte. */
export type HttpIngressRequest = {
  readonly method: string;
  readonly url: string;
  readonly remoteAddress: Option.Option<string>;
  readonly headers: HttpRequestHeaders;
};

/** Why the ingress refused a request; refusal counters are keyed on it. */
export type HttpIngressRefusalReason =
  | "client_identity_unavailable"
  | "trusted_proxy_required"
  | "target_too_long"
  | "not_found"
  | "method_not_allowed"
  | "invalid_content_length"
  | "length_required"
  | "body_too_large"
  | "unsupported_media_type"
  | "rate_limited"
  | "ingress_capacity";

export type HttpIngressDecision =
  | {
      readonly admitted: true;
      readonly path: string;
      readonly routeKind: HttpRouteKind;
      /** The bytes the request may send: its declared length, or the
       * route's bound when it declares none. */
      readonly declared: number;
      /** Resolved client IP for non-proxy-batch requests. */
      readonly clientIdentity?: string;
      /** True when a trusted proxy submitted a coalesced per-tx attributed batch. */
      readonly trustedProxyBatch?: boolean;
      /** Frees the request's slot; idempotent. */
      readonly release: () => void;
    }
  | {
      readonly admitted: false;
      readonly preflight: true;
      readonly status: 204;
      readonly headers: Readonly<Record<string, string>>;
    }
  | {
      readonly admitted: false;
      readonly preflight?: false;
      readonly reason: HttpIngressRefusalReason;
      readonly status: number;
      readonly body: Readonly<Record<string, unknown>>;
      readonly headers: Readonly<Record<string, string>>;
    };

/**
 * The checks every installed route passes before its body is read or database
 * work starts: client identity, target, route, declared length, media type,
 * then the rate and in-flight reservation. A plain function, so the
 * raw `/submit` handler and the Effect router run the same code.
 */
export const admitHttpRequest = (
  request: HttpIngressRequest,
  config: Pick<
    NodeConfigDep,
    "HTTP_TRUSTED_PROXY_PEERS" | "HTTP_SOCKET_PATH" | "HTTP_RATE_LIMITS"
  >,
  controller: ReturnType<typeof createHttpIngress> = httpIngressFor(config),
): HttpIngressDecision => {
  const query = request.url.indexOf("?");
  const path = query === -1 ? request.url : request.url.slice(0, query);
  const routeKind = httpRouteKindOf(path);
  const cors = routeKind === "public" ? PUBLIC_CORS_HEADERS : undefined;
  const refuse = (
    reason: HttpIngressRefusalReason,
    status: number,
    error: string | Readonly<Record<string, unknown>>,
    headers: Readonly<Record<string, string>> = { connection: "close" },
  ): HttpIngressDecision => ({
    admitted: false,
    reason,
    status,
    body: typeof error === "string" ? { error } : error,
    headers: cors === undefined ? headers : { ...cors, ...headers },
  });
  const refuseReservation = (
    denied: Extract<IngressReservation, { readonly accepted: false }>,
    declared: number,
  ) =>
    refuse(
      denied.status === 429 ? "rate_limited" : "ingress_capacity",
      denied.status,
      { error: denied.error, error_code: denied.errorCode },
      {
        "retry-after": denied.retryAfterSeconds.toString(),
        ...(keepsConnection(denied.status, declared)
          ? {}
          : { connection: "close" }),
      },
    );
  const isProxyBatch =
    request.method === "POST" &&
    path === "/submit/batch" &&
    requestMediaType(request.headers["content-type"]) ===
      V1_PROXY_SUBMISSION_BATCH_MEDIA_TYPE;
  if (isProxyBatch && !isTrustedProxyRequest(request, config)) {
    return refuse("trusted_proxy_required", 403, {
      error: "Proxy batch submissions require a trusted proxy peer",
      error_code: "E_TRUSTED_PROXY_REQUIRED",
    });
  }
  const identity = isProxyBatch
    ? undefined
    : httpClientIdentity(request, config);
  if (!isProxyBatch && identity === undefined)
    return refuse(
      "client_identity_unavailable",
      503,
      {
        error: "Socket peer identity is unavailable",
        error_code: "E_HTTP_CLIENT_IDENTITY_UNAVAILABLE",
      },
      RETRY_AFTER,
    );
  if (Buffer.byteLength(request.url) > HTTP_QUERY_MAX_BYTES)
    return refuse("target_too_long", 414, "Request target is too long");
  const actions = HTTP_ROUTE_ACTIONS.filter((action) => action[1] === path);
  if (actions.length === 0)
    return refuse("not_found", 404, "Endpoint not found");
  if (request.method === "OPTIONS" && routeKind === "public") {
    const reservation = controller.reserve(identity!, "read", 0);
    if (!reservation.accepted) return refuseReservation(reservation, 0);
    reservation.release();
    return {
      admitted: false,
      preflight: true,
      status: 204,
      headers: publicCorsPreflightHeaders(path),
    };
  }
  if (!actions.some((action) => action[0] === request.method))
    return refuse("method_not_allowed", 405, "Method not allowed", {
      connection: "close",
      allow: actions.map((a) => a[0]).join(", "),
    });
  const kind = httpRateClassOf(request.method, path, actions[0]![2]);
  // Binary bodies: POST /submit and POST /submit/batch carry bounded bodies;
  // all other POST routes (/init, /commit, /logGlobals) are empty-body admin mutations.
  const isSubmitPath = path === "/submit" || path === "/submit/batch";
  const maxBody =
    path === "/submit/batch"
      ? SUBMIT_BATCH_HTTP_BODY_MAX_BYTES
      : path === "/submit"
        ? SUBMIT_HTTP_BODY_MAX_BYTES
        : 0;
  const rawLength = request.headers["content-length"];
  if (rawLength !== undefined && !/^(0|[1-9][0-9]*)$/u.test(rawLength))
    return refuse("invalid_content_length", 400, "Invalid Content-Length");
  // Submissions declare their length, so they hold only the bytes they send.
  if (request.method === "POST" && isSubmitPath && rawLength === undefined)
    return refuse("length_required", 411, "Content-Length is required");
  const declared = rawLength === undefined ? maxBody : Number(rawLength);
  if (!Number.isSafeInteger(declared) || declared > maxBody)
    return refuse("body_too_large", 413, "Request body exceeds endpoint limit");
  if (isProxyBatch) {
    const reservation = controller.reserveTrustedProxySubmit(declared);
    if (!reservation.accepted) return refuseReservation(reservation, declared);
    return {
      admitted: true,
      path,
      routeKind: routeKind!,
      declared,
      trustedProxyBatch: true,
      release: reservation.release,
    };
  }
  // Unknown lengths reserve the full allowance. Declared lengths are enforced by the bounded reader.
  // A submission carries at least one transaction, so every request checks one token upfront.
  const reservation = controller.reserve(identity!, kind, declared);
  if (!reservation.accepted) return refuseReservation(reservation, declared);
  return {
    admitted: true,
    path,
    routeKind: routeKind!,
    declared,
    clientIdentity: identity,
    trustedProxyBatch: false,
    release: reservation.release,
  };
};

/** All installed routes pass here before body reads or database work. */
export const withHttpIngress = <E, R>(
  handler: Effect.Effect<HttpServerResponse.HttpServerResponse, E, R>,
  controller?: ReturnType<typeof createHttpIngress>,
) =>
  Effect.gen(function* () {
    const request = yield* HttpServerRequest.HttpServerRequest;
    const config = yield* NodeConfig;
    const decision = admitHttpRequest(request, config, controller);
    if (!decision.admitted)
      return decision.preflight
        ? HttpServerResponse.empty({
            status: decision.status,
            headers: decision.headers,
          })
        : yield* HttpServerResponse.json(decision.body, {
            status: decision.status,
            headers: decision.headers,
          });
    const { declared, routeKind } = decision;
    return yield* HttpIncomingMessage.withMaxBodySize(
      handler,
      Option.some(declared),
    ).pipe(
      Effect.flatMap((response) =>
        response.body._tag === "Empty" ||
        (response.body.contentLength !== undefined &&
          response.body.contentLength <= HTTP_RESPONSE_MAX_BYTES)
          ? Effect.succeed(response)
          : HttpServerResponse.json(
              {
                error:
                  "Response exceeds endpoint limit; request a smaller page",
              },
              { status: 413, headers: { connection: "close" } },
            ),
      ),
      Effect.flatMap((response) => compressHttpJsonResponse(request, response)),
      Effect.map((response) => {
        const framed =
          request.method === "POST" &&
          !keepsConnection(response.status, declared)
            ? HttpServerResponse.setHeader(response, "connection", "close")
            : response;
        return routeKind === "public"
          ? HttpServerResponse.setHeaders(framed, PUBLIC_CORS_HEADERS)
          : framed;
      }),
      Effect.ensuring(Effect.sync(decision.release)),
    );
  }) satisfies Effect.Effect<
    HttpServerResponse.HttpServerResponse,
    E | HttpBodyError,
    R | NodeConfig | HttpServerRequest.HttpServerRequest
  >;
