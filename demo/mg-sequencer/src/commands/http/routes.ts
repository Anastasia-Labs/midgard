/** The installed HTTP surface and endpoint names for `mg-sequencer`. This module performs no provider reads or operator actions. */

import type { HttpRateClass } from "../../services/http-rate-limits.js";

export const OPERATOR_STATUS_ENDPOINT = "operator/status";

export const INIT_ENDPOINT: string = "init";

export const COMMIT_ENDPOINT: string = "commit";

export const STATE_QUEUE_ENDPOINT: string = "stateQueue";

export const PIPELINE_STATUS_ENDPOINT: string = "pipeline-status";

export const PROTOCOL_INFO_ENDPOINT: string = "protocol-info";

export const HEALTH_ENDPOINT: string = "healthz";

/**
 * Installed HTTP surface for `mg-sequencer`. Public read/explorer/evaluate
 * routes live on `mg-node`; operator-to-operator mempool gossip runs over
 * libp2p.
 */
export const HTTP_ROUTE_ACTIONS = [
  ["GET", "/healthz", "public"],
  ["GET", "/readyz", "public"],
  ["GET", "/pipeline-status", "public"],
  ["GET", "/protocol-info", "public"],
  ["POST", "/submit", "public"],
  ["POST", "/submit/batch", "public"],
  ["POST", "/init", "admin"],
  ["POST", "/commit", "admin"],
  ["GET", "/stateQueue", "admin"],
  ["POST", "/logGlobals", "admin"],
  ["GET", "/operator/status", "admin"],
  ["GET", "/admin/session", "admin"],
] as const;

/** Who may call a route: anyone or the admin. */
export type HttpRouteKind = (typeof HTTP_ROUTE_ACTIONS)[number][2];

/** The kind of the installed route at `path`, or undefined when none is. */
export const httpRouteKindOf = (path: string): HttpRouteKind | undefined =>
  HTTP_ROUTE_ACTIONS.find((action) => action[1] === path)?.[2];

/** CORS response headers emitted on public routes only (never admin). */
export const PUBLIC_CORS_HEADERS: Readonly<Record<string, string>> = {
  "access-control-allow-origin": "*",
  "access-control-expose-headers": "Retry-After",
};

/** CORS preflight headers for `OPTIONS` on an installed public route. */
export const publicCorsPreflightHeaders = (
  path: string,
): Readonly<Record<string, string>> => {
  const methods = HTTP_ROUTE_ACTIONS.filter((action) => action[1] === path).map(
    (action) => action[0],
  );
  return {
    "access-control-allow-origin": "*",
    "access-control-allow-methods": [...methods, "OPTIONS"].join(", "),
    "access-control-allow-headers":
      path === "/submit/batch"
        ? "Content-Type, Content-Encoding"
        : "Content-Type",
    "access-control-max-age": "86400",
  };
};

/**
 * The rate class the ingress charges a request to an installed route:
 * `health` for `/healthz` and `/readyz`, `admin` by route kind,
 * `write` for `POST /submit` and `POST /submit/batch`, and `read` otherwise.
 */
export const httpRateClassOf = (
  method: string,
  path: string,
  routeKind: HttpRouteKind,
): HttpRateClass =>
  path === "/healthz" || path === "/readyz"
    ? "health"
    : routeKind === "admin"
      ? "admin"
      : method === "POST"
        ? "write"
        : "read";
