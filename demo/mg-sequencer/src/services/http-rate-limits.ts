/**
 * Request-rate policy for the node's HTTP ingress: token buckets per client
 * and class, a looser bucket per address prefix for submissions, and a global
 * bucket for the other public classes.
 */

/**
 * `health` (`/healthz`, `/readyz`) and `admin` (operator routes) are
 * the liveness classes: they have no global bucket, so a public flood cannot
 * starve them, and their few clients live in a table of their own. `read` is
 * public info routes (`/pipeline-status`, `/protocol-info`); `write` is
 * `POST /submit`.
 */
export const HTTP_RATE_CLASSES = ["health", "admin", "read", "write"] as const;
export type HttpRateClass = (typeof HTTP_RATE_CLASSES)[number];
/** Classes whose client buckets live in the fixed-size hashed arrays. */
export const HTTP_PUBLIC_RATE_CLASSES = [
  "read",
  "write",
] as const satisfies readonly HttpRateClass[];
export type HttpPublicRateClass = (typeof HTTP_PUBLIC_RATE_CLASSES)[number];
export const isHttpPublicRateClass = (
  kind: HttpRateClass,
): kind is HttpPublicRateClass =>
  (HTTP_PUBLIC_RATE_CLASSES as readonly HttpRateClass[]).includes(kind);

export type HttpRate = { readonly burst: number; readonly perSecond: number };
/**
 * `peer` is the per-client bucket: one IPv4 address or one IPv6 /56. `prefix`
 * is shared by every client in the same IPv4 /24 or IPv6 /48, so a holder of
 * a whole prefix cannot multiply its quota by spreading over its addresses.
 * `global` is shared by every client. Only public classes take `prefix` or
 * `global`.
 */
export type HttpRateClassPolicy = {
  readonly peer: HttpRate;
  readonly prefix?: HttpRate;
  readonly global?: HttpRate;
};
export type HttpRateLimitPolicy = {
  readonly enabled: boolean;
  readonly classes: Readonly<Record<HttpRateClass, HttpRateClassPolicy>>;
};

/**
 * Public-profile defaults. A submission is charged per transaction: 50 a
 * second per client with a burst of 200, and 500 a second per /24 or /48. It
 * has no global bucket; load shedding on queue state is the global bound.
 */
export const DEFAULT_HTTP_RATE_LIMITS: HttpRateLimitPolicy = {
  enabled: true,
  classes: {
    health: { peer: { burst: 20, perSecond: 5 } },
    admin: { peer: { burst: 30, perSecond: 10 } },
    read: {
      peer: { burst: 60, perSecond: 30 },
      global: { burst: 400, perSecond: 200 },
    },
    write: {
      peer: { burst: 200, perSecond: 50 },
      prefix: { burst: 2_000, perSecond: 500 },
    },
  },
};
