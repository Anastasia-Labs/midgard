import { Option } from "effect";

import type { NodeConfigDep } from "../services/config.js";
import {
  isLoopbackHttpAddress,
  isTrustedHttpProxy,
  normalizeHttpIpAddress,
} from "../services/http-address.js";

/**
 * The request headers the ingress reads (`content-length`, `content-type`,
 * `x-midgard-client-ip`, `x-midgard-trusted-proxy`), each a single string.
 * Node joins a repeated one with ", ", which no check accepts.
 */
export type HttpRequestHeaders = Readonly<Record<string, string | undefined>>;

const LOOPBACK_PROBE_PATHS = new Set([
  "/healthz",
  "/readyz",
  "/pipeline-status",
]);

/** Socket identity only. Forwarded headers cannot mint additional quotas. */
export const httpPeerIdentity = (
  remoteAddress: Option.Option<string>,
): string | undefined =>
  Option.isNone(remoteAddress)
    ? undefined
    : normalizeHttpIpAddress(remoteAddress.value);

type SocketPeer = {
  readonly raw: string;
  readonly socket: string | undefined;
  readonly trusted: boolean;
  readonly loopback: boolean;
};

/** The last socket peer each trusted proxy list judged. */
const lastSocketPeer = new WeakMap<readonly string[], SocketPeer>();

/**
 * The identity and trust of a socket peer address. Behind a proxy nearly
 * every request comes from the same peer, so the verdict on the previous
 * address is kept, one slot per list: a repeat costs one string compare
 * instead of a parse and a range walk.
 */
export const socketPeer = (
  raw: string,
  peers: readonly string[],
): SocketPeer => {
  const last = lastSocketPeer.get(peers);
  if (last?.raw === raw) return last;
  const socket = httpPeerIdentity(Option.some(raw));
  const peer = {
    raw,
    socket,
    trusted: socket !== undefined && isTrustedHttpProxy(socket, peers),
    loopback: socket !== undefined && isLoopbackHttpAddress(socket),
  };
  lastSocketPeer.set(peers, peer);
  return peer;
};

/**
 * Whether `request` arrived from an authenticated trusted proxy peer:
 * - Over `HTTP_SOCKET_PATH`: only the local TLS ingress reaches the Unix
 *   socket, and it stamps `X-Midgard-Trusted-Proxy: 1` strictly from its
 *   `geo $remote_addr` match against configured `trustedProxyCidrs`.
 * - Over TCP: the socket peer IP lies within `HTTP_TRUSTED_PROXY_PEERS`.
 */
export const isTrustedProxyRequest = (
  request: {
    readonly remoteAddress: Option.Option<string>;
    readonly headers: HttpRequestHeaders;
  },
  config: Pick<NodeConfigDep, "HTTP_TRUSTED_PROXY_PEERS" | "HTTP_SOCKET_PATH">,
): boolean => {
  if (config.HTTP_SOCKET_PATH !== undefined) {
    return (
      Option.isNone(request.remoteAddress) &&
      request.headers["x-midgard-trusted-proxy"] === "1"
    );
  }
  if (Option.isNone(request.remoteAddress)) return false;
  return socketPeer(
    request.remoteAddress.value,
    config.HTTP_TRUSTED_PROXY_PEERS,
  ).trusted;
};

/**
 * The client a request is charged to. On HTTP_SOCKET_PATH only the local TLS
 * ingress can connect (the socket's directory admits only its users), so its
 * x-midgard-client-ip names the client and a request without one has no
 * identity. Over TCP the socket peer is the client, unless it lies in a
 * configured trusted proxy range, which then names the client instead. Local
 * operational probes (`GET /healthz`, `/readyz`, `/pipeline-status`) from a
 * loopback trusted proxy without `x-midgard-client-ip` fall back to the
 * loopback socket peer so local health checks keep working when loopback is
 * trusted.
 */
export const httpClientIdentity = (
  request: {
    readonly remoteAddress: Option.Option<string>;
    readonly headers: HttpRequestHeaders;
    readonly method?: string;
    readonly url?: string;
  },
  config: Pick<NodeConfigDep, "HTTP_TRUSTED_PROXY_PEERS" | "HTTP_SOCKET_PATH">,
): string | undefined => {
  const rawHeader = request.headers["x-midgard-client-ip"];
  const named = () => httpPeerIdentity(Option.fromNullable(rawHeader));
  if (config.HTTP_SOCKET_PATH !== undefined)
    return Option.isNone(request.remoteAddress) ? named() : undefined;
  if (Option.isNone(request.remoteAddress)) return undefined;
  const peer = socketPeer(
    request.remoteAddress.value,
    config.HTTP_TRUSTED_PROXY_PEERS,
  );
  if (!peer.trusted) return peer.socket;
  if (rawHeader !== undefined) return named();
  if (
    peer.loopback &&
    peer.socket !== undefined &&
    request.method === "GET" &&
    request.url !== undefined
  ) {
    const query = request.url.indexOf("?");
    const path = query === -1 ? request.url : request.url.slice(0, query);
    if (LOOPBACK_PROBE_PATHS.has(path)) return peer.socket;
  }
  return undefined;
};
