import type { IncomingHttpHeaders } from "node:http";

import {
  isTrustedHttpProxy,
  normalizeHttpIpAddress,
  parseHttpTrustedProxyPeers,
} from "@al-ft/midgard-core/http-address";

type SocketPeerVerdict = Readonly<{
  raw: string;
  socket: string | undefined;
  trusted: boolean;
}>;

const lastPeerByList = new WeakMap<readonly string[], SocketPeerVerdict>();

const judgeSocketPeer = (
  raw: string,
  trustedProxyPeers: readonly string[],
): SocketPeerVerdict => {
  const cached = lastPeerByList.get(trustedProxyPeers);
  if (cached?.raw === raw) return cached;
  const socket = normalizeHttpIpAddress(raw);
  const verdict: SocketPeerVerdict = {
    raw,
    socket,
    trusted:
      socket !== undefined &&
      trustedProxyPeers.length > 0 &&
      isTrustedHttpProxy(socket, trustedProxyPeers),
  };
  lastPeerByList.set(trustedProxyPeers, verdict);
  return verdict;
};

const resolveSingleIpHeader = (
  value: string | string[] | undefined,
): string | undefined =>
  typeof value === "string" ? normalizeHttpIpAddress(value) : undefined;

/**
 * Resolves the right-most untrusted client IP from an `X-Forwarded-For` chain
 * sent by a trusted reverse proxy. Returns `undefined` (fail-closed) if any hop
 * in the header is empty or not a valid IP literal.
 */
const resolveXForwardedFor = (
  rawHeader: string | string[],
  trustedProxyPeers: readonly string[],
): string | undefined => {
  const joined = Array.isArray(rawHeader) ? rawHeader.join(",") : rawHeader;
  const parts = joined.split(",");
  const ips: string[] = [];
  for (const part of parts) {
    const normalized = normalizeHttpIpAddress(part);
    if (normalized === undefined) return undefined;
    ips.push(normalized);
  }
  if (ips.length === 0) return undefined;
  for (let i = ips.length - 1; i >= 0; i -= 1) {
    if (!isTrustedHttpProxy(ips[i]!, trustedProxyPeers)) {
      return ips[i];
    }
  }
  return ips[0];
};

/**
 * Parses `mg-node` trusted reverse-proxy peers from CLI flags, config, or
 * `MG_NODE_TRUSTED_PROXY_PEERS`. Empty input returns an empty list (trust no
 * forwarding headers).
 */
export const parseMgNodeTrustedProxyPeers = (
  input: string | readonly string[] | undefined,
  settingName = "MG_NODE_TRUSTED_PROXY_PEERS",
): readonly string[] => {
  if (input === undefined) return [];
  const raw =
    typeof input === "string"
      ? input
      : input
          .map((item) => item.trim())
          .filter((item) => item.length > 0)
          .join(",");
  return parseHttpTrustedProxyPeers(raw, settingName);
};

/**
 * Resolves the originating client IP for an HTTP request received by `mg-node`.
 *
 * - Untrusted peers always resolve to their normalized socket IP; any
 *   client-supplied forwarding headers are ignored.
 * - Peers matching `trustedProxyPeers` may supply `X-Midgard-Client-IP`,
 *   `X-Forwarded-For` (parsed right-to-left skipping trusted hops), or
 *   `X-Real-IP`. Malformed or duplicate headers fail closed (`undefined`) so
 *   broken proxy configs never silently spoof identities.
 */
export const resolveMgNodeClientIp = (input: {
  readonly remoteAddress: string | undefined;
  readonly headers: IncomingHttpHeaders;
  readonly trustedProxyPeers: readonly string[];
}): string | undefined => {
  if (input.remoteAddress === undefined) return undefined;
  const peer = judgeSocketPeer(input.remoteAddress, input.trustedProxyPeers);
  if (!peer.trusted) return peer.socket;

  const midgardHeader = input.headers["x-midgard-client-ip"];
  if (midgardHeader !== undefined) {
    return resolveSingleIpHeader(midgardHeader);
  }

  const xffHeader = input.headers["x-forwarded-for"];
  if (xffHeader !== undefined) {
    return resolveXForwardedFor(xffHeader, input.trustedProxyPeers);
  }

  const realIpHeader = input.headers["x-real-ip"];
  if (realIpHeader !== undefined) {
    return resolveSingleIpHeader(realIpHeader);
  }

  return peer.socket;
};
