import { type IncomingMessage } from "node:http";

import {
  isTrustedHttpProxy,
  normalizeHttpIpAddress,
} from "@al-ft/midgard-core/http-address";

/**
 * The address a request comes from. The ingress overwrites
 * X-Midgard-Client-IP on every request it forwards, so the header counts only
 * on a connection from the ingress; from anyone else the connection's own
 * address counts and the header is ignored. Undefined when the ingress sent no
 * usable address.
 */
export const clientIp = (
  request: Pick<IncomingMessage, "headers" | "socket">,
  trustedProxyPeers: readonly string[],
): string | undefined => {
  const peer = normalizeHttpIpAddress(request.socket.remoteAddress);
  if (peer === undefined || !isTrustedHttpProxy(peer, trustedProxyPeers))
    return peer;
  const forwarded = request.headers["x-midgard-client-ip"];
  return typeof forwarded === "string"
    ? normalizeHttpIpAddress(forwarded)
    : undefined;
};
