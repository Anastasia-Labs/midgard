import { type IncomingMessage } from "node:http";

import { normalizeHttpIpAddress } from "@al-ft/midgard-core/http-address";

/**
 * The address a request comes from. The ingress overwrites
 * X-Midgard-Client-IP on every request it forwards, so behind it the header
 * counts, and undefined means it named nobody. On a TCP port anyone can send
 * the header, so there the connection's own address counts.
 */
export const clientIp = (
  request: Pick<IncomingMessage, "headers" | "socket">,
  behindIngress: boolean,
): string | undefined => {
  if (!behindIngress)
    return normalizeHttpIpAddress(request.socket.remoteAddress);
  const named = request.headers["x-midgard-client-ip"];
  return typeof named === "string" ? normalizeHttpIpAddress(named) : undefined;
};
