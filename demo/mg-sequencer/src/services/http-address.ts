/**
 * IP addresses as the HTTP ingress keys them, and the trusted proxy ranges
 * (HTTP_TRUSTED_PROXY_PEERS) whose connections may name another client.
 */
export {
  HTTP_TRUSTED_PROXY_MAX_ENTRIES,
  httpAddressBytes,
  isLoopbackHttpAddress,
  isTrustedHttpProxy,
  normalizeHttpIpAddress,
  parseHttpTrustedProxyPeers,
} from "@al-ft/midgard-core/http-address";
