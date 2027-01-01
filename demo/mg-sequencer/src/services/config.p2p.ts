/**
 * DA-agnostic libp2p node host configuration (`P2P_*`).
 *
 * On `committee-v1` deployments, the producer DA runtime manifest
 * (`MIDGARD_DEPLOYMENT_MANIFEST_PATH`) owns the libp2p host's listen/announce
 * addresses and identity (`DA_LIBP2P_PRIVATE_KEY_SOURCE`). On non-committee DA
 * backends such as `celestia-v1`, the sequencer still needs its libp2p host for
 * L2 peer mempool gossip, soft-confirmation GossipSub publishing, and
 * `ledger-snapshot` serving/fetching. These settings configure that host
 * independently of the DA backend (defaulting to `/ip4/0.0.0.0/tcp/39002`).
 */
import { multiaddr } from "@multiformats/multiaddr";
import { Config } from "effect";

export const DEFAULT_NODE_P2P_LISTEN_MULTIADDR = "/ip4/0.0.0.0/tcp/39002";

export const P2P_LISTEN_MULTIADDRS_ENV = "P2P_LISTEN_MULTIADDRS";
export const P2P_ANNOUNCE_MULTIADDRS_ENV = "P2P_ANNOUNCE_MULTIADDRS";
export const P2P_BOOTSTRAP_MULTIADDRS_ENV = "P2P_BOOTSTRAP_MULTIADDRS";
export const P2P_PRIVATE_KEY_SOURCE_ENV = "P2P_PRIVATE_KEY_SOURCE";

const assertHexBytes = (
  value: string,
  fieldName: string,
  byteLength?: number,
): void => {
  const normalized = value.trim().toLowerCase();
  if (!/^[0-9a-f]*$/u.test(normalized) || normalized.length % 2 !== 0) {
    throw new Error(`${fieldName} must be even-length hex`);
  }
  if (byteLength !== undefined && normalized.length !== byteLength * 2) {
    throw new Error(`${fieldName} must be ${byteLength.toString()}-byte hex`);
  }
};

export const validateLibp2pPrivateKeySource = (
  source: string,
  envName: string = P2P_PRIVATE_KEY_SOURCE_ENV,
): void => {
  if (source.startsWith("seed:")) {
    assertHexBytes(source.slice("seed:".length), `${envName} seed`, 32);
    return;
  }
  if (source.startsWith("hex:")) {
    const encoded = source.slice("hex:".length);
    if (encoded.length === 0) {
      throw new Error(`${envName} must include a hex key`);
    }
    assertHexBytes(encoded, `${envName} protobuf key`);
    return;
  }
  if (source.startsWith("file:")) {
    if (source.slice("file:".length).trim() === "") {
      throw new Error(`${envName} must include a file path`);
    }
    return;
  }
  throw new Error(`${envName} must use seed:, hex:, or file:`);
};

export const parseP2pMultiaddrList = (
  envName: string,
  input: string | undefined,
): readonly string[] => {
  if (input === undefined || input.trim().length === 0) return [];
  const entries = input.split(",").map((raw) => raw.trim());
  const normalized: string[] = [];
  const seen = new Set<string>();
  for (const entry of entries) {
    if (entry.length === 0) {
      throw new Error(`${envName} must not contain empty entries`);
    }
    if (/^https?:\/\//iu.test(entry)) {
      throw new Error(`${envName} must contain libp2p multiaddrs, not URLs`);
    }
    let parsed;
    try {
      parsed = multiaddr(entry);
    } catch {
      throw new Error(`${envName}: ${entry} is not a valid libp2p multiaddr`);
    }
    const addr = parsed.toString();
    if (seen.has(addr)) {
      throw new Error(`${envName} contains duplicate multiaddr ${addr}`);
    }
    seen.add(addr);
    normalized.push(addr);
  }
  return normalized;
};

export const parseOptionalP2pPrivateKeySource = (
  input: string | undefined,
  envName: string = P2P_PRIVATE_KEY_SOURCE_ENV,
): string | undefined => {
  const trimmed = input?.trim();
  if (trimmed === undefined || trimmed.length === 0) return undefined;
  validateLibp2pPrivateKeySource(trimmed, envName);
  return trimmed;
};

const multiaddrListConfig = (envName: string) =>
  Config.string(envName).pipe(
    Config.withDefault(""),
    Config.mapAttempt((raw) => parseP2pMultiaddrList(envName, raw)),
  );

export const p2pNodeConfig = Config.all({
  P2P_LISTEN_MULTIADDRS: multiaddrListConfig(P2P_LISTEN_MULTIADDRS_ENV),
  P2P_ANNOUNCE_MULTIADDRS: multiaddrListConfig(P2P_ANNOUNCE_MULTIADDRS_ENV),
  P2P_BOOTSTRAP_MULTIADDRS: multiaddrListConfig(P2P_BOOTSTRAP_MULTIADDRS_ENV),
  P2P_PRIVATE_KEY_SOURCE: Config.string(P2P_PRIVATE_KEY_SOURCE_ENV).pipe(
    Config.withDefault(""),
    Config.mapAttempt(
      (raw) =>
        parseOptionalP2pPrivateKeySource(raw, P2P_PRIVATE_KEY_SOURCE_ENV) ?? "",
    ),
  ),
});
