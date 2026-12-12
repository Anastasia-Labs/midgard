import { readFile } from "node:fs/promises";

import { parseDaLibp2pRuntimeManifest } from "@al-ft/midgard-core/da-transport";

import { validateLibp2pPrivateKeySource } from "../services/config.p2p.js";
import {
  type DaProducerPublicationManifest,
  LIBP2P_PRIVATE_KEY_SOURCE_ENV,
  MANIFEST_PATH_ENV,
  parseCommitteePeers,
} from "./libp2p-producer.parse-committee-peers.js";

export const parseDaProducerPublicationManifest = (
  value: unknown,
  env: NodeJS.ProcessEnv = process.env,
): DaProducerPublicationManifest => {
  const manifest = parseDaLibp2pRuntimeManifest(value);
  if (manifest.runtime_topology.target !== "producer") {
    throw new Error("runtime_topology.target must be producer");
  }
  const { da_committee: daCommittee, da_transport: daTransport } = manifest;
  rejectUrlShapedLibp2pDaConfig(daTransport, "da_transport");
  rejectUrlShapedLibp2pDaConfig(daCommittee, "da_committee");
  const threshold = daCommittee.threshold;
  const peers = parseCommitteePeers(daCommittee);
  const committeePeers = peers.filter((peer) =>
    peer.roles.includes("committee"),
  );
  if (committeePeers.length < threshold) {
    throw new Error(
      "libp2p DA publication requires at least threshold committee peers",
    );
  }
  return {
    deploymentFingerprint: manifest.deployment.fingerprint,
    localPrivateKeySource: requiredLibp2pPrivateKeySource(env),
    threshold,
    requestTimeoutMs: daTransport.limits.request_timeout_ms,
    retentionDays: daTransport.retention_days,
    maxPayloadBytes: daTransport.limits.max_payload_bytes,
    maxInlineResponseBytes: daTransport.limits.max_inline_response_bytes,
    maxChunkBytes: daTransport.limits.max_chunk_bytes,
    maxStreamsPerPeer: daTransport.limits.max_streams_per_peer,
    maxGossipMessageBytes: daTransport.gossip.max_gossip_message_bytes,
    listenMultiaddrs: daTransport.listen_multiaddrs.map((address) =>
      address.trim(),
    ),
    announceMultiaddrs: daTransport.announce_multiaddrs.map((address) =>
      address.trim(),
    ),
    bootstrapMultiaddrs: daTransport.bootstrap_multiaddrs.map((address) =>
      address.trim(),
    ),
    committeePeers,
  };
};

export const loadDaProducerPublicationManifestFromEnv = async (
  env: NodeJS.ProcessEnv = process.env,
): Promise<DaProducerPublicationManifest> => {
  const manifestPath = optionalNonEmpty(env[MANIFEST_PATH_ENV]);
  if (manifestPath === undefined) {
    throw new Error(`${MANIFEST_PATH_ENV} is required for libp2p DA`);
  }
  const raw = await readFile(manifestPath, "utf8");
  const parsed = JSON.parse(raw) as unknown;
  if (!isRecord(parsed)) {
    throw new Error(`${manifestPath} must contain a JSON object`);
  }
  return parseDaProducerPublicationManifest(parsed, env);
};

const requiredLibp2pPrivateKeySource = (env: NodeJS.ProcessEnv): string => {
  const source = optionalNonEmpty(env[LIBP2P_PRIVATE_KEY_SOURCE_ENV]);
  if (source === undefined) {
    throw new Error(
      `${LIBP2P_PRIVATE_KEY_SOURCE_ENV} is required in libp2p DA mode`,
    );
  }
  validateLibp2pPrivateKeySource(source, LIBP2P_PRIVATE_KEY_SOURCE_ENV);
  return source;
};

const rejectUrlShapedLibp2pDaConfig = (value: unknown, path: string): void => {
  if (Array.isArray(value)) {
    value.forEach((entry, index) =>
      rejectUrlShapedLibp2pDaConfig(entry, `${path}[${index.toString()}]`),
    );
    return;
  }
  if (!isRecord(value)) {
    if (typeof value === "string" && /^https?:\/\//i.test(value.trim())) {
      throw new Error(`${path} must not contain HTTP(S) URL values`);
    }
    return;
  }
  for (const [key, entry] of Object.entries(value)) {
    rejectUrlShapedLibp2pDaConfig(entry, `${path}.${key}`);
  }
};

const optionalNonEmpty = (value: string | undefined): string | undefined => {
  const trimmed = value?.trim();
  return trimmed === undefined || trimmed.length === 0 ? undefined : trimmed;
};

export const isRecord = (value: unknown): value is Record<string, unknown> =>
  typeof value === "object" && value !== null && !Array.isArray(value);
