import { writeJsonFileAtomic } from "@al-ft/midgard-core/atomic-write";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  DA_PUBLIC_RETAINED_DA_PROTOCOLS,
  DA_PUBLIC_RETAINED_DA_REQUESTS_PER_PEER,
} from "@al-ft/midgard-core/da-transport";
import {
  DA_RUNTIME_MANIFEST_SCHEMA_VERSION,
  DA_TRANSPORT_LIMITS,
  type DaLibp2pRuntimeManifest,
  normalizeDaDeploymentFingerprintHex,
  parseDaLibp2pRuntimeManifest,
} from "@al-ft/midgard-core/da-transport";
import { multiaddr } from "@multiformats/multiaddr";

import { readFinalizedDeploymentIdentity } from "../commands/contract-deployment-info.build-deployment-manifest.js";
import { admittedProducers } from "./admitted-producers.js";

export const DA_LIBP2P_RUNTIME_PROFILES = [
  "host",
  "producer-container-committee-host",
  "compose",
  "public",
] as const;

export type DaLibp2pRuntimeProfile =
  (typeof DA_LIBP2P_RUNTIME_PROFILES)[number];

export type DaLibp2pRuntimeManifestTarget = "producer" | "committee";

export type DaLibp2pRuntimeCommitteeMemberInput = {
  readonly signerIndex: number;
  readonly daVkey: string;
  readonly libp2pPrivateKeySource: string;
  readonly roles: readonly string[];
  /**
   * This member's own libp2p endpoint, for committees whose members do not
   * share the profile's single committee address. On the single-machine
   * profiles only the port may differ; compose and public members may also
   * name their own host.
   */
  readonly endpoint?: { readonly host?: string; readonly port: number };
};

export type DaLibp2pRuntimeManifestOptions = {
  readonly target: DaLibp2pRuntimeManifestTarget;
  readonly profile: DaLibp2pRuntimeProfile;
  readonly contractDeploymentInfoPath: string;
  readonly network: string;
  readonly producerPrivateKeySource: string;
  /** Dedicated non-signer identity for the public retained-DA process. */
  readonly publicRetainedDaPrivateKeySource?: string;
  readonly committeeMembers: readonly DaLibp2pRuntimeCommitteeMemberInput[];
  readonly threshold: number;
  readonly localSignerIndex?: number;
  readonly producerPort?: number;
  readonly committeePort?: number;
  readonly producerServiceName?: string;
  readonly committeeServiceName?: string;
  readonly producerPublicHost?: string;
  readonly committeePublicHost?: string;
  readonly publicRetainedDaPort?: number;
  readonly publicRetainedDaPublicHost?: string;
  /** IPv4 addresses the target listens on besides its profile's. */
  readonly alsoListenOn?: readonly string[];
  /** Further producers a committee target admits (see admitted-producers). */
  readonly admittedProducerMultiaddrs?: readonly string[];
};

const DEFAULT_PRODUCER_PORT = 39002;
const DEFAULT_COMMITTEE_PORT = 39001;
const DEFAULT_PUBLIC_RETAINED_DA_PORT = 39003;
const DEFAULT_PRODUCER_SERVICE = "midgard-node";
const DEFAULT_COMMITTEE_SERVICE = "da-committee-node";

export const generateDaLibp2pRuntimeManifest = async (
  options: DaLibp2pRuntimeManifestOptions,
): Promise<DaLibp2pRuntimeManifest> => {
  validateProfile(options.profile);
  const deploymentIdentity = readFinalizedDeploymentIdentity(
    options.contractDeploymentInfoPath,
  );
  if (deploymentIdentity.manifest.da.scheme !== "committee-v1") {
    throw new Error(
      `da-libp2p runtime manifest is only valid for committee-v1 deployments (found da.scheme=${deploymentIdentity.manifest.da.scheme})`,
    );
  }
  const deploymentFingerprint = normalizeDaDeploymentFingerprintHex(
    deploymentIdentity.hubOraclePolicyId,
  );
  const producerIdentity = await loadDaLibp2pIdentity(
    options.producerPrivateKeySource,
  );
  if (options.publicRetainedDaPrivateKeySource === undefined) {
    throw new Error(
      "public retained DA runtime manifest requires publicRetainedDaPrivateKeySource",
    );
  }
  const publicRetainedDaIdentity = await loadDaLibp2pIdentity(
    options.publicRetainedDaPrivateKeySource,
  );
  const members = await Promise.all(
    options.committeeMembers.map(async (member) => {
      const identity = await loadDaLibp2pIdentity(
        member.libp2pPrivateKeySource,
      );
      return { ...member, peerId: identity.peerId };
    }),
  );
  validateCommittee(members, options.threshold);
  const localMember =
    options.target === "committee"
      ? memberForSignerIndex(members, options.localSignerIndex)
      : undefined;
  const ports = {
    producer: options.producerPort ?? DEFAULT_PRODUCER_PORT,
    committee: options.committeePort ?? DEFAULT_COMMITTEE_PORT,
    publicRetainedDa:
      options.publicRetainedDaPort ?? DEFAULT_PUBLIC_RETAINED_DA_PORT,
  };
  validatePort(ports.producer, "producer port");
  validatePort(ports.committee, "committee node port");
  validatePort(ports.publicRetainedDa, "public retained DA port");
  const hosts = hostsForProfile(options);
  // A public name for the retained DA: the public profile's, or one a
  // single-machine profile names for its retained DA alone.
  const retainedPublicHost =
    options.profile === "public"
      ? (options.publicRetainedDaPublicHost ?? options.committeePublicHost!)
      : options.publicRetainedDaPublicHost;
  if (options.profile === "public") {
    rejectLocalRuntimeHost(hosts.producer, "producer public host");
    rejectLocalRuntimeHost(hosts.committee, "committee node public host");
  }
  if (retainedPublicHost !== undefined) {
    rejectLocalRuntimeHost(retainedPublicHost, "public retained DA host");
  }
  if (
    publicRetainedDaIdentity.peerId === producerIdentity.peerId ||
    members.some((member) => member.peerId === publicRetainedDaIdentity.peerId)
  ) {
    throw new Error(
      "public retained DA identity must not be a producer or committee identity",
    );
  }

  const producerAddr = multiaddrForHost(
    hosts.producer,
    ports.producer,
    producerIdentity.peerId,
  );
  const endpointOf = (
    member: DaLibp2pRuntimeCommitteeMemberInput,
  ): { readonly host: string; readonly port: number } => ({
    host: member.endpoint?.host ?? hosts.committee,
    port: member.endpoint?.port ?? ports.committee,
  });
  const memberMultiaddrs = members.map((member) => {
    if (isProducerMember(member, producerIdentity.peerId)) return producerAddr;
    const endpoint = endpointOf(member);
    return multiaddrForHost(endpoint.host, endpoint.port, member.peerId);
  });
  const localEndpoint =
    localMember === undefined ? undefined : endpointOf(localMember);
  const localAnnounce =
    localEndpoint === undefined
      ? producerAddr
      : multiaddrForHost(
          localEndpoint.host,
          localEndpoint.port,
          localMember!.peerId,
        );
  const admitted = admittedProducers(
    options.target,
    options.admittedProducerMultiaddrs,
    [
      producerIdentity.peerId,
      publicRetainedDaIdentity.peerId,
      ...members.map((member) => member.peerId),
    ],
  );
  const bootstrapMultiaddrs =
    options.target === "producer"
      ? memberMultiaddrs.filter(
          (_addr, index) => members[index]!.peerId !== producerIdentity.peerId,
        )
      : [producerAddr, ...admitted];
  const publicRetainedDaHost = retainedPublicHost ?? hosts.committee;
  const publicRetainedDaAddr = multiaddrForHost(
    publicRetainedDaHost,
    ports.publicRetainedDa,
    publicRetainedDaIdentity.peerId,
  );
  validateEndpoints({
    profile: options.profile,
    members: members
      .filter((member) => !isProducerMember(member, producerIdentity.peerId))
      .map((member) => ({ member, endpoint: endpointOf(member) })),
    reserved: [
      { label: "producer", host: hosts.producer, port: ports.producer },
      {
        label: "public retained DA",
        host: publicRetainedDaHost,
        port: ports.publicRetainedDa,
      },
    ],
  });

  return parseDaLibp2pRuntimeManifest({
    schemaVersion: DA_RUNTIME_MANIFEST_SCHEMA_VERSION,
    network: options.network,
    deployment: {
      fingerprint: deploymentFingerprint,
    },
    runtime_topology: {
      target: options.target,
      profile: options.profile,
      producer_peer_id: producerIdentity.peerId,
      // An admitted producer's address ends in its peer id.
      ...(localMember && {
        admitted_producer_peer_ids: admitted.map((a) => a.split("/").pop()!),
        local_signer_index: localMember.signerIndex,
      }),
    },
    da_transport: {
      kind: "libp2p",
      no_http_da_transport: true,
      listen_multiaddrs: [
        listenHostForProfile(options.profile),
        ...(options.alsoListenOn ?? []),
      ].map((host) => listenAddr(host, localEndpoint?.port ?? ports.producer)),
      announce_multiaddrs: [localAnnounce],
      bootstrap_multiaddrs: bootstrapMultiaddrs,
      gossip: {
        strict_sign: true,
        emit_self: false,
        allowed_topics_only: true,
        max_gossip_message_bytes: DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
      },
      limits: {
        max_payload_bytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        max_inline_response_bytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
        max_chunk_bytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
        max_streams_per_peer: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
        request_timeout_ms: DA_TRANSPORT_LIMITS.requestTimeoutMs,
      },
      retention_days:
        deploymentIdentity.manifest.da.transportProfile.retentionDays,
    },
    public_retained_da: {
      profile: "public-retained-da-v1",
      access_policy: "any_noise_authenticated_peer",
      peer_id: publicRetainedDaIdentity.peerId,
      // Announced at a public name, it listens on every interface.
      listen_multiaddrs: [
        listenAddr(
          retainedPublicHost === undefined
            ? listenHostForProfile(options.profile)
            : "0.0.0.0",
          ports.publicRetainedDa,
        ),
      ],
      announce_multiaddrs: [publicRetainedDaAddr],
      protocols: [...DA_PUBLIC_RETAINED_DA_PROTOCOLS],
      limits: {
        max_streams_per_peer: 4,
        max_inflight_requests: 32,
        max_inflight_requests_per_peer: DA_PUBLIC_RETAINED_DA_REQUESTS_PER_PEER,
        request_timeout_ms: DA_TRANSPORT_LIMITS.requestTimeoutMs,
      },
    },
    da_committee: {
      threshold: options.threshold,
      members: members.map((member, index) => ({
        signer_index: member.signerIndex,
        da_vkey: normalizeHex(member.daVkey, 32, "da_vkey"),
        peer_id: member.peerId,
        multiaddrs: [memberMultiaddrs[index]!],
        roles: [...member.roles].sort(),
      })),
    },
  });
};

const isProducerMember = (
  member: DaLibp2pRuntimeCommitteeMemberInput & { readonly peerId: string },
  producerPeerId: string,
): boolean =>
  member.peerId === producerPeerId || member.roles.includes("producer");

export const writeDaLibp2pRuntimeManifest = async (
  path: string,
  manifest: DaLibp2pRuntimeManifest,
): Promise<void> => writeJsonFileAtomic(path, manifest);

function validateProfile(
  profile: string,
): asserts profile is DaLibp2pRuntimeProfile {
  if (!(DA_LIBP2P_RUNTIME_PROFILES as readonly string[]).includes(profile)) {
    throw new Error(`unsupported DA libp2p address profile: ${profile}`);
  }
}

const hostsForProfile = (
  options: Pick<
    DaLibp2pRuntimeManifestOptions,
    | "profile"
    | "producerServiceName"
    | "committeeServiceName"
    | "producerPublicHost"
    | "committeePublicHost"
  >,
): { readonly producer: string; readonly committee: string } => {
  switch (options.profile) {
    case "host":
      return { producer: "127.0.0.1", committee: "127.0.0.1" };
    case "producer-container-committee-host":
      return { producer: "127.0.0.1", committee: "host.docker.internal" };
    case "compose":
      return {
        producer: options.producerServiceName ?? DEFAULT_PRODUCER_SERVICE,
        committee: options.committeeServiceName ?? DEFAULT_COMMITTEE_SERVICE,
      };
    case "public":
      if (
        options.producerPublicHost === undefined ||
        options.committeePublicHost === undefined
      ) {
        throw new Error(
          "public DA libp2p profile requires producer and committee node public hosts",
        );
      }
      return {
        producer: options.producerPublicHost,
        committee: options.committeePublicHost,
      };
  }
};

const listenHostForProfile = (profile: DaLibp2pRuntimeProfile): string =>
  profile === "host" ? "127.0.0.1" : "0.0.0.0";

const listenAddr = (host: string, port: number): string =>
  `/ip4/${host}/tcp/${port.toString()}`;

const multiaddrForHost = (
  host: string,
  port: number,
  peerId: string,
): string => {
  const protocol = /^\d+\.\d+\.\d+\.\d+$/.test(host) ? "ip4" : "dns4";
  const addr = `/${protocol}/${host}/tcp/${port.toString()}/p2p/${peerId}`;
  return multiaddr(addr).toString();
};

const validateCommittee = (
  members: readonly (DaLibp2pRuntimeCommitteeMemberInput & {
    readonly peerId: string;
  })[],
  threshold: number,
): void => {
  if (!Number.isSafeInteger(threshold) || threshold <= 0) {
    throw new Error("DA libp2p threshold must be a positive safe integer");
  }
  const committeeMembers = members.filter((member) =>
    member.roles.includes("committee"),
  );
  if (committeeMembers.length < threshold) {
    throw new Error("DA libp2p threshold exceeds committee size");
  }
  const signerIndexes = new Set<number>();
  const peerIds = new Set<string>();
  for (const member of members) {
    if (
      !Number.isSafeInteger(member.signerIndex) ||
      member.signerIndex < 0 ||
      member.signerIndex > 255
    ) {
      throw new Error("DA libp2p signer index must fit in one byte");
    }
    if (signerIndexes.has(member.signerIndex)) {
      throw new Error(
        `duplicate signer index ${member.signerIndex.toString()}`,
      );
    }
    signerIndexes.add(member.signerIndex);
    if (peerIds.has(member.peerId)) {
      throw new Error(`duplicate libp2p peer id ${member.peerId}`);
    }
    peerIds.add(member.peerId);
    if (member.roles.length === 0) {
      throw new Error("DA libp2p committee member roles must be non-empty");
    }
  }
};

const memberForSignerIndex = (
  members: readonly (DaLibp2pRuntimeCommitteeMemberInput & {
    readonly peerId: string;
  })[],
  signerIndex: number | undefined,
): DaLibp2pRuntimeCommitteeMemberInput & { readonly peerId: string } => {
  const selected =
    signerIndex === undefined
      ? members[0]
      : members.find((member) => member.signerIndex === signerIndex);
  if (selected === undefined) {
    throw new Error("committee runtime manifest local signer index is unknown");
  }
  return selected;
};

const SINGLE_MACHINE_PROFILES: readonly DaLibp2pRuntimeProfile[] = [
  "host",
  "producer-container-committee-host",
];

// Every committee member other than the producer listens on its own endpoint,
// so two members, or a member and the producer or public retained-DA
// listener, must never resolve to the same host and port.
const validateEndpoints = ({
  profile,
  members,
  reserved,
}: {
  readonly profile: DaLibp2pRuntimeProfile;
  readonly members: readonly {
    readonly member: DaLibp2pRuntimeCommitteeMemberInput;
    readonly endpoint: { readonly host: string; readonly port: number };
  }[];
  readonly reserved: readonly {
    readonly label: string;
    readonly host: string;
    readonly port: number;
  }[];
}): void => {
  const owners = new Map<string, string>();
  const claim = (label: string, host: string, port: number): void => {
    const key = `${host}:${port.toString()}`;
    const owner = owners.get(key);
    if (owner !== undefined) {
      throw new Error(
        `${label} and ${owner} must not share the libp2p endpoint ${key}`,
      );
    }
    owners.set(key, label);
  };
  for (const { label, host, port } of reserved) claim(label, host, port);
  for (const { member, endpoint } of members) {
    const label = `committee member ${member.signerIndex.toString()}`;
    if (member.endpoint !== undefined) {
      validatePort(member.endpoint.port, `${label} port`);
      if (member.endpoint.host !== undefined) {
        if (SINGLE_MACHINE_PROFILES.includes(profile)) {
          throw new Error(
            `${label} host is fixed by the ${profile} profile; set only its port`,
          );
        }
        if (profile === "public") {
          rejectLocalRuntimeHost(member.endpoint.host, `${label} public host`);
        }
      }
    }
    claim(label, endpoint.host, endpoint.port);
  }
};

const validatePort = (port: number, label: string): void => {
  if (!Number.isSafeInteger(port) || port <= 0 || port > 65_535) {
    throw new Error(`${label} must be a valid TCP port`);
  }
};

const rejectLocalRuntimeHost = (host: string, label: string): void => {
  if (
    host === "localhost" ||
    host === "host.docker.internal" ||
    host.startsWith("127.") ||
    host === "0.0.0.0"
  ) {
    throw new Error(`${label} must not be local-only in public profile`);
  }
};

const normalizeHex = (
  value: string,
  byteLength: number,
  label: string,
): string => {
  const normalized = value.trim().toLowerCase();
  if (!/^[0-9a-f]+$/.test(normalized) || normalized.length !== byteLength * 2) {
    throw new Error(`${label} must be ${byteLength.toString()} bytes of hex`);
  }
  return normalized;
};
