import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import {
  computeDaSha256Hash,
  DA_TRANSPORT_LIMITS,
  type DaAttestationGossip,
  DaGossipTopic,
  daGossipTopic,
} from "@al-ft/midgard-core/da-transport";
import * as SDK from "@al-ft/midgard-sdk/da";
import { freeLoopbackPort } from "@al-ft/midgard-test-support/free-port";
import { blake2b } from "@noble/hashes/blake2.js";
import { createLibp2p } from "libp2p";
import { describe, expect, it, vi } from "vitest";

import type { Libp2pDaTransportConfig } from "../src/config.committee-config.js";
import { createDaLibp2pAttestationGossipHandlers } from "../src/da/libp2p/attestations.create-da-libp2p-attestation-gossip-handlers.js";
import {
  createDaLibp2pAttestationRequestHandlers,
  DaLibp2pAttestationExchange,
} from "../src/da/libp2p/attestations.da-signature-record-from-attestation.js";
import {
  daAttestationGossipFromRecord,
  encodeDaAttestationGossip,
  StoreBackedDaAttestationProtocol,
} from "../src/da/libp2p/attestations.store-backed-da-attestation-protocol.js";
import {
  DaLibp2pNode,
  type DaLibp2pRuntimeNode,
} from "../src/da/libp2p/DaLibp2pNode.js";
import { DaPeerRegistry } from "../src/da/libp2p/DaPeerRegistry.js";
import type {
  DaPayloadRecord,
  DaSignatureRecord,
  DaSignatureRecordV1,
  Header,
} from "../src/domain.da-payload-record.js";
import {
  type DaAvailabilityCommitmentAuthority,
  deriveExpectedDaAvailabilityCommitment,
  validateDaSignatureRecord,
} from "../src/peer/signatures.js";
import {
  type DaCommitteeValidation,
  type DaSigner,
  loadDaSigner,
  signDaAttestation,
  validateDaCommittee,
} from "../src/signer.js";
import { type PostgresCommitteeStore } from "../src/store/postgres.postgres-committee-store.js";
import { bytesToHex } from "../src/utils/hex.js";
import { makePayloadFixture } from "./helpers.js";
import {
  errorMessage,
  type GossipSubscribers,
  MAX_STREAMS_PER_PEER,
  type MemberOptions,
  openStores,
  PROMPT_RESPONSE_MS,
  REQUEST_TIMEOUT_MS,
  rootSummaryFromHeader,
  type RunningMember,
  runningNodes,
  stateQueueRecord,
} from "./libp2p-attestation-exchange.state-queue-record.js";

describe("DA attestation exchange over real libp2p", () => {
  it("pulls a peer's attestations well inside the deadline and repeatedly without leaking streams", async () => {
    const committee = await makeCommittee(2);
    const [storeA, storeB] = await openStores(2);
    await saveVerifiedPayload(storeA!, committee);
    await saveVerifiedPayload(storeB!, committee);
    const signatureB = localSignature(committee, 1);
    await storeB!.saveDaSignature(signatureB);
    const [memberA, memberB] = await startMembers({
      committee,
      stores: [storeA!, storeB!],
    });

    const pull = (headerHash = committee.headerHash) =>
      memberA!.exchange.attestationsByHeader({
        peer: { peerId: memberB!.peerId, signerIndex: 1 },
        deploymentFingerprint: committee.deploymentFingerprint,
        headerHash,
      });

    const startedAt = performance.now();
    const records = await pull();
    expect(performance.now() - startedAt).toBeLessThan(PROMPT_RESPONSE_MS);
    expect(records).toEqual([
      expect.objectContaining({
        headerHash: committee.headerHash,
        signerIndex: 1,
        signatureWitness: signatureB.signatureWitness,
        source: "peer",
        sourcePeer: memberB!.peerId,
      }),
    ]);

    for (let attempt = 0; attempt < 20; attempt += 1) {
      const repeatStartedAt = performance.now();
      await expect(pull()).resolves.toHaveLength(1);
      expect(performance.now() - repeatStartedAt).toBeLessThan(
        PROMPT_RESPONSE_MS,
      );
    }

    // A not-found response closes its stream the same way.
    const unknownStartedAt = performance.now();
    await expect(pull("0f".repeat(28))).resolves.toEqual([]);
    expect(performance.now() - unknownStartedAt).toBeLessThan(
      PROMPT_RESPONSE_MS,
    );
  }, 60_000);

  it("stores a peer signature published on the attestations gossip topic", async () => {
    const committee = await makeCommittee(2);
    const [storeA, storeB] = await openStores(2);
    await saveVerifiedPayload(storeA!, committee);
    await saveVerifiedPayload(storeB!, committee);
    const signatureB = localSignature(committee, 1);
    const [memberA, memberB] = await startMembers({
      committee,
      stores: [storeA!, storeB!],
    });

    await expect(
      memberB!.exchange.publishAttestation({
        peer: { peerId: memberA!.peerId, signerIndex: 0 },
        record: signatureB,
      }),
    ).resolves.toEqual({ status: "accepted" });

    await vi.waitFor(
      async () => {
        expect(await storeA!.listDaSignatures(committee.headerHash)).toEqual([
          expect.objectContaining({
            signerIndex: 1,
            signatureWitness: signatureB.signatureWitness,
            source: "peer",
            sourcePeer: memberB!.peerId,
            broadcastStatus: "posted",
          }),
        ]);
      },
      { timeout: 10_000, interval: 50 },
    );
    const [stored] = await storeA!.listDaSignatures(committee.headerHash);
    // The stored record passes the authority check the coordinator applies.
    expect(
      validateDaSignatureRecord({
        body: stored!,
        headerHash: committee.headerHash,
        deploymentFingerprint: committee.deploymentFingerprint,
        signerValidation: committee.validation,
        verifiedPayload: await storeA!.getDaPayload(committee.headerHash),
        expectedAvailabilityCommitmentCbor: committee.commitment.commitmentCbor,
        expectedAvailabilityCommitmentDigest:
          committee.commitment.commitmentDigest,
      }),
    ).toBeUndefined();
    expect(memberA!.gossipErrors).toEqual([]);
  }, 60_000);

  it("rejects forged, misattributed, and unverifiable gossip attestations without storing them", async () => {
    // Signer index 2 belongs to a committee member that runs no node here.
    const committee = await makeCommittee(3);
    const [storeA, storeB] = await openStores(2);
    await saveVerifiedPayload(storeA!, committee);
    await saveVerifiedPayload(storeB!, committee);
    // Only the sender holds this second block; the receiver never verified it.
    const unverified = await makePayloadFixture(2);
    await saveVerifiedPayload(storeB!, {
      deploymentFingerprint: committee.deploymentFingerprint,
      headerHash: unverified.headerHash,
      header: unverified.header,
      payloadCbor: unverified.payloadCbor,
    });
    const [memberA, memberB] = await startMembers({
      committee,
      stores: [storeA!, storeB!],
    });
    const gossipOf = (
      record: DaSignatureRecord,
      overrides: Partial<DaAttestationGossip> = {},
    ): Buffer =>
      encodeDaAttestationGossip({
        ...daAttestationGossipFromRecord({
          record,
          daVkey: committee.validation.committeeKeys[record.signerIndex]!,
          announcedByPeerId: memberB!.peerId,
        }),
        ...overrides,
      });
    const corruptedWitness = Buffer.from(
      localSignature(committee, 1).signatureWitness,
      "hex",
    );
    corruptedWitness[corruptedWitness.length - 1]! ^= 0x01;
    const unverifiedPayloadHash = computeDaSha256Hash(
      unverified.payloadCbor,
    ).toString("hex");

    const forgeries: readonly {
      readonly name: string;
      readonly headerHash: string;
      readonly message: Buffer;
      readonly reason: RegExp;
    }[] = [
      {
        name: "bad signature",
        headerHash: committee.headerHash,
        message: gossipOf(localSignature(committee, 1), {
          onChainWitness: corruptedWitness,
        }),
        reason:
          /rejected DA attestation gossip from \S+: signature witness verification failed/,
      },
      {
        name: "valid signature of an absent committee member",
        headerHash: committee.headerHash,
        message: gossipOf(localSignature(committee, 2)),
        reason: /signer index 2 does not belong to authenticated peer/,
      },
      {
        name: "valid signature of the receiving member",
        headerHash: committee.headerHash,
        message: gossipOf(localSignature(committee, 0)),
        reason: /signer index 0 does not belong to authenticated peer/,
      },
      {
        name: "wrong deployment fingerprint",
        headerHash: committee.headerHash,
        message: gossipOf(localSignature(committee, 1), {
          deploymentFingerprint: Buffer.alloc(28, 0xee),
        }),
        reason: /deployment fingerprint mismatch/,
      },
      {
        name: "announced as another peer",
        headerHash: committee.headerHash,
        message: gossipOf(localSignature(committee, 1), {
          announcedByPeerId: memberA!.peerId,
        }),
        reason: /announcing peer does not match the authenticated peer/,
      },
      {
        name: "no verified payload",
        headerHash: unverified.headerHash,
        message: gossipOf(
          signatureRecord({
            deploymentFingerprint: committee.deploymentFingerprint,
            headerHash: unverified.headerHash,
            header: unverified.header,
            signerIndex: 1,
            signer: committee.signers[1]!,
            committeeSignersHash: committee.validation.committeeSignersHash,
            payloadHash: unverifiedPayloadHash,
            commitment: commitmentFor(
              unverified.headerHash,
              unverified.payloadCbor,
            ),
          }),
        ),
        reason: /verified payload or observed header is not available/,
      },
    ];

    for (const [index, forgery] of forgeries.entries()) {
      await memberB!.node.publishGossip(
        DaGossipTopic.attestations,
        forgery.message,
      );
      await vi.waitFor(
        () => {
          expect(memberA!.gossipErrors).toHaveLength(index + 1);
        },
        { timeout: 10_000, interval: 50 },
      );
      expect(errorMessage(memberA!.gossipErrors[index]), forgery.name).toMatch(
        forgery.reason,
      );
      await expect(
        storeA!.listDaSignatures(forgery.headerHash),
        forgery.name,
      ).resolves.toEqual([]);
    }

    // The channel stayed live throughout: an honest signature still lands.
    await memberB!.node.publishGossip(
      DaGossipTopic.attestations,
      gossipOf(localSignature(committee, 1)),
    );
    await vi.waitFor(
      async () => {
        expect(await storeA!.listDaSignatures(committee.headerHash)).toEqual([
          expect.objectContaining({ signerIndex: 1, source: "peer" }),
        ]);
      },
      { timeout: 10_000, interval: 50 },
    );
    expect(memberA!.gossipErrors).toHaveLength(forgeries.length);
  }, 60_000);
});

type Committee = {
  readonly deploymentFingerprint: string;
  readonly signerSeeds: readonly string[];
  readonly signers: readonly DaSigner[];
  readonly validation: DaCommitteeValidation;
  readonly header: Header;
  readonly headerHash: string;
  readonly payloadCbor: Buffer;
  readonly payloadHash: string;
  readonly commitment: ReturnType<typeof commitmentFor>;
};

// Matches `minimalConfig`, so committee services and nodes share a deployment.
const DEPLOYMENT_FINGERPRINT = "99".repeat(28);

// Matches the availability authority `minimalConfig` gives a service.
const availabilityCommitmentAuthority: DaAvailabilityCommitmentAuthority = {
  deploymentIdentity: "99".repeat(28),
  responseGeometry: {
    chunkByteLength: 14_020,
    trancheByteLength: 4 * 1024 * 1024,
    maxTrancheCount: 16,
  },
};

const commitmentFor = (headerHash: string, payloadCbor: Buffer) =>
  deriveExpectedDaAvailabilityCommitment({
    authority: availabilityCommitmentAuthority,
    headerHash,
    payloadCborHex: payloadCbor.toString("hex"),
  });

const makeCommittee = async (size: number): Promise<Committee> => {
  const signerSeeds = Array.from(
    { length: size },
    (_, index) => `${"00".repeat(31)}${(0xc1 + index).toString(16)}`,
  );
  const signers = await Promise.all(
    signerSeeds.map((seed) => loadDaSigner(`hex:${seed}`)),
  );
  const committeeHex = signers.map((signer) => signer.publicKeyHex).join("");
  const validation = validateDaCommittee({
    daParams: {
      committeeHex,
      committeeSignersHash: bytesToHex(
        blake2b(Buffer.from(committeeHex, "hex"), { dkLen: 32 }),
      ),
      threshold: 2,
    },
  });
  const { header, headerHash, payloadCbor } = await makePayloadFixture();
  return {
    deploymentFingerprint: DEPLOYMENT_FINGERPRINT,
    signerSeeds,
    signers,
    validation,
    header,
    headerHash,
    payloadCbor,
    payloadHash: computeDaSha256Hash(payloadCbor).toString("hex"),
    commitment: commitmentFor(headerHash, payloadCbor),
  };
};

const localSignature = (
  committee: Committee,
  signerIndex: number,
): DaSignatureRecord =>
  signatureRecord({
    deploymentFingerprint: committee.deploymentFingerprint,
    headerHash: committee.headerHash,
    header: committee.header,
    signerIndex,
    signer: committee.signers[signerIndex]!,
    committeeSignersHash: committee.validation.committeeSignersHash,
    payloadHash: committee.payloadHash,
    commitment: committee.commitment,
  });

/**
 * Starts one real committee libp2p node per store (TCP on loopback, Noise,
 * Yamux, StrictSign GossipSub), wired the way `index.ts` wires a member, and
 * waits until every node sees the others on the attestations topic.
 */
const startMembers = async ({
  committee,
  stores,
  options = stores.map(() => ({
    ingestGossip: true,
    serveAttestations: true,
  })),
}: {
  readonly committee: Committee;
  readonly stores: readonly PostgresCommitteeStore[];
  readonly options?: readonly MemberOptions[];
}): Promise<RunningMember[]> => {
  const keySources = stores.map(
    (_, index) => `seed:${"00".repeat(31)}${(0xa1 + index).toString(16)}`,
  );
  const identities = await Promise.all(
    keySources.map((source) => loadDaLibp2pIdentity(source)),
  );
  const ports = await Promise.all(stores.map(() => freeLoopbackPort()));
  const multiaddrs = identities.map(
    (identity, index) =>
      `/ip4/127.0.0.1/tcp/${ports[index]!.toString()}/p2p/${identity.peerId}`,
  );
  const topicId = daGossipTopic(
    committee.deploymentFingerprint,
    DaGossipTopic.attestations,
  );
  const members = stores.map((store, index) => {
    const config: Libp2pDaTransportConfig = {
      kind: "libp2p",
      deploymentFingerprint: committee.deploymentFingerprint,
      threshold: 2,
      listenMultiaddrs: [`/ip4/127.0.0.1/tcp/${ports[index]!.toString()}`],
      announceMultiaddrs: [multiaddrs[index]!],
      bootstrapMultiaddrs: multiaddrs.filter((_, peer) => peer !== index),
      gossip: {
        maxGossipMessageBytes: DA_TRANSPORT_LIMITS.maxGossipMessageBytes,
      },
      limits: {
        maxPayloadBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
        maxInlineResponseBytes: DA_TRANSPORT_LIMITS.maxInlineResponseBytes,
        maxChunkBytes: DA_TRANSPORT_LIMITS.maxChunkBytes,
        maxStreamsPerPeer: MAX_STREAMS_PER_PEER,
        requestTimeoutMs: REQUEST_TIMEOUT_MS,
      },
      retentionDays: DA_TRANSPORT_LIMITS.minimumRetentionDays,
      producerPeerIds: [],
      peers: identities.map((identity, peer) => ({
        signerIndex: peer,
        daVkey: committee.validation.committeeKeys[peer]!,
        peerId: identity.peerId,
        multiaddrs: [multiaddrs[peer]!],
        roles: ["committee", "retrieval"],
      })),
    };
    const memberOptions = options[index]!;
    const registry = DaPeerRegistry.fromConfig(config);
    const protocol = new StoreBackedDaAttestationProtocol({
      deploymentFingerprint: committee.deploymentFingerprint,
      localPeerId: identities[index]!.peerId,
      committeeValidation: committee.validation,
      availabilityCommitmentAuthority,
      store,
    });
    const gossipErrors: unknown[] = [];
    let topicSubscribers: () => readonly string[] = () => [];
    const node = new DaLibp2pNode({
      config,
      registry,
      privateKeySource: keySources[index]!,
      requestHandlers: memberOptions.serveAttestations
        ? createDaLibp2pAttestationRequestHandlers({
            deploymentFingerprint: committee.deploymentFingerprint,
            protocol,
            limits: config.limits,
          })
        : new Map(),
      gossipHandlers: memberOptions.ingestGossip
        ? createDaLibp2pAttestationGossipHandlers({
            deploymentFingerprint: committee.deploymentFingerprint,
            registry,
            protocol,
            committeeValidation: committee.validation,
            store,
          })
        : new Map(),
      onGossipMessageError: (error) => gossipErrors.push(error),
      libp2pFactory: async (libp2pOptions) => {
        const runtime = await createLibp2p(libp2pOptions);
        const pubsub = (runtime.services as unknown as GossipSubscribers)
          .pubsub;
        topicSubscribers = () =>
          pubsub.getSubscribers(topicId).map((peer) => peer.toString());
        return runtime as unknown as DaLibp2pRuntimeNode;
      },
    });
    runningNodes.push(node);
    return {
      member: {
        peerId: identities[index]!.peerId,
        node,
        exchange: new DaLibp2pAttestationExchange({
          deploymentFingerprint: committee.deploymentFingerprint,
          localPeerId: identities[index]!.peerId,
          node,
          registry,
          protocol,
          committeeValidation: committee.validation,
          store,
          requestTimeoutMs: REQUEST_TIMEOUT_MS,
        }),
        gossipErrors,
      },
      topicSubscribers: () => topicSubscribers(),
    };
  });
  for (const { member } of members) {
    await member.node.start();
  }
  await vi.waitFor(
    () => {
      for (const [index, { topicSubscribers }] of members.entries()) {
        const others = identities
          .filter((_, peer) => peer !== index)
          .map((identity) => identity.peerId);
        expect([...topicSubscribers()].sort()).toEqual(others.sort());
      }
    },
    { timeout: 20_000, interval: 100 },
  );
  return members.map(({ member }) => member);
};

const signatureRecord = ({
  deploymentFingerprint,
  headerHash,
  header,
  signerIndex,
  signer,
  committeeSignersHash,
  payloadHash,
  commitment,
}: {
  readonly deploymentFingerprint: string;
  readonly headerHash: string;
  readonly header: Header;
  readonly signerIndex: number;
  readonly signer: DaSigner;
  readonly committeeSignersHash: string;
  readonly payloadHash: string;
  readonly commitment: ReturnType<typeof commitmentFor>;
}): DaSignatureRecordV1 => ({
  deploymentFingerprint,
  headerHash,
  signerIndex,
  signatureWitness: signDaAttestation({
    signer,
    signerIndex,
    availabilityCommitment: commitment.commitment,
  }),
  availabilityCommitmentCbor: commitment.commitmentCbor,
  availabilityCommitmentDigest: commitment.commitmentDigest,
  payloadHash,
  committeeSignersHash,
  signedAt: new Date().toISOString(),
  broadcastStatus: "posted",
  source: "local",
  l1ChainPoint: {},
  validation: {
    payloadVersion: Number(SDK.DA_PAYLOAD_VERSION),
    rootsMatch: true,
    stateQueueOutRef: "state-queue#0",
    headerHash,
    rootSummary: rootSummaryFromHeader(header),
    countSummary: {
      withdrawalCount: header.withdrawalCount,
      forcedTransactionCount: header.forcedTransactionCount,
      l2TransactionCount: header.l2TransactionCount,
      depositCount: header.depositCount,
      totalEventCount: header.totalEventCount,
      transitionStepCount: header.transitionStepCount,
      validationTraceCount: header.validationTraceCount,
    },
    l1Header: {
      startTime: header.startTime.toString(),
      endTime: header.endTime.toString(),
      operatorVkey: header.operatorVkey,
      prevHeaderHash: header.prevHeaderHash,
      protocolVersion: header.protocolVersion.toString(),
    },
  },
});

const saveVerifiedPayload = async (
  store: PostgresCommitteeStore,
  {
    deploymentFingerprint,
    headerHash,
    header,
    payloadCbor,
  }: Pick<
    Committee,
    "deploymentFingerprint" | "headerHash" | "header" | "payloadCbor"
  >,
): Promise<void> => {
  await store.upsertStateQueueHeader(
    stateQueueRecord({ deploymentFingerprint, headerHash, header }),
  );
  await store.saveDaPayload({
    deploymentFingerprint,
    headerHash,
    payloadSchemaVersion: 1,
    payloadCborHex: payloadCbor.toString("hex"),
    payloadSha256: computeDaSha256Hash(payloadCbor).toString("hex"),
    sourcePeerId: "fixture",
    fetchedAt: new Date().toISOString(),
    verifiedAt: new Date().toISOString(),
    rootSummary: rootSummaryFromHeader(header),
    validationStatus: "verified",
    conflictStatus: "none",
  } satisfies DaPayloadRecord);
};
