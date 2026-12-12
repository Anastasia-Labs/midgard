import { generateKeyPairSync, randomBytes } from "node:crypto";
import { readdirSync } from "node:fs";
import { join } from "node:path";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  concatDaBlobs,
  DA_GOSSIP_PARAMETERS,
  DaBlobGossipTopic,
  daBlobGossipTopicId,
  type DaEntry,
} from "@al-ft/midgard-core/da-blob";
import {
  decodeDaBlobOffer,
  decodeDaBlockManifest,
} from "@al-ft/midgard-core/da-messages";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import { libp2pNodes } from "@al-ft/midgard-test-support/libp2p-nodes";
import { createTrackedTempDirFactory } from "@al-ft/midgard-test-support/temp-files";
import type { ConnectionGater, PeerId } from "@libp2p/interface";
import { afterEach, expect, vi } from "vitest";

import {
  type DaBlobClient,
  type DaBlobClientBlock,
  type DaBlobClientProof,
  type DaBlobClientTransaction,
  type DaSealedBlockStore,
  startDaBlobClient,
} from "../../src/blob-client.js";
import { DaBlobStore } from "../../src/blob-store.js";
import {
  buildCommitteeCommitment,
  committeeCommitmentHashFromCbor,
  encodeCommitteeCommitmentCbor,
  verifyAndPackCommitteeWitnesses,
} from "../../src/engine/committee-commitment.js";
import type { CommitteeCommitL1Context } from "../../src/ports.js";
import {
  type DaTestMember,
  startDaTestMember,
  startGossipNode,
  untilMesh,
} from "./da-test-member.js";
import { testClock } from "./test-clock.js";

export const FINGERPRINT = Buffer.alloc(28, 0xef);
export const DEPLOYMENT_IDENTITY = "11".repeat(28);
export const GEOMETRY = {
  chunkByteLength: 14_020,
  trancheByteLength: 4 * 1024 * 1024,
  maxTrancheCount: 16,
} as const;
export const TOPICS = {
  offers: daBlobGossipTopicId(FINGERPRINT, DaBlobGossipTopic.blobOffers),
  manifests: daBlobGossipTopicId(FINGERPRINT, DaBlobGossipTopic.blockManifests),
  attestations: daBlobGossipTopicId(
    FINGERPRINT,
    DaBlobGossipTopic.attestations,
  ),
};

export const hex = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("hex");

export const transaction = (byteLength: number): DaBlobClientTransaction => ({
  id: randomBytes(32),
  bytes: randomBytes(byteLength),
});

export const block = (
  transactions: readonly DaBlobClientTransaction[],
  entries: readonly DaEntry[] = [],
): DaBlobClientBlock => ({ header: randomBytes(64), transactions, entries });

export const headerHashOf = (sealed: DaBlobClientBlock): Buffer =>
  computeHash28(sealed.header);

/** Sealed rows in memory. A header is stored once; `landed` holds the hex
 * header hashes the test has marked landed. */
export const memorySealedBlocks = () => {
  const rows = new Map<string, Buffer>();
  const landed = new Set<string>();
  const puts: string[] = [];
  const store: DaSealedBlockStore = {
    get: (headerHash) => Promise.resolve(rows.get(hex(headerHash))),
    put: (headerHash, manifest) => {
      const key = hex(headerHash);
      if (rows.has(key)) {
        return Promise.reject(new Error(`header ${key} is already sealed`));
      }
      rows.set(key, Buffer.from(manifest));
      puts.push(key);
      return Promise.resolve();
    },
    unlanded: () =>
      Promise.resolve(
        [...rows].filter(([key]) => !landed.has(key)).map(([, row]) => row),
      ),
    named: (blobIds) => {
      const names = new Set(
        [...rows.values()].flatMap((row) =>
          decodeDaBlockManifest(row).blobs.map((ref) => hex(ref.blobId)),
        ),
      );
      return Promise.resolve(blobIds.filter((id) => names.has(hex(id))));
    },
  };
  return { store, rows, landed, puts };
};

export type MemorySealedBlocks = ReturnType<typeof memorySealedBlocks>;

/** Each 65-byte witness's signer index, in packed order. */
export const signerIndices = (packed: Uint8Array): number[] =>
  Array.from({ length: packed.length / 65 }, (_, at) => packed[at * 65]!);

/**
 * Starts committee members and the sequencer's client on real libp2p nodes:
 * the members are all connected to one another and the client keeps its
 * own first-hop connections. Everything stops after each test, the client
 * first.
 */
export const daClientRig = () => {
  const startNode = libp2pNodes(DA_TRANSPORT_LIMITS);
  const tempDir = createTrackedTempDirFactory("da-blob-client-");
  const clients: DaBlobClient[] = [];
  afterEach(async () => {
    await Promise.all(clients.splice(0).map((client) => client.stop()));
  });

  const start = async (
    options: {
      readonly size?: number;
      readonly threshold?: number;
      readonly root?: string;
      readonly sealed?: MemorySealedBlocks;
      readonly clientGater?: ConnectionGater;
    } = {},
  ) => {
    const size = options.size ?? 7;
    const threshold = options.threshold ?? 5;
    const keys = Array.from({ length: size }, () =>
      generateKeyPairSync("ed25519"),
    );
    const members: DaTestMember[] = await Promise.all(
      keys.map((key, signerIndex) =>
        startDaTestMember({
          startNode,
          fingerprint: FINGERPRINT,
          deploymentIdentity: DEPLOYMENT_IDENTITY,
          geometry: GEOMETRY,
          signerIndex,
          signingKey: key.privateKey,
        }),
      ),
    );
    // Each pair dials once, spread so that no member takes more than half
    // the others inbound: libp2p refuses a sixth inbound connection from one
    // host within a second, and every node here is on 127.0.0.1.
    await Promise.all(
      members.flatMap((member, at) =>
        members
          .slice(at + 1)
          .map((other, step) =>
            step + 1 <= size / 2
              ? member.node.dial(other.node.getMultiaddrs())
              : other.node.dial(member.node.getMultiaddrs()),
          ),
      ),
    );
    // The committee's mesh is formed before the client comes, as it is on a
    // running committee: every member meshes with enough others that the
    // mesh joins them all.
    await Promise.all(
      members.flatMap((member) =>
        [TOPICS.manifests, TOPICS.attestations].map((topic) =>
          untilMesh(
            member.node.services.pubsub,
            topic,
            members
              .filter((other) => other !== member)
              .map((other) => other.peerId),
            Math.min(DA_GOSSIP_PARAMETERS.meshLow, size - 1),
          ),
        ),
      ),
    );
    const context: CommitteeCommitL1Context = {
      daParamsOutRef: { txHash: "aa".repeat(32), outputIndex: 0 },
      poolOutRef: { txHash: "bb".repeat(32), outputIndex: 1 },
      committeeVkeysHex: keys
        .map((key) =>
          key.publicKey
            .export({ format: "der", type: "spki" })
            .subarray(-32)
            .toString("hex"),
        )
        .join(""),
      daThreshold: threshold,
      poolStatus: "Bonded",
      poolLovelace: 10_000_000n,
      poolFloorLovelace: 2_000_000n,
      daBondLovelace: 5_000_000n,
    };

    const clientNode = await startGossipNode(
      startNode,
      FINGERPRINT,
      options.clientGater,
    );
    const pubsub = clientNode.services.pubsub;
    const root = options.root ?? (await tempDir());
    const sealed = options.sealed ?? memorySealedBlocks();
    const blobStore = new DaBlobStore(root);
    const clock = testClock();
    const publish = pubsub.publish.bind(pubsub);
    /** What the client published, in order, with the names in `pending/`
     * at the moment. */
    const published: {
      readonly topic: string;
      readonly data: Buffer;
      readonly pending: readonly string[];
    }[] = [];
    const onPublish = new Set<() => void>();
    vi.spyOn(pubsub, "publish").mockImplementation((topic, data) => {
      published.push({
        topic,
        data: Buffer.from(data ?? new Uint8Array()),
        pending: (() => {
          try {
            return readdirSync(join(root, "pending"));
          } catch {
            return [];
          }
        })(),
      });
      for (const listener of [...onPublish]) {
        listener();
      }
      return publish(topic, data);
    });
    const publishedOn = (topic: string) =>
      published.filter((message) => message.topic === topic);
    /** Hex ids of the blobs the client has offered, in order. */
    const offered = (): string[] =>
      publishedOn(TOPICS.offers).flatMap((message) =>
        decodeDaBlobOffer(message.data).blobs.map((ref) => hex(ref.blobId)),
      );
    /** Resolves once the client has published `count` messages on `topic`. */
    const untilPublished = (topic: string, count: number) =>
      new Promise<void>((resolve) => {
        const check = () => {
          if (publishedOn(topic).length >= count) {
            onPublish.delete(check);
            resolve();
          }
        };
        onPublish.add(check);
        check();
      });

    /** Calls into the pubsub listeners the client added as it started. */
    let heard = 0;
    const addEventListener = pubsub.addEventListener.bind(pubsub) as (
      type: string,
      listener: (event: Event) => void,
      options: unknown,
    ) => void;
    const listeners = vi
      .spyOn(pubsub, "addEventListener")
      .mockImplementation((type, listener, options) => {
        addEventListener(
          type,
          (event) => {
            heard += 1;
            (listener as (event: Event) => void)(event);
          },
          options,
        );
      });
    const client = await startDaBlobClient({
      node: clientNode,
      deploymentFingerprint: FINGERPRINT,
      deploymentIdentity: DEPLOYMENT_IDENTITY,
      responseGeometry: GEOMETRY,
      members: members.map((member) => ({
        id: member.peerId,
        addresses: member.node.getMultiaddrs(),
        signerIndex: member.signerIndex,
      })),
      readCommitContext: () => Promise.resolve(context),
      blobStore,
      sealedBlocks: sealed.store,
      timer: clock.timer,
    });
    listeners.mockRestore();
    clients.push(client);

    /** Ready first-hop peers, as the client reports them. */
    const ready = () =>
      client
        .health()
        .firstHopPeers.filter((peer) => peer.connected)
        .map((peer) => peer.peerId);

    /**
     * Resolves once every peer in `peers` is a ready first-hop peer. A peer
     * becomes ready on the client's own gossip stream opening, which the
     * peer then sees as the client's subscriptions arriving, or on the
     * client learning the peer's subscriptions; this checks after each.
     */
    const untilReady = (peers: readonly PeerId[]) =>
      new Promise<void>((resolve) => {
        let done = false;
        const check = () => {
          if (
            !done &&
            peers.every((peer) => ready().includes(peer.toString()))
          ) {
            done = true;
            resolve();
          }
        };
        pubsub.addEventListener("subscription-change", check);
        for (const member of members) {
          member.node.services.pubsub.addEventListener(
            "subscription-change",
            check,
          );
        }
        check();
      });

    /** Resolves once each of `peers` meshes the client on the attestation
     * topic, so the attestations it forwards reach the client. */
    const untilMeshed = (peers: readonly DaTestMember[]) =>
      Promise.all(
        peers.map((member) =>
          untilMesh(member.node.services.pubsub, TOPICS.attestations, [
            clientNode.peerId,
          ]),
        ),
      );

    /** The members the client is connected to, in signer order. */
    const firstHop = () =>
      members.filter(
        (member) => clientNode.getConnections(member.peerId).length > 0,
      );

    /** The blobs of a sealed header, in manifest order. */
    const sealedBlobs = async (headerHash: Uint8Array) => {
      const row = sealed.rows.get(hex(headerHash));
      expect(row).toBeDefined();
      return Promise.all(
        decodeDaBlockManifest(row!).blobs.map(async (ref) => {
          const blob = await blobStore.read(ref.blobId);
          expect(blob).toBeDefined();
          return blob!;
        }),
      );
    };

    /** Checks a proof against the committee: the commitment of the sealed
     * blobs, and `threshold` valid witnesses in signer order. */
    const checkProof = async (proof: DaBlobClientProof) => {
      const blobs = await sealedBlobs(Buffer.from(proof.headerHash, "hex"));
      const commitment = buildCommitteeCommitment({
        deploymentIdentity: DEPLOYMENT_IDENTITY,
        headerHash: proof.headerHash,
        payload: concatDaBlobs(blobs),
        responseGeometry: GEOMETRY,
      });
      expect(
        Buffer.from(proof.daCommitment).equals(
          committeeCommitmentHashFromCbor(
            encodeCommitteeCommitmentCbor(commitment),
          ),
        ),
      ).toBe(true);
      const witnesses = Array.from(
        { length: proof.packedWitnesses.length / 65 },
        (_, at) =>
          Buffer.from(proof.packedWitnesses.subarray(at * 65, at * 65 + 65)),
      );
      const checked = await verifyAndPackCommitteeWitnesses({
        commitment,
        committeeVkeysHex: context.committeeVkeysHex,
        witnesses,
      });
      expect(checked.validCount).toBe(threshold);
      expect(checked.packedWitnesses.equals(proof.packedWitnesses)).toBe(true);
      return { blobs, commitment };
    };

    return {
      client,
      clientNode,
      members,
      keys,
      context,
      clock,
      root,
      blobStore,
      sealed,
      published,
      publishedOn,
      offered,
      untilPublished,
      heard: () => heard,
      ready,
      untilReady,
      untilMeshed,
      firstHop,
      sealedBlobs,
      checkProof,
    };
  };

  return { start, startNode, tempDir };
};

export type DaClientRig = Awaited<
  ReturnType<ReturnType<typeof daClientRig>["start"]>
>;
