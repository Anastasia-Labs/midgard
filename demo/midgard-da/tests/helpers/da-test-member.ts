import { type KeyObject, sign } from "node:crypto";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import {
  DaBlobGossipTopic,
  daBlobGossipTopicId,
} from "@al-ft/midgard-core/da-blob";
import {
  buildDaCommitmentV1,
  type DaCommitmentV1Geometry,
} from "@al-ft/midgard-core/da-commitment";
import {
  decodeDaBlockProposal,
  encodeDaBlockAttestation,
} from "@al-ft/midgard-core/da-messages";
import type { libp2pNodes } from "@al-ft/midgard-test-support/libp2p-nodes";
import { type GossipSub, gossipsub } from "@libp2p/gossipsub";
import { identify } from "@libp2p/identify";
import type { Connection, ConnectionGater, PeerId } from "@libp2p/interface";

import {
  type DaBlobHaveSender,
  daGossipsubOptions,
  hangUpOnLostGossipStream,
  openDaBlobHaveSender,
  requestDaBlob,
  serveDaBlobById,
  serveDaBlobHave,
} from "../../src/blob-net.js";
import { committeeAttestationMessage } from "../../src/engine/committee-commitment.js";

/** The steps a test can delay or switch off on one member. */
export type DaTestMemberStep = "request" | "announce" | "attest";

const hex = (bytes: Uint8Array): string => Buffer.from(bytes).toString("hex");

/** A started node with the DA gossip options, as a committee member's. */
export const startGossipNode = (
  startNode: ReturnType<typeof libp2pNodes>,
  fingerprint: Uint8Array,
  connectionGater?: ConnectionGater,
) =>
  startNode<{
    identify: ReturnType<ReturnType<typeof identify>>;
    pubsub: GossipSub;
  }>({
    ...(connectionGater === undefined ? {} : { connectionGater }),
    services: {
      identify: identify(),
      pubsub: gossipsub(daGossipsubOptions(fingerprint)),
    },
  });

/** Gossipsub's mesh, which its exported type does not declare. */
type MeshView = { getMeshPeers(topic: string): string[] };

/**
 * Resolves once `pubsub`'s mesh on `topic` holds `count` of `peers`, checked
 * on each graft and heartbeat, the only times the mesh grows. Gossipsub
 * forwards a message only to its mesh, and a peer grafted later is not sent
 * what was forwarded before.
 */
export const untilMesh = (
  pubsub: GossipSub,
  topic: string,
  peers: readonly PeerId[],
  count = peers.length,
) =>
  new Promise<void>((resolve) => {
    const check = () => {
      const mesh = new Set((pubsub as unknown as MeshView).getMeshPeers(topic));
      if (peers.filter((peer) => mesh.has(peer.toString())).length >= count) {
        pubsub.removeEventListener("gossipsub:graft", check);
        pubsub.removeEventListener("gossipsub:heartbeat", check);
        resolve();
      }
    };
    pubsub.addEventListener("gossipsub:graft", check);
    pubsub.addEventListener("gossipsub:heartbeat", check);
    check();
  });

/**
 * A committee member reduced to what the sequencer's client meets: it
 * requests a blob from the first peer that announced it, announces each blob
 * it fetched to every connected peer that did not announce it, and signs a
 * manifest once it holds every blob the manifest names, again each time the
 * manifest reaches it. It checks no entries.
 *
 * Each step can be held, queuing what it would do until released, or
 * switched off, dropping it.
 */
export const startDaTestMember = async (input: {
  readonly startNode: ReturnType<typeof libp2pNodes>;
  readonly fingerprint: Buffer;
  readonly deploymentIdentity: string;
  readonly geometry: DaCommitmentV1Geometry;
  readonly signerIndex: number;
  readonly signingKey: KeyObject;
}) => {
  const { fingerprint } = input;
  const node = await startGossipNode(input.startNode, fingerprint);
  hangUpOnLostGossipStream(node);
  const pubsub = node.services.pubsub;
  const topics = {
    offers: daBlobGossipTopicId(fingerprint, DaBlobGossipTopic.blobOffers),
    manifests: daBlobGossipTopicId(
      fingerprint,
      DaBlobGossipTopic.blockManifests,
    ),
    attestations: daBlobGossipTopicId(
      fingerprint,
      DaBlobGossipTopic.attestations,
    ),
  };
  for (const topic of Object.values(topics)) {
    pubsub.subscribe(topic);
  }

  const held = new Map<string, Buffer>();
  const announcers = new Map<string, PeerId[]>();
  const requesting = new Set<string>();
  const manifests = new Map<string, ReturnType<typeof decodeDaBlockProposal>>();
  const signing = new Set<string>();
  const signed = new Map<
    string,
    { readonly blockTimeMs: bigint; readonly attestation: Buffer }
  >();
  const senders = new Map<string, DaBlobHaveSender>();
  const fetchedBytes = new Map<string, number>();
  const announcedBy = new Map<string, string[]>();
  const watchers = new Set<() => void>();
  const changed = () => {
    for (const watcher of [...watchers]) {
      watcher();
    }
  };

  const modes: Record<DaTestMemberStep, "on" | "held" | "off"> = {
    request: "on",
    announce: "on",
    attest: "on",
  };
  const queued: Record<DaTestMemberStep, (() => void)[]> = {
    request: [],
    announce: [],
    attest: [],
  };
  const run = (step: DaTestMemberStep, action: () => void) => {
    if (modes[step] === "on") {
      action();
    } else if (modes[step] === "held") {
      queued[step].push(action);
    }
  };

  const publish = (topic: string, bytes: Uint8Array) =>
    pubsub.publish(topic, bytes).catch(() => undefined);

  const attest = (
    key: string,
    manifest: ReturnType<typeof decodeDaBlockProposal>,
    blobs: Buffer[],
  ) => {
    const { commitment } = buildDaCommitmentV1({
      deploymentIdentity: input.deploymentIdentity,
      headerHash: key,
      blobs,
      geometry: input.geometry,
    });
    const attestation = encodeDaBlockAttestation({
      headerHash: computeHash28(manifest.header),
      signerIndex: input.signerIndex,
      signature: sign(
        null,
        committeeAttestationMessage(commitment, manifest.blockTimeMs),
        input.signingKey,
      ),
    });
    signed.set(key, { blockTimeMs: manifest.blockTimeMs, attestation });
    void publish(topics.attestations, attestation);
    changed();
  };

  const signWhatIsHeld = () => {
    for (const [key, manifest] of manifests) {
      const blobs = manifest.blobs.map((ref) => held.get(hex(ref.blobId)));
      if (signing.has(key) || blobs.some((blob) => blob === undefined)) {
        continue;
      }
      signing.add(key);
      run("attest", () => {
        attest(key, manifest, blobs as Buffer[]);
      });
    }
  };

  const senderOn = (connection: Connection) => {
    let sender = senders.get(connection.id);
    if (sender === undefined) {
      sender = openDaBlobHaveSender(connection, fingerprint);
      senders.set(connection.id, sender);
    }
    return sender;
  };

  const announce = (id: string) => {
    const told = new Set((announcers.get(id) ?? []).map(String));
    for (const connection of node.getConnections()) {
      if (!told.has(connection.remotePeer.toString())) {
        senderOn(connection).announce([Buffer.from(id, "hex")]);
      }
    }
  };

  const fetchFrom = async (id: string, peer: PeerId) => {
    const connection = node.getConnections(peer)[0];
    const response =
      connection === undefined
        ? undefined
        : await requestDaBlob(
            connection,
            fingerprint,
            Buffer.from(id, "hex"),
            new AbortController().signal,
          ).catch(() => undefined);
    requesting.delete(id);
    if (response?.status !== "found") {
      announcers.set(
        id,
        (announcers.get(id) ?? []).filter((other) => !other.equals(peer)),
      );
      fetch(id);
      return;
    }
    held.set(id, response.blob);
    const from = peer.toString();
    fetchedBytes.set(
      from,
      (fetchedBytes.get(from) ?? 0) + response.blob.length,
    );
    run("announce", () => {
      announce(id);
    });
    signWhatIsHeld();
    changed();
  };

  const fetch = (id: string) => {
    const peer = announcers.get(id)?.[0];
    if (held.has(id) || requesting.has(id) || peer === undefined) {
      return;
    }
    requesting.add(id);
    run("request", () => {
      void fetchFrom(id, peer);
    });
  };

  await Promise.all([
    serveDaBlobById(node, fingerprint, (blobId) =>
      Promise.resolve(held.get(hex(blobId))),
    ),
    serveDaBlobHave(node, fingerprint, (peer, blobIds) => {
      const from = peer.toString();
      for (const blobId of blobIds) {
        const id = hex(blobId);
        announcedBy.set(from, [...(announcedBy.get(from) ?? []), id]);
        const list = announcers.get(id) ?? [];
        if (!list.some((other) => other.equals(peer))) {
          announcers.set(id, [...list, peer]);
        }
        fetch(id);
      }
      changed();
    }),
  ]);

  pubsub.addEventListener("message", (event) => {
    if (event.detail.topic !== topics.manifests) {
      return;
    }
    const manifest = decodeDaBlockProposal(event.detail.data);
    const key = hex(computeHash28(manifest.header));
    manifests.set(key, manifest);
    const cached = signed.get(key);
    if (cached === undefined || cached.blockTimeMs !== manifest.blockTimeMs) {
      if (cached !== undefined) {
        signing.delete(key);
      }
      signWhatIsHeld();
    } else {
      void publish(topics.attestations, cached.attestation);
    }
    changed();
  });

  /** Resolves once `ready` holds, checked after every change. */
  const until = (ready: () => boolean) =>
    new Promise<void>((resolve) => {
      const check = () => {
        if (ready()) {
          watchers.delete(check);
          resolve();
        }
      };
      watchers.add(check);
      check();
    });

  return {
    node,
    peerId: node.peerId,
    signerIndex: input.signerIndex,
    topics,
    /** Queues what the step would do until `release`. */
    hold(step: DaTestMemberStep): void {
      modes[step] = "held";
    },
    /** Does what was queued, and from now on runs the step at once. */
    release(step: DaTestMemberStep): void {
      modes[step] = "on";
      for (const action of queued[step].splice(0)) {
        action();
      }
    },
    /** Drops what was queued, and the step from now on. */
    off(step: DaTestMemberStep): void {
      modes[step] = "off";
      queued[step] = [];
    },
    holds: (blobId: Uint8Array): boolean => held.has(hex(blobId)),
    untilHolds: (blobIds: readonly Uint8Array[]) =>
      until(() => blobIds.every((blobId) => held.has(hex(blobId)))),
    /** Blob bytes this member fetched from `peer`. */
    fetchedFrom: (peer: PeerId): number =>
      fetchedBytes.get(peer.toString()) ?? 0,
    /** Hex ids `peer` announced to this member, in the order it did. */
    announcedBy: (peer: PeerId): readonly string[] =>
      announcedBy.get(peer.toString()) ?? [],
    signed: (headerHash: Uint8Array): boolean => signed.has(hex(headerHash)),
    until,
  };
};

export type DaTestMember = Awaited<ReturnType<typeof startDaTestMember>>;
