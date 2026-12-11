/**
 * The DA thread's entry: it builds the sequencer's DA client for a
 * `committee-v1` deployment, gives it the node's pending transactions, and
 * serves the main thread and the commit worker's seal ports
 * (`../da/da-thread.serve.ts`).
 */
import { type MessagePort, parentPort } from "node:worker_threads";

import { closeSharedL1NodeTransports } from "@al-ft/l1-node-transport";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import {
  type DaBlobClient,
  startDaBlobClient,
} from "@al-ft/midgard-da/blob-client";
import { daGossipsubOptions } from "@al-ft/midgard-da/blob-net";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { requireCommitteeMidgardValidators } from "@al-ft/midgard-sdk/core";
import { noise } from "@chainsafe/libp2p-noise";
import { yamux } from "@chainsafe/libp2p-yamux";
import { type GossipSub, gossipsub } from "@libp2p/gossipsub";
import { type Identify, identify } from "@libp2p/identify";
import { peerIdFromString } from "@libp2p/peer-id";
import { tcp } from "@libp2p/tcp";
import { multiaddr } from "@multiformats/multiaddr";
import { Context, Effect, Exit, Layer, Scope } from "effect";
import { createLibp2p, type Libp2p } from "libp2p";

import {
  committeeAvailability,
  makeCommitteeL1ReadPort,
} from "../da/da-backend.js";
import type { DaThreadEnvelope } from "../da/da-thread.messages.js";
import { feedPendingTransactions } from "../da/da-thread.restart-feed.js";
import { serveDaThread } from "../da/da-thread.serve.js";
import { daBlobStoreRoot } from "../da/hardening-config.js";
import { loadAndValidateProducerIdentity } from "../da/libp2p-producer.create-da-libp2p-retained-payload-request-handlers.js";
import { loadDaProducerPublicationManifestFromEnv } from "../da/libp2p-producer.parse-da-producer-publication-manifest.js";
import { BlockManifestsDB } from "../database/index.js";
import { NodeConfig } from "../services/config.make-config.js";
import { Database } from "../services/database.js";
import { FollowerLucidLive } from "../services/l1-adapter.follower.js";
import { Lucid } from "../services/lucid.js";
import {
  ContractDeploymentIdentity,
  FollowerMidgardContractServices,
  MidgardContracts,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";

/** The thread's own Postgres pool, its node config and the deployment's
 * contracts. */
const daThreadServices = (() => {
  const base = Layer.provideMerge(Database.workerLayer, NodeConfig.layer);
  return Layer.mergeAll(
    base,
    Layer.provide(FollowerMidgardContractServices, base),
  );
})();

type DaNodeServices = { identify: Identify; pubsub: GossipSub };

const startDaThread = async (port: MessagePort): Promise<void> => {
  const scope = Effect.runSync(Scope.make());
  let node: Libp2p<DaNodeServices> | undefined;
  let client: DaBlobClient | undefined;
  // The L1 transport's sidecar is a child of this thread: nothing collects
  // its exit once the thread is gone.
  const release = async (): Promise<void> => {
    try {
      await node?.stop();
    } finally {
      try {
        await Effect.runPromise(Scope.close(scope, Exit.void));
      } finally {
        await closeSharedL1NodeTransports();
      }
    }
  };
  try {
    const services = await Effect.runPromise(
      Layer.buildWithScope(daThreadServices, scope),
    );
    const lucid = await Effect.runPromise(
      Layer.buildWithScope(FollowerLucidLive, scope).pipe(
        Effect.provide(services),
        Effect.map((built) => Context.get(built, Lucid)),
      ),
    );
    const config = Context.get(services, NodeConfig);
    const { hubOraclePolicyId, manifest } = Context.get(
      services,
      ContractDeploymentIdentity,
    );
    if (
      hubOraclePolicyId === undefined ||
      manifest?.da.scheme !== "committee-v1"
    ) {
      throw new Error(
        "the DA thread needs a verified committee-v1 deployment manifest",
      );
    }
    const availability = committeeAvailability(manifest.availabilityChallenge);
    const l1Read = makeCommitteeL1ReadPort(
      lucid.api,
      requireCommitteeMidgardValidators(
        Context.get(services, MidgardContracts),
      ),
      availability.parameters,
    );
    const producer = await loadDaProducerPublicationManifestFromEnv(
      process.env,
    );
    const members = producer.committeePeers.map((peer) => ({
      id: peerIdFromString(peer.peerId),
      addresses: peer.multiaddrs.map((address) => multiaddr(address)),
      signerIndex: peer.signerIndex,
    }));
    const identity = await loadAndValidateProducerIdentity(producer);
    node = await createLibp2p<DaNodeServices>({
      privateKey: identity.privateKey,
      transports: [tcp()],
      connectionEncrypters: [noise()],
      streamMuxers: [
        yamux({
          maxInboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
          maxOutboundStreams: DA_TRANSPORT_LIMITS.maxStreamsPerPeer,
          maxMessageSize: DA_TRANSPORT_LIMITS.maxChunkBytes,
        }),
      ],
      services: {
        identify: identify(),
        pubsub: gossipsub(daGossipsubOptions(producer.deploymentFingerprint)),
      },
    });
    client = await startDaBlobClient({
      node,
      deploymentFingerprint: Buffer.from(producer.deploymentFingerprint, "hex"),
      deploymentIdentity: hubOraclePolicyId,
      responseGeometry: availability.responseGeometry,
      members,
      readCommitContext: l1Read.readCommitContext,
      blobStore: new DaBlobStore(daBlobStoreRoot(config)),
      sealedBlocks: BlockManifestsDB.sealedBlockStore(services),
    });
    await serveDaThread(
      port,
      client,
      (accept) =>
        Effect.runPromise(
          feedPendingTransactions(
            accept,
            config.MEMPOOL_RETRIEVE_PAGE_SIZE,
          ).pipe(Effect.provide(services)),
        ),
      release,
    );
  } catch (error) {
    // The start failure, not a failed clean-up, is what the main thread is
    // told.
    await client?.stop().catch(() => undefined);
    await release().catch(() => undefined);
    const failure: DaThreadEnvelope = {
      type: "start_failed",
      message: error instanceof Error ? error.message : String(error),
    };
    port.postMessage(failure);
    port.close();
  }
};

if (parentPort !== null) {
  void startDaThread(parentPort);
}
