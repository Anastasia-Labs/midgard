/**
 * The DA thread's entry: it builds the sequencer's DA client for a
 * `committee-v1` deployment and
 * serves the main thread and the commit worker's seal ports
 * (`../da/da-thread.serve.ts`).
 */
import { type MessagePort, parentPort } from "node:worker_threads";

import { closeSharedL1NodeTransports } from "@al-ft/l1-node-transport";
import {
  type DaBlobClient,
  startDaBlobClient,
} from "@al-ft/midgard-da/blob-client";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { DaBlobRetainedDaSource } from "@al-ft/midgard-fault-proofs/transition-trace/fetch";
import { requireCommitteeMidgardValidators } from "@al-ft/midgard-sdk/core";
import { Context, Effect, Exit, Layer, Scope } from "effect";

import {
  createDaBlobProducerNode,
  daBlobProducerMembers,
} from "../da/blob-producer-node.js";
import {
  committeeAvailability,
  makeCommitteeL1ReadPort,
} from "../da/da-backend.js";
import { createDaCommitteeFetch } from "../da/da-thread.fetch.js";
import type { DaThreadEnvelope } from "../da/da-thread.messages.js";
import { serveDaThread } from "../da/da-thread.serve.js";
import { daBlobStoreRoot } from "../da/hardening-config.js";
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

const startDaThread = async (port: MessagePort): Promise<void> => {
  const scope = Effect.runSync(Scope.make());
  let node: Awaited<ReturnType<typeof createDaBlobProducerNode>> | undefined;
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
    if (producer.deploymentFingerprint !== hubOraclePolicyId) {
      throw new Error("the DA producer belongs to a different deployment");
    }
    const members = daBlobProducerMembers(producer);
    node = await createDaBlobProducerNode(producer);
    client = await startDaBlobClient({
      node,
      deploymentFingerprint: Buffer.from(producer.deploymentFingerprint, "hex"),
      deploymentIdentity: hubOraclePolicyId,
      responseGeometry: availability.responseGeometry,
      members,
      readCommitContext: l1Read.readCommitContext,
      blobStore: new DaBlobStore(daBlobStoreRoot(config)),
      sealedBlocks: BlockManifestsDB.sealedBlockStore(services, (slot) =>
        lucid.api.slotToUnixTime(slot),
      ),
    });
    const network = node;
    const reader = new DaBlobRetainedDaSource({
      deploymentFingerprint: producer.deploymentFingerprint,
      peers: producer.committeePeers,
      connect: async ({ peerId }, signal) => {
        const member = members.find(({ id }) => id.toString() === peerId);
        if (member === undefined) throw new Error("unknown DA member");
        return network.dial([...member.addresses], { signal });
      },
    });
    await serveDaThread(port, client, release, createDaCommitteeFetch(reader));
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
