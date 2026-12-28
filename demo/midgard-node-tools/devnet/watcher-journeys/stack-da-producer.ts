import { mkdtemp, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import type { DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import type { DaCommitProof } from "@al-ft/midgard-da";
import {
  daBlobClientCommitProof,
  startDaBlobClient,
} from "@al-ft/midgard-da/blob-client";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import {
  committeeAvailability,
  createDaBlobProducerNode,
  daBlobProducerMembers,
  makeCommitteeL1ReadPort,
} from "mg-sequencer/da/da-backend";
import {
  type DaProducerPublicationManifest,
  parseDaProducerPublicationManifest,
} from "mg-sequencer/da/libp2p-producer";

import type { JourneyBlock } from "./fixture.js";
import type { OperatorPause } from "./operator-pause.js";

/** What a commit proof reads of the stack's deployment. */
export type StackCommitDeployment = Readonly<{
  manifest: Pick<DeploymentManifest, "da" | "availabilityChallenge">;
  contracts: SDKCore.MidgardValidators;
  /** Operator-2's L1 view, which reads the DA params and the bond pool. */
  operatorLucid: LucidEvolution;
}>;

/**
 * The drill's producer publication manifest: the stack's own host producer
 * manifest (the committee peers, threshold and limits) with operator-2's
 * libp2p key in place of our node's. The stack wrote that manifest for our
 * node, so its announce addresses name our node's peer id; the producer
 * transport opens only with its own peer id among them, so each one names
 * operator-2's instead. A dial-only transport never listens on or announces
 * them. Refuses our node's own peer id, whose second live connection would
 * endanger our node's DA publishing, and a manifest whose announce addresses
 * are not our node's. Keys are named by their variables only; their values
 * are secrets.
 */
export const readStackDaProducerManifest = async (input: {
  manifestPath: string;
  operatorKey: { name: string; source: string };
  honestProducerKey: { name: string; source: string };
}): Promise<DaProducerPublicationManifest> => {
  const peerIdOf = async ({
    name,
    source,
  }: {
    name: string;
    source: string;
  }) => {
    try {
      return (await loadDaLibp2pIdentity(source)).peerId;
    } catch {
      throw new Error(`${name} is not a libp2p private key source`);
    }
  };
  const operatorPeerId = await peerIdOf(input.operatorKey);
  const honestPeerId = await peerIdOf(input.honestProducerKey);
  if (operatorPeerId === honestPeerId)
    throw new Error(
      `${input.operatorKey.name} is our node's own DA producer identity (${input.honestProducerKey.name}); use operator-2's`,
    );
  const ours = parseDaProducerPublicationManifest(
    JSON.parse(await readFile(input.manifestPath, "utf8")),
    { DA_LIBP2P_PRIVATE_KEY_SOURCE: input.operatorKey.source },
  );
  const ourSuffix = `/p2p/${honestPeerId}`;
  const announceMultiaddrs = ours.announceMultiaddrs.map((address) => {
    if (!address.endsWith(ourSuffix))
      throw new Error(
        `${input.manifestPath} announces ${address}, which is not our node's producer (${input.honestProducerKey.name})`,
      );
    return `${address.slice(0, -ourSuffix.length)}/p2p/${operatorPeerId}`;
  });
  if (announceMultiaddrs.length === 0)
    throw new Error(
      `${input.manifestPath} announces no address for our node's producer (${input.honestProducerKey.name})`,
    );
  return { ...ours, announceMultiaddrs };
};

type StackCommitBlock = Pick<JourneyBlock, "header" | "headerHash"> & {
  readonly payloadEnvelopeCbor: Uint8Array;
};

/**
 * The drill has already cut its block and must use those exact bytes. Give
 * the sequencer client the same manifest and files as a resumed seal would
 * find. The journey checkpoint holds the bytes across attempts.
 */
const sealStackBlock = async (
  block: StackCommitBlock,
  deployment: StackCommitDeployment,
  manifest: DaProducerPublicationManifest,
): Promise<DaCommitProof> => {
  if (deployment.manifest.da.scheme !== "committee-v1")
    throw new Error("Operator-2 requires a committee deployment");
  const header = SDKCore.encodeHeaderCbor(block.header);
  const hash = computeHash28(header);
  if (hash.toString("hex") !== block.headerHash)
    throw new Error("The staged DA header does not match its hash");
  const deploymentFingerprint = Buffer.from(
    manifest.deploymentFingerprint,
    "hex",
  );
  const availability = committeeAvailability(
    deployment.manifest.availabilityChallenge,
  );
  const l1 = makeCommitteeL1ReadPort(
    deployment.operatorLucid,
    SDKCore.requireCommitteeMidgardValidators(deployment.contracts),
    availability.parameters,
  );
  const directory = await mkdtemp(join(tmpdir(), "midgard-journey-da-"));
  try {
    const blobStore = new DaBlobStore(directory);
    const blobs = [];
    for (const bytes of splitDaBlockBytes(block.payloadEnvelopeCbor)) {
      const blobId = daBlobId(bytes);
      await blobStore.writePending(blobId, bytes);
      await blobStore.move(blobId);
      blobs.push({ blobId, byteLength: bytes.length });
    }
    const sealed = encodeDaBlockManifest({
      deploymentFingerprint,
      header,
      blobs,
    });
    const node = await createDaBlobProducerNode(manifest);
    try {
      const client = await startDaBlobClient({
        node,
        deploymentFingerprint,
        deploymentIdentity: deployment.contracts.hubOracle.policyId,
        responseGeometry: availability.responseGeometry,
        readCommitContext: l1.readCommitContext,
        members: daBlobProducerMembers(manifest),
        blobStore,
        sealedBlocks: {
          get: async (key) => (hash.equals(key) ? sealed : undefined),
          put: async () => {
            throw new Error("The journey block is already sealed");
          },
          named: async () => [],
          unlanded: async () => [
            { manifest: sealed, blockTimeMs: Number(block.header.endTime) },
          ],
        },
      });
      try {
        return daBlobClientCommitProof(
          await client.seal({
            header,
            blockTimeMs: Number(block.header.endTime),
            transactions: [],
            entries: [],
          }),
          deployment.contracts.daVerifier.withdrawalScriptHash,
        );
      } finally {
        await client.stop();
      }
    } finally {
      await node.stop();
    }
  } finally {
    await rm(directory, { recursive: true, force: true });
  }
};

/** A session must hold operator-2 stopped before using its producer identity. */
export const stackDaProducer = (
  manifest: DaProducerPublicationManifest,
  seal = sealStackBlock,
) => {
  let hold: Pick<OperatorPause, "assertStopped"> | undefined;
  const proveStopped = async () => {
    try {
      if (hold === undefined)
        throw new Error("no session holds operator-2's node");
      await hold.assertStopped();
    } catch (cause) {
      throw new Error(
        `Operator-2's node is not proven stopped; refusing to publish as operator-2's DA producer: ${cause instanceof Error ? cause.message : String(cause)}`,
        { cause },
      );
    }
  };
  return Object.freeze({
    manifest,
    guard: (value: Pick<OperatorPause, "assertStopped">) => {
      hold = value;
    },
    commitProof: async (
      block: StackCommitBlock,
      deployment: StackCommitDeployment,
    ) => {
      await proveStopped();
      return seal(block, deployment, manifest);
    },
  });
};

/** The producer manifest the stack writes for a node publishing from the host. */
export const stackDaProducerManifestPath = (stackRunDirectory: string) =>
  join(stackRunDirectory, "services/producer-host.json");
