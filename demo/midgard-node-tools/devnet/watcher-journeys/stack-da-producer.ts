import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { loadDaLibp2pIdentity } from "@al-ft/midgard-core/da-libp2p-identity";
import type { DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import type { DaCommitProof } from "@al-ft/midgard-da";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/da";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { makeCommitteeDaPublisher } from "mg-sequencer/da/da-backend";
import {
  createDaLibp2pProducerTransport,
  type DaProducerPublicationManifest,
  type DaProducerPublicationReport,
  type DaProducerTransport,
  parseDaProducerPublicationManifest,
  publishDaPayloadInsert,
} from "mg-sequencer/da/libp2p-producer";
import type { DaPayloadsDB } from "mg-sequencer/database/index";

import type { JourneyBlock } from "./fixture.js";
import type { OperatorPause } from "./operator-pause.js";

/** What a commit proof reads of the stack's deployment. */
export type StackCommitDeployment = Readonly<{
  manifest: Pick<DeploymentManifest, "da" | "availabilityChallenge">;
  contracts: SDKCore.MidgardValidators;
  /** Operator-2's L1 view, which reads the DA params and the bond pool. */
  operatorLucid: LucidEvolution;
}>;

/** The producer's publication row for a block, exactly as a node stores it. */
export const stackDaPayloadInsert = (
  block: JourneyBlock,
): DaPayloadsDB.InsertInput => {
  const { header } = block;
  const payload = Buffer.from(block.payloadEnvelopeCbor);
  return {
    header_hash: Buffer.from(block.headerHash, "hex"),
    consensus_profile_id: MIDGARD_CONSENSUS_PROFILE.profileId,
    version: 1,
    payload_cbor: payload,
    payload_sha256: Buffer.from(SDK.daPayloadHashHex(payload), "hex"),
    utxos_root: header.utxosRoot,
    forced_transactions_root: header.forcedTransactionsRoot,
    transactions_root: header.transactionsRoot,
    deposits_root: header.depositsRoot,
    withdrawals_root: header.withdrawalsRoot,
    transition_trace_root: header.transitionTraceRoot,
    event_to_step_root: header.eventToStepRoot,
    validation_traces_root: header.validationTracesRoot,
    withdrawal_count: header.withdrawalCount,
    forced_transaction_count: header.forcedTransactionCount,
    l2_transaction_count: header.l2TransactionCount,
    deposit_count: header.depositCount,
    total_event_count: header.totalEventCount,
    transition_step_count: header.transitionStepCount,
    validation_trace_count: header.validationTraceCount,
    block_start_time: new Date(Number(header.startTime)),
    block_end_time: new Date(Number(header.endTime)),
    // A header commit's validity ends at its end time, which binds block_time.
    block_time: new Date(Number(header.endTime)),
  };
};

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

/** One publication through a fresh dial-only producer transport. */
export const stackDaProducerPublisher =
  (
    manifest: DaProducerPublicationManifest,
    openTransport: (
      manifest: DaProducerPublicationManifest,
    ) => Promise<DaProducerTransport> = (value) =>
      createDaLibp2pProducerTransport(value, { mode: "dial-only" }),
  ) =>
  async (
    insert: DaPayloadsDB.InsertInput,
  ): Promise<DaProducerPublicationReport> => {
    const transport = await openTransport(manifest);
    try {
      return await publishDaPayloadInsert({ insert, manifest, transport });
    } finally {
      await transport.close?.();
    }
  };

/**
 * Operator-2's DA producer: its publication manifest, and its publications
 * through fresh dial-only transports. The drill publishes with operator-2's
 * producer key only while it holds operator-2's node stopped: every
 * publication first proves it with the hold a session installs (`guard`), and
 * one without a hold, or whose proof fails, is refused before any transport
 * opens.
 */
export const stackDaProducer = (
  manifest: DaProducerPublicationManifest,
  openTransport: (
    manifest: DaProducerPublicationManifest,
  ) => Promise<DaProducerTransport> = (value) =>
    createDaLibp2pProducerTransport(value, { mode: "dial-only" }),
) => {
  const publishOnce = stackDaProducerPublisher(manifest, openTransport);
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
    publish: async (insert: DaPayloadsDB.InsertInput) => {
      await proveStopped();
      return await publishOnce(insert);
    },
    /**
     * A block's commit proof from the stack's committee: its payload
     * submitted through the node's own committee publisher, over a fresh
     * dial-only transport, as operator-2's node submits it before a commit.
     */
    commitProof: async (
      block: Readonly<{ headerHash: string; payloadEnvelopeCbor: Uint8Array }>,
      deployment: StackCommitDeployment,
    ): Promise<DaCommitProof> => {
      await proveStopped();
      const { da, availabilityChallenge } = deployment.manifest;
      if (da.scheme !== "committee-v1")
        throw new Error(
          `The stack's DA scheme is ${da.scheme}; operator-2's commit proof is taken from a committee`,
        );
      const transport = await openTransport(manifest);
      try {
        return await makeCommitteeDaPublisher({
          deploymentIdentity: deployment.contracts.hubOracle.policyId,
          contracts: deployment.contracts,
          availabilityChallenge,
          maxEnvelopeBytes: da.transportProfile.limits.maxPayloadBytes,
          producerManifest: manifest,
          transport,
          lucid: deployment.operatorLucid,
        }).publish({
          headerHash: block.headerHash,
          payloadEnvelopeCbor: Buffer.from(block.payloadEnvelopeCbor),
        });
      } finally {
        await transport.close?.();
      }
    },
  });
};

/** The producer manifest the stack writes for a node publishing from the host. */
export const stackDaProducerManifestPath = (stackRunDirectory: string) =>
  join(stackRunDirectory, "services/producer-host.json");
