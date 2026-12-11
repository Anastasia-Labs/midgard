import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { toUnit, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { CONSUMPTION_INDEX_GRACE_MS } from "mg-challenger/tests/support/published-block-actor.is-unanswered-submission";
import { reconcilePublishedDaTargetConsumption } from "mg-challenger/tests/support/published-da-target-consumption";

import type {
  JourneyBlock,
  JourneyFixtureStage,
  JourneySuccessor,
} from "./fixture.js";
import { readKupoUnitConsumptions } from "./kupo-consumption.js";
import {
  fetchJourneyPublicDaPayload,
  readStackJourneyWatcherConfig,
  STACK_PUBLIC_DA_TRAIL_MS,
} from "./public-da-preflight.js";
import type { StackJourneyContext } from "./stack-context.js";
import {
  readStackDaOutcome,
  type StackDaTarget,
} from "./stack-da-publication.js";
import {
  leftQueueDaTarget,
  readStateQueueTail,
  rebuildMergedRootBlock,
} from "./state-queue-root-anchor.js";

const decodeStateQueueNode = (output: UTxO, stateQueuePolicyId: string) =>
  Effect.runPromise(
    Effect.flatMap(
      SDKStateQueue.utxoToStateQueueUTxO(output, stateQueuePolicyId),
      (utxo) => SDK.getStateQueueNodeFromStateQueueDatum(utxo.datum),
    ),
  );

/**
 * A stack journey's producer-path DA: its blocks' payloads published as
 * operator-2's node would, followed through the stack's own committee and
 * L1, and the stack's healthy queue tail read back from public DA.
 */
export const stackJourneyDa = (
  context: StackJourneyContext,
  input: Pick<JourneyFixtureStage, "readConfirmedTransaction" | "onStage">,
) => {
  const { deployment, provider, kupoUrl } = context;
  const { contracts, chain, operatorLucid: lucid } = deployment;
  const nodeUnit = (headerHash: string) =>
    toUnit(
      contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
    );
  /** The stack's state queue: its root's confirmed state and its blocks. */
  const readQueue = async () => {
    const sorted = await Effect.runPromise(
      SDKStateQueue.fetchSortedStateQueueUTxOsProgram(lucid, {
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        stateQueuePolicyId: contracts.stateQueue.policyId,
      }),
    );
    if (sorted[0] === undefined) throw new Error("State queue has no root");
    const { data: root } = await Effect.runPromise(
      SDKStateQueue.getConfirmedStateFromStateQueueDatum(sorted[0].datum),
    );
    const blocks = sorted.flatMap((entry) =>
      entry.datum.key === "Empty"
        ? []
        : [{ headerHash: entry.datum.key.Key.key, utxo: entry.utxo }],
    );
    return { root, blocks };
  };
  const readTarget = async (headerHash: string): Promise<StackDaTarget> => {
    const outputs = await provider.getUtxosWithUnit(
      contracts.stateQueue.spendingScriptAddress,
      nodeUnit(headerHash),
    );
    if (outputs.length > 1)
      throw new Error(`Ambiguous state queue header ${headerHash}`);
    const output = outputs[0];
    // A block attested and merged between polls is still the attested target.
    if (output === undefined)
      return leftQueueDaTarget({
        headerHash,
        root: (await readQueue()).root,
        kupoUrl,
        stateQueue: contracts.stateQueue,
        readConfirmedTransaction: input.readConfirmedTransaction,
      });
    await decodeStateQueueNode(output, contracts.stateQueue.policyId);
    return { kind: "attested", txHash: output.txHash };
  };
  const readRemoval = async (headerHash: string) => {
    const { readConfirmedTransaction } = input;
    if (readConfirmedTransaction === undefined)
      throw new Error(
        `Header ${headerHash} left the state queue, and this session reads no confirmed transactions to authenticate its removal`,
      );
    input.onStage(
      `DA target ${headerHash} removed; authenticating its removal`,
    );
    const unit = nodeUnit(headerHash);
    const deadline = chain.now() + CONSUMPTION_INDEX_GRACE_MS;
    let consumptions = await readKupoUnitConsumptions(kupoUrl, unit);
    while (consumptions.length === 0 && chain.now() <= deadline) {
      await chain.delaySlots(1);
      consumptions = await readKupoUnitConsumptions(kupoUrl, unit);
    }
    return reconcilePublishedDaTargetConsumption({
      headerHash,
      stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
      stateQueuePolicyId: contracts.stateQueue.policyId,
      fraudProofPolicyId: contracts.fraudProof.policyId,
      consumptions,
      readConfirmedTransaction,
      attestationOutputs: [],
      submitted: [],
    });
  };
  const readAttestedTail = async (): Promise<JourneySuccessor> => {
    const { headerHash, header, commitTxHash } = await readStateQueueTail({
      readQueue,
      decodeBlock: async ({ headerHash, utxo }) => ({
        headerHash,
        header: (
          await decodeStateQueueNode(utxo, contracts.stateQueue.policyId)
        ).header,
        commitTxHash: utxo.txHash,
      }),
      mergedRoot: async (root) => ({
        headerHash: root.headerHash,
        ...(await rebuildMergedRootBlock({
          root,
          kupoUrl,
          stateQueue: contracts.stateQueue,
          readConfirmedTransaction: input.readConfirmedTransaction,
        })),
      }),
    });
    const { payloadEnvelopeCbor } = await fetchJourneyPublicDaPayload({
      watcherConfig: await readStackJourneyWatcherConfig(
        context.watcher.processConfigPath,
      ),
      deploymentIdentity: context.release.deploymentIdentity,
      headerHash,
      availability: { waitMs: STACK_PUBLIC_DA_TRAIL_MS },
    });
    return { header, headerHash, payloadEnvelopeCbor, commitTxHash };
  };
  return {
    outcome: (block: JourneyBlock, role: "history" | "fault") =>
      readStackDaOutcome(block.headerHash, role, {
        readTarget: () => readTarget(block.headerHash),
        readRemoval: () => readRemoval(block.headerHash),
      }),
    readAttestedTail,
  };
};
