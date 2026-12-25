import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { parseContractDeploymentInfo } from "@al-ft/midgard-fault-proofs/inspect-contracts";
import { createLocalStateQueueMutationLeaseCoordinator } from "@al-ft/midgard-fault-proofs/remove-fraudulent-block";
import type {
  BlockReplayMaterial,
  ReplayedBlock,
} from "@al-ft/midgard-fault-proofs/replayed-ledger";
import type { ResolvedProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { syntheticEmulatorPoint } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import {
  applyFamilyApplicationRecord,
  type FamilyApplicationRecord,
  type FamilyApplicationWorkflowIdentity,
} from "@al-ft/midgard-fault-proofs/workflow/family-application";
import { FAMILY_APPLICATION_REGISTRY } from "@al-ft/midgard-fault-proofs/workflow/family-application-registry";
import { authenticatedStateQueueObservationDigest } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";
import type { FraudProofL1Source } from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import {
  createFraudProofWorkflowRegistry,
  type FraudProofFamilyWorkflowAdapter,
  type FraudProofWorkflowTerminalVerifier,
  runDaHashPreimageWorkflowFromCommittedLeaves,
} from "@al-ft/midgard-fault-proofs/workflow/orchestrator";
import type { FraudProofReleaseFinalityAuthority } from "@al-ft/midgard-fault-proofs/workflow/release-finality-policy";
import {
  createWorkflowObjectiveWallet,
  createWorkflowRun,
} from "@al-ft/midgard-fault-proofs/workflow/workflow-run";
import { watcherSha256CanonicalJson } from "@al-ft/midgard-replica/canonical-json";
import { watcherReplayMaterial } from "@al-ft/midgard-replica/l1-follower";
import {
  unsafeAdmitWatcherStateQueueObservationForReplayTest,
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Data, Lucid, type Provider, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { productionDependencies } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import type { WatcherProofMaterialsViews } from "../../src/fault-proofs/proof-materials-views.js";
import type { VerifiedWatcherDeploymentAuthority } from "../../src/runtime/deployment-authority.js";
import { watcherDeploymentProtocolScriptAuthority } from "../../src/runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";

export { driveWatcherFaultProof } from "./adversarial-fuzz.emulator-host.restart.js";

export type CachedDaBinding = Readonly<{
  readonly daCommitment: string;
  readonly availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
}>;

export type BuiltStateQueueObservations = Readonly<{
  readonly stateQueueObservation: WatcherAuthenticatedStateQueueObservation;
  readonly header: WatcherStateQueueHeaderObservation;
  readonly predecessor: WatcherStateQueueHeaderObservation | undefined;
  readonly observation: SDKFraudProof.AuthenticatedStateQueueHeaderObservation;
  readonly authenticatedObservationDigest: string;
  readonly daBindingsByHeaderHash: ReadonlyMap<string, CachedDaBinding>;
}>;

export const buildStateQueueObservations = async ({
  deployment,
  deploymentAuthority,
  targetHeaderHash,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly deploymentAuthority: VerifiedWatcherDeploymentAuthority;
  readonly targetHeaderHash: string;
}>): Promise<BuiltStateQueueObservations> => {
  const { contracts, emulator, operatorLucid } = deployment;
  const sorted = await Effect.runPromise(
    SDKStateQueue.fetchSortedStateQueueUTxOsProgram(operatorLucid, {
      stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
      stateQueuePolicyId: contracts.stateQueue.policyId,
    }),
  );
  const root = sorted[0];
  if (root === undefined || root.datum.key !== "Empty") {
    throw new Error("State queue root missing on emulator");
  }
  const tip = syntheticEmulatorPoint(emulator.blockHeight, emulator.slot);
  const requiredDepth = DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth;
  const daBindingsByHeaderHash = new Map<string, CachedDaBinding>();
  const finalizedHeaders: WatcherStateQueueHeaderObservation[] = [];
  let targetHeaderData: SDK.Header | undefined;
  let targetConfirmations = requiredDepth;

  for (const node of sorted.slice(1)) {
    if (node.datum.key === "Empty") {
      throw new Error("Unexpected extra root node in sorted state queue");
    }
    const headerHash = node.datum.key.Key.key;
    const stateQueueNode = Data.castFrom(node.datum.data, SDK.StateQueueNode);
    daBindingsByHeaderHash.set(headerHash, {
      daCommitment: stateQueueNode.da_commitment,
      availabilityChallenge: stateQueueNode.availability_challenge,
    });
    const status = await emulator.getTransactionStatus(node.utxo.txHash);
    const confirmations =
      status.status === "confirmed" &&
      status.confirmation.confirmations !== undefined
        ? Math.max(status.confirmation.confirmations, requiredDepth)
        : requiredDepth;
    if (headerHash === targetHeaderHash) {
      targetHeaderData = stateQueueNode.header;
      targetConfirmations = confirmations;
    }
    finalizedHeaders.push({
      headerHash,
      headerCborHex: Data.to(stateQueueNode.header, SDK.Header),
      stateQueueNodeCborHex: Data.to(stateQueueNode, SDK.StateQueueNode),
      linkedListDatumCborHex: node.utxo.datum!,
      daCommitment: stateQueueNode.da_commitment,
      availabilityChallenge: stateQueueNode.availability_challenge,
      queueOutRef: `${node.utxo.txHash}#${node.utxo.outputIndex.toString()}`,
      nextHeaderHash:
        node.datum.next === "Empty" ? null : node.datum.next.Key.key,
      observedTransactionHash: node.utxo.txHash,
      observedBlockHash: tip.blockHash,
      observedSlot: tip.slot,
      observedBlockNo: tip.blockNo,
      observedChainPointId: tip.pointId,
      finalityDepth: confirmations.toString(),
    });
  }

  const protocolAuthority = watcherDeploymentProtocolScriptAuthority(
    deploymentAuthority.deploymentIdentity,
  );
  const canonical = {
    schemaVersion: "midgard-watcher-production-state-queue-observation-v1",
    protocolScriptAuthorityDigest: protocolAuthority.authorityDigest,
    stateQueuePolicyId: contracts.stateQueue.policyId,
    hubOraclePolicyId: contracts.hubOracle.policyId,
    nativePoint: {
      blockHash: tip.blockHash,
      parentBlockHash: null,
      slot: tip.slot,
      blockNo: tip.blockNo,
      chainPointId: tip.pointId,
      finalityDepth: requiredDepth.toString(),
    },
    sourceId: "adversarial-fuzz-emulator",
    previousObservationDigest: null,
    checkpoints: [],
    finalizedQueue: [
      {
        headerHash: null,
        outRef: `${root.utxo.txHash}#${root.utxo.outputIndex.toString()}`,
      },
      ...finalizedHeaders.map(({ headerHash, queueOutRef }) => ({
        headerHash,
        outRef: queueOutRef,
      })),
    ],
    finalizedHeaders,
    finalizedCorrectionLock: null,
    correctionLockWitnesses: [],
  };
  const stateQueueObservation =
    unsafeAdmitWatcherStateQueueObservationForReplayTest({
      ...canonical,
      observationDigest: watcherSha256CanonicalJson(canonical),
    });
  const headerIndex = stateQueueObservation.finalizedHeaders.findIndex(
    (entry) => entry.headerHash === targetHeaderHash,
  );
  if (headerIndex < 0 || targetHeaderData === undefined) {
    throw new Error(
      `Target header ${targetHeaderHash} missing from live emulator state_queue`,
    );
  }
  const observation: SDKFraudProof.AuthenticatedStateQueueHeaderObservation = {
    schemaVersion: SDKFraudProof.CANONICAL_EVIDENCE_SOURCE_SCHEMA_VERSION,
    sourceMode: "local_node",
    provenance: {
      trustClass: "authenticated_cardano_l1",
      sourceId: "adversarial-fuzz-emulator",
      grade: "security",
    },
    chainPoint: { slot: BigInt(tip.slot), blockHash: tip.blockHash },
    confirmationDepth: targetConfirmations,
    headerHash: targetHeaderHash,
    header: targetHeaderData,
  };
  const authenticatedObservationDigest =
    await authenticatedStateQueueObservationDigest({
      observation,
      minimumConfirmationDepth: requiredDepth,
    });
  return {
    stateQueueObservation,
    header: stateQueueObservation.finalizedHeaders[headerIndex]!,
    predecessor:
      headerIndex > 0
        ? stateQueueObservation.finalizedHeaders[headerIndex - 1]
        : undefined,
    observation,
    authenticatedObservationDigest,
    daBindingsByHeaderHash,
  };
};

const ZERO_ADMISSION = Object.freeze({
  blockHash: "00".repeat(32),
  slot: "0",
  blockNo: "0",
  transactionHash: "00".repeat(32),
  transactionIndex: "0",
  outputIndex: "0",
});

/**
 * Production `watcherReplayMaterial` wired to live emulator L1 histories and
 * tx_order outputs so `createReplayedLedger` replays honest blocks end-to-end.
 */
export const buildEmulatorBlockReplayMaterial = async (
  deployment: PublishedEmulatorDeployment,
  block: ReplayedBlock,
): Promise<BlockReplayMaterial> => {
  const { contracts, emulator, operatorLucid } = deployment;
  const unit = toUnit(
    contracts.stateQueue.policyId,
    SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + block.headerHash,
  );
  const liveNode = await emulator.getUtxosWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    unit,
  );
  let blockTimeMs = Number(block.header.endTime);
  if (liveNode.length === 1) {
    const view = await Effect.runPromise(
      SDK.getLinkedListNodeViewFromUTxO(liveNode[0]!),
    );
    blockTimeMs = Number(
      Data.castFrom(view.data, SDK.StateQueueNode).block_time,
    );
  }
  const histories = SDKUsers.requireEventHistoryContracts(contracts);
  const depositHistory = SDKUsers.eventHistoryDeploymentFromContracts(
    histories.deposit,
  );
  const withdrawalHistory = SDKUsers.eventHistoryDeploymentFromContracts(
    histories.withdrawal,
  );
  return watcherReplayMaterial({
    network: deployment.manifest.network,
    header: block.header,
    blockTimeMs,
    event: async (kind, id) => {
      if (kind === "deposit") {
        const orders = await Effect.runPromise(
          SDKUsers.fetchDepositUTxOsProgram(operatorLucid, depositHistory),
        );
        const order = orders.find((o) => o.idCbor.toString("hex") === id);
        if (order === undefined) throw new Error(`Deposit ${id} missing on L1`);
        return {
          kind,
          eventId: id,
          nonceOutRef: `${order.event.id.transactionId}#${order.event.id.outputIndex.toString()}`,
          policyId: contracts.deposit.policyId,
          assetNameHex: order.assetName,
          inclusionTime: order.facts.inclusion_time.toString(),
          eventCborHex: Data.to(order.event, SDK.DepositEvent),
          originalAssetsCborHex: Data.to(
            SDKUsers.assetsToValue(order.originalAssets),
            SDK.Value,
          ),
          admission: ZERO_ADMISSION,
        };
      }
      if (kind === "withdrawal") {
        const orders = await Effect.runPromise(
          SDKUsers.fetchWithdrawalUTxOsProgram(
            operatorLucid,
            withdrawalHistory,
          ),
        );
        const order = orders.find((o) => o.idCbor.toString("hex") === id);
        if (order === undefined) {
          throw new Error(`Withdrawal ${id} missing on L1`);
        }
        return {
          kind,
          eventId: id,
          nonceOutRef: `${order.event.id.transactionId}#${order.event.id.outputIndex.toString()}`,
          policyId: contracts.withdrawal.policyId,
          assetNameHex: order.assetName,
          inclusionTime: order.facts.inclusion_time.toString(),
          eventCborHex: Data.to(order.event, SDK.WithdrawalEvent),
          originalAssetsCborHex: null,
          admission: ZERO_ADMISSION,
        };
      }
      for (const { utxo } of Object.values(emulator.ledger)) {
        if (
          utxo.address !== contracts.txOrder.spendingScriptAddress ||
          typeof utxo.datum !== "string"
        ) {
          continue;
        }
        const datum = Data.from(utxo.datum, SDKUsers.TxOrderDatum);
        if (Data.to(datum.event.id, SDK.OutputReference) === id) {
          return {
            kind,
            eventId: id,
            nonceOutRef: `${datum.event.id.transactionId}#${datum.event.id.outputIndex.toString()}`,
            policyId: contracts.txOrder.policyId,
            assetNameHex: "",
            inclusionTime: datum.inclusion_time.toString(),
            eventCborHex: Data.to(datum.event, SDK.TxOrderEvent),
            originalAssetsCborHex: null,
            admission: ZERO_ADMISSION,
          };
        }
      }
      throw new Error(`Forced order ${id} missing on L1`);
    },
  });
};

export const runDaHashPreimageRawScenario = async ({
  deployment,
  provider,
  proverSigner,
  l1Source,
  observation,
  rawTransactionsLeaves,
  proofMaterials,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly provider: Provider;
  readonly proverSigner: ResolvedProverSigner;
  readonly l1Source: FraudProofL1Source;
  readonly observation: SDKFraudProof.AuthenticatedStateQueueHeaderObservation;
  readonly rawTransactionsLeaves: readonly (readonly [string, string])[];
  readonly proofMaterials: WatcherProofMaterialsViews | undefined;
}>): Promise<FraudProofWorkflowTerminal> => {
  const network = deployment.manifest.network;
  const lucid = await Lucid(
    provider,
    network,
    network === "Custom"
      ? { slotConfig: deployment.manifest.l1SlotConfig }
      : {},
  );
  const signer: ResolvedProverSigner =
    proofMaterials === undefined
      ? proverSigner
      : {
          ...proverSigner,
          proofMaterials: proofMaterials.viewFor(
            proverSigner.proofMaterialsAddress,
          ),
        };
  signer.selectWallet(lucid);
  const parsedDeploymentInfo = parseContractDeploymentInfo(
    deployment.deploymentInfo,
  );
  type DaHashPreimageAppliedWorkflow =
    FamilyApplicationWorkflowIdentity<"daHashPreimage"> &
      Readonly<{
        readonly adapter: FraudProofFamilyWorkflowAdapter;
        readonly terminalVerifier: FraudProofWorkflowTerminalVerifier;
        readonly releaseFinalityAuthority: FraudProofReleaseFinalityAuthority;
      }>;
  const daHashPreimageRecord =
    FAMILY_APPLICATION_REGISTRY.daHashPreimage as FamilyApplicationRecord<
      "daHashPreimage",
      unknown,
      DaHashPreimageAppliedWorkflow
    >;
  const applied = await applyFamilyApplicationRecord({
    record: daHashPreimageRecord,
    infrastructure: {
      manifest: deployment.manifest,
      blueprintJson: deployment.blueprintJson,
      deploymentInfo: deployment.deploymentInfo,
      headerHash: observation.headerHash,
      lucid,
      signer,
      l1Source,
      stateQueueMutationLeaseCoordinator:
        createLocalStateQueueMutationLeaseCoordinator(),
    },
    resolveReferenceScript: async ({ contractName }) =>
      await productionDependencies.resolveReferenceScript({
        lucid,
        deploymentInfo: parsedDeploymentInfo,
        contractName,
      }),
    invocation: {
      hubOraclePolicyId: deployment.contracts.hubOracle.policyId,
      category: "daHashPreimage",
      headerHash: observation.headerHash,
    },
  });
  const registry = createFraudProofWorkflowRegistry({
    adapters: [applied.workflow.adapter],
    launchScope: ["daHashPreimage"],
  });
  const objectiveWallet = createWorkflowObjectiveWallet({
    category: "daHashPreimage",
    headerHash: observation.headerHash,
  });
  let preflightStalls = 0;
  for (let turn = 0; turn < 64; turn += 1) {
    const result = await runDaHashPreimageWorkflowFromCommittedLeaves({
      hubOraclePolicyId: deployment.contracts.hubOracle.policyId,
      observation,
      entries: rawTransactionsLeaves,
      registry,
      run: createWorkflowRun(objectiveWallet),
      terminalVerifier: applied.workflow.terminalVerifier,
      releaseFinalityAuthority: applied.workflow.releaseFinalityAuthority,
    });
    if (result.kind === "terminal_included" || result.kind === "completed") {
      return result.terminal;
    }
    if (result.kind === "pending") {
      deployment.emulator.awaitBlock(1);
      continue;
    }
    if (
      result.kind === "stalled" &&
      result.phase === "preflight" &&
      preflightStalls < 3
    ) {
      preflightStalls += 1;
      deployment.emulator.awaitBlock(1);
      continue;
    }
    const detail =
      "reason" in result
        ? result.reason
        : `unexpected outcome kind=${result.kind}`;
    throw new Error(`daHashPreimage raw workflow did not complete: ${detail}`);
  }
  throw new Error("daHashPreimage raw workflow exceeded 64 turns");
};
