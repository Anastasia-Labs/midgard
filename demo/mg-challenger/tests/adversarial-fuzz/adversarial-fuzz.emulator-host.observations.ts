import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { parseContractDeploymentInfo } from "@al-ft/midgard-fault-proofs/inspect-contracts";
import { createLocalStateQueueMutationLeaseCoordinator } from "@al-ft/midgard-fault-proofs/remove-fraudulent-block";
import type { ResolvedProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { syntheticEmulatorPoint } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import { createWorkflowActuationPermitController } from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import {
  applyFamilyApplicationRecord,
  type FamilyApplicationRecord,
  type FamilyApplicationWorkflowIdentity,
} from "@al-ft/midgard-fault-proofs/workflow/family-application";
import { FAMILY_APPLICATION_REGISTRY } from "@al-ft/midgard-fault-proofs/workflow/family-application-registry";
import {
  authenticatedStateQueueObservationDigest,
  type HeaderFaultDecision,
} from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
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
import {
  unsafeAdmitWatcherStateQueueObservationForReplayTest,
  type WatcherAuthenticatedStateQueueObservation,
  type WatcherStateQueueHeaderObservation,
} from "@al-ft/midgard-replica/state-queue";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Data, Lucid, type Provider } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  productionDependencies,
  type WatcherFaultProofApplication,
} from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import type { WatcherProofMaterialsViews } from "../../src/fault-proofs/proof-materials-views.js";
import type { VerifiedWatcherDeploymentAuthority } from "../../src/runtime/deployment-authority.js";
import { watcherDeploymentProtocolScriptAuthority } from "../../src/runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";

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

export const driveWatcherFaultProof = async ({
  deployment,
  application,
  decision,
  hubOraclePolicyId,
  headerHash,
  watcherConfigPath,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly application: WatcherFaultProofApplication;
  readonly decision: HeaderFaultDecision;
  readonly hubOraclePolicyId: string;
  readonly headerHash: string;
  readonly watcherConfigPath: string;
}>): Promise<FraudProofWorkflowTerminal> => {
  const permitController = createWorkflowActuationPermitController({
    decision,
    rollbackGeneration: "1",
  });
  const objectiveWallet = createWorkflowObjectiveWallet({
    category: decision.category,
    headerHash,
  });
  let preflightStalls = 0;
  let lastResultSummary = "none";
  for (let turn = 0; turn < 64; turn += 1) {
    const rawResult = await application.runOrResume({
      category: decision.category,
      hubOraclePolicyId,
      headerHash,
      decisionDigest: decision.decisionDigest,
      actuationPermit: permitController.permit,
      objectiveWallet,
      runtimeConfigPath: watcherConfigPath,
    });
    const result = rawResult as Readonly<{
      kind?: string;
      phase?: string;
      reason?: string;
      terminal?: FraudProofWorkflowTerminal;
    }>;
    lastResultSummary = `kind=${String(result.kind)} phase=${String(result.phase ?? "none")} reason=${String(result.reason ?? "none")}`;
    if (
      (result.kind === "terminal_included" || result.kind === "completed") &&
      result.terminal !== undefined
    ) {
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
    throw new Error(
      `Workflow ${decision.category} returned non-progressing result ${lastResultSummary}`,
    );
  }
  throw new Error(
    `Workflow ${decision.category} did not reach terminal within 64 turns (last: ${lastResultSummary})`,
  );
};
