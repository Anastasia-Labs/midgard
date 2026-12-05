import { mkdir } from "node:fs/promises";
import { join, relative } from "node:path";

import { fraudSlashFeeLovelace } from "@al-ft/midgard-fault-proofs/remove-fraudulent-block";
import type { FraudProofCatalogueCategoryName } from "@al-ft/midgard-sdk/core";

import type {
  ForcedClassificationDrill,
  StateCorrectionFamilyDrill,
} from "./e2e-state-correction-acceptance.required-state-correction-recovery-drill-ids.js";
import type { LocalAuthorityDeployment } from "./e2e-state-correction-local-authority.fetch-json.js";
import {
  E2E_STATE_CORRECTION_FINAL_SNAPSHOT_SCHEMA_VERSION,
  type FinalSnapshot,
  type NodeDatabaseExport,
} from "./e2e-state-correction-reconciliation.final-snapshot.js";
import {
  countUnspentStateQueueBlocks,
  mapBounded,
  parseKupoMatches,
  sha256,
} from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";
import { inspectRemovalTransactionEconomics } from "./e2e-state-correction-runner.l1-economics.js";
import {
  type CapturedL1TxObservation,
  type StateCorrectionL1CaptureClient,
  waitForOgmiosTipDepth,
  writeJsonWithSha256,
} from "./e2e-state-correction-runner.l1-observations.js";
import {
  type JourneyResultArtifact,
  paymentKeyHashOf,
  type StateCorrectionLiveRuntimeProbe,
} from "./e2e-state-correction-runner.live-probe.js";
import type { CollectedWithdrawalChain } from "./e2e-state-correction-runner.withdrawal-payout.js";

const MAX_CAPTURE_CONCURRENCY = 8;

export const inspectAndAssembleFamilyClaims = async ({
  hubOraclePolicyId,
  deployment,
  client,
  familyChains,
  capturedByTxHash,
}: {
  readonly hubOraclePolicyId: string;
  readonly deployment: LocalAuthorityDeployment;
  readonly client: StateCorrectionL1CaptureClient;
  readonly familyChains: readonly {
    readonly familyId: FraudProofCatalogueCategoryName;
    readonly result: JourneyResultArtifact;
    readonly chain: {
      readonly initTxHash: string;
      readonly proofStepTxHashes: readonly string[];
      readonly proofTokenTxHash: string;
    };
  }[];
  readonly capturedByTxHash: ReadonlyMap<string, CapturedL1TxObservation>;
}): Promise<{
  readonly familyClaims: readonly StateCorrectionFamilyDrill[];
  readonly finalEconomics: readonly FinalSnapshot["economics"][number][];
}> => {
  const familyClaims: StateCorrectionFamilyDrill[] = [];
  const finalEconomics: FinalSnapshot["economics"][number][] = [];
  const inspectedFamilies = await mapBounded(
    familyChains,
    MAX_CAPTURE_CONCURRENCY,
    async ({ familyId, result, chain }) => {
      const removalTxHash = result.completion.correction.removalTxHash;
      const removalObs = capturedByTxHash.get(removalTxHash)!;
      const proverCredential = paymentKeyHashOf(
        result.proverAddress,
        `${familyId} prover`,
      );
      const inspected = await inspectRemovalTransactionEconomics({
        client,
        familyId,
        removalTxHash,
        economicTx: removalObs.economicTx,
        expectedProofTokenOutRef: result.completion.proofToken.outRef,
        expectedProverCredential: proverCredential,
        expectedRewardLovelace:
          deployment.economicsPolicy.fraudProverRewardLovelace,
        activeOperatorsAddress: deployment.activeOperatorsAddress,
        activeOperatorsPolicyId: deployment.activeOperatorsPolicyId,
        retiredOperatorsAddress: deployment.retiredOperatorsAddress,
        retiredOperatorsPolicyId: deployment.retiredOperatorsPolicyId,
      });
      const expectedSlashLovelace = fraudSlashFeeLovelace(
        deployment.economicsPolicy,
        BigInt(inspected.operatorBondInputLovelace),
      );
      if (expectedSlashLovelace === null) {
        throw new Error(
          `bond input ${inspected.operatorBondInputLovelace} for ${familyId} cannot cover release slash policy`,
        );
      }
      const expectedSlash = expectedSlashLovelace.toString();
      if (inspected.slashedLovelace !== expectedSlash) {
        throw new Error(
          `on-chain removal fee ${inspected.slashedLovelace} for ${familyId} does not equal expected release slash ${expectedSlash}`,
        );
      }
      const finalStateRoot = sha256(
        `${hubOraclePolicyId}:${familyId}:${result.successor}:${removalTxHash}`,
      );
      return {
        familyId,
        result,
        chain,
        removalObs,
        inspected,
        expectedSlash,
        finalStateRoot,
      };
    },
  );
  for (const entry of inspectedFamilies) {
    const removalTxHash = entry.result.completion.correction.removalTxHash;
    familyClaims.push({
      familyId: entry.familyId,
      violationId: entry.familyId,
      headerHash: entry.result.completion.headerHash,
      routeId: `${entry.familyId}-production-route`,
      detectionSource: "public-l1-da",
      watcherDriven: true,
      initTxHash: entry.chain.initTxHash,
      proofStepTxHashes: entry.chain.proofStepTxHashes,
      proofTokenTxHash: entry.chain.proofTokenTxHash,
      removalTxHash,
      correctionTxHash: removalTxHash,
      permanentProofTokenRetained: true,
      stateQueueNodeRemoved: true,
      correctedQueueObserved: true,
      expectedSlashLovelace: entry.expectedSlash,
      observedSlashLovelace: entry.inspected.slashedLovelace,
      expectedProverRewardLovelace:
        deployment.economicsPolicy.fraudProverRewardLovelace,
      observedProverRewardLovelace: entry.inspected.proverRewardLovelace,
      chainPoint: {
        slot: entry.removalObs.observation.observedAtTip.slot,
        blockHash: entry.removalObs.observation.observedAtTip.blockHash,
      },
      finalStateRoot: entry.finalStateRoot,
    });
    finalEconomics.push({
      familyId: entry.familyId,
      removalTxHash,
      proofTokenUnit: entry.result.completion.proofToken.unit,
      proofTokenOutRef: entry.result.completion.proofToken.outRef,
      removalReferencedProofTokenOutRef:
        entry.result.completion.proofToken.outRef,
      proofTokenFinalState: "retained",
      operatorCredential: entry.inspected.operatorCredential,
      proverCredential: entry.inspected.proverCredential,
      operatorBondInputOutRef: entry.inspected.operatorBondInputOutRef,
      operatorBondInputLovelace: entry.inspected.operatorBondInputLovelace,
      proverRewardOutputOutRef: entry.inspected.proverRewardOutputOutRef,
      removalFeeLovelace: entry.inspected.removalFeeLovelace,
      slashedLovelace: entry.inspected.slashedLovelace,
      proverRewardLovelace: entry.inspected.proverRewardLovelace,
      duplicateRewardCount: entry.inspected.duplicateRewardCount,
    });
  }
  return { familyClaims, finalEconomics };
};

export const buildForcedClassificationClaims = ({
  forcedValidJourney,
  forcedInvalidJourney,
  capturedByTxHash,
}: {
  readonly forcedValidJourney: JourneyResultArtifact;
  readonly forcedInvalidJourney: JourneyResultArtifact;
  readonly capturedByTxHash: ReadonlyMap<string, CapturedL1TxObservation>;
}): readonly ForcedClassificationDrill[] => {
  const forcedValidCorrectionObs = capturedByTxHash.get(
    forcedValidJourney.completion.correction.removalTxHash,
  )!;
  const forcedInvalidCorrectionObs = capturedByTxHash.get(
    forcedInvalidJourney.completion.correction.removalTxHash,
  )!;
  return [
    {
      direction: "valid-marked-invalid",
      operatorClassification: "invalid",
      canonicalClassification: "valid",
      finalClassification: "valid",
      detectionSource: "public-l1-da",
      watcherDriven: true,
      routeId: "forced-valid-marked-invalid-production-route",
      evidenceTxHash: forcedValidJourney.completion.proofToken.createdByTxHash,
      correctionTxHash: forcedValidJourney.completion.correction.removalTxHash,
      corrected: true,
      chainPoint: {
        slot: forcedValidCorrectionObs.observation.observedAtTip.slot,
        blockHash: forcedValidCorrectionObs.observation.observedAtTip.blockHash,
      },
    },
    {
      direction: "invalid-marked-valid",
      operatorClassification: "valid",
      canonicalClassification: "invalid",
      finalClassification: "invalid",
      detectionSource: "public-l1-da",
      watcherDriven: true,
      routeId: "forced-invalid-marked-valid-production-route",
      evidenceTxHash:
        forcedInvalidJourney.completion.proofToken.createdByTxHash,
      correctionTxHash:
        forcedInvalidJourney.completion.correction.removalTxHash,
      corrected: true,
      chainPoint: {
        slot: forcedInvalidCorrectionObs.observation.observedAtTip.slot,
        blockHash:
          forcedInvalidCorrectionObs.observation.observedAtTip.blockHash,
      },
    },
  ];
};

export const captureFinalStateCorrectionSnapshot = async ({
  runId,
  hubOraclePolicyId,
  outDir,
  deployment,
  client,
  runtimeProbe,
  finalEconomics,
  withdrawalChain,
  forcedClassifications,
  newestInclusionHeight,
  releaseConfirmationDepth,
  finalityTimeoutMs,
  pollIntervalMs,
}: {
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly outDir: string;
  readonly deployment: LocalAuthorityDeployment;
  readonly client: StateCorrectionL1CaptureClient;
  readonly runtimeProbe: StateCorrectionLiveRuntimeProbe;
  readonly finalEconomics: readonly FinalSnapshot["economics"][number][];
  readonly withdrawalChain: CollectedWithdrawalChain;
  readonly forcedClassifications: readonly ForcedClassificationDrill[];
  readonly newestInclusionHeight: number;
  readonly releaseConfirmationDepth: number;
  readonly finalityTimeoutMs?: number;
  readonly pollIntervalMs?: number;
}): Promise<{
  readonly finalSnapshot: FinalSnapshot;
  readonly finalSnapshotPath: string;
}> => {
  const [pendingFinalizations, watcherReady] = await Promise.all([
    runtimeProbe.readPendingFinalizations(),
    runtimeProbe.readWatcherReady(),
  ]);
  if (pendingFinalizations !== 0) {
    throw new Error(
      `node database still has ${pendingFinalizations.toString()} pending block finalization(s)`,
    );
  }
  if (!watcherReady) {
    throw new Error(
      "watcher is not ready after state-correction reconciliation",
    );
  }

  const finalDir = join(outDir, "final");
  const finalRawDir = join(finalDir, "raw");
  await mkdir(finalRawDir, { recursive: true });

  const rawStateQueue = await client.fetchKupoMatches(
    `${deployment.stateQueueAddress}?unspent`,
  );
  const queuedDepth = countUnspentStateQueueBlocks(
    parseKupoMatches(rawStateQueue, "captured final Kupo state-queue response"),
    deployment.stateQueuePolicyId,
  );
  if (queuedDepth !== 0) {
    throw new Error(
      `final live Kupo state queue is not drained: ${queuedDepth.toString()} queued block header(s) remain`,
    );
  }
  const rawStateQueueFile = await writeJsonWithSha256(
    join(finalRawDir, "kupo-state-queue.json"),
    rawStateQueue,
  );

  const kupoProofTokenResponses = await mapBounded(
    finalEconomics,
    MAX_CAPTURE_CONCURRENCY,
    async (entry) => {
      const [txHash, outputIndexText] = entry.proofTokenOutRef.split("#");
      const rawProof = await client.fetchKupoMatches(
        `${outputIndexText!}@${txHash!}?resolve_hashes`,
      );
      const written = await writeJsonWithSha256(
        join(finalRawDir, `kupo-proof-token-${entry.familyId}.json`),
        rawProof,
      );
      return {
        unit: entry.proofTokenUnit,
        outRef: entry.proofTokenOutRef,
        responsePath: relative(finalDir, written.path),
        responseSha256: written.sha256,
      };
    },
  );

  const finalTipCapture = await waitForOgmiosTipDepth({
    client,
    referenceHeight: newestInclusionHeight,
    minConfirmationDepth: releaseConfirmationDepth,
    timeoutMs: finalityTimeoutMs ?? 15 * 60_000,
    ...(pollIntervalMs === undefined ? {} : { pollIntervalMs }),
  });
  const finalTipFile = await writeJsonWithSha256(
    join(finalRawDir, "ogmios-tip.json"),
    finalTipCapture.raw,
  );
  const finalObservedAt = {
    slot: finalTipCapture.tip.slot,
    blockHash: finalTipCapture.tip.blockHash,
    confirmationDepth: finalTipCapture.tip.height - newestInclusionHeight + 1,
  };

  const finalWithdrawalState: FinalSnapshot["withdrawalReservePayout"] = {
    withdrawalOrderTxHash: withdrawalChain.withdrawalOrderTxHash,
    reserveTxHash: withdrawalChain.reserveTxHash,
    payoutInitTxHash: withdrawalChain.payoutInitTxHash,
    payoutAddTxHashes: withdrawalChain.payoutAddTxHashes,
    payoutConcludeTxHash: withdrawalChain.payoutConcludeTxHash,
    destination: withdrawalChain.destination,
    payoutValueSha256: withdrawalChain.payoutValueSha256,
    reserveValueSha256: withdrawalChain.reserveValueSha256,
    status: "paid",
  };
  const finalForcedState: FinalSnapshot["forcedClassifications"] =
    forcedClassifications.map((drill) => ({
      direction: drill.direction,
      evidenceTxHash: drill.evidenceTxHash,
      correctionTxHash: drill.correctionTxHash,
      canonicalClassification: drill.canonicalClassification,
      finalClassification: drill.finalClassification,
    }));
  const nodeDbExport: NodeDatabaseExport = {
    schemaVersion: "midgard-e2e-state-correction-node-db-export-v1",
    runId,
    hubOraclePolicyId,
    stateQueue: { depth: 0, fraudulentHeaderHashes: [] },
    jobs: { pendingFinalizations: 0 },
    watcher: {
      readiness: "ready",
      verification: "resumed_after_reconciliation",
    },
    economics: finalEconomics,
    withdrawalReservePayout: finalWithdrawalState,
    forcedClassifications: finalForcedState,
  };
  const nodeDbExportFile = await writeJsonWithSha256(
    join(finalRawDir, "node-database-export.json"),
    nodeDbExport,
  );

  const finalSnapshot: FinalSnapshot = {
    schemaVersion: E2E_STATE_CORRECTION_FINAL_SNAPSHOT_SCHEMA_VERSION,
    runId,
    network: "Preprod",
    hubOraclePolicyId,
    observedAt: finalObservedAt,
    authentication: {
      source: "local-kupmios-ogmios-and-node-db",
      kupoStateQueueResponsePath: relative(finalDir, rawStateQueueFile.path),
      kupoStateQueueResponseSha256: rawStateQueueFile.sha256,
      kupoProofTokenResponses,
      ogmiosTipResponsePath: relative(finalDir, finalTipFile.path),
      ogmiosTipResponseSha256: finalTipFile.sha256,
      nodeDatabaseExportPath: relative(finalDir, nodeDbExportFile.path),
      nodeDatabaseExportSha256: nodeDbExportFile.sha256,
    },
    stateQueue: nodeDbExport.stateQueue,
    jobs: nodeDbExport.jobs,
    watcher: nodeDbExport.watcher,
    economics: nodeDbExport.economics,
    withdrawalReservePayout: nodeDbExport.withdrawalReservePayout,
    forcedClassifications: nodeDbExport.forcedClassifications,
  };
  const finalSnapshotPath = join(finalDir, "final-snapshot.json");
  await writeJsonWithSha256(finalSnapshotPath, finalSnapshot);
  return { finalSnapshot, finalSnapshotPath };
};
