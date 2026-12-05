import { existsSync } from "node:fs";
import { copyFile, mkdir, readFile } from "node:fs/promises";
import { join, resolve } from "node:path";

import { computeDeploymentManifestJsonDigest } from "@al-ft/midgard-core";
import {
  type DeploymentManifest,
  deploymentManifestHubOraclePolicyId,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import { watcherComputationThreadPolicyId } from "mg-challenger";

import type { StackJournal } from "../full-stack/journal.js";
import {
  E2E_STATE_CORRECTION_ACCEPTANCE_SCHEMA_VERSION,
  type E2EStateCorrectionAcceptance,
  parseE2EStateCorrectionAcceptance,
} from "./e2e-state-correction-acceptance.js";
import { writeStateCorrectionBundle } from "./e2e-state-correction-bundle.js";
import { requireManifestContract } from "./e2e-state-correction-local-authority.create-local-kupmios-state-correction-authority.js";
import { loadLocalAuthorityDeployment } from "./e2e-state-correction-local-authority.load-local-authority-deployment.js";
import {
  jsonDigest,
  mapBounded,
  readJson,
  sha256,
} from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";
import { manifestCatalogue } from "./e2e-state-correction-reconciliation.parse-node-database-export.js";
import {
  buildForcedClassificationClaims,
  captureFinalStateCorrectionSnapshot,
  inspectAndAssembleFamilyClaims,
} from "./e2e-state-correction-runner.final-snapshot.js";
import { traceProofTransactionChain } from "./e2e-state-correction-runner.l1-economics.js";
import {
  captureAuthenticatedL1Observation,
  type CapturedL1TxObservation,
  createLocalKupmiosL1CaptureClient,
  type StateCorrectionL1CaptureClient,
  writeJsonWithSha256,
} from "./e2e-state-correction-runner.l1-observations.js";
import {
  createLiveStackStateCorrectionRuntimeProbe,
  journeyResultDirectory,
  loadJourneyResult,
  spawnStateCorrectionJourneys,
  type StateCorrectionLiveRuntimeProbe,
} from "./e2e-state-correction-runner.live-probe.js";
import { runWatcherRecoveryMatrix } from "./e2e-state-correction-runner.recovery-matrix.js";
import {
  collectWithdrawalReservePayoutChain,
  toWithdrawalAcceptanceClaim,
} from "./e2e-state-correction-runner.withdrawal-payout.js";

const MAX_CAPTURE_CONCURRENCY = 8;

export type RunStateCorrectionAcceptanceOptions = {
  readonly runDirectory: string;
  readonly deploymentManifestPath: string;
  readonly blueprintPath: string;
  readonly outDir: string;
  readonly journeysDir?: string;
  readonly cycle?: number;
  readonly finalityTimeoutMs?: number;
  readonly pollIntervalMs?: number;
  readonly client: StateCorrectionL1CaptureClient;
  readonly runtimeProbe: StateCorrectionLiveRuntimeProbe;
  readonly computationThreadPolicyId?: string;
  readonly runMissingJourneys?: () => Promise<void>;
};

export type RunStateCorrectionAcceptanceResult = {
  readonly bundlePath: string;
  readonly evidencePath: string;
  readonly finalSnapshotPath: string;
  readonly runId: string;
  readonly hubOraclePolicyId: string;
  readonly familyCount: number;
  readonly l1ObservationCount: number;
  readonly recoveryDrillCount: number;
};

/**
 * Produces the complete, independently verifiable state-correction acceptance
 * bundle (deployment sources, authenticated L1 observations, 22-case real
 * watcher crash/rollback/degradation recovery matrix, final snapshot + raw
 * Kupo/Ogmios/node-DB exports, aggregate claim, and `bundle.json`).
 */
export const runStateCorrectionAcceptance = async (
  options: RunStateCorrectionAcceptanceOptions,
): Promise<RunStateCorrectionAcceptanceResult> => {
  const outDir = resolve(options.outDir);
  const journeysRoot = resolve(
    options.journeysDir ?? join(options.runDirectory, "work/journeys"),
  );
  await mkdir(outDir, { recursive: true });

  // 1. Verify and export deployment sources (manifest, blueprint, catalogue, parameters).
  const [manifestRaw, blueprintBytes, journalRaw] = await Promise.all([
    readJson(options.deploymentManifestPath),
    readFile(options.blueprintPath),
    readJson(join(options.runDirectory, "stack-journal.json")),
  ]);
  const manifest: DeploymentManifest =
    verifyFinalizedDeploymentManifest(manifestRaw);
  if (manifest.network !== "Preprod") {
    throw new Error(
      `state-correction acceptance requires a Preprod manifest, found ${manifest.network}`,
    );
  }
  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(manifest);
  const journal = journalRaw as StackJournal;
  if (typeof journal.runId !== "string" || journal.runId.length === 0) {
    throw new Error("stack-journal.json is missing runId");
  }
  const runId = journal.runId;
  const deployment = await loadLocalAuthorityDeployment(
    options.deploymentManifestPath,
  );
  const catalogue = manifestCatalogue(manifest);
  const parameters = manifest.cardanoProtocolParameters.snapshot;
  const blueprintSha256 = sha256(blueprintBytes);
  const parametersSha256 = computeDeploymentManifestJsonDigest(parameters);
  const blueprintParsed = JSON.parse(
    blueprintBytes.toString("utf8"),
  ) as unknown;
  const contractScriptHashes = Object.fromEntries(
    Object.entries(manifest.contracts).map(([name, contract]) => [
      name,
      contract.scriptHash,
    ]),
  );
  const computationThreadPolicyId =
    options.computationThreadPolicyId ??
    watcherComputationThreadPolicyId({
      contractScriptHashes,
      blueprint: blueprintParsed,
    });

  const deploymentDir = join(outDir, "deployment");
  await mkdir(deploymentDir, { recursive: true });
  const exportedManifestPath = join(deploymentDir, "deployment-manifest.json");
  const exportedBlueprintPath = join(deploymentDir, "plutus.json");
  const exportedCataloguePath = join(deploymentDir, "catalogue.json");
  const exportedParametersPath = join(deploymentDir, "parameters.json");
  await Promise.all([
    copyFile(options.deploymentManifestPath, exportedManifestPath),
    copyFile(options.blueprintPath, exportedBlueprintPath),
    writeJsonWithSha256(exportedCataloguePath, catalogue),
    writeJsonWithSha256(exportedParametersPath, parameters),
  ]);

  // 2. Optionally run any missing live family + forced-classification journeys.
  if (options.runMissingJourneys !== undefined) {
    await options.runMissingJourneys();
  }

  // 3. Load all 52 launch-scope family journey results in canonical order.
  const familyJourneys = await Promise.all(
    FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.map(async (familyId) => ({
      familyId,
      result: await loadJourneyResult(
        join(journeyResultDirectory(journeysRoot, familyId), "result.json"),
        hubOraclePolicyId,
        `family ${familyId}`,
      ),
    })),
  );

  // 4. Load both forced-classification direction results.
  const forcedValidPath = existsSync(
    join(journeysRoot, "forced-valid-marked-invalid", "result.json"),
  )
    ? join(journeysRoot, "forced-valid-marked-invalid", "result.json")
    : join(journeyResultDirectory(journeysRoot, "minAda"), "result.json");
  const forcedInvalidPath = join(
    journeysRoot,
    "forced-invalid-marked-valid",
    "result.json",
  );
  const [forcedValidJourney, forcedInvalidJourney] = await Promise.all([
    loadJourneyResult(
      forcedValidPath,
      hubOraclePolicyId,
      "forced classification valid-marked-invalid",
    ),
    loadJourneyResult(
      forcedInvalidPath,
      hubOraclePolicyId,
      "forced classification invalid-marked-valid",
    ),
  ]);

  // 5. Trace computation-thread proof chains for every family from live L1.
  const familyChains = await mapBounded(
    familyJourneys,
    MAX_CAPTURE_CONCURRENCY,
    async ({ familyId, result }) => {
      const chain = await traceProofTransactionChain({
        client: options.client,
        proofTokenTxHash: result.completion.proofToken.createdByTxHash,
        computationThreadPolicyId,
      });
      return { familyId, result, chain };
    },
  );

  // 6. Collect withdrawal -> reserve -> payout transaction chain from stack + L1.
  const cycle = options.cycle ?? 0;
  const withdrawalPolicyId = requireManifestContract(
    manifest,
    "withdrawalMint",
  ).scriptHash;
  const payoutPolicyId = requireManifestContract(
    manifest,
    "payoutMint",
  ).scriptHash;
  const depositStepData = journal.steps[`cycle-${cycle.toString()}-deposit`]
    ?.data as { readonly eventId?: string } | undefined;
  const withdrawalStepData = journal.steps[
    `cycle-${cycle.toString()}-withdrawal`
  ]?.data as { readonly eventId?: string } | undefined;
  const [depositAbsorbTxHashFromDb, payoutTokenSpendsFromDb] =
    await Promise.all([
      depositStepData?.eventId !== undefined &&
      options.runtimeProbe.readDepositAbsorbTxHash !== undefined
        ? options.runtimeProbe.readDepositAbsorbTxHash(depositStepData.eventId)
        : Promise.resolve(undefined),
      withdrawalStepData?.eventId !== undefined &&
      options.runtimeProbe.readPayoutTokenSpends !== undefined
        ? options.runtimeProbe.readPayoutTokenSpends(withdrawalStepData.eventId)
        : Promise.resolve(undefined),
    ]);
  const withdrawalChain = await collectWithdrawalReservePayoutChain({
    client: options.client,
    runDirectory: options.runDirectory,
    journal,
    cycle,
    withdrawalPolicyId,
    payoutPolicyId,
    reserveAddress: deployment.reserveAddress,
    ...(depositAbsorbTxHashFromDb === undefined
      ? {}
      : { depositAbsorbTxHashFromDb }),
    ...(payoutTokenSpendsFromDb === undefined
      ? {}
      : { payoutTokenSpendsFromDb }),
  });

  // 7. Authenticate every unique required L1 transaction against local Kupo + Ogmios.
  const requiredTxHashSet = new Set<string>([
    ...familyChains.flatMap(({ result, chain }) => [
      chain.initTxHash,
      ...chain.proofStepTxHashes,
      chain.proofTokenTxHash,
      result.completion.correction.removalTxHash,
    ]),
    withdrawalChain.withdrawalOrderTxHash,
    withdrawalChain.reserveTxHash,
    withdrawalChain.payoutInitTxHash,
    ...withdrawalChain.payoutAddTxHashes,
    withdrawalChain.payoutConcludeTxHash,
    forcedValidJourney.completion.proofToken.createdByTxHash,
    forcedValidJourney.completion.correction.removalTxHash,
    forcedInvalidJourney.completion.proofToken.createdByTxHash,
    forcedInvalidJourney.completion.correction.removalTxHash,
  ]);
  const orderedTxHashes = [...requiredTxHashSet].sort();
  const releaseConfirmationDepth = deployment.finalityPolicy.confirmationDepth;
  const capturedL1List = await mapBounded(
    orderedTxHashes,
    MAX_CAPTURE_CONCURRENCY,
    async (txHash) =>
      await captureAuthenticatedL1Observation({
        client: options.client,
        runId,
        hubOraclePolicyId,
        txHash,
        outDir,
        minConfirmationDepth: releaseConfirmationDepth,
        ...(options.finalityTimeoutMs === undefined
          ? {}
          : { finalityTimeoutMs: options.finalityTimeoutMs }),
        ...(options.pollIntervalMs === undefined
          ? {}
          : { pollIntervalMs: options.pollIntervalMs }),
      }),
  );
  const capturedByTxHash = new Map<string, CapturedL1TxObservation>(
    capturedL1List.map((entry) => [entry.observation.txHash, entry]),
  );

  // 8. Inspect removal/slashing economics on-chain and assemble family claims.
  const { familyClaims, finalEconomics } = await inspectAndAssembleFamilyClaims(
    {
      hubOraclePolicyId,
      deployment,
      client: options.client,
      familyChains,
      capturedByTxHash,
    },
  );

  // 9. Assemble forced-classification claims.
  const forcedClassifications = buildForcedClassificationClaims({
    forcedValidJourney,
    forcedInvalidJourney,
    capturedByTxHash,
  });

  // 10. Run the real 22-case watcher crash/rollback/degradation recovery matrix.
  const recoveryDrills = await runWatcherRecoveryMatrix({
    runId,
    hubOraclePolicyId,
    manifest,
    deployment,
    blueprintSha256,
    outDir,
  });

  // 11. Capture final chain/queue/proof-token/node-db snapshot and verify drained state.
  const newestInclusionHeight = Math.max(
    ...capturedL1List.map((entry) => entry.inclusionHeight),
  );
  const { finalSnapshot, finalSnapshotPath } =
    await captureFinalStateCorrectionSnapshot({
      runId,
      hubOraclePolicyId,
      outDir,
      deployment,
      client: options.client,
      runtimeProbe: options.runtimeProbe,
      finalEconomics,
      withdrawalChain,
      forcedClassifications,
      newestInclusionHeight,
      releaseConfirmationDepth,
      ...(options.finalityTimeoutMs === undefined
        ? {}
        : { finalityTimeoutMs: options.finalityTimeoutMs }),
      ...(options.pollIntervalMs === undefined
        ? {}
        : { pollIntervalMs: options.pollIntervalMs }),
    });

  const payoutConcludeObs = capturedByTxHash.get(
    withdrawalChain.payoutConcludeTxHash,
  )!;
  const acceptance: E2EStateCorrectionAcceptance =
    parseE2EStateCorrectionAcceptance({
      schemaVersion: E2E_STATE_CORRECTION_ACCEPTANCE_SCHEMA_VERSION,
      runId,
      network: "Preprod",
      deployment: {
        hubOraclePolicyId,
        blueprintSha256,
        catalogueRoot: catalogue.root,
        parametersSha256,
      },
      families: familyClaims,
      withdrawalReservePayout: toWithdrawalAcceptanceClaim(withdrawalChain, {
        slot: payoutConcludeObs.observation.observedAtTip.slot,
        blockHash: payoutConcludeObs.observation.observedAtTip.blockHash,
      }),
      forcedClassifications,
      recoveryDrills: recoveryDrills.map((drill) => drill.claim),
      finalState: {
        stateQueueDepth: 0,
        pendingFinalizations: 0,
        watcherReady: true,
        watcherVerificationResumed: true,
        exactEconomicReconciliation: true,
        finalStateSha256: jsonDigest(finalSnapshot),
      },
    });
  const evidencePath = join(outDir, "state-correction-acceptance.json");
  await writeJsonWithSha256(evidencePath, acceptance);

  const l1ObservationPaths = capturedL1List.map(
    (entry) => entry.observationPath,
  );
  const recoveryObservationPaths = recoveryDrills.map(
    (entry) => entry.observationPath,
  );
  const bundlePath = await writeStateCorrectionBundle({
    bundleDir: outDir,
    runId,
    hubOraclePolicyId,
    evidencePath,
    independentSourcePaths: {
      deploymentManifestPath: exportedManifestPath,
      blueprintPath: exportedBlueprintPath,
      cataloguePath: exportedCataloguePath,
      parametersPath: exportedParametersPath,
      l1ObservationPaths,
      recoveryObservationPaths,
      finalSnapshotPath,
    },
  });

  return {
    bundlePath,
    evidencePath,
    finalSnapshotPath,
    runId,
    hubOraclePolicyId,
    familyCount: familyClaims.length,
    l1ObservationCount: l1ObservationPaths.length,
    recoveryDrillCount: recoveryObservationPaths.length,
  };
};

export {
  createLiveStackStateCorrectionRuntimeProbe,
  createLocalKupmiosL1CaptureClient,
  spawnStateCorrectionJourneys,
  type StateCorrectionLiveRuntimeProbe,
};
