import {
  bindFraudProofTerminalDeployment,
  bindFraudProofWorkflowDeployment,
  captureHeaderEventWindows,
  type CompleteCanonicalReplayContext,
  createHeaderClassifier,
  createTransitionTraceEventAuthority,
  FAMILY_APPLICATION_REGISTRY,
  FraudProofL1CheckpointChangedError,
  headerDecisionReplayContext,
  healthyHeaderEventWindow,
  installWorkflowApplicationRegistry,
  normalizeWorkflowJson,
  resolveFamilyApplicationReferences,
  runOrResumeFraudProofWorkflow,
  TRANSITION_TRACE_WORKFLOW_DATUM_SCHEMAS,
  verifyCompletedFraudProofWorkflow,
  WORKFLOW_RUNNER_FACTORIES,
  type WorkflowAdapterRunner,
  workflowJsonDigest,
} from "@al-ft/midgard-fault-proofs";
import {
  assertWatcherStateQueueHeaderObservation,
  assertWatcherStateQueueObservation,
} from "@al-ft/midgard-replica/state-queue";

import { admitWatcherWorkflowFundingProfileOverlay } from "../funding/workflow-funding-profile-overlay.js";
import { assertWatcherVerifiedDeploymentAuthority } from "../runtime/deployment-authority.js";
import { assertVerifiedWatcherDeploymentIdentity } from "../runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import {
  matchesWatcherSignedDeploymentManifest,
  watcherDeploymentReleaseFinalityAuthority,
} from "../runtime/deployment-identity.watcher-deployment-availability-challenge-authority.js";
import {
  createWatcherRetainedDaRuntimeOwner,
  createWatcherWorkflowRuntimeLoader,
} from "../storage/retained-da-runtime.create-watcher-retained-da-runtime-owner.js";
import {
  admitInfrastructure,
  readSecret,
  requireCanonicalFile,
  resolveWatcherStartupReadiness,
} from "./fault-proof-application.bind-watcher-deployment-authority.js";
import {
  admittedApplications,
  type ApplicationConstruction,
  buildCommonInfrastructure,
  replayContextsPinnedAtLoadStart,
  type WatcherFaultProofApplicationWithLoaderForTest,
  watcherFaultProofSourceId,
} from "./fault-proof-application.build-common-infrastructure.js";
import { createWatcherCatalogueReplayer } from "./fault-proof-application.create-catalogue-replayer.js";
import { driveProvenCorrectionFrom } from "./fault-proof-application.drive-proven-correction.js";
import { openOwnThreadCancellerFrom } from "./fault-proof-application.own-thread-canceller.js";
import {
  WATCHER_FAULT_PROOF_APPLICATION,
  WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
  type WatcherFaultProofApplication,
  type WatcherInstalledWorkflowCategory,
} from "./fault-proof-application.production-dependencies.js";
import {
  classifyWatcherReplayedHeader,
  watcherReplayCheckpointAdvance,
} from "./fault-proof-application.replayed-ledger.js";
import { sweepProofMaterialsFrom } from "./fault-proof-application.sweep-proof-materials.js";
import { createWatcherProofMaterialsViews } from "./proof-materials-views.js";

export function createApplication(
  input: ApplicationConstruction &
    Readonly<{ unsafeExposeRuntimeLoaderForTest: true }>,
): WatcherFaultProofApplicationWithLoaderForTest;

export function createApplication(
  input: ApplicationConstruction,
): WatcherFaultProofApplication;

export function createApplication({
  options,
  dependencies,
  environment,
  allowExecution,
  unsafeExposeRuntimeLoaderForTest = false,
}: ApplicationConstruction &
  Readonly<{
    unsafeExposeRuntimeLoaderForTest?: boolean;
  }>): WatcherFaultProofApplication {
  if (unsafeExposeRuntimeLoaderForTest && allowExecution) {
    throw new Error(
      "watcher runtime loader is exposed only to a non-executing test application",
    );
  }
  const deploymentIdentity = options.deploymentIdentity;
  assertVerifiedWatcherDeploymentIdentity(deploymentIdentity);
  const watcherConfig = options.watcherConfig;
  const l1 = options.l1;
  const deploymentAuthority = options.deploymentAuthority;
  const replayedLedger = options.replayedLedger;
  if (allowExecution && replayedLedger === undefined)
    throw new Error("watcher execution requires a durable replay ledger");
  if (allowExecution) {
    if (deploymentAuthority === undefined) {
      throw new Error("watcher execution requires deployment/rule authority");
    }
    assertWatcherVerifiedDeploymentAuthority(deploymentAuthority);
    if (deploymentAuthority.deploymentIdentity !== deploymentIdentity) {
      throw new Error("watcher application deployment authorities differ");
    }
  }
  const infrastructure = admitInfrastructure(options.infrastructure);
  admitWatcherWorkflowFundingProfileOverlay({
    overlay: options.fundingProfileOverlay,
    allowExecution,
  });
  const environmentSnapshot = Object.freeze({ ...environment });
  const replayContexts = new Map<string, CompleteCanonicalReplayContext>();
  let authorityGeneration = 0;
  const retainedDaOptions = {
    deploymentIdentity,
    ...(options.unsafeTransportFactoryForTest === undefined
      ? {}
      : {
          unsafeTransportFactoryForTest: options.unsafeTransportFactoryForTest,
        }),
  };
  const retainedDaOwner =
    createWatcherRetainedDaRuntimeOwner(retainedDaOptions);
  const loaderOptions = {
    ...retainedDaOptions,
    runtimeOwner: retainedDaOwner,
    ...(replayedLedger === undefined
      ? {}
      : {
          ...(replayedLedger.daReader === undefined
            ? {}
            : { daReader: replayedLedger.daReader }),
          daBinding: replayedLedger.daBinding,
          ...(replayedLedger.availabilityAuthority === undefined
            ? {}
            : { availabilityAuthority: replayedLedger.availabilityAuthority }),
        }),
  };
  const pinnedReplayContexts = replayContextsPinnedAtLoadStart(replayContexts);
  const proofMaterials = createWatcherProofMaterialsViews(l1.provider);
  /** One loader for all installed families; the record does the rest. */
  const loadRuntime = pinnedReplayContexts.loader(
    createWatcherWorkflowRuntimeLoader({
      ...loaderOptions,
      watcherConfig,
      buildInfrastructure: async ({ watcherConfig, invocation }) =>
        await buildCommonInfrastructure({
          watcherConfig,
          invocation,
          infrastructure,
          deploymentIdentity,
          replayContext: pinnedReplayContexts.started(invocation),
          l1,
          dependencies,
          environment: environmentSnapshot,
          proofMaterials,
        }),
    }),
  );
  const runners: WatcherFaultProofApplication["runners"] = Object.freeze(
    Object.fromEntries(
      WATCHER_INSTALLED_WORKFLOW_CATEGORIES.map(
        (
          category,
        ): readonly [
          WatcherInstalledWorkflowCategory,
          WorkflowAdapterRunner,
        ] => [category, WORKFLOW_RUNNER_FACTORIES[category](loadRuntime)],
      ),
    ) as Record<WatcherInstalledWorkflowCategory, WorkflowAdapterRunner>,
  );
  const applicationRegistry = installWorkflowApplicationRegistry({
    hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
    requiredInstalledCategories: WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
    installations: WATCHER_INSTALLED_WORKFLOW_CATEGORIES.map((category) => ({
      category,
      hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
      runner: runners[category],
    })),
  });
  let classifierPromise: ReturnType<typeof createHeaderClassifier> | undefined;
  const loadClassifier = (headerHash: string) => {
    classifierPromise ??= (async () => {
      const [manifestJson, blueprintJson, deploymentInfoJson] =
        await Promise.all(
          [
            infrastructure.manifestPath,
            infrastructure.blueprintPath,
            infrastructure.deploymentInfoPath,
          ].map(
            async (path) =>
              await dependencies.readText(
                await requireCanonicalFile(path, dependencies),
              ),
          ),
        );
      const manifest: unknown = JSON.parse(manifestJson!);
      if (!matchesWatcherSignedDeploymentManifest(deploymentIdentity, manifest))
        throw new Error(
          "classifier manifest differs from the signed deployment manifest",
        );
      const transitionBinding = await bindFraudProofWorkflowDeployment({
        manifest,
        blueprintJson: blueprintJson!,
        deploymentInfo: JSON.parse(deploymentInfoJson!),
        category: "transitionTrace",
        headerHash,
        proverCredential: "00".repeat(28),
        stepDatumSchemas: TRANSITION_TRACE_WORKFLOW_DATUM_SCHEMAS,
      });
      const transitionTraceEventAuthority = createTransitionTraceEventAuthority(
        {
          binding: transitionBinding,
          l1: l1.source(
            `watcher-transition-events/${deploymentIdentity.hubOraclePolicyId}`,
          ),
        },
      );
      await watcherDeploymentReleaseFinalityAuthority(
        deploymentIdentity,
      ).verifyForWorkflow({
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
      });
      const lucid = await dependencies.makeLucid({
        network: watcherConfig.targetNetwork,
        slotConfig: watcherConfig.customNetwork?.slotConfig,
        provider: l1.provider,
      });
      const proverSecret = await readSecret({
        source: watcherConfig.proverWallet.keySource,
        dependencies,
        environment: environmentSnapshot,
        label: "watcher prover wallet",
      });
      const signer = dependencies.resolveSigner({
        network: watcherConfig.targetNetwork,
        secret: proverSecret,
      });
      const replayer = await createWatcherCatalogueReplayer({
        manifestJson: manifestJson!,
        blueprintJson: blueprintJson!,
        deploymentInfoJson: deploymentInfoJson!,
        headerHash,
        owner: signer.paymentKeyHash,
        lucid,
        network: watcherConfig.targetNetwork,
        deploymentIdentity,
        ...(options.onValidationTraceReplayStuck === undefined
          ? {}
          : { onReplayStuck: options.onValidationTraceReplayStuck }),
        ...(options.faultDetectorAlert === undefined
          ? {}
          : { faultDetectorAlert: options.faultDetectorAlert }),
      });
      return await createHeaderClassifier({
        transitionTraceEventAuthority,
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
        replayer,
        releaseFinalityAuthority:
          watcherDeploymentReleaseFinalityAuthority(deploymentIdentity),
      });
    })();
    return classifierPromise;
  };
  // The chain-driven operations' authority; they act only while admitted.
  const applicationAuthority = Object.freeze({
    isExecutable: () => allowExecution && admittedApplications.has(application),
    watcherConfig,
    infrastructure,
    deploymentIdentity,
    l1,
    dependencies,
    environment: environmentSnapshot,
    proofMaterials,
  });
  const methods: WatcherFaultProofApplication = {
    advanceReplayedLedger: watcherReplayCheckpointAdvance({
      watcherConfig,
      replayedLedger,
      retainedDaOwner,
      isAdmitted: () => admittedApplications.has(application),
    }),
    close: async () => {
      admittedApplications.delete(application);
      authorityGeneration += 1;
      replayContexts.clear();
      await retainedDaOwner.close();
    },
    schemaVersion: WATCHER_FAULT_PROOF_APPLICATION,
    hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
    installedCategories: WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
    runners,
    applicationRegistry,
    proofMaterials,
    retainedDaTransportStatus: retainedDaOwner.transportStatus,
    retainDecisionAuthorities: (decisionDigest) => {
      authorityGeneration += 1;
      for (const digest of replayContexts.keys())
        if (digest !== decisionDigest) replayContexts.delete(digest);
    },
    replayEventWindows: Object.freeze({
      verified: healthyHeaderEventWindow,
      capture: async (headerHash: string) =>
        await captureHeaderEventWindows(
          await loadClassifier(headerHash),
          headerHash,
        ),
    }),
    classifyHeader: async (input) => {
      const generation = authorityGeneration;
      assertWatcherStateQueueObservation(input.stateQueueObservation);
      assertWatcherStateQueueHeaderObservation(input.header);
      if (
        input.stateQueueObservation.hubOraclePolicyId !==
          deploymentIdentity.hubOraclePolicyId ||
        input.header.headerHash !== input.observation.headerHash ||
        !input.stateQueueObservation.finalizedHeaders.includes(input.header)
      ) {
        throw new Error(
          "classifier header is not from this deployment's authenticated queue",
        );
      }
      if (!admittedApplications.has(application)) {
        throw new Error(
          "watcher fault-proof production application is not admitted",
        );
      }
      const assertAuthority = () => {
        if (generation !== authorityGeneration) {
          throw new Error(
            "decision authority was invalidated during classification",
          );
        }
      };
      const completedDecision = await classifyWatcherReplayedHeader({
        request: input,
        assertAuthority,
        watcherConfig,
        retainedDaOwner,
        replayedLedger,
        loadClassifier,
      });
      assertAuthority();
      if (completedDecision.decision !== "fault_detected")
        return completedDecision;
      const replayContext = headerDecisionReplayContext(completedDecision);
      if (replayContext !== undefined)
        replayContexts.set(completedDecision.decisionDigest, replayContext);
      return completedDecision;
    },
    assertStartupReady: async (invocation) => {
      if (!admittedApplications.has(application))
        throw new Error("watcher fault-proof application is closed");
      const [readiness] = await resolveWatcherStartupReadiness({
        invocations: [invocation],
        memoizeReferenceScripts: false,
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
        watcherConfig,
        infrastructure,
        l1,
        dependencies,
        resolveCategoryReferences: (category, resolveReferenceScript) =>
          resolveFamilyApplicationReferences({
            record: FAMILY_APPLICATION_REGISTRY[category],
            resolveReferenceScript,
          }),
      });
      return readiness!;
    },
    assertStartupReadyBatch: async (invocations) => {
      if (!admittedApplications.has(application))
        throw new Error("watcher fault-proof application is closed");
      return await resolveWatcherStartupReadiness({
        invocations,
        memoizeReferenceScripts: true,
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
        watcherConfig,
        infrastructure,
        l1,
        dependencies,
        resolveCategoryReferences: (category, resolveReferenceScript) =>
          resolveFamilyApplicationReferences({
            record: FAMILY_APPLICATION_REGISTRY[category],
            resolveReferenceScript,
          }),
      });
    },
    verifyCompleted: async (input) => {
      if (!admittedApplications.has(application))
        throw new Error("watcher fault-proof application is not admitted");
      if (!WATCHER_INSTALLED_WORKFLOW_CATEGORIES.includes(input.category))
        throw new Error("completed workflow category is not installed");
      const [manifestJson, blueprintJson, deploymentJson] = await Promise.all(
        [
          infrastructure.manifestPath,
          infrastructure.blueprintPath,
          infrastructure.deploymentInfoPath,
        ].map(async (path) =>
          dependencies.readText(await requireCanonicalFile(path, dependencies)),
        ),
      );
      const manifest: unknown = JSON.parse(manifestJson!);
      if (!matchesWatcherSignedDeploymentManifest(deploymentIdentity, manifest))
        throw new Error(
          "completed workflow manifest differs from the signed deployment manifest",
        );
      // The removal must cite the prover's record: the credential a fresh
      // run's terminal names, else (an observed completion) the wallet's key.
      const proverCredential =
        input.terminal?.economics.proverCredential ??
        dependencies.resolveSigner({
          network: watcherConfig.targetNetwork,
          secret: await readSecret({
            source: watcherConfig.proverWallet.keySource,
            dependencies,
            environment: environmentSnapshot,
            label: "watcher prover wallet",
          }),
        }).paymentKeyHash;
      const binding = await bindFraudProofTerminalDeployment({
        manifest,
        blueprintJson: blueprintJson!,
        deploymentInfo: JSON.parse(deploymentJson!),
        category: input.category,
        headerHash: input.headerHash,
        proverCredential,
      });
      const finality = await watcherDeploymentReleaseFinalityAuthority(
        deploymentIdentity,
      ).verifyForWorkflow({
        hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
      });
      if (
        workflowJsonDigest(normalizeWorkflowJson(binding.releaseFinality)) !==
        workflowJsonDigest(normalizeWorkflowJson(finality))
      )
        throw new Error(
          "completed workflow changed its verified deployment release",
        );
      const authority = l1
        .source(
          watcherFaultProofSourceId({
            category: input.category,
            hubOraclePolicyId: deploymentIdentity.hubOraclePolicyId,
            localL1Source: watcherConfig.l1.source,
          }),
        )
        .snapshotAuthority({
          releaseFinality: binding.releaseFinality,
          observationDepth: "inclusion",
        });
      try {
        return await verifyCompletedFraudProofWorkflow({
          binding,
          authority,
          decisionDigest: input.decisionDigest,
          ...(input.terminal === undefined ? {} : { terminal: input.terminal }),
        });
      } catch (error) {
        if (error instanceof FraudProofL1CheckpointChangedError)
          return { kind: "pending", reason: "checkpoint_changed" };
        throw error;
      }
    },
    driveProvenCorrection: driveProvenCorrectionFrom(applicationAuthority),
    openOwnThreadCanceller: openOwnThreadCancellerFrom(applicationAuthority),
    sweepProofMaterials: sweepProofMaterialsFrom(applicationAuthority),
    runOrResume: async (invocation) => {
      if (!allowExecution) {
        throw new Error(
          "unsafe watcher fault-proof test application cannot execute transactions",
        );
      }
      if (!admittedApplications.has(application)) {
        throw new Error(
          "watcher fault-proof production application is not admitted",
        );
      }
      return await runOrResumeFraudProofWorkflow({
        ...invocation,
        applicationRegistry,
      });
    },
  };
  const application: WatcherFaultProofApplication = Object.freeze(
    unsafeExposeRuntimeLoaderForTest
      ? { ...methods, unsafeLoadRuntimeForTest: loadRuntime }
      : methods,
  );
  admittedApplications.add(application);
  return application;
}
