import type { WorkflowAdapterRunnerInput } from "@al-ft/midgard-fault-proofs/workflow/adapters";
import type { CompleteCanonicalReplayContext } from "@al-ft/midgard-fault-proofs/workflow/complete-replay";
import {
  applyFamilyApplicationRecord,
  type FamilyApplicationRecord,
  type FamilyApplicationWorkflowIdentity,
} from "@al-ft/midgard-fault-proofs/workflow/family-application";
import { FAMILY_APPLICATION_REGISTRY } from "@al-ft/midgard-fault-proofs/workflow/family-application-registry";
import type { HeaderDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type { FraudProofL1Source } from "@al-ft/midgard-fault-proofs/workflow/l1-source";
import { PREDECESSOR_LEDGER_PROOF_CATEGORIES } from "@al-ft/midgard-fault-proofs/workflow/replay-requirements";
import { FRAUD_PROOF_CATALOGUE_CATEGORY_IDS } from "@al-ft/midgard-sdk/core";
import { type Provider, validatorToAddress } from "@lucid-evolution/lucid";
import { afterAll, beforeAll, describe, expect, it, vi } from "vitest";

import { watcherFaultProofSourceId } from "../../src/fault-proofs/fault-proof-application.build-common-infrastructure.js";
import { unsafeCreateWatcherFaultProofApplicationForTest } from "../../src/fault-proofs/fault-proof-application.create-watcher-fault-proof-readiness-application.js";
import {
  WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
  type WatcherFaultProofApplicationDependencies,
  type WatcherInstalledWorkflowCategory,
} from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import { watcherDeploymentReleaseFinalityAuthority } from "../../src/runtime/deployment-identity.watcher-deployment-availability-challenge-authority.js";
import { fundingTerminal } from "../funding/funding-handoff-fixture.js";
import { WATCHER_HISTORY_FIXTURE_BOUNDS } from "../support/deployment-authority-fixture.build-watcher-authority-contracts.js";
import {
  HEADER_HASH,
  observation,
  OBSERVATION_DIGEST,
  queueHeader,
  queueObservation,
} from "./fault-proof-application.queue-header-fixture.js";
import {
  admittedWatcherConfig,
  AUTHORITY,
  dependencies,
  DEPLOYMENT,
  FORWARDED_RUNTIME_CONFIG_PATH,
  infrastructure,
  rawConfig,
  testFaultProofL1,
  transportFactory,
} from "./fault-proof-application.raw-config.js";

/** Only the classifier supplies the live context. The watcher's runtime
 * loader and the family record's requirements run for real. */
const classifier = vi.hoisted(() => ({
  hubOraclePolicyId: "",
  contexts: new WeakMap<object, CompleteCanonicalReplayContext | undefined>(),
  decision: undefined as HeaderDecision | undefined,
  releaseFinality: undefined as unknown,
}));

vi.mock("@al-ft/midgard-fault-proofs", async (load) => {
  const actual = await load<typeof import("@al-ft/midgard-fault-proofs")>();
  const bound = () => ({
    hubOraclePolicyId: classifier.hubOraclePolicyId,
    resolvedContracts: {
      contracts: Object.fromEntries(
        [
          ["fabricatedDeposit", "depositHistoryRetentionSpend"],
          ["fabricatedWithdrawal", "withdrawalHistoryRetentionSpend"],
        ].map(([category, retention]) => [
          category,
          {
            history: {
              inlineLimitBytes: BigInt(
                WATCHER_HISTORY_FIXTURE_BOUNDS.inlineLimitBytes,
              ),
              maxPayloadBytes: BigInt(
                WATCHER_HISTORY_FIXTURE_BOUNDS.maxPayloadBytes,
              ),
              maxPayloadNodes: BigInt(
                WATCHER_HISTORY_FIXTURE_BOUNDS.maxPayloadNodes,
              ),
              retentionAddress: validatorToAddress("Preprod", {
                type: "PlutusV3",
                script: AUTHORITY.contracts[retention!]!.contract.cborHex,
              }),
            },
          },
        ]),
      ),
    },
  });
  return {
    ...actual,
    // The watcher's classifier loader binds the compiled blueprint; the
    // synthetic deployment fixture has none, so the bindings are tokens that
    // carry its deployment identity and the explicit history configuration.
    bindFraudProofWorkflowDeployment: async () => bound(),
    bindFraudProofTerminalDeployment: async () => ({
      hubOraclePolicyId: classifier.hubOraclePolicyId,
      releaseFinality: classifier.releaseFinality,
    }),
    createTransitionTraceEventAuthority: () => bound(),
    createHeaderClassifier: async (
      input: Parameters<typeof actual.createHeaderClassifier>[0],
    ) => ({
      classifierVersion: "midgard-production-header-classifier-v1",
      hubOraclePolicyId: input.hubOraclePolicyId,
      launchScope: input.replayer.launchScope,
    }),
    classifyHeader: async () => {
      if (classifier.decision === undefined) {
        throw new Error("test issued no classifier decision");
      }
      return classifier.decision;
    },
    headerDecisionReplayContext: (decision: HeaderDecision) => {
      if (!classifier.contexts.has(decision)) {
        throw new Error("production header decision was not module-admitted");
      }
      return classifier.contexts.get(decision);
    },
  };
});

/** Hand-built queue observations stand in for the production source's admission. */
vi.mock("@al-ft/midgard-replica/state-queue", async (load) => ({
  ...(await load<typeof import("@al-ft/midgard-replica/state-queue")>()),
  assertWatcherStateQueueObservation: (value: object) => {
    if (value !== queueObservation)
      throw new Error("test queue observation was not admitted");
  },
  assertWatcherStateQueueHeaderObservation: (value: object) => {
    if (value !== queueHeader)
      throw new Error("test queue header was not admitted");
  },
}));

classifier.hubOraclePolicyId = DEPLOYMENT;

const decisionDigestFor = (category: WatcherInstalledWorkflowCategory) =>
  `${FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[category]}${"0".repeat(56)}`;

/** Issue a live decision with its optional module-owned context. */
const issue = (
  category: WatcherInstalledWorkflowCategory,
  replayContext: CompleteCanonicalReplayContext | undefined,
): HeaderDecision => {
  const decision: HeaderDecision = Object.freeze({
    schemaVersion: "midgard-production-header-decision-v1",
    classifierVersion: "midgard-production-header-classifier-v1",
    hubOraclePolicyId: DEPLOYMENT,
    headerHash: HEADER_HASH,
    authenticatedObservationDigest: OBSERVATION_DIGEST,
    payloadEnvelopeSha256: "26".repeat(32),
    payloadSha256: "27".repeat(32),
    replayVersion: "midgard-complete-canonical-replay-v1",
    replayDigest: "28".repeat(32),
    launchScope: WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
    launchScopeDigest: "29".repeat(32),
    classificationDigest: "2a".repeat(32),
    decisionDigest: decisionDigestFor(category),
    decision: "fault_detected",
    category,
    violationId: `${category}_v1`,
    detectionId: `${category}_v1:0`,
    position: "0",
  });
  classifier.contexts.set(decision, replayContext);
  return decision;
};

/** A context carrying the authenticated predecessor; its content is opaque here. */
const PREDECESSOR_CONTEXT = Object.freeze({
  predecessor: Object.freeze({}),
}) as unknown as CompleteCanonicalReplayContext;

const REPLAY_CONTEXT_FAMILIES = WATCHER_INSTALLED_WORKFLOW_CATEGORIES.filter(
  (category) =>
    FAMILY_APPLICATION_REGISTRY[category].requires.includes("replayContext"),
);

describe("watcher fault decision replay context", () => {
  let deps: WatcherFaultProofApplicationDependencies;
  let application: ReturnType<
    typeof unsafeCreateWatcherFaultProofApplicationForTest
  >;

  /** Starts the application, as each watcher process does. */
  const start = () =>
    unsafeCreateWatcherFaultProofApplicationForTest(
      {
        l1: testFaultProofL1(),
        watcherConfig: admittedWatcherConfig(),
        deploymentIdentity: AUTHORITY.result,
        infrastructure: infrastructure(),
        unsafeTransportFactoryForTest: transportFactory().factory,
      },
      deps,
      {
        MIDGARD_WATCHER_PROVER_KEY: "word ".repeat(24).trim(),
      },
    );

  beforeAll(() => {
    deps = dependencies();
    application = start();
  });

  afterAll(async () => {
    await application?.close();
  });

  const classify = async (decision: HeaderDecision) => {
    classifier.decision = decision;
    try {
      return await application.classifyHeader({
        observation,
        stateQueueObservation: queueObservation,
        header: queueHeader,
        authenticatedObservationDigest: OBSERVATION_DIGEST,
      });
    } finally {
      classifier.decision = undefined;
    }
  };

  /**
   * What the family's runner would see: the watcher loads the runtime for
   * the decision and applies the family's real record, whose `requires`
   * gate is the only thing under test, so construction is stubbed.
   * `whileLoading` runs once the runner has started the load and before the
   * load has finished, as a shutdown or rollback would.
   */
  const applyRecordFor = async <
    Category extends WatcherInstalledWorkflowCategory,
  >(
    category: Category,
    whileLoading?: () => void,
  ) => {
    const execution = {
      category,
      hubOraclePolicyId: DEPLOYMENT,
      headerHash: HEADER_HASH,
      runtimeConfigPath: FORWARDED_RUNTIME_CONFIG_PATH,
      decisionDigest: decisionDigestFor(category),
      actuationPermit: Object.freeze({
        permitVersion: "midgard-production-workflow-actuation-permit-v1",
      }),
    } as unknown as WorkflowAdapterRunnerInput;
    const loading = application.unsafeLoadRuntimeForTest({
      runtimeConfigPath: FORWARDED_RUNTIME_CONFIG_PATH,
      invocation: execution,
    });
    whileLoading?.();
    const loaded = await loading;
    const resolvedBefore = vi.mocked(deps.resolveReferenceScript).mock.calls
      .length;
    const entry = FAMILY_APPLICATION_REGISTRY[category];
    const record = {
      ...entry,
      bindConfig: () => undefined,
      constructWorkflow: async () => ({
        binding: {
          hubOraclePolicyId: DEPLOYMENT,
          definition: { category, headerHash: HEADER_HASH },
        },
        decisionDigest: execution.decisionDigest,
      }),
      execute: async () => undefined,
    } as unknown as FamilyApplicationRecord<
      Category,
      unknown,
      FamilyApplicationWorkflowIdentity<Category>
    >;
    try {
      const applied = await applyFamilyApplicationRecord({
        record,
        infrastructure: loaded.infrastructure,
        resolveReferenceScript: loaded.resolveReferenceScript,
        invocation: {
          hubOraclePolicyId: DEPLOYMENT,
          category,
          headerHash: HEADER_HASH,
        },
      });
      return {
        applied,
        replayContext: loaded.infrastructure.replayContext,
        resolvedContractNames: vi
          .mocked(deps.resolveReferenceScript)
          .mock.calls.slice(resolvedBefore)
          .map(([input]) => input.contractName)
          .sort(),
      };
    } finally {
      await loaded.close();
    }
  };

  it("loads a structural transition proof with only the classifier's L1 events", async () => {
    const context = {
      transitionTraceEvents: {
        headerHash: HEADER_HASH,
        snapshotDigest: "ac".repeat(32),
        evidenceDigest: "ad".repeat(32),
      },
    };
    const decision = issue("transitionTrace", context);
    await expect(classify(decision)).resolves.toBe(decision);
    const loaded = await applyRecordFor("transitionTrace");
    expect(loaded.replayContext).toBe(context);
    application.retainDecisionAuthorities(null);
  });

  it.each(PREDECESSOR_LEDGER_PROOF_CATEGORIES)(
    "admits a %s fault decision with the predecessor and hands the context to the family at load time",
    async (category) => {
      const decision = issue(category, PREDECESSOR_CONTEXT);
      await expect(classify(decision)).resolves.toBe(decision);
      const { applied, replayContext, resolvedContractNames } =
        await applyRecordFor(category);
      expect(replayContext).toBe(PREDECESSOR_CONTEXT);
      expect(Object.keys(applied.referenceScriptOutRefs)).toEqual(
        Object.keys(FAMILY_APPLICATION_REGISTRY[category].roster),
      );
      expect(resolvedContractNames).toEqual(
        Object.values(FAMILY_APPLICATION_REGISTRY[category].roster).sort(),
      );
      // The acting load builds its lease coordinator from nothing: removal is
      // coordinated locally and no Midgard node admin key is read.
      expect(deps.createLeaseCoordinator).toHaveBeenCalled();
      for (const call of vi.mocked(deps.createLeaseCoordinator).mock.calls) {
        expect(call).toEqual([]);
      }
      application.retainDecisionAuthorities(null);
    },
  );

  it.each(REPLAY_CONTEXT_FAMILIES)(
    "keeps a %s run's replay context when its decision's authority is withdrawn while the runtime loads",
    async (category) => {
      const decision = issue(category, PREDECESSOR_CONTEXT);
      await expect(classify(decision)).resolves.toBe(decision);
      // Shutdown and rollback withdraw every decision's authority at once.
      // The run already started keeps the context it started with: its
      // revoked permit, not a missing context, is what stops it.
      await expect(
        applyRecordFor(category, () =>
          application.retainDecisionAuthorities(null),
        ),
      ).resolves.toBeDefined();
      // A run started after the withdrawal is handed no context.
      await expect(applyRecordFor(category)).rejects.toThrow(
        `${category} application requires replayContext, which the host did not supply`,
      );
    },
  );

  it.each(REPLAY_CONTEXT_FAMILIES)(
    "hands a restarted %s runner its replay context once recovery classifies the header again",
    async (category) => {
      const decided = issue(category, PREDECESSOR_CONTEXT);
      await expect(classify(decided)).resolves.toBe(decided);
      await expect(applyRecordFor(category)).resolves.toBeDefined();
      // The context lived in the stopped process's memory only.
      await application.close();
      application = start();
      await expect(applyRecordFor(category)).rejects.toThrow(
        `${category} application requires replayContext, which the host did not supply`,
      );
      // Recovery classifies every queued header of a fresh process again,
      // and the same header and evidence seal the same decision digest.
      const reclassified = issue(category, PREDECESSOR_CONTEXT);
      expect(reclassified.decisionDigest).toBe(decided.decisionDigest);
      await expect(classify(reclassified)).resolves.toBe(reclassified);
      await expect(applyRecordFor(category)).resolves.toBeDefined();
      application.retainDecisionAuthorities(null);
    },
  );
});

describe("watcher admitted runtime configuration", () => {
  it("uses the injected config for classify and verifyCompleted", async () => {
    const admittedConfig = rawConfig();
    const deps = dependencies();
    const sourceIds: string[] = [];
    const proverPhrase = "word ".repeat(24).trim();
    const application = unsafeCreateWatcherFaultProofApplicationForTest(
      {
        l1: {
          provider: {} as Provider,
          source: (sourceId) => {
            sourceIds.push(sourceId);
            return {
              sourceId,
              snapshotAuthority: () => {
                throw new Error("completion verification reached L1");
              },
            } as unknown as FraudProofL1Source;
          },
        },
        watcherConfig: admittedWatcherConfig(),
        deploymentIdentity: AUTHORITY.result,
        infrastructure: infrastructure(),
        unsafeTransportFactoryForTest: transportFactory().factory,
      },
      deps,
      { MIDGARD_WATCHER_PROVER_KEY: proverPhrase },
    );
    classifier.releaseFinality =
      await watcherDeploymentReleaseFinalityAuthority(
        AUTHORITY.result,
      ).verifyForWorkflow({ hubOraclePolicyId: DEPLOYMENT });
    try {
      const decision = issue("doubleSpend", undefined);
      classifier.decision = decision;
      await expect(
        application.classifyHeader({
          observation,
          stateQueueObservation: queueObservation,
          header: queueHeader,
          authenticatedObservationDigest: OBSERVATION_DIGEST,
        }),
      ).resolves.toBe(decision);
      expect(deps.resolveSigner).toHaveBeenCalledWith({
        network: "Preprod",
        secret: proverPhrase,
      });

      await expect(
        application.verifyCompleted({
          category: "doubleSpend",
          headerHash: HEADER_HASH,
          decisionDigest: decisionDigestFor("doubleSpend"),
          terminal: fundingTerminal(
            HEADER_HASH,
            "aa".repeat(32),
            "bb".repeat(32),
          ),
        }),
      ).rejects.toThrow("completion verification reached L1");
      expect(sourceIds).toContain(
        watcherFaultProofSourceId({
          category: "doubleSpend",
          hubOraclePolicyId: DEPLOYMENT,
          localL1Source: admittedConfig.l1.source,
        }),
      );
    } finally {
      classifier.decision = undefined;
      await application.close();
    }
  });
});
