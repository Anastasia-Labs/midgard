import { readFile } from "node:fs/promises";
import { join } from "node:path";

import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { createTransitionTraceEventAuthority } from "@al-ft/midgard-fault-proofs/transition-trace/l1-events";
import { createCatalogueCompleteCanonicalReplay } from "@al-ft/midgard-fault-proofs/workflow/catalogue-replay";
import {
  authenticatedStateQueueObservationDigest,
  classifyHeader,
  createHeaderClassifier,
} from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import {
  computeFraudProofWorkflowId,
  FRAUD_PROOF_WORKFLOW_IDENTITY_SCHEMA_VERSION,
} from "@al-ft/midgard-fault-proofs/workflow/identity";
import {
  computeFraudProofReleaseFinalityPolicyDigest,
  FRAUD_PROOF_RELEASE_FINALITY_AUTHORITY,
  FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
} from "@al-ft/midgard-fault-proofs/workflow/release-finality-policy";
import { decodeBlock, openSqliteFactStore } from "@al-ft/midgard-l1-follower";
import {
  SIM_ORIGIN,
  SimChain,
  simStoreOptions,
  simUniverse,
} from "@al-ft/midgard-l1-follower/testing";
import { CANONICAL_EVIDENCE_SOURCE_SCHEMA_VERSION } from "@al-ft/midgard-sdk/fraud-proof";
import {
  credentialToAddress,
  type LucidEvolution,
} from "@lucid-evolution/lucid";
import {
  createWatcherFaultProofL1Source,
  WATCHER_FAULT_PROOF_SOURCE_ID_PREFIX,
  WATCHER_INSTALLED_WORKFLOW_CATEGORIES,
  type WatcherFaultProofJob,
} from "mg-challenger";
import {
  createFollowerRawReads,
  createWatcherProofRetention,
  createWatcherProofRosterRetention,
  readWatcherObservation,
  watcherProjection,
  watcherUnitHistoryPolicies,
} from "mg-challenger/replayed-ledger";

import type { REQUIRED_STATE_CORRECTION_RECOVERY_DRILL_IDS } from "./e2e-state-correction-acceptance.required-state-correction-recovery-drill-ids.js";
import { sha256 } from "./e2e-state-correction-reconciliation.parse-kupo-matches.js";
import {
  buildCanonicalDoubleSpendBlock,
  buildCommitFaultTx,
  buildProtocolInitTx,
  h28,
  makeSimProjectionDeployment,
  ONE_SHOT,
  scriptAddress,
} from "./e2e-state-correction-runner.recovery-sim-chain.js";

export type RecoveryDrillId =
  (typeof REQUIRED_STATE_CORRECTION_RECOVERY_DRILL_IDS)[number];

export const WATCHER_JOURNAL_DB_FILE = "watcher-journals.sqlite";
export const DRILL_LAUNCH_SCOPE = WATCHER_INSTALLED_WORKFLOW_CATEGORIES;

export type DrillExecutionResult = {
  readonly beforeJournalSha256: string;
  readonly afterJournalSha256: string;
  readonly duplicateSubmissionCount: number;
  readonly lostEvidenceCount: number;
  readonly verifiedBeforeReconciliationCount: number;
  readonly unrecoverableWorkflowCount: number;
  readonly manualRepairCount: number;
};

export const completedRunnerOutcome = (
  hubOraclePolicyId: string,
  job: WatcherFaultProofJob,
  removalTxHash: string,
  confirmationDepth: number,
) => ({
  kind: "completed" as const,
  result: {
    kind: "completed" as const,
    workflowId: computeFraudProofWorkflowId({
      schemaVersion: FRAUD_PROOF_WORKFLOW_IDENTITY_SCHEMA_VERSION,
      hubOraclePolicyId,
      category: job.category,
      target: { headerHash: job.headerHash },
      decisionDigest: job.decisionDigest,
    }),
    terminal: {
      correction: { removalTxHash },
      observedAt: { confirmationDepth },
    },
  },
});

export const journalFileSha256 = async (
  journalRoot: string,
): Promise<string> => {
  const bytes = await readFile(join(journalRoot, WATCHER_JOURNAL_DB_FILE));
  return sha256(bytes);
};

export const waitUntil = async (
  label: string,
  predicate: () => boolean,
  timeoutMs = 15_000,
): Promise<void> => {
  const deadline = Date.now() + timeoutMs;
  while (!predicate()) {
    if (Date.now() > deadline) {
      throw new Error(`recovery drill timed out waiting for ${label}`);
    }
    await new Promise((resolve) => setTimeout(resolve, 10));
  }
};

export const makeDecisionAndObservations = async ({
  hubOraclePolicyId,
  blueprintHash,
  releaseDepth,
  ordinal,
}: {
  readonly hubOraclePolicyId: string;
  readonly blueprintHash: string;
  readonly releaseDepth: number;
  readonly ordinal: number;
}) => {
  const fault = await buildCanonicalDoubleSpendBlock(ordinal);
  const { deployment, authority, eventScripts } =
    makeSimProjectionDeployment(hubOraclePolicyId);
  const securityParameter = releaseDepth + 4;
  const chain = new SimChain(simUniverse(), SIM_ORIGIN);
  const roster = createWatcherProofRosterRetention();
  const store = openSqliteFactStore({
    ...simStoreOptions(
      [watcherProjection(deployment)],
      securityParameter,
      "sqlite",
    ),
    pruneFloors: [roster.floor],
    path: ":memory:",
  });
  const start = await store.start();
  if (start.kind !== "ready") {
    throw new Error(`recovery follower store failed to start: ${start.kind}`);
  }
  const initialized = await store.initialize(SIM_ORIGIN);
  if (initialized.kind !== "initialized") {
    throw new Error(
      `recovery follower store failed to initialize: ${initialized.kind}`,
    );
  }
  const fundingBlock = chain.forward([
    {
      inputs: [ONE_SHOT],
      outputs: [
        {
          address: scriptAddress(deployment.hubOracleMint),
          lovelace: 10_000_000n,
        },
      ],
      nonce: 899_999,
    },
  ]);
  const fundingTxHash = fundingBlock.encoded.txHashes[0]!;
  const appliedFunding = await store.applyBlock(
    decodeBlock(fundingBlock.encoded.raw),
  );
  if (appliedFunding.kind !== "applied") {
    throw new Error(`recovery funding block rejected: ${appliedFunding.kind}`);
  }
  const initBlock = chain.forward([
    buildProtocolInitTx(deployment, eventScripts, {
      txHash: fundingTxHash,
      index: 0,
    }),
  ]);
  const initTxHash = initBlock.encoded.txHashes[0]!;
  const decodedInit = decodeBlock(initBlock.encoded.raw);
  const appliedInit = await store.applyBlock(decodedInit);
  if (appliedInit.kind !== "applied") {
    throw new Error(`recovery init block rejected: ${appliedInit.kind}`);
  }
  const commitPointBeforeFault = decodedInit.point;
  const commitBlock = chain.forward([
    buildCommitFaultTx(
      deployment,
      { txHash: initTxHash, index: 2 },
      { txHash: initTxHash, index: 1 },
      fault,
      900_001 + ordinal,
    ),
  ]);
  const appliedCommit = await store.applyBlock(
    decodeBlock(commitBlock.encoded.raw),
  );
  if (appliedCommit.kind !== "applied") {
    throw new Error(`recovery commit block rejected: ${appliedCommit.kind}`);
  }

  const readObservation = async (depth: number) => {
    const read = await readWatcherObservation(store, {
      authority,
      sourceId: `recovery-drill:${ordinal.toString()}`,
      depth,
      releaseDepth,
    });
    if (read.kind !== "ok") {
      throw new Error(
        `recovery observation unready (${read.reason}): ${read.detail}`,
      );
    }
    return read.observation;
  };

  const advanceEmptyBlocks = async (count: number) => {
    for (let i = 0; i < count; i += 1) {
      const next = chain.forward([]);
      const applied = await store.applyBlock(decodeBlock(next.encoded.raw));
      if (applied.kind !== "applied") {
        throw new Error(`recovery empty block rejected: ${applied.kind}`);
      }
    }
  };

  const unitHistoryPolicies = watcherUnitHistoryPolicies(deployment);
  const rawReads = createFollowerRawReads(store, {
    stateQueuePolicyId: deployment.stateQueueMint,
    unitHistoryPolicies,
  });
  const proofRetention = createWatcherProofRetention(store, {
    unitHistoryPolicies,
    stateQueuePolicyId: deployment.stateQueueMint,
    roster,
    fraudProofSpend: deployment.fraudProofSpend,
  });
  const l1 = createWatcherFaultProofL1Source({
    store,
    rawReads,
    pending: {
      atTip: async () => {
        const view = await store.currentView();
        if (view === null) {
          throw new Error("recovery follower store has no cursor");
        }
        return { view, pending: [] };
      },
      latest: async () => [],
    },
    sourceId: `${WATCHER_FAULT_PROOF_SOURCE_ID_PREFIX}recovery-drill:${ordinal.toString()}`,
    proofRetention,
  });

  const policy = {
    confirmationDepth: releaseDepth,
    automaticRecoveryMaxDepth: 2160 as const,
    deepRollbackPolicy: "automated_rewind_replay_incident-v1" as const,
  };
  const releaseFinality = {
    schemaVersion: FRAUD_PROOF_RELEASE_FINALITY_POLICY_SCHEMA_VERSION,
    hubOraclePolicyId,
    blueprintHash,
    policyDigest: computeFraudProofReleaseFinalityPolicyDigest(policy),
    policy,
  };
  const historyParameters = {
    inlineLimitBytes: 512n,
    maxPayloadBytes: 5000n,
    maxPayloadNodes: 512n,
    retentionAddresses: {
      deposit: credentialToAddress("Preprod", {
        type: "Script",
        hash: eventScripts.depositHistoryData,
      }),
      withdrawal: credentialToAddress("Preprod", {
        type: "Script",
        hash: eventScripts.withdrawalHistoryData,
      }),
    },
  };
  const transitionTraceEventAuthority = createTransitionTraceEventAuthority({
    binding: {
      hubOraclePolicyId,
      blueprintHash,
      network: "Preprod" as const,
      releaseFinality,
      resolvedContracts: {
        hubOraclePolicyId,
        contracts: { transitionTrace: { history: historyParameters } },
      },
      definition: { headerHash: fault.headerHash },
    } as Parameters<typeof createTransitionTraceEventAuthority>[0]["binding"],
    l1,
  });
  const lucid = {
    utxosAt: async () => {
      throw new Error(
        "Transaction-only recovery block does not read event history UTxOs",
      );
    },
  } as unknown as LucidEvolution;
  const replayer = createCatalogueCompleteCanonicalReplay({
    lucid,
    l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
    network: "Preprod",
    hubOraclePolicyId,
    minimumConfirmationDepth: releaseDepth,
    owner: h28(0xb1),
    history: {
      deposit: {
        ...historyParameters,
        retentionAddress: historyParameters.retentionAddresses.deposit,
      },
      withdrawal: {
        ...historyParameters,
        retentionAddress: historyParameters.retentionAddresses.withdrawal,
      },
    },
  });
  const classifier = await createHeaderClassifier({
    hubOraclePolicyId,
    replayer,
    releaseFinalityAuthority: {
      authorityVersion: FRAUD_PROOF_RELEASE_FINALITY_AUTHORITY,
      verifyForWorkflow: async () => releaseFinality,
    },
    transitionTraceEventAuthority,
  });

  const classifyFromObservation = async (
    observation: Awaited<ReturnType<typeof readObservation>>,
    daMode: "available" | "missing" | "withholding",
  ) => {
    const headerObs = observation.finalizedHeaders[0];
    if (headerObs === undefined) {
      throw new Error("recovery observation missing committed fault header");
    }
    const headerObservation = {
      schemaVersion: CANONICAL_EVIDENCE_SOURCE_SCHEMA_VERSION,
      sourceMode: "local_node" as const,
      provenance: {
        trustClass: "authenticated_cardano_l1" as const,
        sourceId: `recovery-drill:${ordinal.toString()}`,
        grade: "security" as const,
      },
      chainPoint: {
        slot: BigInt(headerObs.observedSlot),
        blockHash: headerObs.observedBlockHash,
      },
      confirmationDepth: releaseDepth,
      headerHash: fault.headerHash,
      header: fault.header,
    };
    const sources = [
      {
        sourceId: "public-l1-da-drill",
        fetchPayloadByHeaderHash: async () => {
          if (daMode === "missing") {
            return {
              ok: false as const,
              sourceId: "public-l1-da-drill",
              reason: "not_found" as const,
              attempts: [],
            };
          }
          if (daMode === "withholding") {
            return {
              ok: false as const,
              sourceId: "public-l1-da-drill",
              reason: "timeout" as const,
              attempts: [],
            };
          }
          return {
            ok: true as const,
            sourceId: "public-l1-da-drill",
            sourcePeerId: "public-da-peer-1",
            payloadEnvelopeCbor: fault.payloadEnvelopeCbor,
            attempts: [],
            provenance: {
              trustClass: "public_or_permissionless_da" as const,
              sourceId: "public-l1-da-drill/public-da-peer-1",
              grade: "security" as const,
            },
          };
        },
      },
    ];
    return await classifyHeader({
      classifier,
      observation: headerObservation,
      authenticatedObservationDigest:
        await authenticatedStateQueueObservationDigest({
          observation: headerObservation,
          minimumConfirmationDepth: 1,
        }),
      sources,
    });
  };

  return {
    fault,
    deployment,
    chain,
    store,
    securityParameter,
    proofRetention,
    commitPointBeforeFault,
    initTxHash,
    readObservation,
    advanceEmptyBlocks,
    classifyFromObservation,
    close: async () => {
      await store.close();
    },
  };
};
