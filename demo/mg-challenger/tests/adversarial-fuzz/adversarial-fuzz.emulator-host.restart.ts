import {
  createWorkflowActuationPermitController,
  isWorkflowActuationRevokedError,
  type WorkflowActuationPermit,
  type WorkflowActuationPermitController,
} from "@al-ft/midgard-fault-proofs/workflow/actuation-permit";
import type { HeaderFaultDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";
import {
  createWorkflowObjectiveWallet,
  type WorkflowObjectiveWallet,
} from "@al-ft/midgard-fault-proofs/workflow/workflow-run";
import { CML } from "@lucid-evolution/lucid";

import type {
  WatcherFaultProofApplication,
  WatcherInstalledWorkflowCategory,
} from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import type { BuiltStateQueueObservations } from "./adversarial-fuzz.emulator-host.observations.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";

export type SubmitHook = (txHash: string, txCbor: string) => void;

export type RecordedSubmittedTx = Readonly<{
  readonly txHash: string;
  readonly mintedPolicies: ReadonlySet<string>;
}>;

export type DrivenProofOutcome = Readonly<{
  readonly terminal: FraudProofWorkflowTerminal;
  readonly activeApplication: WatcherFaultProofApplication;
  readonly restarted: boolean;
}>;

/** Collect policy IDs that `txCbor` mints with strictly positive quantity. */
export const mintedPositivePolicies = (txCbor: string): ReadonlySet<string> => {
  const minted = new Set<string>();
  const tx = CML.Transaction.from_cbor_hex(txCbor);
  const body = tx.body();
  const mint = body.mint();
  try {
    if (mint === undefined) return minted;
    const policies = mint.keys();
    try {
      for (let i = 0; i < policies.len(); i += 1) {
        const policy = policies.get(i);
        const policyHex = policy.to_hex();
        const assets = mint.get_assets(policy);
        if (assets !== undefined) {
          const names = assets.keys();
          try {
            for (let j = 0; j < names.len(); j += 1) {
              const name = names.get(j);
              try {
                if ((assets.get(name) ?? 0n) > 0n) minted.add(policyHex);
              } finally {
                name.free();
              }
            }
          } finally {
            names.free();
            assets.free();
          }
        }
        policy.free();
      }
    } finally {
      policies.free();
    }
    return minted;
  } finally {
    mint?.free();
    body.free();
    tx.free();
  }
};

/**
 * Verify that Phase 2 after a simulated crash resumed from standing on-chain
 * state with zero duplicate tx hashes and zero re-submitted init/proof mints.
 */
export const assertPostRestartResumeInvariants = ({
  deployment,
  phase1Txs,
  phase2Txs,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly phase1Txs: readonly RecordedSubmittedTx[];
  readonly phase2Txs: readonly RecordedSubmittedTx[];
}>): void => {
  if (phase1Txs.length === 0) {
    throw new Error(
      "Simulated restart triggered before Phase 1 submitted any proof tx",
    );
  }
  const seen = new Set<string>();
  for (const tx of phase1Txs) {
    if (seen.has(tx.txHash)) {
      throw new Error(`Duplicate txHash ${tx.txHash} within Phase 1`);
    }
    seen.add(tx.txHash);
  }
  for (const tx of phase2Txs) {
    if (seen.has(tx.txHash)) {
      throw new Error(
        `Post-restart watcher re-submitted duplicate txHash ${tx.txHash}`,
      );
    }
    seen.add(tx.txHash);
  }
  const checks: readonly (readonly [string, string])[] = [
    [
      deployment.contracts.computationThread.policyId,
      "init (minted computation_thread again)",
    ],
    [deployment.contracts.fraudProof.policyId, "fraud_proof token minting"],
    [
      deployment.contracts.fraudProofContracts.validationTraceDispute.case
        .policyId,
      "validation_trace case minting",
    ],
  ];
  for (const [policyId, label] of checks) {
    if (
      phase1Txs.some((tx) => tx.mintedPolicies.has(policyId)) &&
      phase2Txs.some((tx) => tx.mintedPolicies.has(policyId))
    ) {
      throw new Error(
        `Post-restart watcher re-submitted ${label} instead of resuming standing on-chain state`,
      );
    }
  }
};

export type RestartSession = {
  readonly application: () => WatcherFaultProofApplication;
  readonly decision: () => HeaderFaultDecision;
  readonly permit: () => WorkflowActuationPermit;
  readonly objectiveWallet: () => WorkflowObjectiveWallet;
  readonly isRestarted: () => boolean;
  readonly phase1Count: () => number;
  readonly handleRevocation: (error: unknown) => Promise<boolean>;
  readonly restartIfRevoked: () => Promise<boolean>;
  readonly assertCompleted: () => void;
  readonly cleanup: (hadError: boolean) => Promise<void>;
};

export const createRestartSession = ({
  deployment,
  application,
  decision,
  observations,
  headerHash,
  restartAfterTx,
  setSubmitHook,
  createFreshApplication,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly application: WatcherFaultProofApplication;
  readonly decision: HeaderFaultDecision;
  readonly observations: BuiltStateQueueObservations;
  readonly headerHash: string;
  readonly restartAfterTx: number | undefined;
  readonly setSubmitHook: (hook: SubmitHook | undefined) => void;
  readonly createFreshApplication: () => Promise<WatcherFaultProofApplication>;
}>): RestartSession => {
  const category = decision.category;
  let activeApp = application;
  let activeDecision = decision;
  let permitCtrl: WorkflowActuationPermitController =
    createWorkflowActuationPermitController({
      decision: activeDecision,
      rollbackGeneration: "1",
    });
  let wallet = createWorkflowObjectiveWallet({ category, headerHash });
  const phase1Txs: RecordedSubmittedTx[] = [];
  const phase2Txs: RecordedSubmittedTx[] = [];
  let revoked = false;
  let restarted = false;

  const installHook = (phase: 1 | 2): void => {
    setSubmitHook((txHash, txCbor) => {
      const entry = { txHash, mintedPolicies: mintedPositivePolicies(txCbor) };
      if (phase === 1) {
        phase1Txs.push(entry);
        if (
          restartAfterTx !== undefined &&
          restartAfterTx > 0 &&
          !revoked &&
          phase1Txs.length >= restartAfterTx
        ) {
          revoked = true;
          permitCtrl.revoke("simulated_crash");
        }
      } else {
        phase2Txs.push(entry);
      }
    });
  };
  installHook(1);

  const performRestart = async (): Promise<void> => {
    setSubmitHook(undefined);
    deployment.emulator.awaitBlock(1);
    await activeApp.close();
    activeApp = await createFreshApplication();
    const decision2 = await activeApp.classifyHeader({
      observation: observations.observation,
      stateQueueObservation: observations.stateQueueObservation,
      header: observations.header,
      authenticatedObservationDigest:
        observations.authenticatedObservationDigest,
      ...(observations.predecessor === undefined
        ? {}
        : { predecessor: observations.predecessor }),
    });
    if (decision2.decision !== "fault_detected") {
      throw new Error(
        `Post-restart classifyHeader expected fault_detected, got ${decision2.decision}`,
      );
    }
    if (decision2.decisionDigest !== decision.decisionDigest) {
      throw new Error(
        `Post-restart decisionDigest mismatch: ${decision2.decisionDigest} !== ${decision.decisionDigest}`,
      );
    }
    activeDecision = decision2;
    permitCtrl = createWorkflowActuationPermitController({
      decision: activeDecision,
      rollbackGeneration: "2",
    });
    wallet = createWorkflowObjectiveWallet({ category, headerHash });
    restarted = true;
    installHook(2);
  };

  return {
    application: () => activeApp,
    decision: () => activeDecision,
    permit: () => permitCtrl.permit,
    objectiveWallet: () => wallet,
    isRestarted: () => restarted,
    phase1Count: () => phase1Txs.length,
    handleRevocation: async (error) => {
      if (!isWorkflowActuationRevokedError(error) || !revoked || restarted)
        return false;
      await performRestart();
      return true;
    },
    restartIfRevoked: async () => {
      if (!revoked || restarted) return false;
      await performRestart();
      return true;
    },
    assertCompleted: () => {
      if (restarted)
        assertPostRestartResumeInvariants({ deployment, phase1Txs, phase2Txs });
    },
    cleanup: async (hadError) => {
      setSubmitHook(undefined);
      if (hadError && activeApp !== application) await activeApp.close();
    },
  };
};

const runWatcherTurns = async ({
  deployment,
  application,
  category,
  hubOraclePolicyId,
  headerHash,
  decisionDigest,
  actuationPermit,
  objectiveWallet,
  watcherConfigPath,
  maxTurns = 64,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly application: WatcherFaultProofApplication;
  readonly category: WatcherInstalledWorkflowCategory;
  readonly hubOraclePolicyId: string;
  readonly headerHash: string;
  readonly decisionDigest: string;
  readonly actuationPermit: WorkflowActuationPermit;
  readonly objectiveWallet: WorkflowObjectiveWallet;
  readonly watcherConfigPath: string;
  readonly maxTurns?: number;
}>): Promise<FraudProofWorkflowTerminal> => {
  let preflightStalls = 0;
  let lastSummary = "none";
  for (let turn = 0; turn < maxTurns; turn += 1) {
    const rawResult = await application.runOrResume({
      category,
      hubOraclePolicyId,
      headerHash,
      decisionDigest,
      actuationPermit,
      objectiveWallet,
      runtimeConfigPath: watcherConfigPath,
    });
    const res = rawResult as Readonly<{
      kind?: string;
      phase?: string;
      reason?: string;
      terminal?: FraudProofWorkflowTerminal;
    }>;
    lastSummary = `kind=${String(res.kind)} phase=${String(res.phase ?? "none")} reason=${String(res.reason ?? "none")}`;
    if (
      (res.kind === "terminal_included" || res.kind === "completed") &&
      res.terminal !== undefined
    ) {
      return res.terminal;
    }
    if (res.kind === "pending") {
      deployment.emulator.awaitBlock(1);
      continue;
    }
    if (
      res.kind === "stalled" &&
      res.phase === "preflight" &&
      preflightStalls < 3
    ) {
      preflightStalls += 1;
      deployment.emulator.awaitBlock(1);
      continue;
    }
    throw new Error(`Workflow ${category} did not progress (${lastSummary})`);
  }
  throw new Error(
    `Workflow ${category} exceeded ${maxTurns.toString()} turns (${lastSummary})`,
  );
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
  return await runWatcherTurns({
    deployment,
    application,
    category: decision.category,
    hubOraclePolicyId,
    headerHash,
    decisionDigest: decision.decisionDigest,
    actuationPermit: permitController.permit,
    objectiveWallet: createWorkflowObjectiveWallet({
      category: decision.category,
      headerHash,
    }),
    watcherConfigPath,
  });
};

export const driveWatcherFaultProofWithRestart = async ({
  deployment,
  application,
  decision,
  observations,
  hubOraclePolicyId,
  headerHash,
  watcherConfigPath,
  restartAfterTx,
  setSubmitHook,
  createFreshApplication,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly application: WatcherFaultProofApplication;
  readonly decision: HeaderFaultDecision;
  readonly observations: BuiltStateQueueObservations;
  readonly hubOraclePolicyId: string;
  readonly headerHash: string;
  readonly watcherConfigPath: string;
  readonly restartAfterTx: number;
  readonly setSubmitHook: (hook: SubmitHook | undefined) => void;
  readonly createFreshApplication: () => Promise<WatcherFaultProofApplication>;
}>): Promise<DrivenProofOutcome> => {
  const session = createRestartSession({
    deployment,
    application,
    decision,
    observations,
    headerHash,
    restartAfterTx,
    setSubmitHook,
    createFreshApplication,
  });
  const runPhase = () =>
    runWatcherTurns({
      deployment,
      application: session.application(),
      category: session.decision().category,
      hubOraclePolicyId,
      headerHash,
      decisionDigest: session.decision().decisionDigest,
      actuationPermit: session.permit(),
      objectiveWallet: session.objectiveWallet(),
      watcherConfigPath,
    });
  let failed = false;
  try {
    let terminal: FraudProofWorkflowTerminal;
    try {
      terminal = await runPhase();
      if (await session.restartIfRevoked()) terminal = await runPhase();
    } catch (error) {
      if (!(await session.handleRevocation(error))) throw error;
      terminal = await runPhase();
    }
    if (!session.isRestarted() && restartAfterTx === 1) {
      throw new Error(
        `Expected simulated crash after tx 1 to trigger restart (submitted ${session.phase1Count().toString()} tx(s))`,
      );
    }
    session.assertCompleted();
    return {
      terminal,
      activeApplication: session.application(),
      restarted: session.isRestarted(),
    };
  } catch (error) {
    failed = true;
    throw error;
  } finally {
    await session.cleanup(failed);
  }
};
