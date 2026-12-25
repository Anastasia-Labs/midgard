import type { HeaderFaultDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";

import type { WatcherFaultProofApplication } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import {
  type ActiveDefender,
  submitDefenderDefend,
  submitDefenderRevealIfTurn,
} from "./adversarial-fuzz.emulator-host.dispute-defender.js";
import type { BuiltStateQueueObservations } from "./adversarial-fuzz.emulator-host.observations.js";
import {
  createRestartSession,
  type DrivenProofOutcome,
  driveWorkflowTurns,
  type SubmitHook,
  type WorkflowTurnResult,
} from "./adversarial-fuzz.emulator-host.restart.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  DisputeDefenseMode,
} from "./adversarial-fuzz.types.js";

type DisputeRunResult = WorkflowTurnResult &
  Readonly<{
    readonly outRef?: string;
    readonly responseDeadline?: number;
    readonly namedState?: Readonly<{ readonly name?: string }>;
  }>;

export const driveValidationTraceDispute = async ({
  deployment,
  application,
  decision,
  built,
  observations,
  hubOraclePolicyId,
  operatorVkey,
  watcherConfigPath,
  disputeDefense = "undefended",
  restartAfterTx,
  setSubmitHook,
  createFreshApplication,
  onApplicationReplaced,
}: Readonly<{
  deployment: PublishedEmulatorDeployment;
  application: WatcherFaultProofApplication;
  decision: HeaderFaultDecision;
  built: AdversarialBuiltBlocks;
  observations: BuiltStateQueueObservations;
  hubOraclePolicyId: string;
  operatorVkey: string;
  watcherConfigPath: string;
  disputeDefense?: DisputeDefenseMode;
  restartAfterTx?: number;
  setSubmitHook: (hook: SubmitHook | undefined) => void;
  createFreshApplication: () => Promise<WatcherFaultProofApplication>;
  onApplicationReplaced?: (app: WatcherFaultProofApplication) => void;
}>): Promise<DrivenProofOutcome> => {
  const headerHash = built.candidate.headerHash;
  const maxTurns = disputeDefense === "undefended" ? 80 : 160;
  const session = createRestartSession({
    deployment,
    application,
    decision,
    observations,
    headerHash,
    restartAfterTx,
    setSubmitHook,
    createFreshApplication,
    ...(onApplicationReplaced === undefined ? {} : { onApplicationReplaced }),
  });
  let defender: ActiveDefender | undefined;
  try {
    const terminal = await driveWorkflowTurns<DisputeRunResult>({
      emulator: deployment.emulator,
      label: "validationTraceDispute",
      maxTurns,
      maxPreflightStalls: 5,
      step: async () => {
        if (defender !== undefined) {
          await submitDefenderRevealIfTurn(deployment, defender);
        }
        try {
          return (await session.application().runOrResume({
            category: "validationTraceDispute",
            hubOraclePolicyId,
            headerHash,
            decisionDigest: session.decision().decisionDigest,
            actuationPermit: session.permit(),
            objectiveWallet: session.objectiveWallet(),
            runtimeConfigPath: watcherConfigPath,
          })) as DisputeRunResult;
        } catch (error) {
          if (await session.handleRevocation(error)) return "retry";
          throw error;
        }
      },
      onTerminal: async () =>
        (await session.restartIfRevoked()) ? "continue" : "accept",
      onPending: (res) => {
        if (res.namedState !== undefined) {
          throw new Error(
            `Dispute halted in ${String(res.namedState.name)}: ${String(res.reason ?? "none")}`,
          );
        }
      },
      onUnhandled: async (res, lastSummary) => {
        if (res.kind !== "awaiting_counterparty") return false;
        const reason = res.reason ?? "";
        if (
          reason.startsWith("validation-trace-case-open:") &&
          disputeDefense !== "undefended" &&
          defender === undefined
        ) {
          defender = await submitDefenderDefend(
            deployment,
            built,
            operatorVkey,
            res.outRef,
            disputeDefense,
          );
          return true;
        }
        if (reason.startsWith("validation-trace-thread-awaiting-defender:")) {
          if (defender === undefined) {
            throw new Error(`Unexpected defender wait: ${reason}`);
          }
          if (!(await submitDefenderRevealIfTurn(deployment, defender))) {
            deployment.emulator.awaitBlock(1);
          }
          return true;
        }
        if (res.responseDeadline === undefined) {
          throw new Error(`Missing responseDeadline (${lastSummary})`);
        }
        await deployment.chain.awaitLedgerTime(res.responseDeadline + 2_000);
        deployment.emulator.awaitBlock(1);
        return true;
      },
    });
    session.assertCompleted();
    return {
      terminal,
      activeApplication: session.application(),
      restarted: session.isRestarted(),
    };
  } finally {
    session.cleanup();
  }
};
