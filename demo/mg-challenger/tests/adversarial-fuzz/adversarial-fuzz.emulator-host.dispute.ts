import type { HeaderFaultDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";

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
  type SubmitHook,
} from "./adversarial-fuzz.emulator-host.restart.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  DisputeDefenseMode,
} from "./adversarial-fuzz.types.js";

type DisputeRunResult = Readonly<{
  kind?: string;
  phase?: string;
  reason?: string;
  outRef?: string;
  responseDeadline?: number;
  namedState?: Readonly<{ name?: string }>;
  terminal?: FraudProofWorkflowTerminal;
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
  });
  let defender: ActiveDefender | undefined;
  let preflightStalls = 0;
  let lastSummary = "none";
  let failed = false;
  try {
    for (let turn = 0; turn < maxTurns; turn += 1) {
      if (defender) await submitDefenderRevealIfTurn(deployment, defender);
      let rawResult: unknown;
      try {
        rawResult = await session.application().runOrResume({
          category: "validationTraceDispute",
          hubOraclePolicyId,
          headerHash,
          decisionDigest: session.decision().decisionDigest,
          actuationPermit: session.permit(),
          objectiveWallet: session.objectiveWallet(),
          runtimeConfigPath: watcherConfigPath,
        });
      } catch (error) {
        if (await session.handleRevocation(error)) continue;
        throw error;
      }
      const res = rawResult as DisputeRunResult;
      lastSummary = `kind=${String(res.kind)} phase=${String(res.phase ?? "none")} reason=${String(res.reason ?? "none")}`;
      if (
        (res.kind === "terminal_included" || res.kind === "completed") &&
        res.terminal
      ) {
        if (await session.restartIfRevoked()) continue;
        session.assertCompleted();
        return {
          terminal: res.terminal,
          activeApplication: session.application(),
          restarted: session.isRestarted(),
        };
      }
      if (res.kind === "awaiting_counterparty") {
        const reason = res.reason ?? "";
        if (
          reason.startsWith("validation-trace-case-open:") &&
          disputeDefense !== "undefended" &&
          !defender
        ) {
          defender = await submitDefenderDefend(
            deployment,
            built,
            operatorVkey,
            res.outRef,
            disputeDefense,
          );
          continue;
        }
        if (reason.startsWith("validation-trace-thread-awaiting-defender:")) {
          if (!defender) throw new Error(`Unexpected defender wait: ${reason}`);
          if (!(await submitDefenderRevealIfTurn(deployment, defender))) {
            deployment.emulator.awaitBlock(1);
          }
          continue;
        }
        if (res.responseDeadline === undefined) {
          throw new Error(`Missing responseDeadline (${lastSummary})`);
        }
        await deployment.chain.awaitLedgerTime(res.responseDeadline + 2_000);
        deployment.emulator.awaitBlock(1);
        continue;
      }
      if (res.kind === "pending") {
        if (res.namedState) {
          throw new Error(
            `Dispute halted in ${String(res.namedState.name)}: ${String(res.reason ?? "none")}`,
          );
        }
        deployment.emulator.awaitBlock(1);
        continue;
      }
      if (
        res.kind === "stalled" &&
        res.phase === "preflight" &&
        preflightStalls < 5
      ) {
        preflightStalls += 1;
        deployment.emulator.awaitBlock(1);
        continue;
      }
      throw new Error(`validationTraceDispute failed (${lastSummary})`);
    }
    throw new Error(
      `validationTraceDispute exceeded ${maxTurns.toString()} turns (${lastSummary})`,
    );
  } catch (error) {
    failed = true;
    throw error;
  } finally {
    await session.cleanup(failed);
  }
};
