/** A second prover on the emulator, and the runs a dispute test reads from
 * it. */
import { generateEmulatorAccount, Lucid } from "@lucid-evolution/lucid";

import { resolveProverSigner } from "../../src/runtime.resolve-prover-signer.js";
import type { FraudProofWorkflowRunResult } from "../../src/workflow/orchestrator.fraud-proof-workflow-run-result.js";
import { network } from "./emulator/blueprints.js";
import type { FaultProofEmulatorHarness } from "./emulator/harness.js";
import type { ConfirmedValidationTraceStage } from "./validation-trace-confirmed-stages.js";
import type { Scene } from "./validation-trace-dispute-open-scene.js";
import type { Runner } from "./validation-trace-dispute-runner.js";

/** Another prover, funded from ours, with its own wallet and key. */
export const fundedSecondProver = async (h: FaultProofEmulatorHarness) => {
  const signer = resolveProverSigner({
    network,
    walletSeedPhrase: generateEmulatorAccount({ lovelace: 0n }).seedPhrase,
  });
  const funding = await h.proverLucid
    .newTx()
    .pay.ToAddress(signer.address, { lovelace: 15_000_000_000n })
    .pay.ToAddress(signer.address, { lovelace: 5_000_000_000n })
    .complete({ localUPLCEval: true });
  await h.proverLucid.awaitTx(
    await (await funding.sign.withWallet().complete()).submit(),
  );
  const lucid = await Lucid(h.emulator, "Custom");
  signer.selectWallet(lucid);
  return { lucid, signer };
};

/** The first stage `stage` that `runner`'s process sent and the emulator
 * confirmed. */
export const stageOf = async (
  runner: Runner,
  stage: ConfirmedValidationTraceStage["action"]["stage"],
) => (await runner.confirmed()).find(({ action }) => action.stage === stage);

/** Runs `theirs` on the scene's failing block until their removal is
 * included; that run's result, with its terminal. */
export const runTheirRemoval = async (theirs: Runner, scene: Scene) => {
  let theirResult: FraudProofWorkflowRunResult | undefined;
  const history: string[] = [];
  for (
    let attempt = 0;
    attempt < 16 && theirResult === undefined;
    attempt += 1
  ) {
    const outcome = await theirs.runOnce(scene.failing);
    history.push(
      "reason" in outcome ? `${outcome.kind}: ${outcome.reason}` : outcome.kind,
    );
    if (outcome.kind === "terminal_included") theirResult = outcome;
  }
  if (theirResult === undefined || !("terminal" in theirResult))
    throw new Error(`their removal did not land: ${history.join("\n")}`);
  return theirResult;
};
