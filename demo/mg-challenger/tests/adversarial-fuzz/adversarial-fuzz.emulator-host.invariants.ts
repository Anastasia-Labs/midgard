import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { TransitionTraceChallengerError } from "@al-ft/midgard-fault-proofs/transition-trace/errors";
import type { HeaderDecision } from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import { toUnit, type UTxO } from "@lucid-evolution/lucid";

import type { WatcherFaultProofApplication } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import { assertFitsVanRossemLimits } from "./adversarial-fuzz.config.js";
import type { BuiltStateQueueObservations } from "./adversarial-fuzz.emulator-host.observations.js";
import { ensureCommitWindow } from "./adversarial-fuzz.emulator-host.setup.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  BuiltHeaderBlock,
  SubmittedTxTelemetry,
} from "./adversarial-fuzz.types.js";

export const summarizeProofTelemetry = (
  txs: readonly SubmittedTxTelemetry[],
  label: string,
) => {
  let peakSignedBytes = 0;
  let peakMemoryUnits = 0n;
  let peakCpuUnits = 0n;
  for (const tx of txs) {
    assertFitsVanRossemLimits(tx, label);
    peakSignedBytes = Math.max(peakSignedBytes, tx.signedBytes);
    if (tx.memoryUnits > peakMemoryUnits) peakMemoryUnits = tx.memoryUnits;
    if (tx.cpuUnits > peakCpuUnits) peakCpuUnits = tx.cpuUnits;
  }
  return { peakSignedBytes, peakMemoryUnits, peakCpuUnits };
};

export const classifyFromObs = (
  app: WatcherFaultProofApplication,
  obs: BuiltStateQueueObservations,
): Promise<HeaderDecision> =>
  app.classifyHeader({
    observation: obs.observation,
    stateQueueObservation: obs.stateQueueObservation,
    header: obs.header,
    authenticatedObservationDigest: obs.authenticatedObservationDigest,
    ...(obs.predecessor ? { predecessor: obs.predecessor } : {}),
  });

export const assertDaHashPreimageFailClosed = async (
  app: WatcherFaultProofApplication,
  hubOraclePolicyId: string,
  headerHash: string,
  obs: BuiltStateQueueObservations,
): Promise<void> => {
  const readiness = await app.assertStartupReady({
    category: "daHashPreimage",
    hubOraclePolicyId,
    headerHash,
  });
  if (!readiness.ready) {
    throw new Error("daHashPreimage startup readiness did not report ready");
  }
  let caught: unknown;
  try {
    const decision = await classifyFromObs(app, obs);
    throw new Error(
      `Expected da_hash_preimage_raw rootMismatch, got ${decision.decision}`,
    );
  } catch (error) {
    caught = error;
  }
  const hasCode =
    caught instanceof TransitionTraceChallengerError &&
    caught.code === "rootMismatch";
  const detail = caught instanceof Error ? caught.message : String(caught);
  if (!hasCode && !/rootMismatch|Payload roots do not match/iu.test(detail)) {
    throw new Error(
      `Expected da_hash_preimage_raw rootMismatch, got: ${detail}`,
    );
  }
};

export const assertHonestBlocksHealthy = async ({
  application,
  honestBlocks,
  obsFor,
}: Readonly<{
  application: WatcherFaultProofApplication;
  honestBlocks: readonly { readonly block: BuiltHeaderBlock }[];
  obsFor: (headerHash: string) => Promise<BuiltStateQueueObservations>;
}>): Promise<void> => {
  for (const honest of honestBlocks) {
    const hd = await classifyFromObs(
      application,
      await obsFor(honest.block.headerHash),
    );
    if (hd.decision !== "healthy") {
      throw new Error(
        `Honest block ${honest.block.headerHash} misclassified as ${hd.decision}${hd.decision === "fault_detected" ? ` (${hd.category})` : ""}`,
      );
    }
  }
};

export const commitScenarioChain = async ({
  deployment,
  commitBlock,
  rootUnit,
  commitChain,
}: Readonly<{
  deployment: PublishedEmulatorDeployment;
  commitBlock: (block: BuiltHeaderBlock, anchorUtxo: UTxO) => Promise<unknown>;
  rootUnit: string;
  commitChain: readonly BuiltHeaderBlock[];
}>): Promise<void> => {
  const stateQueueAddr = deployment.contracts.stateQueue.spendingScriptAddress;
  const [liveRoot] = await deployment.operatorLucid.utxosAtWithUnit(
    stateQueueAddr,
    rootUnit,
  );
  if (!liveRoot) {
    throw new Error("State queue root UTxO missing before commit");
  }
  let anchorUtxo = liveRoot;
  for (const block of commitChain) {
    await ensureCommitWindow(deployment, block);
    await commitBlock(block, anchorUtxo);
    const unit = toUnit(
      deployment.contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + block.headerHash,
    );
    const [committed] = await deployment.operatorLucid.utxosAtWithUnit(
      stateQueueAddr,
      unit,
    );
    if (!committed) {
      throw new Error(
        `Committed state_queue UTxO missing for ${block.headerHash}`,
      );
    }
    anchorUtxo = committed;
  }
  deployment.emulator.awaitBlock(
    DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth + 1,
  );
  const tailEndMs = Math.max(
    ...commitChain.map((b) => Number(b.header.endTime)),
  );
  if (deployment.emulator.now() < tailEndMs + 5_000) {
    await deployment.chain.awaitLedgerTime(tailEndMs + 5_000);
  }
};

export const assertPostRemovalMultiBlockInvariants = async (
  deployment: PublishedEmulatorDeployment,
  application: WatcherFaultProofApplication,
  built: AdversarialBuiltBlocks,
  category: SDK.FraudProofCatalogueCategoryName,
  terminal: FraudProofWorkflowTerminal | undefined,
): Promise<void> => {
  const { contracts, emulator } = deployment;
  const flushMempool = () => {
    if (Object.keys(emulator.mempool).length > 0) emulator.awaitBlock(1);
  };
  const liveQueued = (headerHash: string) =>
    emulator.getUtxosWithUnit(
      contracts.stateQueue.spendingScriptAddress,
      toUnit(
        contracts.stateQueue.policyId,
        SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
      ),
    );
  flushMempool();
  const candidateHash = built.candidate.headerHash;
  const descendants = built.descendantBlocks ?? [];
  const fraudProofAssetName =
    terminal !== undefined && terminal.proofToken.unit.length > 56
      ? terminal.proofToken.unit.slice(56)
      : `${SDK.FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[category]}${candidateHash}`;
  for (let attempt = 0; attempt < descendants.length + 2; attempt += 1) {
    if ((await liveQueued(candidateHash)).length === 0) break;
    const driven = await application.driveProvenCorrection({
      correction: { targetHeaderHash: candidateHash, fraudProofAssetName },
    });
    if (driven.kind !== "proven") break;
    await driven.removal;
    flushMempool();
  }
  for (const block of [
    built.predecessor,
    ...(built.honestBlocks ?? []).map((e) => e.block),
  ]) {
    const live = await liveQueued(block.headerHash);
    if (live.length !== 1) {
      throw new Error(
        `Surviving block ${block.headerHash} missing from state_queue (${live.length.toString()})`,
      );
    }
  }
  for (const block of [built.candidate, ...descendants]) {
    const live = await liveQueued(block.headerHash);
    if (live.length !== 0) {
      throw new Error(
        `Block ${block.headerHash} still on state_queue (${live.length.toString()} remaining)`,
      );
    }
  }
  const expectedProofUnit = toUnit(
    contracts.fraudProof.policyId,
    `${SDK.FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[category]}${candidateHash}`,
  );
  if (
    terminal !== undefined &&
    terminal.proofToken.unit !== expectedProofUnit
  ) {
    throw new Error(
      `Terminal proof unit ${terminal.proofToken.unit} !== ${expectedProofUnit}`,
    );
  }
  const proofUtxos = await emulator.getUtxosWithUnit(
    contracts.fraudProof.spendingScriptAddress,
    expectedProofUnit,
  );
  if (
    proofUtxos.length !== 1 ||
    proofUtxos[0]!.assets[expectedProofUnit] !== 1n
  ) {
    throw new Error(
      `Permanent fraud-proof token ${expectedProofUnit} missing (${proofUtxos.length.toString()})`,
    );
  }
  const threadPolicy = contracts.computationThread.policyId;
  const liveThreads = Object.values(emulator.ledger).filter(
    ({ spent, utxo }) =>
      !spent &&
      Object.entries(utxo.assets).some(
        ([u, q]) => u.startsWith(threadPolicy) && q > 0n,
      ),
  );
  if (liveThreads.length !== 0) {
    throw new Error(
      `Found ${liveThreads.length.toString()} live computation_thread UTxO(s) after completion`,
    );
  }
};
