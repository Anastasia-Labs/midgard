import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { TransitionTraceChallengerError } from "@al-ft/midgard-fault-proofs/transition-trace/errors";
import type {
  HeaderDecision,
  HeaderFaultDecision,
} from "@al-ft/midgard-fault-proofs/workflow/header-classifier";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import { toUnit, type UTxO } from "@lucid-evolution/lucid";

import type { WatcherFaultProofApplication } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import type { BuiltStateQueueObservations } from "./adversarial-fuzz.emulator-host.observations.js";
import {
  type PublishedEmulatorDeployment,
  stateQueueNodeUtxos,
} from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  AdversarialScenario,
  BuiltHeaderBlock,
  CaseTelemetry,
  SubmittedTxTelemetry,
} from "./adversarial-fuzz.types.js";

const ensureCommitWindow = async (
  deployment: PublishedEmulatorDeployment,
  block: BuiltHeaderBlock,
): Promise<void> => {
  const maxLeadMs = Math.max(
    60_000,
    SELECTED_DEPLOYMENT_PROFILE.timing.max_validity_range_ms - 120_000,
  );
  const minCommitNow = Number(block.header.endTime) - maxLeadMs;
  if (deployment.emulator.now() < minCommitNow) {
    await deployment.chain.awaitLedgerTime(minCommitNow);
  }
};

const summarizeProofTelemetry = (txs: readonly SubmittedTxTelemetry[]) => {
  let peakSignedBytes = 0;
  let peakMemoryUnits = 0n;
  let peakCpuUnits = 0n;
  for (const tx of txs) {
    peakSignedBytes = Math.max(peakSignedBytes, tx.signedBytes);
    if (tx.memoryUnits > peakMemoryUnits) peakMemoryUnits = tx.memoryUnits;
    if (tx.cpuUnits > peakCpuUnits) peakCpuUnits = tx.cpuUnits;
  }
  return { peakSignedBytes, peakMemoryUnits, peakCpuUnits };
};

export const buildCaseTelemetry = ({
  scenario,
  built,
  proofTxs,
  classifiedDecision,
  classifiedCategory,
  restarted,
  durationMs,
}: Readonly<{
  readonly scenario: AdversarialScenario;
  readonly built: AdversarialBuiltBlocks;
  readonly proofTxs: readonly SubmittedTxTelemetry[];
  readonly classifiedDecision: CaseTelemetry["classifiedDecision"];
  readonly classifiedCategory: CaseTelemetry["classifiedCategory"];
  readonly restarted: boolean;
  readonly durationMs: number;
}>): CaseTelemetry => {
  if (classifiedCategory === null && proofTxs.length !== 0) {
    throw new Error(
      `Expected 0 proof txs for healthy block, got ${proofTxs.length.toString()}`,
    );
  }
  if (classifiedCategory !== null && proofTxs.length < 1) {
    throw new Error(`Expected >= 1 proof tx for ${classifiedCategory}`);
  }
  return {
    id: scenario.id,
    family: scenario.family,
    direction: scenario.direction,
    seed: scenario.seed,
    classifiedDecision,
    classifiedCategory,
    proofTxCount: proofTxs.length,
    ...summarizeProofTelemetry(proofTxs),
    durationMs,
    ...(restarted ? { restarted: true } : {}),
    ...(built.oracleVerdict === undefined
      ? {}
      : { oracleValid: built.oracleVerdict.valid }),
    ...(scenario.scaleTag === undefined ? {} : { scaleTag: scenario.scaleTag }),
  };
};

export const assertExpectedDecision = (
  scenario: AdversarialScenario,
  built: AdversarialBuiltBlocks,
  decision: HeaderDecision,
): HeaderFaultDecision | null => {
  const expectHealthy =
    built.oracleVerdict !== undefined
      ? built.oracleVerdict.valid ||
        built.oracleVerdict.unansweredByDesign === true
      : scenario.expectHealthy === true;
  if (expectHealthy) {
    if (decision.decision !== "healthy") {
      throw new Error(
        `Expected healthy${built.oracleVerdict ? ` (oracle: ${built.oracleVerdict.reason})` : ""}, got decision=${decision.decision} category=${decision.decision === "fault_detected" ? decision.category : "none"}`,
      );
    }
    return null;
  }
  if (decision.decision !== "fault_detected") {
    const oracleDetail =
      built.oracleVerdict === undefined
        ? ""
        : ` oracle="${built.oracleVerdict.reason}" mutation="${built.mutationSummary}" seed=${scenario.seed.toString()}`;
    throw new Error(
      `Expected fault_detected, got decision=${decision.decision}${decision.decision === "unprovable" ? ` reason=${decision.reason} violation=${decision.violationId}` : ""}${oracleDetail}`,
    );
  }
  if (
    scenario.expectedCategories.length > 0 &&
    !scenario.expectedCategories.includes(decision.category)
  ) {
    throw new Error(
      `Category ${decision.category} not in expected [${scenario.expectedCategories.join(", ")}]`,
    );
  }
  return decision;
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
  let decision: HeaderDecision;
  try {
    decision = await classifyFromObs(app, obs);
  } catch (error) {
    const hasCode =
      error instanceof TransitionTraceChallengerError &&
      error.code === "rootMismatch";
    const detail = error instanceof Error ? error.message : String(error);
    if (!hasCode && !/rootMismatch|Payload roots do not match/iu.test(detail)) {
      throw new Error(
        `Expected da_hash_preimage_raw rootMismatch, got: ${detail}`,
      );
    }
    return;
  }
  throw new Error(
    `Expected da_hash_preimage_raw rootMismatch, got ${decision.decision}`,
  );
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
    const [committed] = await stateQueueNodeUtxos(deployment, block.headerHash);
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
  flushMempool();
  const candidateHash = built.candidate.headerHash;
  const descendants = built.descendantBlocks ?? [];
  const fraudProofAssetName =
    terminal !== undefined && terminal.proofToken.unit.length > 56
      ? terminal.proofToken.unit.slice(56)
      : `${SDK.FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[category]}${candidateHash}`;
  for (let attempt = 0; attempt < descendants.length + 2; attempt += 1) {
    if ((await stateQueueNodeUtxos(deployment, candidateHash)).length === 0) {
      break;
    }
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
    const live = await stateQueueNodeUtxos(deployment, block.headerHash);
    if (live.length !== 1) {
      throw new Error(
        `Surviving block ${block.headerHash} missing from state_queue (${live.length.toString()})`,
      );
    }
  }
  for (const block of [built.candidate, ...descendants]) {
    const live = await stateQueueNodeUtxos(deployment, block.headerHash);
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
