import { join } from "node:path";

import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { type DaResponseGeometry, InMemoryDaBackend } from "@al-ft/midgard-da";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
  EMPTY_LEDGER_ROOT,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import type { FraudProofWorkflowTerminal } from "@al-ft/midgard-fault-proofs/workflow/identity";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Data, type Emulator, toUnit, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { WatcherFaultProofApplication } from "../../src/fault-proofs/fault-proof-application.production-dependencies.js";
import type { WatcherReplayedLedger } from "../../src/fault-proofs/replayed-ledger.js";
import { WATCHER_CONFIG_SCHEMA_VERSION } from "../../src/runtime/config.watcher-config.js";
import { assertFitsVanRossemLimits } from "./adversarial-fuzz.config.js";
import type { CachedDaBinding } from "./adversarial-fuzz.emulator-host.observations.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  BuiltHeaderBlock,
  SubmittedTxTelemetry,
} from "./adversarial-fuzz.types.js";

export type EmulatorSnapshot = Readonly<{
  readonly ledger: Emulator["ledger"];
  readonly mempool: Emulator["mempool"];
  readonly chain: Emulator["chain"];
  readonly blockHeight: number;
  readonly slot: number;
  readonly time: number;
  readonly datumTable: Emulator["datumTable"];
  readonly treasury: bigint;
  readonly transactionHistory: Emulator["transactionHistory"];
}>;

export const captureEmulatorSnapshot = (
  emulator: Emulator,
): EmulatorSnapshot => ({
  ledger: structuredClone(emulator.ledger),
  mempool: structuredClone(emulator.mempool),
  chain: structuredClone(emulator.chain),
  blockHeight: emulator.blockHeight,
  slot: emulator.slot,
  time: emulator.time,
  datumTable: structuredClone(emulator.datumTable),
  treasury: emulator.treasury,
  transactionHistory: structuredClone(emulator.transactionHistory),
});

export const restoreEmulatorSnapshot = (
  emulator: Emulator,
  snapshot: EmulatorSnapshot,
): void => {
  emulator.ledger = structuredClone(snapshot.ledger);
  emulator.mempool = structuredClone(snapshot.mempool);
  emulator.chain = structuredClone(snapshot.chain);
  emulator.blockHeight = snapshot.blockHeight;
  emulator.slot = snapshot.slot;
  emulator.time = snapshot.time;
  emulator.datumTable = structuredClone(snapshot.datumTable);
  emulator.treasury = snapshot.treasury;
  emulator.transactionHistory = structuredClone(snapshot.transactionHistory);
};

export const summarizeProofTelemetry = (
  txs: readonly SubmittedTxTelemetry[],
  label: string,
) => {
  let peakSignedBytes = 0;
  let peakMemoryUnits = 0n;
  let peakCpuUnits = 0n;
  for (const tx of txs) {
    assertFitsVanRossemLimits(tx, label);
    if (tx.signedBytes > peakSignedBytes) peakSignedBytes = tx.signedBytes;
    if (tx.memoryUnits > peakMemoryUnits) peakMemoryUnits = tx.memoryUnits;
    if (tx.cpuUnits > peakCpuUnits) peakCpuUnits = tx.cpuUnits;
  }
  return { peakSignedBytes, peakMemoryUnits, peakCpuUnits };
};

export const advancePastHistoryProtection = async (
  deployment: PublishedEmulatorDeployment,
): Promise<void> => {
  const histories = SDKUsers.requireEventHistoryContracts(deployment.contracts);
  let maxProtectedUntil = 0n;
  for (const entry of [histories.deposit, histories.withdrawal]) {
    const history = SDKUsers.eventHistoryDeploymentFromContracts(entry);
    const nodes = SDKUsers.authenticateHistoryNodes(
      await deployment.operatorLucid.utxosAt(history.address),
      history,
    );
    for (const { node } of nodes) {
      if (node.protected_until > maxProtectedUntil) {
        maxProtectedUntil = node.protected_until;
      }
    }
  }
  await deployment.chain.awaitLedgerTime(Number(maxProtectedUntil) + 60_000);
};

export const fundHostWalletsAndTxOrderRef = async (
  deployment: PublishedEmulatorDeployment,
  proverAddress: string,
  operatorAddress: string,
): Promise<UTxO> => {
  let fundingBuilder = deployment.publisherLucid.newTx();
  for (let i = 0; i < 6; i += 1) {
    fundingBuilder = fundingBuilder.pay
      .ToAddress(proverAddress, { lovelace: 500_000_000n })
      .pay.ToAddress(proverAddress, { lovelace: 100_000_000n });
  }
  for (let i = 0; i < 12; i += 1) {
    fundingBuilder = fundingBuilder.pay.ToAddress(operatorAddress, {
      lovelace: 20_000_000n,
    });
  }
  const fundingTx = await fundingBuilder.complete({ localUPLCEval: true });
  const fundingHash = await (
    await fundingTx.sign.withWallet().complete()
  ).submit();
  await deployment.publisherLucid.awaitTx(fundingHash, 500);

  const publisherAddress = await deployment.publisherLucid.wallet().address();
  const refTx = await deployment.publisherLucid
    .newTx()
    .pay.ToAddressWithData(
      publisherAddress,
      undefined,
      { lovelace: 20_000_000n },
      deployment.contracts.txOrder.mintingScript,
    )
    .complete({ localUPLCEval: true });
  const refHash = await (await refTx.sign.withWallet().complete()).submit();
  await deployment.publisherLucid.awaitTx(refHash, 500);
  const [txOrderMintRefUtxo] = await deployment.publisherLucid.utxosByOutRef([
    { txHash: refHash, outputIndex: 0 },
  ]);
  if (txOrderMintRefUtxo === undefined) {
    throw new Error("Published tx_order minting reference UTxO missing");
  }
  return txOrderMintRefUtxo;
};

export const buildRawWatcherConfig = (
  deployment: PublishedEmulatorDeployment,
  directory: string,
) => ({
  schemaVersion: WATCHER_CONFIG_SCHEMA_VERSION,
  mode: "acceptance" as const,
  targetNetwork: deployment.manifest.network,
  ...(deployment.manifest.network === "Custom"
    ? {
        customNetwork: {
          networkMagic: 42,
          slotConfig: {
            zeroTime: deployment.manifest.l1SlotConfig.zeroTime,
            zeroSlot: 0,
            slotLength: deployment.manifest.l1SlotConfig.slotLength,
          },
        },
      }
    : {}),
  l1: {
    source: {
      sourceMode: "local_node" as const,
      authorityNodeId: "adversarial-fuzz-emulator",
      chainSync: {
        kind: "cardano_node_socket" as const,
        socketPath: "/run/cardano/node.socket",
        nodeConfigPath: join(directory, "node-config.json"),
        genesisIdentitySha256: "11".repeat(32),
      },
    },
    requestTimeoutMs: 10_000,
    maxConcurrency: 4,
    finality: { depth: DEPLOYMENT_MANIFEST_L1_FINALITY.confirmationDepth },
  },
  da: {
    peers: [
      {
        identity: "da-peer-a",
        multiaddr:
          "/dns4/da-a.example/tcp/443/p2p/12D3KooWAbcdefghijkmnopqrstuvwxyz12345",
      },
    ],
    requestTimeoutMs: 10_000,
    maxConcurrency: 4,
  },
  storage: {
    driver: "sqlite" as const,
    path: join(directory, "watcher.sqlite"),
  },
  proverWallet: {
    keySource: {
      kind: "environment" as const,
      variable: "MIDGARD_WATCHER_PROVER_KEY",
    },
  },
  deadlines: {
    daFetchMs: 60_000,
    daPublishMs: 60_000,
    proofConstructMs: 300_000,
    proofSubmitMs: 120_000,
  },
});

export const ensureCommitWindow = async (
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

export const createScenarioReplayedLedger = async ({
  deployment,
  built,
  publishCandidateToDa,
  daResponseGeometry,
  availabilityAuthority,
  daBindingsByHeaderHash,
}: Readonly<{
  readonly deployment: PublishedEmulatorDeployment;
  readonly built: AdversarialBuiltBlocks;
  readonly publishCandidateToDa: boolean;
  readonly daResponseGeometry: DaResponseGeometry;
  readonly availabilityAuthority:
    | (() => SDKDa.DaPayloadAvailabilityAuthority)
    | undefined;
  readonly daBindingsByHeaderHash: ReadonlyMap<string, CachedDaBinding>;
}>): Promise<WatcherReplayedLedger> => {
  const daBackend = new InMemoryDaBackend({
    scheme: "committee-v1",
    deploymentIdentity: deployment.contracts.hubOracle.policyId,
    responseGeometry: daResponseGeometry,
  });
  await daBackend.publish({
    headerHash: built.predecessor.headerHash,
    payloadEnvelopeCbor: Buffer.from(built.predecessor.payloadEnvelopeCbor),
  });
  if (publishCandidateToDa) {
    await daBackend.publish({
      headerHash: built.candidate.headerHash,
      payloadEnvelopeCbor: Buffer.from(built.candidate.payloadEnvelopeCbor),
    });
  }
  const ledgerStore = createLedgerStore(createMemoryLedgerStorage());
  const predecessorLedger =
    built.predecessor.header.utxosRoot === EMPTY_LEDGER_ROOT
      ? await ledgerStore.at(EMPTY_LEDGER_ROOT)
      : await ledgerStore.admit(
          built.predecessorLedger,
          built.predecessor.header.utxosRoot,
        );
  const daBinding: WatcherReplayedLedger["daBinding"] = async (headerHash) => {
    const unit = toUnit(
      deployment.contracts.stateQueue.policyId,
      SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + headerHash,
    );
    const live = await deployment.emulator.getUtxosWithUnit(
      deployment.contracts.stateQueue.spendingScriptAddress,
      unit,
    );
    if (live.length === 1) {
      const nodeView = await Effect.runPromise(
        SDK.getLinkedListNodeViewFromUTxO(live[0]!),
      );
      const node = Data.castFrom(nodeView.data, SDK.StateQueueNode);
      return {
        daCommitment: node.da_commitment,
        availabilityChallenge: node.availability_challenge,
      };
    }
    const cached = daBindingsByHeaderHash.get(headerHash);
    if (cached !== undefined) return cached;
    throw new Error(`No on-chain DA binding for header ${headerHash}`);
  };
  return {
    ledgerAt: () => async (headerHash) => {
      if (headerHash === built.predecessor.headerHash) {
        return predecessorLedger;
      }
      if (headerHash === SDK.GENESIS_HEADER_HASH) {
        return await ledgerStore.at(EMPTY_LEDGER_ROOT);
      }
      return undefined;
    },
    advance: async () => [],
    mayStillFetch: () => [],
    daReader: daBackend,
    daBinding,
    ...(availabilityAuthority === undefined ? {} : { availabilityAuthority }),
  };
};

export const assertPostRemovalInvariants = async (
  deployment: PublishedEmulatorDeployment,
  application: WatcherFaultProofApplication,
  candidateHeaderHash: string,
  category: SDK.FraudProofCatalogueCategoryName,
  terminal: FraudProofWorkflowTerminal | undefined,
): Promise<void> => {
  const { contracts, emulator } = deployment;
  const flushMempool = () => {
    if (Object.keys(emulator.mempool).length > 0) emulator.awaitBlock(1);
  };
  flushMempool();
  const candidateUnit = toUnit(
    contracts.stateQueue.policyId,
    SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX + candidateHeaderHash,
  );
  const remainingBeforeDrive = await emulator.getUtxosWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    candidateUnit,
  );
  if (remainingBeforeDrive.length > 0) {
    const fraudProofAssetName =
      terminal !== undefined && terminal.proofToken.unit.length > 56
        ? terminal.proofToken.unit.slice(56)
        : `${SDK.FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[category]}${candidateHeaderHash}`;
    const driven = await application.driveProvenCorrection({
      correction: {
        targetHeaderHash: candidateHeaderHash,
        fraudProofAssetName,
      },
    });
    if (driven.kind === "proven") {
      await driven.removal;
      flushMempool();
    }
  }
  const remainingAfter = await emulator.getUtxosWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    candidateUnit,
  );
  if (remainingAfter.length !== 0) {
    throw new Error(
      `Candidate block ${candidateHeaderHash} state_queue UTxO still on-chain after fault proof (${remainingAfter.length.toString()} remaining)`,
    );
  }
  const threadPolicy = contracts.computationThread.policyId;
  const liveThreads = Object.values(emulator.ledger).filter(
    ({ spent, utxo }) =>
      !spent &&
      Object.entries(utxo.assets).some(
        ([unit, qty]) => unit.startsWith(threadPolicy) && qty > 0n,
      ),
  );
  if (liveThreads.length !== 0) {
    throw new Error(
      `Found ${liveThreads.length.toString()} live computation_thread UTxO(s) after completion`,
    );
  }
};

export const settleSchedulerAndReadGenesis = async (
  deployment: PublishedEmulatorDeployment,
): Promise<
  Readonly<{
    readonly rootUnit: string;
    readonly genesisHeaderHash: string;
    readonly genesisUtxosRoot: string;
    readonly genesisEndTime: bigint;
  }>
> => {
  const { contracts, chain, emulator, operatorLucid } = deployment;
  const schedulerUnit = toUnit(
    contracts.scheduler.policyId,
    SDK.SCHEDULER_ASSET_NAME,
  );
  const [schedulerUtxo] = await operatorLucid.utxosAtWithUnit(
    contracts.scheduler.spendingScriptAddress,
    schedulerUnit,
  );
  if (schedulerUtxo?.datum != null) {
    const parsed = Data.from(schedulerUtxo.datum, SDK.SchedulerDatum);
    if (parsed !== "NoActiveOperators") {
      const safeShiftTime = Number(parsed.ActiveOperator.start_time) + 65_000;
      if (emulator.now() < safeShiftTime) {
        await chain.awaitLedgerTime(safeShiftTime);
      }
    }
  }
  const rootUnit = toUnit(
    contracts.stateQueue.policyId,
    SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
  );
  const [genesisRootUtxo] = await operatorLucid.utxosAtWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    rootUnit,
  );
  if (genesisRootUtxo === undefined) {
    throw new Error("Genesis state_queue root UTxO missing");
  }
  const genesisState = await Effect.runPromise(
    SDKStateQueue.getConfirmedStateFromStateQueueDatum(
      await Effect.runPromise(
        SDK.getLinkedListNodeViewFromUTxO(genesisRootUtxo),
      ),
    ),
  );
  const {
    headerHash: genesisHeaderHash,
    utxoRoot: genesisUtxosRoot,
    endTime: genesisEndTime,
  } = genesisState.data;
  if (emulator.now() <= Number(genesisEndTime)) {
    await chain.awaitLedgerTime(Number(genesisEndTime) + 1_000);
  }
  if (Object.keys(emulator.mempool).length > 0) {
    emulator.awaitBlock(1);
  }
  return { rootUnit, genesisHeaderHash, genesisUtxosRoot, genesisEndTime };
};
