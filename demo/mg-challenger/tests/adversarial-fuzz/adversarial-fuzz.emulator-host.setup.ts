import { join } from "node:path";

import { DEPLOYMENT_MANIFEST_L1_FINALITY } from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { type DaResponseGeometry, InMemoryDaBackend } from "@al-ft/midgard-da";
import {
  createLedgerStore,
  createMemoryLedgerStorage,
  EMPTY_LEDGER_ROOT,
} from "@al-ft/midgard-fault-proofs/ledger-store";
import {
  createReplayedLedger,
  type ReplayedLedgerRefusal,
} from "@al-ft/midgard-fault-proofs/replayed-ledger";
import { retainedPayloadReplaySource } from "@al-ft/midgard-fault-proofs/retained-payload-replay-source";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  Data,
  type Emulator,
  type Provider,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { WatcherReplayedLedger } from "../../src/fault-proofs/replayed-ledger.js";
import { WATCHER_CONFIG_SCHEMA_VERSION } from "../../src/runtime/config.watcher-config.js";
import {
  buildEmulatorBlockReplayMaterial,
  type CachedDaBinding,
} from "./adversarial-fuzz.emulator-host.observations.js";
import type { SubmitHook } from "./adversarial-fuzz.emulator-host.restart.js";
import type { PublishedEmulatorDeployment } from "./adversarial-fuzz.l1-events.js";
import type {
  AdversarialBuiltBlocks,
  BuiltHeaderBlock,
} from "./adversarial-fuzz.types.js";

export const captureEmulatorSnapshot = (e: Emulator) => ({
  ledger: structuredClone(e.ledger),
  mempool: structuredClone(e.mempool),
  chain: structuredClone(e.chain),
  blockHeight: e.blockHeight,
  slot: e.slot,
  time: e.time,
  datumTable: structuredClone(e.datumTable),
  treasury: e.treasury,
  transactionHistory: structuredClone(e.transactionHistory),
});

export const restoreEmulatorSnapshot = (
  e: Emulator,
  s: ReturnType<typeof captureEmulatorSnapshot>,
): void => {
  e.ledger = structuredClone(s.ledger);
  e.mempool = structuredClone(s.mempool);
  e.chain = structuredClone(s.chain);
  e.blockHeight = s.blockHeight;
  e.slot = s.slot;
  e.time = s.time;
  e.datumTable = structuredClone(s.datumTable);
  e.treasury = s.treasury;
  e.transactionHistory = structuredClone(s.transactionHistory);
};

// Delegate via a plain Provider so Lucid keeps Preprod's manifest slotConfig.
export const createEmulatorProvider = (
  emulator: Emulator,
  getSubmitHook: () => SubmitHook | undefined,
): Provider => ({
  getProtocolParameters: () => emulator.getProtocolParameters(),
  getUtxos: (a) => emulator.getUtxos(a),
  getUtxosWithUnit: (a, u) => emulator.getUtxosWithUnit(a, u),
  getUtxoByUnit: (u) => emulator.getUtxoByUnit(u),
  getUtxosByOutRef: (refs) => emulator.getUtxosByOutRef(refs),
  getDelegation: (r) => emulator.getDelegation(r),
  getDatum: (h) => emulator.getDatum(h),
  awaitTx: (h) => emulator.awaitTx(h),
  submitTx: async (tx) => {
    const txHash = await emulator.submitTx(tx);
    getSubmitHook()?.(txHash, tx);
    return txHash;
  },
  evaluateTx: (tx, extra) => emulator.evaluateTx(tx, extra),
});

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
      if (node.protected_until > maxProtectedUntil)
        maxProtectedUntil = node.protected_until;
    }
  }
  await deployment.chain.awaitLedgerTime(Number(maxProtectedUntil) + 60_000);
};

export const fundHostWalletsAndTxOrderRef = async (
  deployment: PublishedEmulatorDeployment,
  proverAddress: string,
  operatorAddress: string,
  forcedPublisherAddress?: string,
): Promise<UTxO> => {
  const { publisherLucid } = deployment;
  let tx = publisherLucid
    .newTx()
    .pay.ToAddress(proverAddress, { lovelace: 20_000_000_000n });
  for (let i = 0; i < 6; i += 1) {
    tx = tx.pay
      .ToAddress(proverAddress, { lovelace: 500_000_000n })
      .pay.ToAddress(proverAddress, { lovelace: 100_000_000n });
  }
  for (let i = 0; i < 2; i += 1) {
    tx = tx.pay.ToAddress(operatorAddress, { lovelace: 200_000_000n });
  }
  for (let i = 0; i < 16; i += 1) {
    tx = tx.pay.ToAddress(operatorAddress, { lovelace: 20_000_000n });
  }
  if (forcedPublisherAddress !== undefined) {
    for (let i = 0; i < 6; i += 1) {
      tx = tx.pay.ToAddress(forcedPublisherAddress, { lovelace: 200_000_000n });
    }
  }
  const fundHash = await (
    await (await tx.complete({ localUPLCEval: true })).sign
      .withWallet()
      .complete()
  ).submit();
  await publisherLucid.awaitTx(fundHash, 500);

  const publisherAddress = await publisherLucid.wallet().address();
  const refBuilt = await publisherLucid
    .newTx()
    .pay.ToAddressWithData(
      publisherAddress,
      undefined,
      { lovelace: 20_000_000n },
      deployment.contracts.txOrder.mintingScript,
    )
    .complete({ localUPLCEval: true });
  const refHash = await (await refBuilt.sign.withWallet().complete()).submit();
  await publisherLucid.awaitTx(refHash, 500);
  const [refUtxo] = await publisherLucid.utxosByOutRef([
    { txHash: refHash, outputIndex: 0 },
  ]);
  if (!refUtxo)
    throw new Error("Published tx_order minting reference UTxO missing");
  return refUtxo;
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
  deployment: PublishedEmulatorDeployment;
  built: AdversarialBuiltBlocks;
  publishCandidateToDa: boolean;
  daResponseGeometry: DaResponseGeometry;
  availabilityAuthority:
    | (() => SDKDa.DaPayloadAvailabilityAuthority)
    | undefined;
  daBindingsByHeaderHash: ReadonlyMap<string, CachedDaBinding>;
}>): Promise<WatcherReplayedLedger> => {
  const daBackend = new InMemoryDaBackend({
    scheme: "committee-v1",
    deploymentIdentity: deployment.contracts.hubOracle.policyId,
    responseGeometry: daResponseGeometry,
  });
  const honestBlocks = built.honestBlocks ?? [];
  const allBlocks: readonly BuiltHeaderBlock[] = [
    built.predecessor,
    ...honestBlocks.map((entry) => entry.block),
    built.candidate,
    ...(built.descendantBlocks ?? []),
  ];
  for (const block of allBlocks) {
    if (!publishCandidateToDa && block === built.candidate) continue;
    await daBackend.publish({
      headerHash: block.headerHash,
      payloadEnvelopeCbor: Buffer.from(block.payloadEnvelopeCbor),
    });
  }
  const headerByHash = new Map<string, SDK.Header>(
    allBlocks.map((block) => [block.headerHash, block.header]),
  );
  const replayCheckedHonest = new Map<string, string>();
  const ledgerStore = createLedgerStore(createMemoryLedgerStorage());
  if (built.predecessor.header.utxosRoot !== EMPTY_LEDGER_ROOT) {
    await ledgerStore.admit(
      built.predecessorLedger,
      built.predecessor.header.utxosRoot,
    );
  }
  for (const honest of honestBlocks) {
    if (honest.replayThroughLedgerStore === true) {
      replayCheckedHonest.set(
        honest.block.headerHash,
        honest.block.header.utxosRoot,
      );
    } else if (honest.block.header.utxosRoot !== EMPTY_LEDGER_ROOT) {
      await ledgerStore.admit(
        honest.ledgerAfter,
        honest.block.header.utxosRoot,
      );
    }
  }
  const refusals = new Map<string, ReplayedLedgerRefusal>();
  const keeper = createReplayedLedger({
    store: ledgerStore,
    onRefusal: (refusal) => {
      refusals.set(refusal.headerHash, refusal);
    },
  });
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
      const view = await Effect.runPromise(
        SDK.getLinkedListNodeViewFromUTxO(live[0]!),
      );
      const node = Data.castFrom(view.data, SDK.StateQueueNode);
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
    ledgerAt: (sources, retries) => {
      const alreadyBound =
        sources.length === 1 &&
        sources[0]!.sourceId === `da-reader:${daBackend.scheme}`;
      const retained = retainedPayloadReplaySource({
        ...(alreadyBound ? {} : { daReader: daBackend }),
        sources,
        ...(retries === undefined ? {} : { retries }),
        availability: {
          binding: daBinding,
          ...(availabilityAuthority === undefined
            ? {}
            : { authority: availabilityAuthority }),
        },
      });
      const derive = keeper.ledgerAt({
        headerAt: async (headerHash) => headerByHash.get(headerHash),
        payloadAt: (headerHash) => retained.payloadAt(headerHash),
        materialFor: (block) =>
          buildEmulatorBlockReplayMaterial(deployment, block),
        l1SlotConfig: deployment.manifest.l1SlotConfig,
      });
      return async (headerHash) => {
        const ledger = await derive(headerHash);
        const refusal = refusals.get(headerHash);
        if (refusal !== undefined) {
          throw new Error(
            `Cross-block replayed ledger refused ${headerHash} (${refusal.kind}): ${refusal.detail}`,
          );
        }
        const expectedRoot = replayCheckedHonest.get(headerHash);
        if (expectedRoot !== undefined) {
          if (ledger === undefined || ledger.root !== expectedRoot) {
            throw new Error(
              `Honest block ${headerHash} derived root=${String(ledger?.root)} !== expected=${expectedRoot}`,
            );
          }
          const persisted = await ledgerStore.at(expectedRoot);
          if (persisted === undefined || persisted.root !== expectedRoot) {
            throw new Error(
              `Honest block ${headerHash} root=${expectedRoot} not persisted to ledgerStore`,
            );
          }
        }
        return ledger;
      };
    },
    advance: async () => [],
    mayStillFetch: () => [],
    daReader: daBackend,
    daBinding,
    ...(availabilityAuthority === undefined ? {} : { availabilityAuthority }),
  };
};

export { assertPostRemovalMultiBlockInvariants } from "./adversarial-fuzz.emulator-host.invariants.js";

export const settleSchedulerAndReadGenesis = async (
  deployment: PublishedEmulatorDeployment,
) => {
  const { contracts, chain, emulator, operatorLucid } = deployment;
  const [schedulerUtxo] = await operatorLucid.utxosAtWithUnit(
    contracts.scheduler.spendingScriptAddress,
    toUnit(contracts.scheduler.policyId, SDK.SCHEDULER_ASSET_NAME),
  );
  if (schedulerUtxo?.datum != null) {
    const parsed = Data.from(schedulerUtxo.datum, SDK.SchedulerDatum);
    if (parsed !== "NoActiveOperators") {
      const safeShiftTime = Number(parsed.ActiveOperator.start_time) + 65_000;
      if (emulator.now() < safeShiftTime)
        await chain.awaitLedgerTime(safeShiftTime);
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
  if (!genesisRootUtxo)
    throw new Error("Genesis state_queue root UTxO missing");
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
  if (Object.keys(emulator.mempool).length > 0) emulator.awaitBlock(1);
  return { rootUnit, genesisHeaderHash, genesisUtxosRoot, genesisEndTime };
};
