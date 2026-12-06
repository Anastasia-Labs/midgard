import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import {
  computeDeploymentManifestJsonDigest,
  DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { userNamespaceV0 } from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  Emulator,
  type LucidEvolution,
  paymentCredentialOf,
  SLOT_CONFIG_NETWORK,
  toUnit,
  unixTimeToEnclosingSlot,
  type UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { buildContractDeploymentInfoFromContracts } from "../src/commands/contract-deployment-info.build-contract-deployment-info-from-contracts.js";
import { buildDeploymentManifest } from "../src/commands/contract-deployment-info.build-deployment-manifest.js";
import {
  buildReferenceScriptOutRefMap,
  collectScriptDescriptors,
} from "../src/commands/contract-deployment-info.build-reference-script-out-ref-map.js";
import { publishedDeployableScripts } from "../src/deployable-scripts.js";
import { loadRealBlueprintSha256 } from "../src/services/midgard-contracts.load-reference-script-auth-validator.js";
import { TEST_CARDANO_PROTOCOL_PARAMETERS } from "./helpers/cardano-protocol-parameters.js";
import { createMainnetEmulatorLucid } from "./helpers/mainnet-protocol-parameters.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./initialization-emulator.init-emulator-lucid.js";

export const TEST_DISPUTE_BOND_LOVELACE = 10_000_000_000n;
export const TEST_NAMESPACE = userNamespaceV0(Buffer.from("midgard1"));
export const TEST_NAMESPACE_HEX = TEST_NAMESPACE.toString("hex");
export const PREPROD_SLOTS = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;
export const OP_SEED =
  "you scissors negative normal letter vibrant baby museum limit lawn enhance surprise general leisure differ satoshi random scare cabin concert dentist ostrich satoshi ill";
export const REF_SEED =
  "exercise segment hair weird float indoor drum pet symptom card aim weasel final mobile injury hollow cake garbage female column mountain bracket blind screen";
export const AUTHORITY_SEED =
  "panther fly crawl express smile lend company blue slogan dawn wall tip angle tomorrow battle myth category vanish misery ocean include salon wood rail";
export const TEST_CELESTIA_AUTHORITY_KEY_HASH = paymentCredentialOf(
  walletFromSeed(AUTHORITY_SEED, { network: "Preprod" }).address,
).hash.toLowerCase();

export const initPreprodEmulator = async () => {
  const mkAccount = (seedPhrase: string, lovelace: bigint) => ({
    seedPhrase,
    address: walletFromSeed(seedPhrase, {
      addressType: "Base",
      accountIndex: 0,
      network: "Preprod",
    }).address,
    assets: { lovelace },
    privateKey: "",
  });
  const operator = mkAccount(OP_SEED, 30_000_000_000n);
  const publisher = mkAccount(REF_SEED, 40_000_000_000n);
  const emulator = new Emulator(
    [operator, publisher],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  emulator.time = 1_788_739_200_000;
  emulator.slot = unixTimeToEnclosingSlot(
    emulator.time,
    SLOT_CONFIG_NETWORK.Preprod,
  );
  emulator.blockHeight = Math.floor(emulator.slot / 20);
  const lucid = await createMainnetEmulatorLucid(emulator, "Preprod");
  const refLucid = await createMainnetEmulatorLucid(emulator, "Preprod");
  lucid.selectWallet.fromSeed(operator.seedPhrase);
  refLucid.selectWallet.fromSeed(publisher.seedPhrase);
  const split = await (
    await lucid
      .newTx()
      .pay.ToAddress(operator.address, { lovelace: 5_000_000n })
      .complete({ localUPLCEval: true })
  ).sign
    .withWallet()
    .complete();
  const splitHash = await split.submit();
  await lucid.awaitTx(splitHash);
  const [nonceUtxo] = await lucid.utxosByOutRef([
    { txHash: splitHash, outputIndex: 0 },
  ]);
  const referenceScriptAuth =
    await SDKStateQueue.createReferenceScriptAuthPolicy(
      refLucid,
      emulator.now(),
    );
  return {
    emulator,
    lucid,
    refLucid,
    nonceUtxo: nonceUtxo!,
    referenceScriptAuth,
  };
};

const testCelestiaRefOutRefs = (
  contracts: SDK.MidgardValidators,
  referenceScriptAuth: SDKStateQueue.ReferenceScriptAuthPolicy,
  publishedUtxos: readonly UTxO[] = [],
) => {
  const outRefs = new Map<
    string,
    { readonly txHash: string; readonly outputIndex: number }
  >(
    publishedDeployableScripts(contracts).map(({ contract }, outputIndex) => [
      contract,
      { txHash: "aa".repeat(32), outputIndex },
    ]),
  );
  if (publishedUtxos.length > 0) {
    for (const [contract, outRef] of buildReferenceScriptOutRefMap(
      publishedUtxos,
      collectScriptDescriptors(contracts),
      referenceScriptAuth,
    )) {
      outRefs.set(contract, outRef);
    }
  }
  return outRefs;
};

export const makeBlockPayloadEnvelope = (
  header: SDK.Header,
  headerHash: string,
) =>
  wrapDaPayload(
    SDKDa.encodeDaPayload({
      version: SDKDa.DA_PAYLOAD_VERSION,
      block_body: {
        header_hash: headerHash,
        header,
        deposits: [],
        withdrawals: [],
        forced_transactions: [],
        transactions: [],
        transaction_preimages: [],
        forced_transaction_preimages: [],
        transition_trace: [],
        event_to_step: [],
        validation_traces: [],
        validation_trace_witnesses: [],
        counts: {
          depositCount: 1n,
          withdrawalCount: 0n,
          forcedTransactionCount: 0n,
          l2TransactionCount: 0n,
          totalEventCount: 1n,
          transitionStepCount: 1n,
          validationTraceCount: 0n,
        },
      },
    }),
    { mode: "zstd", zstdLevel: 3 },
  );

export const buildFinalizedCelestiaTestManifest = async (params: {
  readonly contracts: SDK.MidgardValidators;
  readonly referenceScriptAuth: SDKStateQueue.ReferenceScriptAuthPolicy;
  readonly catalogue: Parameters<
    typeof buildContractDeploymentInfoFromContracts
  >[3];
  readonly refDeployAddr: string;
  readonly nonceUtxo: Pick<UTxO, "txHash" | "outputIndex">;
  readonly initTxHash: string;
  readonly authorityKeyHash?: string;
  readonly publishedUtxos?: readonly UTxO[];
}) => {
  const deploymentInfo = buildContractDeploymentInfoFromContracts(
    params.contracts,
    SDKStateQueue.referenceScriptAuthPolicyDeploymentInfo(
      params.referenceScriptAuth,
      "celestia-v1",
    ),
    testCelestiaRefOutRefs(
      params.contracts,
      params.referenceScriptAuth,
      params.publishedUtxos,
    ),
    params.catalogue,
  );
  return buildDeploymentManifest(deploymentInfo, {
    network: SELECTED_DEPLOYMENT_PROFILE.network,
    cardanoProtocolParameters: {
      snapshot: TEST_CARDANO_PROTOCOL_PARAMETERS,
      digest: computeDeploymentManifestJsonDigest(
        TEST_CARDANO_PROTOCOL_PARAMETERS,
      ),
    },
    genesis: {
      headerHash: SDK.GENESIS_HEADER_HASH,
      utxoSetDigest: computeDeploymentManifestJsonDigest([]),
    },
    da: {
      scheme: "celestia-v1",
      namespaceHex: TEST_NAMESPACE_HEX,
      authorityKeyHash:
        params.authorityKeyHash ?? TEST_CELESTIA_AUTHORITY_KEY_HASH,
      maxBlobBytes: 1_800_000,
      envelopeEncoding: "zstd",
      zstdLevel: 3,
    },
    artifacts: {
      blueprintHash: await Effect.runPromise(loadRealBlueprintSha256()),
    },
    economics:
      DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE[
        SELECTED_DEPLOYMENT_PROFILE.economics.profile
      ],
    availabilityChallenge: null,
    disputeBondLovelace: Number(TEST_DISPUTE_BOND_LOVELACE),
    l1SlotConfig: PREPROD_SLOTS,
    referenceScriptDeployAddress: params.refDeployAddr,
    hubOracleOneShotTxHash: params.nonceUtxo.txHash,
    hubOracleOneShotOutputIndex: params.nonceUtxo.outputIndex,
    hubOracleOneShotStatus: "consumed_by_init",
    steps: {
      initProtocol: { status: "complete", txHash: params.initTxHash },
      availabilityRegistration: { status: "pending" },
    },
  });
};

export const appointFirstActiveOperator = async (params: {
  readonly emulator: Emulator;
  readonly lucid: LucidEvolution;
  readonly contracts: SDK.MidgardValidators;
  readonly operatorKeyHash: string;
  readonly activeNodeUnit: string;
}): Promise<void> => {
  const { emulator, lucid, contracts, operatorKeyHash, activeNodeUnit } =
    params;
  const [schedulerUtxo] = await lucid.utxosAtWithUnit(
    contracts.scheduler.spendingScriptAddress,
    toUnit(contracts.scheduler.policyId, SDK.SCHEDULER_ASSET_NAME),
  );
  const [activeNode] = await lucid.utxosAtWithUnit(
    contracts.activeOperators.spendingScriptAddress,
    activeNodeUnit,
  );
  const [registeredRoot] = await lucid.utxosAtWithUnit(
    contracts.registeredOperators.spendingScriptAddress,
    toUnit(
      contracts.registeredOperators.policyId,
      SDK.REGISTERED_OPERATORS_ROOT_ASSET_NAME,
    ),
  );
  const validFrom = BigInt(emulator.now());
  const validTo = validFrom + 60_000n;
  const { tx } = await Effect.runPromise(
    SDK.buildUnsignedSchedulerRefreshTxProgram({
      lucid,
      scheduler: contracts.scheduler,
      schedulerInput: schedulerUtxo!,
      selection: {
        kind: "AppointFirst",
        activeNode: { utxo: activeNode! },
        registeredWitnessNode: { utxo: registeredRoot! },
      },
      refreshedDatum: {
        ActiveOperator: { operator: operatorKeyHash, start_time: validTo - 1n },
      } as SDK.SchedulerDatum,
      operatorKeyHash,
      validFrom,
      validTo,
    }),
  );
  await lucid.awaitTx(await (await tx.sign.withWallet().complete()).submit());
};

export const buildCelestiaCommitFixtureArgs = async (params: {
  readonly emulator: Emulator;
  readonly lucid: LucidEvolution;
  readonly refLucid: LucidEvolution;
  readonly contracts: SDK.MidgardValidators;
  readonly latestAfterInit: SDKStateQueue.StateQueueUTxO;
  readonly operatorKeyHash: string;
  readonly activeNodeUnit: string;
  readonly hubOracleUtxo: UTxO;
}) => {
  const {
    emulator,
    lucid,
    refLucid,
    contracts,
    latestAfterInit,
    operatorKeyHash,
    activeNodeUnit,
    hubOracleUtxo,
  } = params;
  const rootDatum = await Effect.runPromise(
    SDKStateQueue.getConfirmedStateFromStateQueueDatum(latestAfterInit.datum),
  );
  emulator.awaitSlot(65);
  const validFrom = emulator.now();
  const validTo = validFrom + 60_000;
  const newHeader: SDK.Header = {
    prevUtxosRoot: rootDatum.data.utxoRoot,
    utxosRoot: rootDatum.data.utxoRoot,
    withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    ...SDK.EMPTY_HEADER_TRANSITION_COMMITMENTS,
    depositsRoot: "d5".repeat(32),
    transitionTraceRoot: "d5".repeat(32),
    eventToStepRoot: "d5".repeat(32),
    depositCount: 1n,
    totalEventCount: 1n,
    transitionStepCount: 1n,
    startTime: rootDatum.data.endTime,
    endTime: BigInt(validTo) - 1n,
    blockSlot:
      BigInt(PREPROD_SLOTS.zeroSlot) +
      (BigInt(validTo) - BigInt(PREPROD_SLOTS.zeroTime)) /
        BigInt(PREPROD_SLOTS.slotLength) -
      1n,
    expectedNetworkId: 0n,
    minFeeA: 44n,
    minFeeB: 155381n,
    prevHeaderHash: rootDatum.data.headerHash,
    operatorVkey: operatorKeyHash,
    protocolVersion: 1n,
  };
  const newHeaderHash = SDKStateQueue.stateQueueHeaderHash(newHeader);
  const refUtxos = await refLucid.wallet().getUtxos();
  const findRef = (role: string): UTxO => {
    const unit = SDKStateQueue.referenceScriptAuthUnit(
      contracts.referenceScriptAuth.policyId,
      role,
    );
    const found = refUtxos.find((u) => u.assets[unit] === 1n);
    if (found === undefined) throw new Error(`Missing ref script ${role}`);
    return found;
  };
  const [currentScheduler] = await lucid.utxosAtWithUnit(
    contracts.scheduler.spendingScriptAddress,
    toUnit(contracts.scheduler.policyId, SDK.SCHEDULER_ASSET_NAME),
  );
  const [correctionLockUtxo] = await lucid.utxosAtWithUnit(
    contracts.correctionLock.spendingScriptAddress,
    toUnit(contracts.hubOracle.policyId, SDK.CORRECTION_LOCK_ASSET_NAME),
  );
  const [activeOperatorInput] = await lucid.utxosAtWithUnit(
    contracts.activeOperators.spendingScriptAddress,
    activeNodeUnit,
  );
  return {
    newHeader,
    newHeaderHash,
    baseCommitArgs: {
      lucid,
      contracts,
      latestBlock: latestAfterInit,
      updatedNodeDatum: {
        ...latestAfterInit.datum,
        next: { Key: { key: newHeaderHash } },
      },
      newHeader,
      validFrom,
      validTo,
      witness: {
        operatorKeyHash,
        schedulerRefInput: currentScheduler!,
        hubOracleRefInput: hubOracleUtxo,
        correctionLockRefInput: {
          utxo: correctionLockUtxo!,
          datum: "Idle" as const,
          assetName: SDK.CORRECTION_LOCK_ASSET_NAME,
        },
        activeOperatorInput: activeOperatorInput! as UTxO & {
          readonly datum: string;
        },
        activeOperatorsSpendingScript: contracts.activeOperators.spendingScript,
        activeOperatorsSpendingScriptRef: findRef("active-operators spending"),
        stateQueueSpendingScriptRef: findRef("state-queue spending"),
        stateQueueMintingScriptRef: findRef("state-queue minting"),
        stateQueueCommitYieldScriptRef: findRef(
          "state-queue commit withdrawal",
        ),
        daVerifierScriptRef: findRef("da-verifier withdrawal"),
        operatorWalletInputs: await lucid.wallet().getUtxos(),
      },
    },
  };
};
