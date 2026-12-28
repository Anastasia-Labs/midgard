import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import type * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import type * as SDKDeployment from "@al-ft/midgard-sdk/deployment";
import { createReferenceScriptAuthPolicy } from "@al-ft/midgard-sdk/state-queue";
import {
  Emulator,
  type EmulatorAccount,
  type Script,
  UTxO,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { IntentJournalWithoutFollower } from "../src/services/intent-journal.js";
import { ensureAtomicProtocolInitReferenceScriptsProgram } from "../src/transactions/initialization.derive-operator-da-params.js";
import { buildAtomicProtocolInitTxProgram } from "../src/transactions/initialization.fetch-protocol-deployment-status.js";
import { ensureEventHistoryRewardAccountsRegisteredProgram } from "../src/transactions/script-reward-registration.js";
import { runWithoutFollower } from "./helpers/intent-journal.js";
import {
  createMainnetEmulatorLucid,
  MAINNET_PROTOCOL_PARAMETERS,
} from "./helpers/mainnet-protocol-parameters.js";
import { loadRealMidgardContractsForTest } from "./helpers/real-midgard-contracts.js";

export const loadContracts = (
  oneShotOutRef: {
    txHash: string;
    outputIndex: number;
  },
  referenceScriptAuth?: SDK.MintingValidator,
) => loadRealMidgardContractsForTest(oneShotOutRef, referenceScriptAuth);

export const EMULATOR_PROTOCOL_PARAMETERS = {
  ...MAINNET_PROTOCOL_PARAMETERS,
  maxTxSize: 16_384,
  maxTxExMem: 16_500_000n,
  maxTxExSteps: 10_000_000_000n,
  maxCollateralInputs: 3,
} as const;

// On-chain bond. `operator-directory/registered-operators.ak` enforces
// `registered_node_lovelace == env.required_bond`, and `env/testnet.ak` — the env this blueprint is built with, matching
// `.github/workflows/midgard-node-ci.yml` — sets
// `required_bond = slashing_penalty (500_000_000) + fraud_prover_reward
// (400_000_000)`. `SDK.getProtocolParameters` carries the same 900_000_000n for
// every non-mainnet profile. Any other value makes the registration mint
// crash, so this constant is derived from the contract, not chosen.
export const EMULATOR_REQUIRED_BOND_LOVELACE = 900_000_000n;

export const TEST_PROTOCOL_PARAMS = (
  da: SDKDa.DaParamsDatum,
): SDKDeployment.InitialProtocolParams => ({
  l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  minFeeA: 44n,
  minFeeB: 155_381n,
  owners: da.owners,
  threshold: da.update_threshold,
});

export const makeFakeInitReferenceScripts = (
  nonceUtxo: UTxO,
  contracts: Awaited<ReturnType<typeof loadContracts>>,
): SDKDeployment.AtomicProtocolInitReferenceScripts => {
  const ref = (outputIndex: number, scriptRef: Script): UTxO => ({
    ...nonceUtxo,
    outputIndex,
    assets: { lovelace: 1n },
    scriptRef,
  });
  return {
    depositHistory: ref(90, contracts.deposit.mintingScript),
    withdrawalHistory: ref(91, contracts.withdrawal.mintingScript),
    hubOracleMinting: ref(92, contracts.hubOracle.mintingScript),
    protocolParamsMinting: ref(110, contracts.protocolParams.mintingScript),
    daParamsGovernorMinting: ref(93, contracts.daParamsGovernor.mintingScript),
    schedulerMinting: ref(94, contracts.scheduler.mintingScript),
    stateQueueMinting: ref(95, contracts.stateQueue.mintingScript),
    registeredOperatorsMinting: ref(
      96,
      contracts.registeredOperators.mintingScript,
    ),
    activeOperatorsMinting: ref(97, contracts.activeOperators.mintingScript),
    retiredOperatorsMinting: ref(98, contracts.retiredOperators.mintingScript),
    fraudProofCatalogueMinting: ref(
      99,
      contracts.fraudProofCatalogue.mintingScript,
    ),
    daBondPoolMinting: ref(101, contracts.daBondPool.mintingScript),
    feeAccountsMinting: ref(102, contracts.feeAccounts.mintingScript),
    validationCaseConfigMinting: ref(
      100,
      contracts.fraudProofContracts.validationTraceDispute.caseConfig
        .mintingScript,
    ),
  };
};

export const EMPTY_FRAUD_PROOF_CATALOGUE_ROOT = "00".repeat(32);

/**
 * Dev/emulator DA cosigner seed.
 *
 * The emulator bootstrap uses a two-key committee and owner set, whose governed
 * floors are two. The emulator has no committee peers, so the harness holds
 * the second key itself and
 * passes it as `DA_COSIGNER_SEED_PHRASE`. It only ever signs attestation
 * messages, so it never needs emulator funds.
 */
export const TEST_DA_COSIGNER_SEED_PHRASE =
  "second salad helmet humble left noise inform person swamp surround twice animal fitness sing laundry saddle stove guess cabin rural kidney reject oil fee";

/**
 * A floor-compliant 2-of-2 committee with a 2-of-2 owner set. Both sets are
 * sorted-unique because `valid_datum` measures them with its `sorted_unique_*`
 * walkers.
 */
export const TEST_DA_PARAMS: SDKDa.DaParamsDatum = {
  committee: "00".repeat(32) + "01".repeat(32),
  committee_signers_hash: "11".repeat(32),
  da_threshold: 2n,
  owners: ["22".repeat(28), "33".repeat(28)],
  update_threshold: 2n,
};

export const buildAtomicInitializationTx = async (
  lucid: Awaited<ReturnType<typeof createMainnetEmulatorLucid>>,
  referenceScriptsLucid: Awaited<ReturnType<typeof createMainnetEmulatorLucid>>,
  contracts: SDK.MidgardValidators,
  nonceUtxo: UTxO,
  operatorSeedPhrase: string,
) => {
  const referenceScripts = await runWithoutFollower(
    ensureAtomicProtocolInitReferenceScriptsProgram(
      referenceScriptsLucid,
      contracts,
    ),
  );
  await runWithoutFollower(
    ensureEventHistoryRewardAccountsRegisteredProgram(lucid, contracts),
  );
  return Effect.runPromise(
    buildAtomicProtocolInitTxProgram(
      lucid,
      contracts,
      {
        MIN_FEE_A: 0n,
        MIN_FEE_B: 0n,
        HUB_ORACLE_ONE_SHOT_TX_HASH: nonceUtxo.txHash,
        HUB_ORACLE_ONE_SHOT_OUTPUT_INDEX: nonceUtxo.outputIndex,
        L1_OPERATOR_SEED_PHRASE: operatorSeedPhrase,
        DA_COSIGNER_SEED_PHRASE: TEST_DA_COSIGNER_SEED_PHRASE,
        NETWORK: "Preprod",
      },
      EMPTY_FRAUD_PROOF_CATALOGUE_ROOT,
      undefined,
      referenceScripts,
    ).pipe(Effect.provide(IntentJournalWithoutFollower)),
  );
};

/**
 * Fixed wallets, so that under a fixed clock every transaction this emulator
 * builds is the same bytes on every run and a value derived from it (the
 * watcher's initialization frame) depends only on the blueprint. The clock
 * stays the caller's: the node's reference-script publication compares the
 * auth policy's deadline with `Date.now()`.
 */
const OPERATOR_SEED_PHRASE =
  "you scissors negative normal letter vibrant baby museum limit lawn enhance surprise general leisure differ satoshi random scare cabin concert dentist ostrich satoshi ill";
const REFERENCE_SCRIPTS_SEED_PHRASE =
  "exercise segment hair weird float indoor drum pet symptom card aim weasel final mobile injury hollow cake garbage female column mountain bracket blind screen";

const fixedEmulatorAccount = (
  seedPhrase: string,
  lovelace: bigint,
): EmulatorAccount => ({
  seedPhrase,
  address: walletFromSeed(seedPhrase, {
    addressType: "Base",
    accountIndex: 0,
    network: "Custom",
  }).address,
  assets: { lovelace },
  privateKey: "",
});

/**
 * Builds a Lucid emulator instance for initialization tests.
 */
export const initEmulatorLucid = async () => {
  const operator = fixedEmulatorAccount(OPERATOR_SEED_PHRASE, 30_000_000_000n);
  const referenceScripts = fixedEmulatorAccount(
    REFERENCE_SCRIPTS_SEED_PHRASE,
    40_000_000_000n,
  );
  const emulator = new Emulator(
    [operator, referenceScripts],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  const lucid = await createMainnetEmulatorLucid(emulator, "Custom");
  const referenceScriptsLucid = await createMainnetEmulatorLucid(
    emulator,
    "Custom",
  );
  lucid.selectWallet.fromSeed(operator.seedPhrase);
  referenceScriptsLucid.selectWallet.fromSeed(referenceScripts.seedPhrase);
  // Reserve the one-shot before deriving scripts; registration spends separate funding.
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
  if (!nonceUtxo) {
    throw new Error("Expected at least one wallet UTxO in emulator");
  }
  const referenceScriptAuth = await createReferenceScriptAuthPolicy(
    referenceScriptsLucid,
    emulator.now(),
  );
  return {
    emulator,
    lucid,
    referenceScriptsLucid,
    nonceUtxo,
    operatorSeedPhrase: operator.seedPhrase,
    referenceScriptAuth,
  };
};

/**
 * The real atomic initialization in a fresh emulator, built and signed but
 * not submitted. `acceptedFrames` maps the hash of every transaction the
 * emulator accepted, from the reference-script publications on, to its CBOR;
 * submitting `signed` adds it.
 */
export const signAtomicInitialization = async () => {
  const setup = await initEmulatorLucid();
  const {
    emulator,
    lucid,
    referenceScriptsLucid,
    nonceUtxo,
    operatorSeedPhrase,
    referenceScriptAuth,
  } = setup;
  const acceptedFrames = new Map<string, string>();
  const submit = emulator.submitTx.bind(emulator);
  emulator.submitTx = async (cbor) => {
    const hash = await submit(cbor);
    acceptedFrames.set(hash, cbor);
    return hash;
  };
  const contracts = await loadContracts(
    {
      txHash: nonceUtxo.txHash,
      outputIndex: nonceUtxo.outputIndex,
    },
    referenceScriptAuth,
  );

  emulator.awaitSlot(120);
  const initTx = await buildAtomicInitializationTx(
    lucid,
    referenceScriptsLucid,
    contracts,
    nonceUtxo,
    operatorSeedPhrase,
  );
  const signed = await (await initTx.complete({ localUPLCEval: true })).sign
    .withWallet()
    .complete();
  return { ...setup, contracts, signed, acceptedFrames };
};
