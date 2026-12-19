import {
  Emulator,
  generateEmulatorAccount,
  getAddressDetails,
  Lucid,
  toUnit,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  EMPTY_MERKLE_TREE_ROOT,
  GENESIS_HEADER_HASH,
  hashBlockHeader,
  type Header as HeaderType,
  utxoToStateQueueUTxO,
} from "../src/index.js";
import {
  buildTestContracts,
  buildTransactionsRoot,
  commitBlockSlot,
  emulatorL1SlotConfig,
  TWO_TRANSACTION_HEADER_COMMITMENTS,
} from "./state-queue.build-test-contracts.js";
import {
  alwaysSucceedsBlueprintPath,
  EMULATOR_PROTOCOL_PARAMETERS,
  readBlueprint,
  realBlueprintPath,
} from "./state-queue.state-queue-operator-funding-inputs.js";
import { submitSetupTx } from "./state-queue.submit-setup-tx.js";

export const makeHeader = (
  lucid: Awaited<ReturnType<typeof Lucid>>,
  operator: string,
  transactionsRoot: string,
  prevHeaderHash: string,
  startTime: bigint,
  endTime: bigint,
): HeaderType => ({
  prevUtxosRoot: EMPTY_MERKLE_TREE_ROOT,
  utxosRoot: EMPTY_MERKLE_TREE_ROOT,
  withdrawalsRoot: EMPTY_MERKLE_TREE_ROOT,
  ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
  ...TWO_TRANSACTION_HEADER_COMMITMENTS,
  transactionsRoot,
  depositsRoot: EMPTY_MERKLE_TREE_ROOT,
  startTime,
  endTime,
  blockSlot: commitBlockSlot(lucid, endTime),
  expectedNetworkId: 0n,
  minFeeA: 0n,
  minFeeB: 0n,
  totalFees: 0n,
  prevHeaderHash,
  operatorVkey: operator,
  protocolVersion: 1n,
});

export const openHarness = async () => {
  const operatorAccount = generateEmulatorAccount({
    lovelace: 80_000_000_000n,
  });
  const mergeAccount = generateEmulatorAccount({ lovelace: 40_000_000_000n });
  const emulator = new Emulator(
    [operatorAccount, mergeAccount],
    EMULATOR_PROTOCOL_PARAMETERS,
  );
  const lucidOp = await Lucid(emulator, "Custom");
  lucidOp.selectWallet.fromSeed(operatorAccount.seedPhrase);
  const lucidMerge = await Lucid(emulator, "Custom");
  lucidMerge.selectWallet.fromSeed(mergeAccount.seedPhrase);

  const paymentCredential = getAddressDetails(
    await lucidOp.wallet().address(),
  ).paymentCredential;
  if (paymentCredential === undefined || paymentCredential.type !== "Key") {
    throw new Error("Expected operator wallet to expose a payment key hash");
  }
  const operator = paymentCredential.hash;
  const contracts = await buildTestContracts(
    readBlueprint(realBlueprintPath),
    readBlueprint(alwaysSucceedsBlueprintPath),
    emulatorL1SlotConfig(lucidOp),
    operator,
  );
  emulator.awaitSlot(1);
  const initValidFrom = BigInt(emulator.now());
  const initValidTo = initValidFrom + 120_000n;
  const genesisTime = initValidTo - 1n;
  const transactionsRoot = await buildTransactionsRoot();
  const h1 = makeHeader(
    lucidOp,
    operator,
    transactionsRoot,
    GENESIS_HEADER_HASH,
    genesisTime,
    genesisTime + 1_000n,
  );
  const h1Hash = await Effect.runPromise(hashBlockHeader(h1));
  const setup = await submitSetupTx({
    lucid: lucidOp,
    contracts,
    nonceUtxo: (await lucidOp.wallet().getUtxos())[0]!,
    operator,
    schedulerStartTime: genesisTime,
    stateQueueGenesisTime: genesisTime,
    initValidFrom,
    initValidTo,
    fraudulentHeaderHash: h1Hash,
  });
  const root = await Effect.runPromise(
    utxoToStateQueueUTxO(setup.stateQueueRoot, contracts.stateQueue.policyId),
  );
  const fetchConfig = {
    stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
    stateQueuePolicyId: contracts.stateQueue.policyId,
  };
  const base = {
    emulator,
    lucid: lucidOp,
    contracts,
    scheduler: setup.scheduler,
    correctionLock: setup.correctionLock,
    commitYield: setup.commitYield,
  };
  const fetchNode = async (
    lucid: Awaited<ReturnType<typeof Lucid>>,
    assetName: string,
  ) => {
    const [utxo] = await lucid.utxosAtWithUnit(
      fetchConfig.stateQueueAddress,
      toUnit(fetchConfig.stateQueuePolicyId, assetName),
    );
    return Effect.runPromise(
      utxoToStateQueueUTxO(utxo!, fetchConfig.stateQueuePolicyId),
    );
  };
  return {
    emulator,
    lucidOp,
    lucidMerge,
    operator,
    contracts,
    fetchConfig,
    setup,
    root,
    base,
    fetchNode,
    transactionsRoot,
    h1,
    h1Hash,
  };
};
