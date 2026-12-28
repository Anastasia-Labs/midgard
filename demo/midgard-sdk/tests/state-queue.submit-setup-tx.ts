import {
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  fromText,
  Lucid,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX,
  ACTIVE_OPERATORS_ROOT_ASSET_NAME,
  addressDataFromBech32,
  castActiveOperatorDatumToData,
  ConfirmedState,
  CORRECTION_LOCK_ASSET_NAME,
  CorrectionLockDatum,
  EMPTY_MERKLE_TREE_ROOT,
  encodeLinkedListNodeView,
  FEE_ACCOUNTS_ROOT_ASSET_NAME,
  FeeAccountsMintRedeemer,
  FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT,
  FraudProofTokenDatum,
  GENESIS_HEADER_HASH,
  GENESIS_PROTOCOL_VERSION,
  HUB_ORACLE_ASSET_NAME,
  HubOracleDatum,
  MMR_EMPTY_ROOT,
  REFERENCE_SCRIPT_AUTH_TOKEN_NAMES,
  requireUniqueOutputIndex,
  RETIRED_OPERATORS_ROOT_ASSET_NAME,
  SCHEDULER_ASSET_NAME,
  SchedulerDatum,
  scriptRewardAddress,
  STATE_QUEUE_ROOT_ASSET_NAME,
  StateQueueRedeemer,
} from "../src/index.js";
import { protocolParamsUnit } from "../src/protocol-parameters.js";
import { setupProtocolParams } from "./state-queue.committee.js";
import {
  network,
  type StateQueueTestContracts,
} from "./state-queue.state-queue-operator-funding-inputs.js";

export const submitSetupTx = async ({
  lucid,
  contracts,
  nonceUtxo,
  operator,
  schedulerStartTime,
  stateQueueGenesisTime,
  initValidFrom,
  initValidTo,
  fraudulentHeaderHash,
}: {
  readonly lucid: Awaited<ReturnType<typeof Lucid>>;
  readonly contracts: StateQueueTestContracts;
  readonly nonceUtxo: UTxO;
  readonly operator: string;
  readonly schedulerStartTime: bigint;
  readonly stateQueueGenesisTime: bigint;
  readonly initValidFrom: bigint;
  readonly initValidTo: bigint;
  readonly fraudulentHeaderHash: string;
}): Promise<{
  readonly hubOracle: UTxO;
  readonly stateQueueRoot: UTxO;
  readonly scheduler: UTxO;
  readonly activeOperatorsRoot: UTxO;
  readonly retiredOperatorsRoot: UTxO;
  readonly activeOperatorRefInput: UTxO;
  readonly fraudProof: UTxO;
  readonly correctionLock: UTxO;
  readonly feeAccountsRoot: UTxO;
  readonly commitYield: UTxO;
  readonly mergeYield: UTxO;
  readonly fraudRemovalYield: UTxO;
}> => {
  const paramsAssets = {
    [protocolParamsUnit(contracts.hubOracle.policyId)]: 1n,
  };
  const hubOracleAssets = {
    [toUnit(contracts.hubOracle.policyId, HUB_ORACLE_ASSET_NAME)]: 1n,
  };
  const correctionLockAssets = {
    [toUnit(contracts.hubOracle.policyId, CORRECTION_LOCK_ASSET_NAME)]: 1n,
  };
  const schedulerAssets = {
    [toUnit(contracts.scheduler.policyId, SCHEDULER_ASSET_NAME)]: 1n,
  };
  const commitYieldAssets = {
    [toUnit(
      contracts.scheduler.policyId,
      fromText(
        REFERENCE_SCRIPT_AUTH_TOKEN_NAMES["state-queue commit withdrawal"],
      ),
    )]: 1n,
  };
  const mergeYieldAssets = {
    [toUnit(
      contracts.scheduler.policyId,
      fromText(
        REFERENCE_SCRIPT_AUTH_TOKEN_NAMES["state-queue merge withdrawal"],
      ),
    )]: 1n,
  };
  const fraudRemovalYieldAssets = {
    [toUnit(
      contracts.scheduler.policyId,
      fromText(
        REFERENCE_SCRIPT_AUTH_TOKEN_NAMES[
          "state-queue fraud-removal withdrawal"
        ],
      ),
    )]: 1n,
  };
  const stateQueueAssets = {
    [toUnit(contracts.stateQueue.policyId, STATE_QUEUE_ROOT_ASSET_NAME)]: 1n,
  };
  const feeAccountsAssets = {
    [toUnit(contracts.feeAccounts.policyId, FEE_ACCOUNTS_ROOT_ASSET_NAME)]: 1n,
  };
  const activeOperatorsRootAssets = {
    [toUnit(
      contracts.activeOperators.policyId,
      ACTIVE_OPERATORS_ROOT_ASSET_NAME,
    )]: 1n,
  };
  const activeOperatorNodeUnit = toUnit(
    contracts.activeOperators.policyId,
    ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX + operator,
  );
  const activeOperatorNodeAssets = {
    [activeOperatorNodeUnit]: 1n,
  };
  const retiredOperatorsAssets = {
    [toUnit(
      contracts.retiredOperators.policyId,
      RETIRED_OPERATORS_ROOT_ASSET_NAME,
    )]: 1n,
  };
  const fraudProofAssetName =
    "00".repeat(FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT) + fraudulentHeaderHash;
  const fraudProofAssets = {
    [toUnit(contracts.fraudProof.policyId, fraudProofAssetName)]: 1n,
  };
  const confirmedState = {
    headerHash: GENESIS_HEADER_HASH,
    prevHeaderHash: GENESIS_HEADER_HASH,
    utxoRoot: EMPTY_MERKLE_TREE_ROOT,
    startTime: stateQueueGenesisTime,
    endTime: stateQueueGenesisTime,
    protocolVersion: GENESIS_PROTOCOL_VERSION,
    eventBlocksCount: 0n,
    mmrRoot: MMR_EMPTY_ROOT,
  };
  const rootNodeDatum = (data: unknown): string =>
    encodeLinkedListNodeView({
      key: "Empty",
      next: "Empty",
      data: data as never,
    });
  const sharedAddressData = await Effect.runPromise(
    addressDataFromBech32(contracts.activeOperators.spendingScriptAddress),
  );
  const stateQueueAddressData = await Effect.runPromise(
    addressDataFromBech32(contracts.stateQueue.spendingScriptAddress),
  );
  const fraudProofAddressData = await Effect.runPromise(
    addressDataFromBech32(contracts.fraudProof.spendingScriptAddress),
  );
  const reserveAddressData = await Effect.runPromise(
    addressDataFromBech32(contracts.reserve.spendingScriptAddress),
  );
  const feeAccountsAddressData = await Effect.runPromise(
    addressDataFromBech32(contracts.feeAccounts.spendingScriptAddress),
  );
  const hubOracleDatum = Data.to(
    {
      registered_operators: contracts.activeOperators.policyId,
      active_operators: contracts.activeOperators.policyId,
      retired_operators: contracts.retiredOperators.policyId,
      scheduler: contracts.scheduler.policyId,
      state_queue: contracts.stateQueue.policyId,
      fraud_proof_catalogue: contracts.fraudProof.policyId,
      fraud_proof: contracts.fraudProof.policyId,
      deposit: contracts.fraudProof.policyId,
      withdrawal: contracts.fraudProof.policyId,
      tx_order: contracts.fraudProof.policyId,
      registered_operators_addr: sharedAddressData,
      active_operators_addr: sharedAddressData,
      retired_operators_addr: sharedAddressData,
      scheduler_addr: sharedAddressData,
      state_queue_addr: stateQueueAddressData,
      fraud_proof_catalogue_addr: fraudProofAddressData,
      fraud_proof_addr: fraudProofAddressData,
      deposit_addr: fraudProofAddressData,
      withdrawal_addr: fraudProofAddressData,
      tx_order_addr: fraudProofAddressData,
      reserve_addr: reserveAddressData,
      reserve_observer: contracts.reserve.withdrawalScriptHash,
      fee_accounts: contracts.feeAccounts.policyId,
      fee_accounts_addr: feeAccountsAddressData,
    },
    HubOracleDatum,
  );

  const walletAddress = await lucid.wallet().address();
  const unsigned = await lucid
    .newTx()
    .validFrom(Number(initValidFrom))
    .validTo(Number(initValidTo))
    .collectFrom([nonceUtxo])
    .mintAssets(
      { ...hubOracleAssets, ...correctionLockAssets, ...paramsAssets },
      Data.void(),
    )
    .pay.ToContract(
      contracts.hubOracle.spendingScriptAddress,
      {
        kind: "inline",
        value: setupProtocolParams(
          contracts.hubOracle.policyId,
          lucid.config().slotConfig!,
        ),
      },
      paramsAssets,
    )
    .pay.ToAddressWithData(
      credentialToAddress(
        network,
        scriptHashToCredential(contracts.hubOracle.policyId),
      ),
      { kind: "inline", value: hubOracleDatum },
      hubOracleAssets,
    )
    .pay.ToContract(
      contracts.correctionLock.spendingScriptAddress,
      { kind: "inline", value: Data.to("Idle", CorrectionLockDatum) },
      // The correction-lock validator conserves the singleton's value exactly
      // across Idle -> Locked, whose larger inline datum raises the min-ada
      // floor. Fund the lock above that floor so Lucid never bumps the
      // continuation output's lovelace.
      { ...correctionLockAssets, lovelace: 5_000_000n },
    )
    .mintAssets(
      {
        ...schedulerAssets,
        ...commitYieldAssets,
        ...mergeYieldAssets,
        ...fraudRemovalYieldAssets,
      },
      Data.void(),
    )
    .pay.ToContract(
      contracts.scheduler.spendingScriptAddress,
      {
        kind: "inline",
        value: Data.to(
          {
            ActiveOperator: {
              operator,
              start_time: schedulerStartTime,
            },
          },
          SchedulerDatum,
        ),
      },
      schedulerAssets,
    )
    .pay.ToAddressWithData(
      walletAddress,
      undefined,
      { ...commitYieldAssets, lovelace: 20_000_000n },
      contracts.commitYield.spendingScript,
    )
    .pay.ToAddressWithData(
      walletAddress,
      undefined,
      { ...mergeYieldAssets, lovelace: 20_000_000n },
      contracts.mergeYield.spendingScript,
    )
    .pay.ToAddressWithData(
      walletAddress,
      undefined,
      { ...fraudRemovalYieldAssets, lovelace: 20_000_000n },
      contracts.fraudRemovalYield.spendingScript,
    )
    .register.Stake(
      scriptRewardAddress(network, contracts.daVerifier.withdrawalScript),
    )
    .register.Stake(
      scriptRewardAddress(network, contracts.commitYield.spendingScript),
    )
    .register.Stake(
      scriptRewardAddress(network, contracts.mergeYield.spendingScript),
    )
    .register.Stake(
      scriptRewardAddress(network, contracts.fraudRemovalYield.spendingScript),
    )
    .register.Stake(
      scriptRewardAddress(network, contracts.reserve.withdrawalScript),
    )
    .mintAssets(stateQueueAssets, ((ctx) =>
      Data.to(
        {
          InitV1: {
            output_index: requireUniqueOutputIndex(
              ctx.outputs,
              (output) =>
                output.address === contracts.stateQueue.spendingScriptAddress &&
                Object.keys(stateQueueAssets).every(
                  (unit) => output.assets[unit] === 1n,
                ),
              "state-queue root",
            ),
          },
        },
        StateQueueRedeemer,
      )) satisfies BuildTxWithRedeemer)
    .pay.ToContract(
      contracts.stateQueue.spendingScriptAddress,
      {
        kind: "inline",
        value: rootNodeDatum(Data.castTo(confirmedState, ConfirmedState)),
      },
      stateQueueAssets,
    )
    .mintAssets(feeAccountsAssets, ((ctx) =>
      Data.to(
        {
          Init: {
            output_index: requireUniqueOutputIndex(
              ctx.outputs,
              (output) =>
                output.address ===
                  contracts.feeAccounts.spendingScriptAddress &&
                Object.keys(feeAccountsAssets).every(
                  (unit) => output.assets[unit] === 1n,
                ),
              "fee-accounts root",
            ),
          },
        },
        FeeAccountsMintRedeemer,
      )) satisfies BuildTxWithRedeemer)
    .pay.ToContract(
      contracts.feeAccounts.spendingScriptAddress,
      { kind: "inline", value: rootNodeDatum("") },
      feeAccountsAssets,
    )
    .mintAssets(
      { ...activeOperatorsRootAssets, ...activeOperatorNodeAssets },
      Data.void(),
    )
    .pay.ToContract(
      contracts.activeOperators.spendingScriptAddress,
      { kind: "inline", value: rootNodeDatum("") },
      activeOperatorsRootAssets,
    )
    .mintAssets(retiredOperatorsAssets, Data.void())
    .pay.ToContract(
      contracts.retiredOperators.spendingScriptAddress,
      { kind: "inline", value: rootNodeDatum("") },
      retiredOperatorsAssets,
    )
    .pay.ToContract(
      contracts.activeOperators.spendingScriptAddress,
      {
        kind: "inline",
        value: encodeLinkedListNodeView({
          key: { Key: { key: operator } },
          next: "Empty",
          data: castActiveOperatorDatumToData({
            inactivity_strikes: 0n,
          }) as never,
        }),
      },
      { ...activeOperatorNodeAssets, lovelace: 20_000_000n },
    )
    .mintAssets(fraudProofAssets, Data.void())
    .pay.ToContract(
      contracts.fraudProof.spendingScriptAddress,
      {
        kind: "inline",
        value: Data.to({ fraud_prover: operator }, FraudProofTokenDatum),
      },
      fraudProofAssets,
    )
    .attach.MintingPolicy(contracts.hubOracle.mintingScript)
    .attach.MintingPolicy(contracts.scheduler.mintingScript)
    .attach.MintingPolicy(contracts.stateQueue.mintingScript)
    .attach.MintingPolicy(contracts.feeAccounts.mintingScript)
    .attach.MintingPolicy(contracts.activeOperators.mintingScript)
    .attach.MintingPolicy(contracts.retiredOperators.mintingScript)
    .attach.MintingPolicy(contracts.fraudProof.mintingScript)
    .complete({ localUPLCEval: true });
  const signed = await unsigned.sign.withWallet().complete();
  const txHash = await signed.submit();
  await lucid.awaitTx(txHash);

  const [stateQueueRoot] = await lucid.utxosAtWithUnit(
    contracts.stateQueue.spendingScriptAddress,
    Object.keys(stateQueueAssets)[0]!,
  );
  const [feeAccountsRoot] = await lucid.utxosAtWithUnit(
    contracts.feeAccounts.spendingScriptAddress,
    Object.keys(feeAccountsAssets)[0]!,
  );
  const [hubOracle] = await lucid.utxosAtWithUnit(
    credentialToAddress(
      network,
      scriptHashToCredential(contracts.hubOracle.policyId),
    ),
    Object.keys(hubOracleAssets)[0]!,
  );
  const [scheduler] = await lucid.utxosAtWithUnit(
    contracts.scheduler.spendingScriptAddress,
    Object.keys(schedulerAssets)[0]!,
  );
  const [correctionLock] = await lucid.utxosAtWithUnit(
    contracts.correctionLock.spendingScriptAddress,
    Object.keys(correctionLockAssets)[0]!,
  );
  const [activeOperatorsRoot] = await lucid.utxosAtWithUnit(
    contracts.activeOperators.spendingScriptAddress,
    Object.keys(activeOperatorsRootAssets)[0]!,
  );
  const [retiredOperatorsRoot] = await lucid.utxosAtWithUnit(
    contracts.retiredOperators.spendingScriptAddress,
    Object.keys(retiredOperatorsAssets)[0]!,
  );
  const [fraudProof] = await lucid.utxosAtWithUnit(
    contracts.fraudProof.spendingScriptAddress,
    Object.keys(fraudProofAssets)[0]!,
  );
  const [commitYield] = await lucid.utxosAtWithUnit(
    walletAddress,
    Object.keys(commitYieldAssets)[0]!,
  );
  const [mergeYield] = await lucid.utxosAtWithUnit(
    walletAddress,
    Object.keys(mergeYieldAssets)[0]!,
  );
  const [fraudRemovalYield] = await lucid.utxosAtWithUnit(
    walletAddress,
    Object.keys(fraudRemovalYieldAssets)[0]!,
  );
  const [activeOperatorRefInput] = await lucid.utxosAtWithUnit(
    contracts.activeOperators.spendingScriptAddress,
    activeOperatorNodeUnit,
  );

  if (
    hubOracle === undefined ||
    stateQueueRoot === undefined ||
    scheduler === undefined ||
    activeOperatorsRoot === undefined ||
    retiredOperatorsRoot === undefined ||
    activeOperatorRefInput === undefined ||
    fraudProof === undefined ||
    correctionLock === undefined ||
    feeAccountsRoot === undefined ||
    commitYield === undefined ||
    mergeYield === undefined ||
    fraudRemovalYield === undefined
  ) {
    throw new Error("Setup transaction did not produce all expected UTxOs");
  }

  return {
    hubOracle,
    stateQueueRoot,
    scheduler,
    activeOperatorsRoot,
    retiredOperatorsRoot,
    activeOperatorRefInput,
    fraudProof,
    correctionLock,
    feeAccountsRoot,
    commitYield,
    mergeYield,
    fraudRemovalYield,
  };
};
