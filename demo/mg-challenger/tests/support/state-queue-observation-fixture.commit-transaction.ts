import { computeHash28 } from "@al-ft/midgard-core/codec/hash";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  CML,
  createCostModels,
  credentialToAddress,
  Data,
  fromText,
  PROTOCOL_PARAMETERS_DEFAULT,
  scriptHashToCredential,
} from "@lucid-evolution/lucid";

import { watcherDeploymentProtocolScriptAuthority } from "../../src/runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import {
  h28,
  h32,
} from "./deployment-authority-fixture.build-watcher-authority-contracts.js";

// Unit fixture only. Init/Commit shapes are copied from the ordinary SQ
// observation tests; no Plutus evaluation, wallet signature, Cardano consensus
// validity, emulator validity or public-chain inclusion is claimed. The follower
// store's projection and observation read over them remain real.
type ProtocolAuthority = ReturnType<
  typeof watcherDeploymentProtocolScriptAuthority
>;

const value = (policyId: string, assetName: string): CML.Value => {
  const multiasset = CML.MultiAsset.new();
  multiasset.set(
    CML.ScriptHash.from_hex(policyId),
    CML.AssetName.from_hex(assetName),
    1n,
  );
  return CML.Value.new(2_000_000n, multiasset);
};

const transactionWithScriptData = (
  body: CML.TransactionBody,
  witnessSet: CML.TransactionWitnessSet,
): string => {
  const languages = CML.LanguageList.new();
  languages.add(CML.Language.PlutusV3);
  const redeemers = witnessSet.redeemers();
  if (redeemers === undefined)
    throw new Error("Synthetic SQ transaction has no redeemers");
  const scriptDataHash = CML.calc_script_data_hash(
    redeemers,
    CML.PlutusDataList.new(),
    createCostModels(PROTOCOL_PARAMETERS_DEFAULT.costModels),
    languages,
  );
  if (scriptDataHash === undefined)
    throw new Error("Synthetic SQ transaction has no script-data commitment");
  body.set_script_data_hash(scriptDataHash);
  return CML.Transaction.new(body, witnessSet, true).to_canonical_cbor_hex();
};

export const initializationTransaction = (
  authority: ProtocolAuthority,
): string => {
  const stateQueueAddress = credentialToAddress(
    authority.network,
    scriptHashToCredential(authority.protocolScriptHashes.stateQueueSpend),
  );
  const correctionLockAddress = credentialToAddress(
    authority.network,
    scriptHashToCredential(authority.protocolScriptHashes.correctionLockSpend),
  );
  const rootDatum = Data.to(
    SDK.nodeViewToLinkedListDatum({
      key: "Empty",
      next: "Empty",
      data: Data.to([]),
    }),
    SDK.LinkedListDatum,
  );
  const protocolParamsAddress = credentialToAddress(
    authority.network,
    scriptHashToCredential(authority.protocolScriptHashes.protocolParamsMint),
  );
  const protocolParamsDatum = Data.to(
    {
      updater_script_hash: h28("ee"),
      updater_data: Data.to([]),
      min_fee_a: 44n,
      min_fee_b: 155_381n,
      pending_fee_update: null,
      l1_slot_config: { zero_time: 0n, zero_slot: 0n, slot_length: 1000n },
      protocol_treasury_credential: { ScriptCredential: [h28("ef")] },
      operator_allow_list: null,
    },
    SDK.MidgardProtocolParams,
  );
  const outputs = CML.TransactionOutputList.new();
  outputs.add(
    CML.TransactionOutput.new(
      CML.Address.from_bech32(stateQueueAddress),
      value(
        authority.protocolScriptHashes.stateQueueMint,
        SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
      ),
      CML.DatumOption.new_datum(CML.PlutusData.from_cbor_hex(rootDatum)),
      undefined,
    ),
  );
  {
    outputs.add(
      CML.TransactionOutput.new(
        CML.Address.from_bech32(correctionLockAddress),
        value(
          authority.protocolScriptHashes.hubOracleMint,
          SDK.CORRECTION_LOCK_ASSET_NAME,
        ),
        CML.DatumOption.new_datum(
          CML.PlutusData.from_cbor_hex(
            Data.to("Idle", SDK.CorrectionLockDatum),
          ),
        ),
        undefined,
      ),
    );
  }
  outputs.add(
    CML.TransactionOutput.new(
      CML.Address.from_bech32(protocolParamsAddress),
      value(
        authority.protocolScriptHashes.protocolParamsMint,
        fromText("MIDGARD_PROTOCOL_PARAMS"),
      ),
      CML.DatumOption.new_datum(
        CML.PlutusData.from_cbor_hex(protocolParamsDatum),
      ),
      undefined,
    ),
  );
  const body = CML.TransactionBody.new(
    CML.TransactionInputList.new(),
    outputs,
    170_000n,
  );
  const mint = CML.Mint.new();
  mint.set(
    CML.ScriptHash.from_hex(authority.protocolScriptHashes.stateQueueMint),
    CML.AssetName.from_hex(SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME),
    1n,
  );
  mint.set(
    CML.ScriptHash.from_hex(authority.protocolScriptHashes.hubOracleMint),
    CML.AssetName.from_hex(SDK.CORRECTION_LOCK_ASSET_NAME),
    1n,
  );
  mint.set(
    CML.ScriptHash.from_hex(authority.protocolScriptHashes.protocolParamsMint),
    CML.AssetName.from_hex(fromText("MIDGARD_PROTOCOL_PARAMS")),
    1n,
  );
  body.set_mint(mint);
  const policies = [
    authority.protocolScriptHashes.stateQueueMint,
    authority.protocolScriptHashes.hubOracleMint,
    authority.protocolScriptHashes.protocolParamsMint,
  ].sort();
  const stateQueuePolicyIndex = policies.indexOf(
    authority.protocolScriptHashes.stateQueueMint,
  );
  const redeemerCbor = Data.to(
    { InitV1: { output_index: 0n } },
    SDKStateQueue.StateQueueRedeemer,
  );
  const witnessSet = CML.TransactionWitnessSet.new();
  const witnessRedeemers = CML.LegacyRedeemerList.new();
  witnessRedeemers.add(
    CML.LegacyRedeemer.new(
      CML.RedeemerTag.Mint,
      BigInt(stateQueuePolicyIndex),
      CML.PlutusData.from_cbor_hex(redeemerCbor),
      CML.ExUnits.new(0n, 0n),
    ),
  );
  witnessSet.set_redeemers(
    CML.Redeemers.new_arr_legacy_redeemer(witnessRedeemers),
  );
  return transactionWithScriptData(body, witnessSet);
};

export const createSyntheticStateQueueHeader = (): SDK.Header => ({
  prevUtxosRoot: h32("01"),
  utxosRoot: h32("02"),
  withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  transactionsRoot: h32("03"),
  depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
  transitionTraceRoot: h32("04"),
  eventToStepRoot: h32("05"),
  withdrawalCount: 0n,
  forcedTransactionCount: 0n,
  l2TransactionCount: 1n,
  depositCount: 0n,
  startTime: 1n,
  endTime: 2n,
  totalFees: 0n,
  prevHeaderHash: h28("06"),
  operatorVkey: h28("07"),
});

export const commitTransaction = (
  authority: ProtocolAuthority,
  initializationTxHash: string,
  nodeHeader: SDK.Header,
): string => {
  const stateQueueAddress = credentialToAddress(
    authority.network,
    scriptHashToCredential(authority.protocolScriptHashes.stateQueueSpend),
  );
  const headerCborHex = Data.to(nodeHeader, SDK.Header);
  const computedHeaderHash = computeHash28(
    Buffer.from(headerCborHex, "hex"),
  ).toString("hex");
  const nodeAssetHeaderHash = computedHeaderHash;
  const stateQueueNode: SDK.StateQueueNode = {
    proven_fraud: null,
    header: nodeHeader,
    block_time: nodeHeader.endTime,
    da_commitment: "44".repeat(32),
    availability_challenge: null,
  };
  const rootDatumCborHex = Data.to(
    SDK.nodeViewToLinkedListDatum({
      key: "Empty",
      next: { Key: { key: nodeAssetHeaderHash } },
      data: Data.to([]),
    }),
    SDK.LinkedListDatum,
  );
  const nodeDatumCborHex = Data.to(
    SDK.nodeViewToLinkedListDatum({
      key: { Key: { key: nodeAssetHeaderHash } },
      next: "Empty",
      data: Data.castTo(stateQueueNode, SDK.StateQueueNode),
    }),
    SDK.LinkedListDatum,
  );
  const outputs = CML.TransactionOutputList.new();
  outputs.add(
    CML.TransactionOutput.new(
      CML.Address.from_bech32(stateQueueAddress),
      value(
        authority.protocolScriptHashes.stateQueueMint,
        SDKStateQueue.STATE_QUEUE_ROOT_ASSET_NAME,
      ),
      CML.DatumOption.new_datum(CML.PlutusData.from_cbor_hex(rootDatumCborHex)),
      undefined,
    ),
  );
  outputs.add(
    CML.TransactionOutput.new(
      CML.Address.from_bech32(stateQueueAddress),
      value(
        authority.protocolScriptHashes.stateQueueMint,
        `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${nodeAssetHeaderHash}`,
      ),
      CML.DatumOption.new_datum(CML.PlutusData.from_cbor_hex(nodeDatumCborHex)),
      undefined,
    ),
  );
  const inputs = CML.TransactionInputList.new();
  inputs.add(
    CML.TransactionInput.new(
      CML.TransactionHash.from_hex(initializationTxHash),
      0n,
    ),
  );
  const references = CML.TransactionInputList.new();
  references.add(
    CML.TransactionInput.new(
      CML.TransactionHash.from_hex(initializationTxHash),
      1n,
    ),
  );
  const body = CML.TransactionBody.new(inputs, outputs, 170_000n);
  body.set_reference_inputs(references);
  const mint = CML.Mint.new();
  mint.set(
    CML.ScriptHash.from_hex(authority.protocolScriptHashes.stateQueueMint),
    CML.AssetName.from_hex(
      `${SDK.STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${nodeAssetHeaderHash}`,
    ),
    1n,
  );
  body.set_mint(mint);
  const redeemerCbor = Data.to(
    {
      CommitBlockHeader: {
        yield_to_ref_input_index: 0n,
        new_block_output_index: 1n,
        continued_latest_block_output_index: 0n,
        operator: nodeHeader.operatorVkey,
        scheduler_ref_input_index: 0n,
        active_operator_ref_input_index: 0n,
      },
    },
    SDKStateQueue.StateQueueRedeemer,
  );
  const witnessSet = CML.TransactionWitnessSet.new();
  const witnessRedeemers = CML.LegacyRedeemerList.new();
  witnessRedeemers.add(
    CML.LegacyRedeemer.new(
      CML.RedeemerTag.Mint,
      0n,
      CML.PlutusData.from_cbor_hex(redeemerCbor),
      CML.ExUnits.new(0n, 0n),
    ),
  );
  witnessSet.set_redeemers(
    CML.Redeemers.new_arr_legacy_redeemer(witnessRedeemers),
  );
  return transactionWithScriptData(body, witnessSet);
};
