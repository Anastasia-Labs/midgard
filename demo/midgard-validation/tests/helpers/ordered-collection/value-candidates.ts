import { CML } from "@lucid-evolution/lucid";

import { convergeFee } from "./fee-convergence.js";
import {
  CARDANO_BOUNDARY_MAX_VALUE_SIZE,
  CARDANO_BOUNDARY_NESTED_VALUE_LOVELACE,
  CARDANO_BOUNDARY_NESTED_VALUE_POLICY_ID_HEXES,
  type SignedCardanoCollectionCandidate,
} from "./parameters.js";

/**
 * A closed-form reference model for the number of traverse steps a balanced
 * `cardanoBoundaryNestedDataCbor` datum owes.
 *
 * The builder emits one balanced binary tree of indefinite lists over
 * `leafCount` leaves inside a fixed outer frame, so the traversal's step count
 * is a linear function of the leaf count rather than a measurement: every leaf
 * costs the same fixed run of head/fold/finalize transitions, and the outer
 * `d866 82 1880 9f a1 d87980 … ff` framing costs a constant. The tests check the
 * model against the real producer at small leaf counts, and then require the
 * boundary datum to satisfy it — which is what a traversal that stopped early,
 * or that grew a step per byte, would fail.
 */
const NESTED_DATA_TRAVERSE_STEPS_PER_LEAF = 24;
const NESTED_DATA_TRAVERSE_FRAMING_STEPS = 23;
export const balancedNestedDataTraverseSteps = (leafCount: number): number =>
  NESTED_DATA_TRAVERSE_STEPS_PER_LEAF * leafCount +
  NESTED_DATA_TRAVERSE_FRAMING_STEPS;

export const cardanoBoundaryNestedDataCbor = (
  nestedLeafCount: number,
): string => {
  if (!Number.isSafeInteger(nestedLeafCount) || nestedLeafCount <= 0) {
    throw new Error("Cardano nested Data leaf count must be positive");
  }
  const balancedList = (firstLeafIndex: number, leafCount: number): string => {
    if (leafCount === 1) {
      return firstLeafIndex === 0 ? "4101" : "00";
    }
    const leftCount = Math.floor(leafCount / 2);
    return [
      "9f",
      balancedList(firstLeafIndex, leftCount),
      balancedList(firstLeafIndex + leftCount, leafCount - leftCount),
      "ff",
    ].join("");
  };
  return [
    "d8668218809f",
    "a1",
    "d87980",
    balancedList(0, nestedLeafCount),
    "ff",
  ].join("");
};

export type CardanoBoundaryNestedValueAsset = {
  readonly policyIdHex: string;
  readonly assetNameHex: string;
  readonly quantity: bigint;
};

export const cardanoBoundaryNestedValueAssets = (
  requestedValueCborBytes: number,
): readonly CardanoBoundaryNestedValueAsset[] => {
  if (
    requestedValueCborBytes !== CARDANO_BOUNDARY_MAX_VALUE_SIZE &&
    requestedValueCborBytes !== CARDANO_BOUNDARY_MAX_VALUE_SIZE + 1
  ) {
    throw new Error(
      "Nested Cardano Value boundary shape only supports 5,000 or 5,001 bytes",
    );
  }
  const adjacent =
    requestedValueCborBytes === CARDANO_BOUNDARY_MAX_VALUE_SIZE + 1;
  return CARDANO_BOUNDARY_NESTED_VALUE_POLICY_ID_HEXES.flatMap(
    (policyIdHex, policyIndex) => {
      const assetCount = policyIndex < 3 ? 228 : 227;
      return Array.from(
        { length: assetCount },
        (_, policyAssetIndex): CardanoBoundaryNestedValueAsset => ({
          policyIdHex,
          assetNameHex:
            policyAssetIndex === 0
              ? ""
              : Buffer.from([policyAssetIndex - 1]).toString("hex"),
          quantity:
            adjacent &&
            policyIndex + 1 ===
              CARDANO_BOUNDARY_NESTED_VALUE_POLICY_ID_HEXES.length &&
            policyAssetIndex + 1 === assetCount
              ? 24n
              : 1n,
        }),
      );
    },
  );
};

/**
 * Builds a signed Cardano transaction with one fixed-lovelace multi-asset
 * output whose CML Value CBOR is exactly 5,000 or 5,001 bytes. A separate
 * ADA-only change output keeps the measured Value independent of the fee.
 */
export const buildSignedCardanoNestedValueCandidate = async ({
  privateKeyBech32,
  inputTransactionId,
  inputOutputIndex,
  inputLovelace,
  recipientAddress,
  requestedValueCborBytes,
  minFeeA,
  minFeeB,
  minFeeRefScriptCostPerByte,
}: {
  readonly privateKeyBech32: string;
  readonly inputTransactionId: string;
  readonly inputOutputIndex: bigint;
  readonly inputLovelace: bigint;
  readonly recipientAddress: string;
  readonly requestedValueCborBytes: number;
  readonly minFeeA: number;
  readonly minFeeB: number;
  readonly minFeeRefScriptCostPerByte: number;
}): Promise<SignedCardanoCollectionCandidate> => {
  const valueAssets = cardanoBoundaryNestedValueAssets(requestedValueCborBytes);
  const privateKey = CML.PrivateKey.from_bech32(privateKeyBech32);
  const address = CML.Address.from_bech32(recipientAddress);
  const multiasset = CML.MultiAsset.new();
  const policyAssets = new Map<string, CML.MapAssetNameToCoin>();
  for (const asset of valueAssets) {
    const assets =
      policyAssets.get(asset.policyIdHex) ?? CML.MapAssetNameToCoin.new();
    assets.insert(
      CML.AssetName.from_raw_bytes(Buffer.from(asset.assetNameHex, "hex")),
      asset.quantity,
    );
    policyAssets.set(asset.policyIdHex, assets);
  }
  for (const [policyIdHex, assets] of policyAssets) {
    multiasset.insert_assets(CML.ScriptHash.from_hex(policyIdHex), assets);
  }
  const boundaryValue = CML.Value.new(
    CARDANO_BOUNDARY_NESTED_VALUE_LOVELACE,
    multiasset,
  );
  const actualValueCborBytes = boundaryValue.to_cbor_bytes().length;
  if (actualValueCborBytes !== requestedValueCborBytes) {
    throw new Error(
      `Nested Cardano Value shape encoded to ${actualValueCborBytes.toString()} bytes instead of ${requestedValueCborBytes.toString()}`,
    );
  }
  const linearFee = CML.LinearFee.new(
    BigInt(minFeeA),
    BigInt(minFeeB),
    BigInt(minFeeRefScriptCostPerByte),
  );
  const makeSigned = (
    fee: bigint,
  ): { readonly transaction: CML.Transaction; readonly cborHex: string } => {
    const changeLovelace =
      inputLovelace - CARDANO_BOUNDARY_NESTED_VALUE_LOVELACE - fee;
    if (changeLovelace <= 0n) {
      throw new Error(
        `Nested Cardano Value candidate ${requestedValueCborBytes.toString()} exhausts its funding input`,
      );
    }
    const inputs = CML.TransactionInputList.new();
    inputs.add(
      CML.TransactionInput.new(
        CML.TransactionHash.from_hex(inputTransactionId),
        inputOutputIndex,
      ),
    );
    const outputs = CML.TransactionOutputList.new();
    outputs.add(
      CML.TransactionOutputBuilder.new()
        .with_address(address)
        .next()
        .with_value(boundaryValue)
        .build()
        .output(),
    );
    outputs.add(
      CML.TransactionOutputBuilder.new()
        .with_address(address)
        .next()
        .with_value(CML.Value.from_coin(changeLovelace))
        .build()
        .output(),
    );
    const body = CML.TransactionBody.new(inputs, outputs, fee);
    const vkeyWitnesses = CML.VkeywitnessList.new();
    vkeyWitnesses.add(
      CML.make_vkey_witness(CML.hash_transaction(body), privateKey),
    );
    const witnessSet = CML.TransactionWitnessSet.new();
    witnessSet.set_vkeywitnesses(vkeyWitnesses);
    const transaction = CML.Transaction.new(body, witnessSet, true, undefined);
    return {
      transaction,
      cborHex: transaction.to_cbor_hex(),
    };
  };

  return convergeFee({
    minFeeB,
    makeSigned,
    nextFee: (transaction) => CML.min_no_script_fee(transaction, linearFee),
    requestedItemCount: requestedValueCborBytes,
    label: "Nested Cardano Value",
  });
};
