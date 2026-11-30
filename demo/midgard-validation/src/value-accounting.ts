import type { MidgardLedgerOutputAsset } from "@al-ft/midgard-core";
import type { MidgardValue } from "@al-ft/midgard-core/codec";
import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";

import type { MidgardLedgerMint } from "./ledger-tx/types.js";
import type { ScriptMintValue } from "./script-context.js";
import type { MidgardValueDelta } from "./types.js";

type MutableAssets = Map<string, Map<string, bigint>>;

const addAssetDelta = (
  assets: MutableAssets,
  policyId: string,
  assetName: string,
  quantity: bigint,
): void => {
  if (quantity === 0n) {
    return;
  }
  const policy = assets.get(policyId) ?? new Map<string, bigint>();
  const nextQuantity = (policy.get(assetName) ?? 0n) + quantity;
  if (nextQuantity === 0n) {
    policy.delete(assetName);
  } else {
    policy.set(assetName, nextQuantity);
  }
  if (policy.size === 0) {
    assets.delete(policyId);
  } else {
    assets.set(policyId, policy);
  }
};

const EMPTY_ORDERED_ASSETS: ReadonlyMap<
  string,
  ReadonlyMap<string, bigint>
> = new Map();

const orderedAssets = (
  assets: MutableAssets,
): ReadonlyMap<string, ReadonlyMap<string, bigint>> =>
  assets.size === 0
    ? EMPTY_ORDERED_ASSETS
    : new Map(
        [...assets.entries()]
          .sort(([left], [right]) => (left < right ? -1 : left > right ? 1 : 0))
          .map(([policyId, policyAssets]) => [
            policyId,
            new Map(
              [...policyAssets.entries()].sort(([left], [right]) =>
                left < right ? -1 : left > right ? 1 : 0,
              ),
            ),
          ]),
      );

const addValueInto = (
  assets: MutableAssets | undefined,
  value: MidgardValue,
  multiplier: bigint,
): {
  readonly lovelace: bigint;
  readonly assets: MutableAssets | undefined;
} => {
  if (value.assets.size > 0) {
    const target = assets ?? new Map<string, Map<string, bigint>>();
    for (const [policyId, policyAssets] of value.assets.entries()) {
      for (const [assetName, quantity] of policyAssets.entries()) {
        addAssetDelta(target, policyId, assetName, quantity * multiplier);
      }
    }
    return { lovelace: value.lovelace * multiplier, assets: target };
  }
  return { lovelace: value.lovelace * multiplier, assets };
};

const addDeltaInto = (
  assets: MutableAssets | undefined,
  delta: MidgardValueDelta,
  multiplier: bigint,
): {
  readonly lovelace: bigint;
  readonly assets: MutableAssets | undefined;
} => {
  if (delta.assets.size > 0) {
    const target = assets ?? new Map<string, Map<string, bigint>>();
    for (const [policyId, policyAssets] of delta.assets.entries()) {
      for (const [assetName, quantity] of policyAssets.entries()) {
        addAssetDelta(target, policyId, assetName, quantity * multiplier);
      }
    }
    return { lovelace: delta.lovelace * multiplier, assets: target };
  }
  return { lovelace: delta.lovelace * multiplier, assets };
};

export const countMidgardValueAssets = (value: MidgardValue): number => {
  let count = 0;
  for (const policyAssets of value.assets.values()) {
    count += policyAssets.size;
  }
  return count;
};

export const midgardValueAssets = (
  value: MidgardValue,
): readonly MidgardLedgerOutputAsset[] =>
  [...value.assets.entries()].flatMap(([policyId, policyAssets]) =>
    [...policyAssets.entries()].map(([assetName, quantity]) => ({
      policyId: Buffer.from(policyId, "hex"),
      assetName: Buffer.from(assetName, "hex"),
      quantity,
    })),
  );

export const sumMidgardValues = (
  values: readonly MidgardValue[],
): MidgardValue => {
  let assets: MutableAssets | undefined;
  let lovelace = 0n;
  for (let index = 0; index < values.length; index += 1) {
    const step = addValueInto(assets, values[index]!, 1n);
    lovelace += step.lovelace;
    assets = step.assets;
  }
  return {
    lovelace,
    assets: assets === undefined ? EMPTY_ORDERED_ASSETS : orderedAssets(assets),
  };
};

export const mintToValueDelta = (
  mint: MidgardLedgerMint,
): MidgardValueDelta => {
  if (mint.assets.length === 0) {
    return { lovelace: 0n, assets: EMPTY_ORDERED_ASSETS };
  }
  const assets: MutableAssets = new Map();
  for (const entry of mint.assets) {
    addAssetDelta(
      assets,
      entry.policyId.toString("hex"),
      entry.assetName.toString("hex"),
      entry.quantity,
    );
  }
  return {
    lovelace: 0n,
    assets: orderedAssets(assets),
  };
};

export const valuePreservationDeltaFromSpent = (
  spent: readonly { readonly output: { readonly value: MidgardValue } }[],
  fee: bigint,
  mintDelta: MidgardValueDelta,
  outputSum: MidgardValue,
): MidgardValueDelta => {
  let assets: MutableAssets | undefined;
  let lovelace = -fee;
  for (let index = 0; index < spent.length; index += 1) {
    const step = addValueInto(assets, spent[index]!.output.value, 1n);
    lovelace += step.lovelace;
    assets = step.assets;
  }
  const mintStep = addDeltaInto(assets, mintDelta, 1n);
  lovelace += mintStep.lovelace;
  assets = mintStep.assets;
  const outputStep = addValueInto(assets, outputSum, -1n);
  lovelace += outputStep.lovelace;
  assets = outputStep.assets;
  return {
    lovelace,
    assets: assets === undefined ? EMPTY_ORDERED_ASSETS : orderedAssets(assets),
  };
};

export const valuePreservationDelta = (
  inputSum: MidgardValue,
  fee: bigint,
  mintDelta: MidgardValueDelta,
  outputSum: MidgardValue,
): MidgardValueDelta =>
  valuePreservationDeltaFromSpent(
    [{ output: { value: inputSum } }],
    fee,
    mintDelta,
    outputSum,
  );

export const isZeroValueDelta = (delta: MidgardValueDelta): boolean => {
  if (delta.lovelace !== 0n) return false;
  for (const assets of delta.assets.values()) {
    for (const quantity of assets.values()) {
      if (quantity !== 0n) return false;
    }
  }
  return true;
};

export const describeValueDelta = (delta: MidgardValueDelta): string => {
  const assets = [...delta.assets.entries()]
    .flatMap(([policyId, policyAssets]) =>
      [...policyAssets.entries()].map(
        ([assetName, quantity]) => `${policyId}.${assetName}=${quantity}`,
      ),
    )
    .join(",");
  return `lovelace=${delta.lovelace} assets=${assets === "" ? "none" : assets}`;
};

export const mintDeltaToScriptMintValue = (
  mintDelta: MidgardValueDelta,
): ScriptMintValue => {
  const result = new Map<string, Map<string, bigint>>();
  for (const [policyId, policyAssets] of mintDelta.assets.entries()) {
    result.set(policyId, new Map(policyAssets));
  }
  return result;
};

// Mirrors `min_ada_output_overhead_bytes`/`min_ada_lovelace_v1`/
// `output_meets_min_ada_v1` in
// onchain/aiken/lib/midgard/validation-machine/ verbatim: the
// Cardano minimum-Ada floor for one ledger output is linear in its serialized
// size, with a fixed 160-byte UTxO entry overhead and no additional Midgard
// margin at any size.
//
// This is a HAND MIRROR of the Aiken twin, not a call into a ledger library.
// `CML.min_ada_required` does appear in
// `demo/midgard-sdk/src/fraud-proof/validation-proof-item.ts`, but it funds a
// _proof publication output_ on L1 and is not this consensus quantity; do not
// read the two as the same computation (decision 0003).
//
// Both copies are hand-written, so a change to the slope, the
// intercept, or the comparison on either side must be mirrored by hand.
export const MIN_ADA_OUTPUT_OVERHEAD_BYTES = 160n;

export const minAdaLovelace = (
  coinsPerUtxoByte: bigint,
  serializedOutputBytes: bigint,
): bigint =>
  coinsPerUtxoByte * (MIN_ADA_OUTPUT_OVERHEAD_BYTES + serializedOutputBytes);

export const outputMeetsMinAda = (
  coinsPerUtxoByte: bigint,
  serializedOutputBytes: bigint,
  lovelace: bigint,
): boolean =>
  lovelace >= minAdaLovelace(coinsPerUtxoByte, serializedOutputBytes);

/**
 * The deployment rate the two twins above are instantiated at.
 *
 * The floor itself stays parameterized -- both twins take
 * `coinsPerUtxoByte` as an argument and remain linear in the serialized size,
 * which is what decision 0003 protects when it forbids replacing the floor
 * with a flat constant. What is compiled is only the *rate's source*:
 * `coins_per_utxo_byte` is a deployment
 * constant rather than a block-header field or a validation-context element,
 * because the rate that convicts a block is not the block producer's to
 * declare. Its Aiken counterpart is `env.coins_per_utxo_byte`
 * (onchain/aiken/env/default.ak, onchain/aiken/env/testnet.ak); the two
 * production pins must stay equal to each other and to the C70 snapshot.
 */
export const MIDGARD_COINS_PER_UTXO_BYTE = BigInt(
  MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte,
);

/**
 * `E_MIN_ADA` (MIN-ADA-TX) over one canonical serialized transaction output.
 *
 * The off-chain twin of the ValueAndMint stage-3 output-descriptor conjunct in
 * onchain/aiken/lib/midgard/validation-machine/: the on-chain step reads
 * `descriptor.total_length` and `descriptor.lovelace` off the authenticated
 * output descriptor, and `total_length` is by construction the length of these
 * very bytes (`buildMidgardLedgerOutputMaterialV1` sets it from the canonical
 * output CBOR).
 */
export const outputCborMeetsMinAda = (
  outputCbor: Uint8Array,
  lovelace: bigint,
): boolean =>
  outputMeetsMinAda(
    MIDGARD_COINS_PER_UTXO_BYTE,
    BigInt(outputCbor.length),
    lovelace,
  );

/** The absolute floor, in lovelace, that `outputCborMeetsMinAda` compares against. */
export const outputCborMinAdaLovelace = (outputCbor: Uint8Array): bigint =>
  minAdaLovelace(MIDGARD_COINS_PER_UTXO_BYTE, BigInt(outputCbor.length));
