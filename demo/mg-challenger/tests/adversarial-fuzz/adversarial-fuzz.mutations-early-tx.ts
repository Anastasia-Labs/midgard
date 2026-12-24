import {
  compareMidgardAddressWitnessItems,
  computeMidgardNativeTxId,
  decodeMidgardTxOutput,
  deriveMidgardNativeTxBodyCompact,
  deriveMidgardNativeTxCompact,
  EMPTY_NULL_ROOT,
  encodeCbor,
  encodeMidgardFieldPreimage,
  encodeMidgardFieldPreimageForField,
  encodeMidgardForcedTxCanonical,
  encodeMidgardNativeTxCanonical,
  encodeMidgardNativeTxProofFieldLengths,
  encodeMidgardSpendInputItem,
  encodeMidgardVersionedScript,
  materializeMidgardForcedTxFromCanonical,
  MIDGARD_NATIVE_NETWORK_ID_NONE,
  MIDGARD_NATIVE_TX_VERSION,
  MIDGARD_POSIX_TIME_NONE,
  type MidgardNativeTxBodyCanonical,
  type MidgardNativeTxCanonical,
  type MidgardNativeTxFull,
  type MidgardNativeTxWitnessSetCanonical,
  type MidgardTxValidity,
  type MidgardValue,
} from "@al-ft/midgard-core/codec";
import { decodeSingleCbor } from "@al-ft/midgard-core/codec/cbor";
import { buildCountedRoot } from "@al-ft/midgard-fault-proofs/transition-trace/phas";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import { EMPTY_CBOR_LIST } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { CML, Data } from "@lucid-evolution/lucid";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import type { CanonicalLedgerEntry } from "./adversarial-fuzz.types.js";
import {
  type FuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const entryValue = (entry: CanonicalLedgerEntry): MidgardValue =>
  decodeMidgardTxOutput(entry.output).value;

export const feeFor = (world: FuzzWorld, estimatedBytes = 2_000n): bigint =>
  world.minFeeA * estimatedBytes + world.minFeeB + 10_000n;

export const makeBalancedOutput = (
  entry: CanonicalLedgerEntry,
  addressBytes: Buffer,
  fee: bigint,
): Buffer => {
  const value = entryValue(entry);
  return makeMultiAssetOutputCbor({
    addressBytes,
    lovelace: value.lovelace - fee,
    ...(value.assets.size === 0 ? {} : { assets: value.assets }),
  });
};

export const withExtraPredecessorEntries = (
  world: FuzzWorld,
  extra: readonly CanonicalLedgerEntry[],
): FuzzWorld => ({
  ...world,
  predecessorLedger: [...world.predecessorLedger, ...extra].sort((a, b) =>
    Buffer.compare(a.outRef, b.outRef),
  ),
});

export const makeSyntheticOutRef = (
  rng: ExtendedRng,
  outputIndex = 0,
): Buffer => encodeMidgardSpendInputItem({ txId: rng.bytes(32), outputIndex });

export const makeEnterpriseAddressBytes = (
  networkTag: 0 | 1,
  keyHash: Buffer,
): Buffer => Buffer.concat([Buffer.from([0x60 | networkTag]), keyHash]);

export const makeDistinctSortedHashes28 = (
  rng: ExtendedRng,
): readonly [Buffer, Buffer] => {
  const first = rng.bytes(28);
  let second = rng.bytes(28);
  while (second.equals(first)) {
    second = rng.bytes(28);
  }
  return Buffer.compare(first, second) < 0 ? [first, second] : [second, first];
};

export const makeValidPubkeySpendTx = (
  world: FuzzWorld,
  extra: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const entry = world.pubkeyEntries[0]!;
  const fee = extra.fee ?? feeFor(world);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    signers: [world.primaryKey.privateKey],
    ...extra,
  });
};

export const makeValidNativeSpendTx = (world: FuzzWorld) => {
  const entry = world.nativeScriptEntry;
  const fee = feeFor(world);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    signers: [world.primaryKey.privateKey],
    scriptWitnesses: [world.nativeScriptWitness],
  });
};

export const makeBalancedMultiAssetSpendTx = (
  world: FuzzWorld,
  extra: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const entry = world.multiAssetEntry;
  const fee = extra.fee ?? feeFor(world);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    signers: [world.primaryKey.privateKey],
    ...extra,
  });
};

export const makeValidNativeMintTx = (world: FuzzWorld, rng: ExtendedRng) => {
  const entry = world.pubkeyEntries[0]!;
  const fee = feeFor(world);
  const assetName = rng.bytes(4);
  const policyHex = world.nativeScriptHash.toString("hex");
  const mintPreimageCbor = encodeMidgardFieldPreimageForField({
    fieldIndex: 5,
    items: [
      {
        policyId: world.nativeScriptHash,
        assets: [{ assetName, quantity: 1n }],
      },
    ],
  });
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [
      makeMultiAssetOutputCbor({
        addressBytes: world.primaryKey.addressBytes,
        lovelace: entryValue(entry).lovelace - fee,
        assets: new Map([
          [policyHex, new Map([[assetName.toString("hex"), 1n]])],
        ]),
      }),
    ],
    fee,
    signers: [world.primaryKey.privateKey],
    scriptWitnesses: [world.nativeScriptWitness],
    mintPreimageCbor,
  });
};

const encodeRawNativeTxEnvelope = (
  canonical: MidgardNativeTxCanonical,
): Buffer =>
  encodeCbor([
    canonical.version,
    [
      canonical.body.spendInputsPreimageCbor,
      canonical.body.referenceInputsPreimageCbor,
      canonical.body.outputsPreimageCbor,
      canonical.body.fee,
      canonical.body.validityIntervalStart,
      canonical.body.validityIntervalEnd,
      canonical.body.requiredObserversPreimageCbor,
      canonical.body.requiredSignersPreimageCbor,
      canonical.body.mintPreimageCbor,
      canonical.body.scriptIntegrityHash,
      canonical.body.auxiliaryDataHash,
      canonical.body.networkId,
    ],
    [
      canonical.witnessSet.addrTxWitsPreimageCbor,
      canonical.witnessSet.scriptTxWitsPreimageCbor,
      canonical.witnessSet.redeemerTxWitsPreimageCbor,
    ],
    canonical.validity === "TxIsValid" ? 0n : 1n,
  ]);

export const signCustomBodyNativeTx = (input: {
  readonly body: MidgardNativeTxBodyCanonical;
  readonly signers: readonly CML.PrivateKey[];
  readonly scriptWitnesses?: readonly Buffer[];
  readonly redeemerTxWitsPreimageCbor?: Buffer;
  readonly validity?: MidgardTxValidity;
  readonly rawEnvelope?: boolean;
}): Readonly<{
  readonly txId: Buffer;
  readonly txCbor: Buffer;
  readonly forcedCbor?: Buffer;
}> => {
  const version = MIDGARD_NATIVE_TX_VERSION;
  const validity = input.validity ?? "TxIsValid";
  const bodyHash = computeMidgardNativeTxId({
    version,
    transactionBody: deriveMidgardNativeTxBodyCompact(input.body),
    transactionWitnessSetHash: Buffer.alloc(32),
    validity,
  });
  const addrTxWitsPreimageCbor =
    input.signers.length === 0
      ? EMPTY_CBOR_LIST
      : encodeMidgardFieldPreimage(
          input.signers
            .map((key) =>
              Buffer.from(
                CML.make_vkey_witness(
                  CML.TransactionHash.from_raw_bytes(bodyHash),
                  key,
                ).to_cbor_bytes(),
              ),
            )
            .sort(compareMidgardAddressWitnessItems),
        );
  const witnessSet: MidgardNativeTxWitnessSetCanonical = {
    addrTxWitsPreimageCbor,
    scriptTxWitsPreimageCbor: encodeMidgardFieldPreimage(
      input.scriptWitnesses ?? [],
    ),
    redeemerTxWitsPreimageCbor:
      input.redeemerTxWitsPreimageCbor ?? EMPTY_CBOR_LIST,
  };
  const compact = deriveMidgardNativeTxCompact(
    input.body,
    witnessSet,
    validity,
    version,
  );
  const txId = computeMidgardNativeTxId(compact);
  if (input.rawEnvelope === true) {
    return {
      txId,
      txCbor: encodeRawNativeTxEnvelope({
        version,
        validity,
        body: input.body,
        witnessSet,
      }),
    };
  }
  const full: MidgardNativeTxFull = {
    version,
    validity,
    compact,
    body: input.body,
    witnessSet,
  };
  return {
    txId,
    txCbor: encodeMidgardNativeTxCanonical(full),
    forcedCbor: encodeMidgardForcedTxCanonical(
      materializeMidgardForcedTxFromCanonical({
        version,
        body: input.body,
        witnessSet,
      }),
    ),
  };
};

export const buildValidBodyTemplate = (
  world: FuzzWorld,
  fee: bigint,
  overrides: Partial<MidgardNativeTxBodyCanonical> = {},
): MidgardNativeTxBodyCanonical => {
  const entry = world.pubkeyEntries[0]!;
  return {
    spendInputsPreimageCbor: encodeMidgardFieldPreimage([entry.outRef]),
    referenceInputsPreimageCbor: EMPTY_CBOR_LIST,
    outputsPreimageCbor: encodeMidgardFieldPreimage([
      makeBalancedOutput(entry, world.primaryKey.addressBytes, fee),
    ]),
    fee,
    validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
    validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
    requiredObserversPreimageCbor: EMPTY_CBOR_LIST,
    requiredSignersPreimageCbor: EMPTY_CBOR_LIST,
    mintPreimageCbor: EMPTY_CBOR_LIST,
    scriptIntegrityHash: EMPTY_NULL_ROOT,
    auxiliaryDataHash: EMPTY_NULL_ROOT,
    networkId: MIDGARD_NATIVE_NETWORK_ID_NONE,
    ...overrides,
  };
};

export const mutateForcedFieldPreimageLength = async (input: {
  readonly view: SDKDa.DaBlockView;
  readonly header: SDK.Header;
  readonly fieldIndex: number;
}): Promise<{
  readonly view: SDKDa.DaBlockView;
  readonly header: SDK.Header;
}> => {
  const mutatedEntries = input.view.forced_transactions.map(
    ([keyHex, valueHex], index): [string, string] => {
      if (index !== 0) return [keyHex, valueHex];
      const leaf = Data.from(valueHex, SDK.ForcedInclusionTxV1);
      const rawLengths = decodeSingleCbor(
        Buffer.from(leaf.submitted_source.field_preimage_lengths_cbor, "hex"),
      );
      if (!Array.isArray(rawLengths) || rawLengths.length !== 9) {
        throw new Error("Expected 9-element field_preimage_lengths_cbor array");
      }
      const mutatedLengths = rawLengths.map((entry, idx) => {
        const value = Number(entry);
        return idx === input.fieldIndex ? value + 1 : value;
      });
      const mutatedLeaf: SDK.ForcedInclusionTxV1 = {
        ...leaf,
        submitted_source: {
          ...leaf.submitted_source,
          field_preimage_lengths_cbor:
            encodeMidgardNativeTxProofFieldLengths(mutatedLengths).toString(
              "hex",
            ),
        },
      };
      return [keyHex, Data.to(mutatedLeaf, SDK.ForcedInclusionTxV1)];
    },
  );
  const forcedTransactionsRoot = (
    await buildCountedRoot(
      SDK.ROOT_DOMAINS.forcedTransactionsV1,
      mutatedEntries.map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    )
  ).root;
  return {
    view: { ...input.view, forced_transactions: mutatedEntries },
    header: { ...input.header, forcedTransactionsRoot },
  };
};

export const buildDaalAssetMap = (
  policyHexes: readonly string[],
  quantity: bigint,
): Map<string, Map<string, bigint>> => {
  const assets = new Map<string, Map<string, bigint>>();
  for (const policyHex of policyHexes) {
    const policyAssets = new Map<string, bigint>();
    for (let byte = 0; byte < 256; byte += 1) {
      policyAssets.set(byte.toString(16).padStart(2, "0"), quantity);
    }
    assets.set(policyHex, policyAssets);
  }
  return assets;
};

export const makeLovelaceOutput = (
  world: FuzzWorld,
  lovelace: bigint,
): Buffer =>
  makeMultiAssetOutputCbor({
    addressBytes: world.primaryKey.addressBytes,
    lovelace,
  });

export const buildDaalInputCrossingTx = (
  rng: ExtendedRng,
  baseWorld: FuzzWorld,
) => {
  const policySet = new Set<string>();
  while (policySet.size < 6) policySet.add(rng.hex(28));
  const policies = [...policySet].sort();
  const inputLovelace = 25_000_000n;
  const inputOutputCbor = makeMultiAssetOutputCbor({
    addressBytes: baseWorld.primaryKey.addressBytes,
    lovelace: inputLovelace,
    assets: buildDaalAssetMap(policies, 1n),
  });
  const daalEntries: CanonicalLedgerEntry[] = Array.from(
    { length: 11 },
    (_, index) => ({
      outRef: makeSyntheticOutRef(rng, index),
      output: inputOutputCbor,
    }),
  ).sort((left, right) => Buffer.compare(left.outRef, right.outRef));
  const world = withExtraPredecessorEntries(baseWorld, daalEntries);
  const fee = feeFor(world, 6_000n);
  return {
    world,
    ...makeSignedNativeTx({
      spendInputs: daalEntries.map((entry) => entry.outRef),
      outputs: [
        makeMultiAssetOutputCbor({
          addressBytes: world.primaryKey.addressBytes,
          lovelace: inputLovelace * 11n - fee,
          assets: buildDaalAssetMap(policies, 11n),
        }),
      ],
      fee,
      signers: [world.primaryKey.privateKey],
    }),
  };
};

export { encodeMidgardVersionedScript };
