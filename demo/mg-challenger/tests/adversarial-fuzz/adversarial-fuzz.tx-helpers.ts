import * as CoreCodec from "@al-ft/midgard-core/codec";
import type * as SDK from "@al-ft/midgard-sdk/core";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import type {
  AdversarialBuildContext,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  type AssembledAdversarialBlocks,
  computeBlockWindow,
  type FuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const CANONICAL_REDEEMER_DATA = Buffer.from("00", "hex");
export const NON_CANONICAL_REDEEMER_DATA = Buffer.from("1800", "hex");
export const EMPTY_FIELD_PREIMAGE = CoreCodec.encodeMidgardFieldPreimage([]);
const MALFORMED_NATIVE_REF_SCRIPT = Buffer.from("8200428109", "hex");

export const entryValue = (
  entry: CanonicalLedgerEntry,
): CoreCodec.MidgardValue =>
  CoreCodec.decodeMidgardTxOutput(entry.output).value;

export const entryLovelace = (
  entryOrOutput: CanonicalLedgerEntry | Buffer,
): bigint =>
  CoreCodec.decodeMidgardTxOutput(
    Buffer.isBuffer(entryOrOutput) ? entryOrOutput : entryOrOutput.output,
  ).value.lovelace;

export const makeSyntheticOutRef = (
  rng: ExtendedRng,
  outputIndex = 0,
): Buffer =>
  CoreCodec.encodeMidgardSpendInputItem({ txId: rng.bytes(32), outputIndex });

export const distinctHash28 = (rng: ExtendedRng, avoid: Buffer): Buffer => {
  let candidate = rng.bytes(28);
  while (candidate.equals(avoid)) candidate = rng.bytes(28);
  return candidate;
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

export const feeFor = (
  world: FuzzWorld,
  estimatedBytes = 2_000n,
  margin = 10_000n,
): bigint => world.minFeeA * estimatedBytes + world.minFeeB + margin;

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

export const makeNativeScriptWitness = (
  nativeScript: CoreCodec.MidgardNativeScript,
): Readonly<{
  readonly witnessCbor: Buffer;
  readonly hashHex: string;
  readonly hashBytes: Buffer;
}> => {
  const script = {
    language: "NativeCardano" as const,
    scriptBytes: CoreCodec.encodeMidgardNativeScript(nativeScript),
    nativeScript,
  };
  const hashHex = CoreCodec.hashMidgardVersionedScript(script);
  return {
    witnessCbor: CoreCodec.encodeMidgardVersionedScript(script),
    hashHex,
    hashBytes: Buffer.from(hashHex, "hex"),
  };
};

export const makeRedeemerItem = (
  purpose: CoreCodec.MidgardRedeemerPurpose,
  index: bigint,
  redeemerCbor: Buffer = CANONICAL_REDEEMER_DATA,
): Buffer =>
  CoreCodec.encodeMidgardRedeemerWitnessItem({
    purpose,
    index,
    redeemerCbor,
    executionUnits: { memory: 1_000n, steps: 1_000n },
  });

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

export const makeValidNativeSpendTx = (
  world: FuzzWorld,
  extra: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const entry = world.nativeScriptEntry;
  const fee = extra.fee ?? feeFor(world);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    signers: [world.primaryKey.privateKey],
    scriptWitnesses: [world.nativeScriptWitness],
    ...extra,
  });
};

export const makePlutusV3SpendTx = (
  world: FuzzWorld,
  overrides: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const entry = world.plutusV3Entry;
  const fee = overrides.fee ?? feeFor(world);
  const redeemerPreimage =
    overrides.redeemerTxWitsPreimageCbor ??
    CoreCodec.encodeMidgardFieldPreimage([makeRedeemerItem("Spend", 0n)]);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    scriptWitnesses: [world.plutusV3Witness],
    redeemerTxWitsPreimageCbor: redeemerPreimage,
    scriptLanguages: ["PlutusV3"],
    ...overrides,
  });
};

export const corruptAddressWitnessAt = (
  txCbor: Buffer,
  witnessIndex = 0,
): Readonly<{ readonly txId: Buffer; readonly txCbor: Buffer }> => {
  const canonical = CoreCodec.decodeMidgardNativeTxCanonical(txCbor);
  const witnesses = CoreCodec.decodeMidgardAddressWitnessFieldPreimage(
    canonical.witnessSet.addrTxWitsPreimageCbor,
  );
  if (witnessIndex < 0 || witnessIndex >= witnesses.length) {
    throw new Error(
      `corruptAddressWitnessAt: index ${witnessIndex.toString()} out of range (count=${witnesses.length.toString()})`,
    );
  }
  const mutated = CoreCodec.materializeMidgardNativeTxFromCanonical({
    version: canonical.version,
    validity: canonical.validity,
    body: canonical.body,
    witnessSet: {
      ...canonical.witnessSet,
      addrTxWitsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage(
        witnesses.map((witness, index) => {
          if (index !== witnessIndex) {
            return CoreCodec.encodeMidgardAddressWitnessItem(witness);
          }
          const signature = Buffer.from(witness.signature);
          signature[signature.length - 1] =
            signature[signature.length - 1]! ^ 0x01;
          return CoreCodec.encodeMidgardAddressWitnessItem({
            verificationKey: witness.verificationKey,
            signature,
          });
        }),
      ),
    },
  });
  return {
    txId: CoreCodec.computeMidgardNativeTxId(mutated),
    txCbor: CoreCodec.encodeMidgardNativeTxCanonical(mutated),
  };
};

export const makeMalformedNativeRefOutput = (addressBytes: Buffer): Buffer => {
  const plainOutput = CoreCodec.encodeMidgardTxOutput({
    address: addressBytes,
    value: { lovelace: 5_000_000n, assets: new Map() },
  });
  return Buffer.concat([
    Buffer.from([0xa3]),
    plainOutput.subarray(1),
    Buffer.from([0x03]),
    MALFORMED_NATIVE_REF_SCRIPT,
  ]);
};

export const buildForcedRejectionBlocks = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly world: FuzzWorld;
  readonly builtTx: Readonly<{
    readonly txId: Buffer;
    readonly forcedCbor: Buffer;
  }>;
  readonly reason: SDK.RejectionReason;
  readonly mutationSummary: string;
}): Promise<AssembledAdversarialBlocks> => {
  const order = await input.ctx.mintForcedTxOrder({
    submittedTxCbor: input.builtTx.forcedCbor,
  });
  const { startTime, endTime } = await computeBlockWindow(input.ctx, [
    order.inclusionTimeMs,
  ]);
  return await assembleAdversarialBlocks({
    ctx: input.ctx,
    world: input.world,
    startTimeOverride: startTime,
    endTimeOverride: endTime,
    events: [
      {
        kind: "forced",
        txOrderId: order.txOrderId,
        txId: input.builtTx.txId,
        forcedCbor: input.builtTx.forcedCbor,
        verdict: { ForcedTxInvalid: { reason: input.reason } },
      },
    ],
    mutationSummary: input.mutationSummary,
  });
};
