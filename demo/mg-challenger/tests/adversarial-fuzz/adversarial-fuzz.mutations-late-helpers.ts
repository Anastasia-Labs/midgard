import {
  computeHash32,
  computeMidgardNativeTxId,
  computeScriptIntegrityHashForLanguages,
  decodeMidgardAddressWitnessFieldPreimage,
  decodeMidgardNativeTxCanonical,
  decodeMidgardTxOutput,
  encodeMidgardAddressWitnessItem,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeScript,
  encodeMidgardNativeTxCanonical,
  encodeMidgardRedeemerWitnessItem,
  encodeMidgardSpendInputItem,
  encodeMidgardTxOutput,
  encodeMidgardVersionedScript,
  hashMidgardVersionedScript,
  materializeMidgardNativeTxFromCanonical,
  type MidgardNativeScript,
  type MidgardRedeemerPurpose,
  type MidgardValue,
} from "@al-ft/midgard-core/codec";
import type * as SDK from "@al-ft/midgard-sdk/core";

import {
  type ExtendedRng,
  makeExtendedRng,
} from "./adversarial-fuzz.config.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  AdversarialScenario,
  CanonicalLedgerEntry,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  computeBlockWindow,
  createFuzzWorld,
  type FuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const CANONICAL_REDEEMER_DATA = Buffer.from("00", "hex");
export const NON_CANONICAL_REDEEMER_DATA = Buffer.from("1800", "hex");
export const EMPTY_FIELD_PREIMAGE = encodeMidgardFieldPreimage([]);
const MALFORMED_NATIVE_REF_SCRIPT = Buffer.from("8200428109", "hex");

export const entryValue = (entry: CanonicalLedgerEntry): MidgardValue =>
  decodeMidgardTxOutput(entry.output).value;

export const feeFor = (world: FuzzWorld, estimatedBytes = 1_500n): bigint =>
  world.minFeeA * estimatedBytes + world.minFeeB + 5_000n;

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

export const distinctHash28 = (rng: ExtendedRng, avoid: Buffer): Buffer => {
  let candidate = rng.bytes(28);
  while (candidate.equals(avoid)) candidate = rng.bytes(28);
  return candidate;
};

export const makeNativeScriptWitness = (
  nativeScript: MidgardNativeScript,
): Readonly<{
  readonly witnessCbor: Buffer;
  readonly hashHex: string;
  readonly hashBytes: Buffer;
}> => {
  const script = {
    language: "NativeCardano" as const,
    scriptBytes: encodeMidgardNativeScript(nativeScript),
    nativeScript,
  };
  const hashHex = hashMidgardVersionedScript(script);
  return {
    witnessCbor: encodeMidgardVersionedScript(script),
    hashHex,
    hashBytes: Buffer.from(hashHex, "hex"),
  };
};

export const makeRedeemerItem = (
  purpose: MidgardRedeemerPurpose,
  index: bigint,
  redeemerCbor: Buffer = CANONICAL_REDEEMER_DATA,
): Buffer =>
  encodeMidgardRedeemerWitnessItem({
    purpose,
    index,
    redeemerCbor,
    executionUnits: { memory: 1_000n, steps: 1_000n },
  });

export const plutusV3IntegrityHash = (redeemerPreimage: Buffer): Buffer =>
  computeScriptIntegrityHashForLanguages(computeHash32(redeemerPreimage), [
    "PlutusV3",
  ]);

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

export const makePlutusV3SpendTx = (
  world: FuzzWorld,
  overrides: Partial<Parameters<typeof makeSignedNativeTx>[0]> = {},
) => {
  const entry = world.plutusV3Entry;
  const fee = overrides.fee ?? feeFor(world);
  const redeemerPreimage =
    overrides.redeemerTxWitsPreimageCbor ??
    encodeMidgardFieldPreimage([makeRedeemerItem("Spend", 0n)]);
  return makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [makeBalancedOutput(entry, world.primaryKey.addressBytes, fee)],
    fee,
    scriptWitnesses: [world.plutusV3Witness],
    redeemerTxWitsPreimageCbor: redeemerPreimage,
    scriptLanguages: ["PlutusV3"],
    scriptDataHashOverride: plutusV3IntegrityHash(redeemerPreimage),
    ...overrides,
  });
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
}): Promise<AdversarialBuiltBlocks> => {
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

export const corruptFirstAddressWitnessSignature = (
  txCbor: Buffer,
): Readonly<{ readonly txId: Buffer; readonly txCbor: Buffer }> => {
  const canonical = decodeMidgardNativeTxCanonical(txCbor);
  const witnesses = decodeMidgardAddressWitnessFieldPreimage(
    canonical.witnessSet.addrTxWitsPreimageCbor,
  );
  if (witnesses.length === 0) {
    throw new Error("corruptFirstAddressWitnessSignature requires a witness");
  }
  const mutatedWitnesses = witnesses.map((witness, index) => {
    if (index !== 0) return witness;
    const signature = Buffer.from(witness.signature);
    signature[signature.length - 1] = signature[signature.length - 1]! ^ 0x01;
    return { verificationKey: witness.verificationKey, signature };
  });
  const mutated = materializeMidgardNativeTxFromCanonical({
    version: canonical.version,
    validity: canonical.validity,
    body: canonical.body,
    witnessSet: {
      ...canonical.witnessSet,
      addrTxWitsPreimageCbor: encodeMidgardFieldPreimage(
        mutatedWitnesses.map(encodeMidgardAddressWitnessItem),
      ),
    },
  });
  return {
    txId: computeMidgardNativeTxId(mutated),
    txCbor: encodeMidgardNativeTxCanonical(mutated),
  };
};

export const makeMalformedNativeRefOutput = (addressBytes: Buffer): Buffer => {
  const plainOutput = encodeMidgardTxOutput({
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

export const createLateScenarioBuilders = (
  baseSeed: number,
  initialSalt: number,
) => {
  let salt = initialSalt;
  const nextSeed = (): number => {
    salt += 1;
    return ((baseSeed >>> 0) ^ Math.imul(salt, 0x9e3779b1)) >>> 0;
  };
  const acceptedL2 = (
    family: SinglePartyFaultCategory,
    suffix: string,
    label: string,
    buildTx: (
      rng: ExtendedRng,
      baseWorld: FuzzWorld,
    ) => Readonly<{
      readonly world?: FuzzWorld;
      readonly txId: Buffer;
      readonly txCbor: Buffer;
      readonly mutationSummary: string;
    }>,
  ): AdversarialScenario => ({
    id: `${family}-A-${suffix}`,
    label,
    seed: nextSeed(),
    family,
    direction: "A",
    expectedCategories: [family],
    build: async (ctx) => {
      const rng = makeExtendedRng(ctx.seed);
      const baseWorld = createFuzzWorld(rng);
      const built = buildTx(rng, baseWorld);
      return await assembleAdversarialBlocks({
        ctx,
        world: built.world ?? baseWorld,
        events: [{ kind: "l2", txId: built.txId, txCbor: built.txCbor }],
        mutationSummary: built.mutationSummary,
      });
    },
  });
  const forcedRejection = (
    family: SinglePartyFaultCategory,
    suffix: string,
    label: string,
    reason: SDK.RejectionReason,
    mutationSummary: string,
    buildTx: (
      rng: ExtendedRng,
      baseWorld: FuzzWorld,
    ) => Readonly<{
      readonly world?: FuzzWorld;
      readonly txId: Buffer;
      readonly forcedCbor: Buffer;
    }> = (_rng, world) => makeValidPubkeySpendTx(world),
  ): AdversarialScenario => ({
    id: `${family}-B-${suffix}`,
    label,
    seed: nextSeed(),
    family,
    direction: "B",
    expectedCategories: [family],
    build: async (ctx) => {
      const rng = makeExtendedRng(ctx.seed);
      const baseWorld = createFuzzWorld(rng);
      const built = buildTx(rng, baseWorld);
      return await buildForcedRejectionBlocks({
        ctx,
        world: built.world ?? baseWorld,
        builtTx: built,
        reason,
        mutationSummary,
      });
    },
  });
  return { acceptedL2, forcedRejection };
};
