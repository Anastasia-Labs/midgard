import {
  computeMidgardNativeTxId,
  decodeMidgardAddressWitnessFieldPreimage,
  decodeMidgardNativeTxCanonical,
  encodeMidgardAddressWitnessItem,
  encodeMidgardFieldPreimage,
  encodeMidgardNativeTxCanonical,
  encodeMidgardTxOutput,
  materializeMidgardNativeTxFromCanonical,
  type MidgardNativeScript,
} from "@al-ft/midgard-core/codec";
import { selectMidgardFieldCarriageTier } from "@al-ft/midgard-core/codec/native-tx-field-access";
import type * as SDK from "@al-ft/midgard-sdk/core";
import {
  canonicalDatumOfExactLength,
  fundingLovelaceForOutputs,
  makeOutput,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import {
  MIDGARD_COINS_PER_UTXO_BYTE,
  minAdaLovelace,
  outputCborMinAdaLovelace,
} from "@al-ft/midgard-validation/value-accounting";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import {
  buildForcedRejectionBlocks,
  EARLY_DEFAULT_MIN_FEE_B,
} from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  makeSyntheticOutRef,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  distinctHash28,
  makeNativeScriptWitness,
} from "./adversarial-fuzz.mutations-late-helpers.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  createFuzzWorld,
  type FuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const SCALE_MIN_FEE_B = EARLY_DEFAULT_MIN_FEE_B;

export const scaleFeeFor = (world: FuzzWorld, bytes = 4_000n): bigint =>
  world.minFeeA * bytes + world.minFeeB + 25_000n;

export const corruptAddressWitnessAt = (
  txCbor: Buffer,
  witnessIndex: number,
): Readonly<{ readonly txId: Buffer; readonly txCbor: Buffer }> => {
  const canonical = decodeMidgardNativeTxCanonical(txCbor);
  const witnesses = decodeMidgardAddressWitnessFieldPreimage(
    canonical.witnessSet.addrTxWitsPreimageCbor,
  );
  const mutated = materializeMidgardNativeTxFromCanonical({
    version: canonical.version,
    validity: canonical.validity,
    body: canonical.body,
    witnessSet: {
      ...canonical.witnessSet,
      addrTxWitsPreimageCbor: encodeMidgardFieldPreimage(
        witnesses.map((w, idx) => {
          if (idx !== witnessIndex) return encodeMidgardAddressWitnessItem(w);
          const signature = Buffer.from(w.signature);
          signature[signature.length - 1] =
            signature[signature.length - 1]! ^ 1;
          return encodeMidgardAddressWitnessItem({
            verificationKey: w.verificationKey,
            signature,
          });
        }),
      ),
    },
  });
  return {
    txId: computeMidgardNativeTxId(mutated),
    txCbor: encodeMidgardNativeTxCanonical(mutated),
  };
};

const finalizeBuiltTx = async (
  ctx: AdversarialBuildContext,
  world: FuzzWorld,
  builtTx: Readonly<{
    readonly txId: Buffer;
    readonly txCbor: Buffer;
    readonly forcedCbor: Buffer;
  }>,
  mutationSummary: string,
  forcedReason?: SDK.RejectionReason,
): Promise<AdversarialBuiltBlocks> =>
  forcedReason !== undefined
    ? await buildForcedRejectionBlocks({
        ctx,
        world,
        builtTx,
        reason: forcedReason,
        mutationSummary,
      })
    : await assembleAdversarialBlocks({
        ctx,
        world,
        events: [{ kind: "l2", txId: builtTx.txId, txCbor: builtTx.txCbor }],
        mutationSummary,
      });

export const makeExactSizeOutputForAddress = (
  addressBytes: Buffer,
  targetItemBytes: number,
  assets: ReadonlyMap<string, ReadonlyMap<string, bigint>> = new Map(),
): Buffer => {
  const lovelace =
    minAdaLovelace(MIDGARD_COINS_PER_UTXO_BYTE, BigInt(targetItemBytes)) +
    100_000n;
  const encodeWith = (datumBytes: number): Buffer =>
    encodeMidgardTxOutput({
      address: addressBytes,
      value: { lovelace, assets },
      datum: { kind: "inline", cbor: canonicalDatumOfExactLength(datumBytes) },
    });
  let datumBytes = targetItemBytes - (encodeWith(1_024).length - 1_024);
  for (let round = 0; round < 6; round += 1) {
    const candidate = encodeWith(datumBytes);
    if (candidate.length === targetItemBytes) return candidate;
    datumBytes += targetItemBytes - candidate.length;
  }
  throw new Error(
    `scale.helpers: could not size ${targetItemBytes.toString()} B output`,
  );
};

export const makeHighAssetMap = (
  rng: ExtendedRng,
  policyCount: number,
  assetsPerPolicy: number,
): Map<string, Map<string, bigint>> => {
  const policies = new Set<string>();
  while (policies.size < policyCount) policies.add(rng.hex(28));
  const assets = new Map<string, Map<string, bigint>>();
  for (const policyHex of [...policies].sort()) {
    const names = new Map<string, bigint>();
    for (let i = 0; i < assetsPerPolicy; i += 1) {
      names.set(
        i.toString(16).padStart(8, "0"),
        rng.bigintBetween(2n, 50_000n),
      );
    }
    assets.set(policyHex, names);
  }
  return assets;
};

export const mutateNthAssetQuantity = (
  assets: ReadonlyMap<string, ReadonlyMap<string, bigint>>,
  targetOrdinal: number,
  delta: bigint,
): Map<string, Map<string, bigint>> => {
  let ordinal = 0;
  const out = new Map<string, Map<string, bigint>>();
  for (const [policyHex, policyMap] of assets.entries()) {
    const next = new Map<string, bigint>();
    for (const [assetHex, qty] of policyMap.entries()) {
      next.set(assetHex, ordinal === targetOrdinal ? qty + delta : qty);
      ordinal += 1;
    }
    out.set(policyHex, next);
  }
  return out;
};

export const buildTierTxBlocks = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly rng: ExtendedRng;
  readonly tier: "RawUtxo" | "Certified";
  readonly targetFieldBytes: number;
  readonly addressFor?: (world: FuzzWorld, index: number) => Buffer;
  readonly assetsAtLast?: ReadonlyMap<string, ReadonlyMap<string, bigint>>;
  readonly trailingOutput?: (world: FuzzWorld) => Buffer;
  readonly feeOverride?: bigint;
  readonly inputDelta?: bigint;
  readonly networkId?: bigint;
  readonly forcedReason?: SDK.RejectionReason;
  readonly summaryLabel: string;
}): Promise<AdversarialBuiltBlocks> => {
  const base = createFuzzWorld(input.rng, { minFeeB: SCALE_MIN_FEE_B });
  const trailing = input.trailingOutput?.(base);
  const trailingBytes = trailing === undefined ? 0 : trailing.length + 3;
  const perItem =
    Math.floor((input.targetFieldBytes - 2 - trailingBytes) / 2) - 3;
  const outputs: Buffer[] = [0, 1].map((idx) =>
    makeExactSizeOutputForAddress(
      input.addressFor?.(base, idx) ?? base.primaryKey.addressBytes,
      perItem,
      idx === 1 ? input.assetsAtLast : undefined,
    ),
  );
  if (trailing !== undefined) outputs.push(trailing);
  const fieldBytes = encodeMidgardFieldPreimage(outputs).length;
  const actualTier = selectMidgardFieldCarriageTier(fieldBytes);
  if (actualTier !== input.tier) {
    throw new Error(
      `scale.helpers: expected ${input.tier}, got ${actualTier} (${fieldBytes.toString()} B)`,
    );
  }
  const fee =
    input.feeOverride ?? scaleFeeFor(base, BigInt(fieldBytes + 2_000));
  const lovelace =
    fundingLovelaceForOutputs(outputs) + fee - (input.inputDelta ?? 0n);
  const entry: CanonicalLedgerEntry = {
    outRef: makeSyntheticOutRef(input.rng, 0),
    output:
      input.assetsAtLast === undefined
        ? makeOutput(lovelace, base.primaryKey.addressBytes)
        : makeMultiAssetOutputCbor({
            addressBytes: base.primaryKey.addressBytes,
            lovelace,
            assets: input.assetsAtLast,
          }),
  };
  const world = withExtraPredecessorEntries(base, [entry]);
  const builtTx = makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs,
    fee,
    ...(input.networkId === undefined ? {} : { networkId: input.networkId }),
    signers: [world.primaryKey.privateKey],
  });
  return await finalizeBuiltTx(
    input.ctx,
    world,
    builtTx,
    `${input.tier} (${fieldBytes.toString()} B) ${input.summaryLabel}`,
    input.forcedReason,
  );
};

export const buildHighAssetTxBlocks = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly rng: ExtendedRng;
  readonly addressFor: (world: FuzzWorld) => Buffer;
  readonly mutateOutputAssets?: (
    assets: ReadonlyMap<string, ReadonlyMap<string, bigint>>,
  ) => ReadonlyMap<string, ReadonlyMap<string, bigint>>;
  readonly networkId?: bigint;
  readonly forcedReason?: SDK.RejectionReason;
  readonly mutationSummary: string;
}): Promise<AdversarialBuiltBlocks> => {
  const assets = makeHighAssetMap(input.rng, 5, 20);
  const base = createFuzzWorld(input.rng, { minFeeB: SCALE_MIN_FEE_B });
  const probe = makeMultiAssetOutputCbor({
    addressBytes: base.primaryKey.addressBytes,
    lovelace: 20_000_000n,
    assets,
  });
  const lovelace = outputCborMinAdaLovelace(probe) + 5_000_000n;
  const entry: CanonicalLedgerEntry = {
    outRef: makeSyntheticOutRef(input.rng, 0),
    output: makeMultiAssetOutputCbor({
      addressBytes: base.primaryKey.addressBytes,
      lovelace,
      assets,
    }),
  };
  const world = withExtraPredecessorEntries(base, [entry]);
  const fee = scaleFeeFor(world, 3_000n);
  const builtTx = makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [
      makeMultiAssetOutputCbor({
        addressBytes: input.addressFor(world),
        lovelace: lovelace - fee,
        assets: input.mutateOutputAssets?.(assets) ?? assets,
      }),
    ],
    fee,
    ...(input.networkId === undefined ? {} : { networkId: input.networkId }),
    signers: [world.primaryKey.privateKey],
  });
  return await finalizeBuiltTx(
    input.ctx,
    world,
    builtTx,
    input.mutationSummary,
    input.forcedReason,
  );
};

export const buildLargeNativeScriptBlocks = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly rng: ExtendedRng;
  readonly satisfied: boolean;
  readonly useRefScript: boolean;
  readonly forcedReason?: SDK.RejectionReason;
}): Promise<AdversarialBuiltBlocks> => {
  const base = createFuzzWorld(input.rng, { minFeeB: SCALE_MIN_FEE_B });
  const nodeCount = 135 + input.rng.int(16);
  const kind: "all" | "any" = input.rng.int(2) === 0 ? "all" : "any";
  const sigCount = nodeCount - 1;
  const scripts: MidgardNativeScript[] = Array.from(
    { length: sigCount },
    (_, idx) => ({
      type: "sig",
      keyHash: (
        kind === "all"
          ? input.satisfied || idx < sigCount - 1
          : input.satisfied && idx === sigCount - 1
      )
        ? base.primaryKey.keyHash
        : distinctHash28(input.rng, base.primaryKey.keyHash),
    }),
  );
  const big = makeNativeScriptWitness({ type: kind, scripts });
  const locked: CanonicalLedgerEntry = {
    outRef: makeSyntheticOutRef(input.rng, 1),
    output: makeOutput(
      15_000_000n,
      Buffer.concat([Buffer.from([0x70]), big.hashBytes]),
    ),
  };
  const extra: CanonicalLedgerEntry[] = [locked];
  let refInputs: readonly Buffer[] = [];
  if (input.useRefScript) {
    const probe = makeMultiAssetOutputCbor({
      addressBytes: base.primaryKey.addressBytes,
      lovelace: 30_000_000n,
      referenceScriptCbor: big.witnessCbor,
    });
    const ref: CanonicalLedgerEntry = {
      outRef: makeSyntheticOutRef(input.rng, 0),
      output: makeMultiAssetOutputCbor({
        addressBytes: base.primaryKey.addressBytes,
        lovelace: outputCborMinAdaLovelace(probe) + 2_000_000n,
        referenceScriptCbor: big.witnessCbor,
      }),
    };
    extra.push(ref);
    refInputs = [ref.outRef];
  }
  const world = withExtraPredecessorEntries(base, extra);
  const fee = scaleFeeFor(world, 6_000n);
  const builtTx = makeSignedNativeTx({
    spendInputs: [locked.outRef],
    referenceInputs: refInputs,
    outputs: [makeOutput(15_000_000n - fee, world.primaryKey.addressBytes)],
    fee,
    signers: [world.primaryKey.privateKey],
    ...(input.useRefScript ? {} : { scriptWitnesses: [big.witnessCbor] }),
  });
  return await finalizeBuiltTx(
    input.ctx,
    world,
    builtTx,
    `${nodeCount.toString()}-node ${kind} ${input.useRefScript ? "ref" : "witness"} (${big.witnessCbor.length.toString()} B > 4,095 B)`,
    input.forcedReason,
  );
};
