import {
  decodeMidgardFieldPreimage,
  encodeMidgardFieldPreimage,
  encodeMidgardFieldPreimageForField,
} from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Data } from "@lucid-evolution/lucid";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import {
  makeExactSizeOutputForAddress,
  SCALE_MIN_FEE_B,
  scaleFeeFor,
} from "./adversarial-fuzz.scale.helpers.js";
import {
  corruptAddressWitnessAt,
  distinctHash28,
  entryLovelace,
  makeSyntheticOutRef,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.tx-helpers.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  computeBlockWindow,
  countedHexRoot,
  createFuzzWorld,
  makeSeededKeypair,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export type ScaleBuilder = (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
) => Promise<AdversarialBuiltBlocks>;

export const buildChunkedL2TransitionBlocks: ScaleBuilder = async (
  ctx,
  rng,
) => {
  const base = createFuzzWorld(rng, { minFeeB: 0n });
  const largeOut = makeExactSizeOutputForAddress(
    base.secondaryKey.addressBytes,
    11_500 + rng.int(1_000),
  );
  if (largeOut.length < 11_500 || Math.ceil(largeOut.length / 4_096) < 3) {
    throw new Error(
      `buildChunkedL2TransitionBlocks: output ${largeOut.length.toString()} B does not force multi-chunk proof carriage`,
    );
  }
  const entry: CanonicalLedgerEntry = {
    outRef: makeSyntheticOutRef(rng, 0),
    output: makeOutput(entryLovelace(largeOut), base.primaryKey.addressBytes),
  };
  const world = withExtraPredecessorEntries(base, [entry]);
  const tx = makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [largeOut],
    fee: 0n,
    signers: [world.primaryKey.privateKey],
  });
  return await assembleAdversarialBlocks({
    ctx,
    world,
    events: [{ kind: "l2", txId: tx.txId, txCbor: tx.txCbor }],
    mutationSummary: `chunked transitionTrace (${largeOut.length.toString()} B output): stale post_utxos_root`,
    mutateAssembled: async ({ view, header }) => {
      const [keyHex, valHex] = view.transition_trace[0]!;
      const step = Data.from(valHex, SDK.TransitionStep);
      const updated: readonly [string, string][] = [
        [
          keyHex,
          Data.to(
            { ...step, post_utxos_root: header.prevUtxosRoot },
            SDK.TransitionStep,
          ),
        ],
      ];
      return {
        view: { ...view, transition_trace: updated },
        header: {
          ...header,
          utxosRoot: header.prevUtxosRoot,
          transitionTraceRoot: await countedHexRoot(
            SDK.ROOT_DOMAINS.transitionTrace,
            updated,
          ),
        },
      };
    },
  });
};

export const buildDepositDeepMpfTransitionBlocks: ScaleBuilder = async (
  ctx,
  rng,
) => {
  const base = createFuzzWorld(rng);
  const deep: CanonicalLedgerEntry[] = Array.from({ length: 44 }, (_, i) => ({
    outRef: makeSyntheticOutRef(rng, i % 8),
    output: makeOutput(10_000_000n, base.primaryKey.addressBytes),
  }));
  const world = withExtraPredecessorEntries(base, deep);
  const minted = await ctx.mintDeposit({
    l2Address: world.primaryKey.addressBech32,
    lovelace: rng.bigintBetween(5_000_000n, 10_000_000n),
    l2Datum: Data.to("ab".repeat(320)),
  });
  const { startTime, endTime } = await computeBlockWindow(ctx, [
    minted.inclusionTimeMs,
  ]);
  return await assembleAdversarialBlocks({
    ctx,
    world,
    events: [
      {
        kind: "deposit",
        depositId: minted.order.event.id,
        depositEvent: minted.order.event,
        outRef: minted.outRefCbor,
        output: minted.outputCbor,
        applyToLedger: false,
      },
    ],
    startTimeOverride: startTime,
    endTimeOverride: endTime,
    mutationSummary: `deposit transitionTrace (320B inline l2Datum, ${world.predecessorLedger.length.toString()}-UTxO deep MPF)`,
  });
};

export const buildLargeMintDeclaredLimitBlocks: ScaleBuilder = async (
  ctx,
  rng,
) => {
  const world = createFuzzWorld(rng, { minFeeB: SCALE_MIN_FEE_B });
  const entry = world.pubkeyEntries[0]!;
  const fee = scaleFeeFor(world, 3_000n);
  const declaredCount = 16_385 + rng.int(500);
  const policy0 = Buffer.concat([Buffer.from([0x00]), rng.bytes(27)]);
  const policy1 = Buffer.concat([Buffer.from([0xff]), rng.bytes(27)]);
  const validItem = decodeMidgardFieldPreimage(
    encodeMidgardFieldPreimageForField({
      fieldIndex: 5,
      items: [
        {
          policyId: policy0,
          assets: [{ assetName: rng.bytes(4), quantity: 1n }],
        },
      ],
    }),
  )[0]!;
  const crossingItem = Buffer.concat([
    Buffer.from([0x82, 0x58, 0x1c]),
    policy1,
    Buffer.from([
      0xb9,
      (declaredCount >> 8) & 0xff,
      declaredCount & 0xff,
      0x40,
      0x01,
    ]),
  ]);
  const tx = makeSignedNativeTx({
    spendInputs: [entry.outRef],
    outputs: [
      makeOutput(entryLovelace(entry) - fee, world.primaryKey.addressBytes),
    ],
    fee,
    signers: [world.primaryKey.privateKey],
    mintPreimageCbor: encodeMidgardFieldPreimage([validItem, crossingItem]),
  });
  return await assembleAdversarialBlocks({
    ctx,
    world,
    events: [{ kind: "l2", txId: tx.txId, txCbor: tx.txCbor }],
    mutationSummary: `mintDeclaredAssetLimit Dir A: policy 1 declares ${declaredCount.toString()} > 16,384`,
  });
};

export const buildHighWitnessFaultBlocks =
  (mode: "missing" | "invalid"): ScaleBuilder =>
  async (ctx, rng) => {
    const world = createFuzzWorld(rng, { minFeeB: SCALE_MIN_FEE_B });
    const entry = world.pubkeyEntries[0]!;
    const witnessCount = mode === "missing" ? 26 + rng.int(8) : 30;
    const keys = [
      world.primaryKey,
      ...Array.from({ length: witnessCount - 1 }, () =>
        makeSeededKeypair(rng.bytes(32)),
      ),
    ];
    const fee = scaleFeeFor(world, 6_000n);
    const signed = makeSignedNativeTx({
      spendInputs: [entry.outRef],
      outputs: [
        makeOutput(entryLovelace(entry) - fee, world.primaryKey.addressBytes),
      ],
      fee,
      ...(mode === "missing"
        ? {
            requiredSignerItems: [
              ...keys.map((k) => k.keyHash),
              distinctHash28(rng, world.primaryKey.keyHash),
            ],
          }
        : {}),
      signers: keys.map((k) => k.privateKey),
    });
    const finalTx =
      mode === "invalid" ? corruptAddressWitnessAt(signed.txCbor, 25) : signed;
    return await assembleAdversarialBlocks({
      ctx,
      world,
      events: [{ kind: "l2", txId: finalTx.txId, txCbor: finalTx.txCbor }],
      mutationSummary:
        mode === "missing"
          ? `${witnessCount.toString()} witnesses + uninvertible hash at last required_signer`
          : "30 vkey witnesses with bad signature at index 25",
    });
  };

export const buildHighInputDoubleSpendBlocks: ScaleBuilder = async (
  ctx,
  rng,
) => {
  const base = createFuzzWorld(rng, { minFeeB: SCALE_MIN_FEE_B });
  const pool: CanonicalLedgerEntry[] = Array.from({ length: 39 }, (_, i) => ({
    outRef: makeSyntheticOutRef(rng, i % 8),
    output: makeOutput(10_000_000n, base.primaryKey.addressBytes),
  }));
  const world = withExtraPredecessorEntries(base, pool);
  const sortRefs = (list: readonly CanonicalLedgerEntry[]) =>
    [...list]
      .sort((a, b) => Buffer.compare(a.outRef, b.outRef))
      .map((e) => e.outRef);
  const fee = scaleFeeFor(world, 3_000n);
  const tx1 = makeSignedNativeTx({
    spendInputs: sortRefs([pool[0]!, ...pool.slice(1, 20)]),
    outputs: [makeOutput(200_000_000n - fee, world.primaryKey.addressBytes)],
    fee,
    signers: [world.primaryKey.privateKey],
  });
  const tx2 = makeSignedNativeTx({
    spendInputs: sortRefs([pool[0]!, ...pool.slice(20, 39)]),
    outputs: [makeOutput(200_000_000n - fee, world.secondaryKey.addressBytes)],
    fee,
    signers: [world.primaryKey.privateKey],
  });
  return await assembleAdversarialBlocks({
    ctx,
    world,
    events: [
      { kind: "l2", txId: tx1.txId, txCbor: tx1.txCbor },
      { kind: "l2", txId: tx2.txId, txCbor: tx2.txCbor },
    ],
    mutationSummary: "two 20-input sorted L2 txs share 1 double-spent UTxO",
  });
};
