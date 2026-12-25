import {
  encodeMidgardSpendInputItem,
  protectMidgardAddress,
} from "@al-ft/midgard-core/codec";
import type * as SDK from "@al-ft/midgard-sdk/core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import { makeNonCanonicalOutputBait } from "./adversarial-fuzz.dir-b-all.owners.js";
import {
  buildForcedRejectionBlocks,
  EARLY_DEFAULT_MIN_FEE_B,
} from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  entryValue,
  feeFor,
  makeBalancedOutput,
  makeDistinctSortedHashes28,
  makeLovelaceOutput,
  makeSyntheticOutRef,
  makeValidPubkeySpendTx,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  distinctHash28,
  makeNativeScriptWitness,
} from "./adversarial-fuzz.mutations-late-helpers.js";
import { corruptAddressWitnessAt } from "./adversarial-fuzz.scale.helpers.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import {
  alignToSlotEnd,
  createFuzzWorld,
  makeSignedNativeTx,
  nativeToForcedCbor,
} from "./adversarial-fuzz.world-builder.js";

type BuiltForcedTxBody = Readonly<{
  readonly txId: Buffer;
  readonly forcedCbor: Buffer;
}>;

const prefixedOutRef = (
  rng: ExtendedRng,
  prefixByte: number,
  outputIndex = 0,
): Buffer =>
  encodeMidgardSpendInputItem({
    txId: Buffer.concat([Buffer.from([prefixByte]), rng.bytes(31)]),
    outputIndex,
  });

type MaskingCase = Readonly<{
  readonly name: string;
  readonly phase: number;
  readonly build: () => BuiltForcedTxBody;
  readonly earlier: readonly SDK.RejectionReason[];
  readonly later: readonly SDK.RejectionReason[];
}>;

const R_REQ_SIG_0: SDK.RejectionReason = {
  RequiredSignerUnsigned: { signer_index: 0n },
};
const R_MIN_ADA_0: SDK.RejectionReason = {
  OutputBelowMinAda: { output_index: 0n },
};
const R_INPUT_0: SDK.RejectionReason = {
  InputNotFound: { source_kind: 0n, input_index: 0n },
};
const R_PLUTUS_0: SDK.RejectionReason = {
  PlutusExecutionFailed: { purpose_kind: 0n, purpose_index: 0n },
};
const R_OUT_NC_0: SDK.RejectionReason = {
  OutputNonCanonical: { output_index: 0n },
};

export const buildWrongPhaseMasking = async (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
): Promise<AdversarialBuiltBlocks> => {
  const world = createFuzzWorld(rng, { minFeeB: EARLY_DEFAULT_MIN_FEE_B });
  const pk0 = world.pubkeyEntries[0]!;
  const fee = feeFor(world);
  const lov0 = entryValue(pk0).lovelace;
  const approxSlot = ctx.blockSlotFor(
    alignToSlotEnd(ctx.l1SlotConfig, BigInt(ctx.nowMs()) + 400_000n),
  );
  const stdOpts = {
    networkId: 0n,
    requiredSignerItems: [world.primaryKey.keyHash],
  };
  const mk = (
    name: string,
    phase: number,
    build: () => BuiltForcedTxBody,
    earlier: readonly SDK.RejectionReason[],
    later: readonly SDK.RejectionReason[],
  ): MaskingCase => ({ name, phase, build, earlier, later });
  const cases: readonly MaskingCase[] = [
    mk(
      "FeeBelowMinimum",
      2,
      () =>
        makeValidPubkeySpendTx(world, {
          ...stdOpts,
          fee: 0n,
          outputs: [makeBalancedOutput(pk0, world.primaryKey.addressBytes, 0n)],
        }),
      [{ FieldPreimageLengthMismatch: { field_index: 0n } }],
      ["EmptyInputs", R_REQ_SIG_0, R_MIN_ADA_0, "ValueNotPreserved"],
    ),
    mk(
      "NetworkIdMismatch",
      2,
      () => makeValidPubkeySpendTx(world, { ...stdOpts, networkId: 1n }),
      [{ FieldItemWidthIllegal: { field_index: 0n, item_index: 0n } }],
      ["EmptyInputs", R_REQ_SIG_0, R_INPUT_0, "ValueNotPreserved"],
    ),
    mk(
      "DuplicateInput",
      3,
      () =>
        makeValidPubkeySpendTx(world, {
          ...stdOpts,
          referenceInputs: [pk0.outRef],
        }),
      ["FeeBelowMinimum", "NetworkIdMismatch"],
      [R_REQ_SIG_0, R_MIN_ADA_0, "ValueNotPreserved"],
    ),
    mk(
      "AddressWitnessSignatureInvalid",
      4,
      () => {
        const bad = corruptAddressWitnessAt(
          makeValidPubkeySpendTx(world, { networkId: 0n }).txCbor,
          0,
        );
        return { txId: bad.txId, forcedCbor: nativeToForcedCbor(bad.txCbor) };
      },
      ["FeeBelowMinimum", "EmptyInputs"],
      ["ValidityIntervalExcludesBlockSlot", R_MIN_ADA_0, R_PLUTUS_0],
    ),
    mk(
      "RequiredSignerUnsigned",
      4,
      () =>
        makeValidPubkeySpendTx(world, {
          networkId: 0n,
          requiredSignerItems: [distinctHash28(rng, world.primaryKey.keyHash)],
        }),
      ["FeeBelowMinimum", "EmptyInputs"],
      ["ValidityIntervalExcludesBlockSlot", R_INPUT_0, R_MIN_ADA_0],
    ),
    mk(
      "WitnessNativeScriptFalse",
      5,
      () =>
        makeValidPubkeySpendTx(world, {
          ...stdOpts,
          scriptWitnesses: [
            makeNativeScriptWitness({
              type: "sig",
              keyHash: world.secondaryKey.keyHash,
            }).witnessCbor,
          ],
        }),
      ["FeeBelowMinimum", "EmptyInputs", R_REQ_SIG_0],
      ["ValidityIntervalExcludesBlockSlot", R_MIN_ADA_0, "ValueNotPreserved"],
    ),
    mk(
      "ObserverOrderInvalid",
      6,
      () => {
        const [low, high] = makeDistinctSortedHashes28(rng);
        return makeValidPubkeySpendTx(world, {
          ...stdOpts,
          observerItems: [high, low],
        });
      },
      ["FeeBelowMinimum", "EmptyInputs", R_REQ_SIG_0],
      ["ValidityIntervalExcludesBlockSlot", R_MIN_ADA_0, "ValueNotPreserved"],
    ),
    mk(
      "ValidityIntervalExcludesBlockSlot",
      7,
      () =>
        makeValidPubkeySpendTx(world, {
          ...stdOpts,
          validityIntervalStart: approxSlot + 1_000n,
        }),
      ["FeeBelowMinimum", "EmptyInputs", R_REQ_SIG_0],
      [R_MIN_ADA_0, "ValueNotPreserved", R_PLUTUS_0],
    ),
    mk(
      "InputNotFound",
      7,
      () =>
        makeSignedNativeTx({
          spendInputs: [makeSyntheticOutRef(rng, 0)],
          outputs: [makeLovelaceOutput(world, 5_000_000n)],
          fee,
          ...stdOpts,
          signers: [world.primaryKey.privateKey],
        }),
      ["FeeBelowMinimum", "EmptyInputs", R_REQ_SIG_0],
      [R_OUT_NC_0, R_MIN_ADA_0, R_PLUTUS_0],
    ),
    mk(
      "SpendInputSignerMissing",
      7,
      () =>
        makeValidPubkeySpendTx(world, {
          networkId: 0n,
          signers: [world.secondaryKey.privateKey],
        }),
      ["FeeBelowMinimum", "EmptyInputs", "NetworkIdMismatch"],
      [R_MIN_ADA_0, "ValueNotPreserved", R_PLUTUS_0],
    ),
    mk(
      "OutputBelowMinAda",
      12,
      () =>
        makeSignedNativeTx({
          spendInputs: [pk0.outRef],
          outputs: [
            makeLovelaceOutput(world, 50_000n),
            makeLovelaceOutput(world, lov0 - fee - 50_000n),
          ],
          fee,
          ...stdOpts,
          signers: [world.primaryKey.privateKey],
        }),
      ["FeeBelowMinimum", "EmptyInputs", R_REQ_SIG_0, R_INPUT_0, R_OUT_NC_0],
      [],
    ),
    mk(
      "ValueNotPreserved",
      12,
      () =>
        makeSignedNativeTx({
          spendInputs: [pk0.outRef],
          outputs: [makeLovelaceOutput(world, lov0 - fee + 100_000n)],
          fee,
          ...stdOpts,
          signers: [world.primaryKey.privateKey],
        }),
      ["FeeBelowMinimum", "EmptyInputs", R_REQ_SIG_0, R_INPUT_0, R_OUT_NC_0],
      [],
    ),
  ];
  const chosen = rng.pick(cases);
  const useLater = chosen.later.length > 0 && rng.int(2) === 0;
  const reason = rng.pick(useLater ? chosen.later : chosen.earlier);
  return await buildForcedRejectionBlocks({
    ctx,
    world,
    builtTx: chosen.build(),
    reason,
    mutationSummary: `wrong-phase-masking: true=${chosen.name}(P${chosen.phase.toString()}) claimed=${useLater ? "later" : "earlier"}`,
  });
};

export const buildSamePhaseWrongCoord = async (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
): Promise<AdversarialBuiltBlocks> => {
  const base = createFuzzWorld(rng, { minFeeB: EARLY_DEFAULT_MIN_FEE_B });
  const pk0 = base.pubkeyEntries[0]!;
  const fee = feeFor(base);
  const lov0 = entryValue(pk0).lovelace;
  const bogus = rng.pick([0n, 5n]);
  const variant = rng.int(6);
  let world = base;
  let builtTx: BuiltForcedTxBody;
  let reason: SDK.RejectionReason;
  let tag: string;
  if (variant === 0) {
    builtTx = makeSignedNativeTx({
      spendInputs: [pk0.outRef],
      outputs: [
        makeLovelaceOutput(world, lov0 - fee - 50_000n),
        makeLovelaceOutput(world, 50_000n),
      ],
      fee,
      signers: [world.primaryKey.privateKey],
    });
    reason = { OutputBelowMinAda: { output_index: bogus } };
    tag = `OutputBelowMinAda(real=1,claimed=${bogus.toString()})`;
  } else if (variant === 1) {
    builtTx = makeValidPubkeySpendTx(world, {
      requiredSignerItems: [
        world.primaryKey.keyHash,
        distinctHash28(rng, world.primaryKey.keyHash),
      ],
    });
    reason = { RequiredSignerUnsigned: { signer_index: bogus } };
    tag = `RequiredSignerUnsigned(real=1,claimed=${bogus.toString()})`;
  } else if (variant === 2) {
    const lowEntry: CanonicalLedgerEntry = {
      outRef: prefixedOutRef(rng, 0x00, 0),
      output: makeOutput(8_000_000n, base.primaryKey.addressBytes),
    };
    world = withExtraPredecessorEntries(base, [lowEntry]);
    builtTx = makeSignedNativeTx({
      spendInputs: [lowEntry.outRef, prefixedOutRef(rng, 0xff, 1)],
      outputs: [makeLovelaceOutput(world, 8_000_000n - fee)],
      fee,
      signers: [world.primaryKey.privateKey],
    });
    reason = { InputNotFound: { source_kind: 0n, input_index: bogus } };
    tag = `InputNotFound(real=1,claimed=${bogus.toString()})`;
  } else if (variant === 3) {
    const signed = makeValidPubkeySpendTx(world, {
      signers: [world.primaryKey.privateKey, world.secondaryKey.privateKey],
    });
    const bad = corruptAddressWitnessAt(signed.txCbor, 1);
    builtTx = { txId: bad.txId, forcedCbor: nativeToForcedCbor(bad.txCbor) };
    reason = { AddressWitnessSignatureInvalid: { witness_index: bogus } };
    tag = `AddressWitnessSignatureInvalid(real=1,claimed=${bogus.toString()})`;
  } else if (variant === 4) {
    const lowOwned: CanonicalLedgerEntry = {
      outRef: prefixedOutRef(rng, 0x00, 0),
      output: makeOutput(8_000_000n, base.primaryKey.addressBytes),
    };
    const highSec: CanonicalLedgerEntry = {
      outRef: prefixedOutRef(rng, 0xff, 1),
      output: makeOutput(6_000_000n, base.secondaryKey.addressBytes),
    };
    world = withExtraPredecessorEntries(base, [lowOwned, highSec]);
    builtTx = makeSignedNativeTx({
      spendInputs: [lowOwned.outRef, highSec.outRef],
      outputs: [makeLovelaceOutput(world, 14_000_000n - fee)],
      fee,
      signers: [world.primaryKey.privateKey],
    });
    reason = { SpendInputSignerMissing: { input_index: bogus } };
    tag = `SpendInputSignerMissing(real=1,claimed=${bogus.toString()})`;
  } else {
    builtTx = makeSignedNativeTx({
      spendInputs: [pk0.outRef],
      outputs: [
        makeLovelaceOutput(world, 2_000_000n),
        makeOutput(
          lov0 - fee - 2_000_000n,
          protectMidgardAddress(world.secondaryKey.addressBytes),
        ),
      ],
      fee,
      signers: [world.primaryKey.privateKey],
    });
    reason = { ProtectedOutputSignerMissing: { output_index: bogus } };
    tag = `ProtectedOutputSignerMissing(real=1,claimed=${bogus.toString()})`;
  }
  return await buildForcedRejectionBlocks({
    ctx,
    world,
    builtTx,
    reason,
    mutationSummary: `same-phase-wrong-coord: ${tag}`,
  });
};

export const buildCrossFieldNonCanonicalBait = async (
  ctx: AdversarialBuildContext,
  rng: ExtendedRng,
): Promise<AdversarialBuiltBlocks> => {
  const world = createFuzzWorld(rng, { minFeeB: EARLY_DEFAULT_MIN_FEE_B });
  const pk0 = world.pubkeyEntries[0]!;
  const fee = feeFor(world);
  const lov0 = entryValue(pk0).lovelace;
  const half = (lov0 - fee) / 2n;
  const baitIndex = rng.int(2);
  const bait = makeNonCanonicalOutputBait(
    rng,
    world.primaryKey.addressBytes,
    half,
  );
  const clean = makeLovelaceOutput(world, lov0 - fee - half);
  const builtTx = makeSignedNativeTx({
    spendInputs: [pk0.outRef],
    outputs: baitIndex === 0 ? [bait.output, clean] : [clean, bait.output],
    fee,
    networkId: 0n,
    requiredSignerItems: [world.primaryKey.keyHash],
    signers: [world.primaryKey.privateKey],
  });
  const reason = rng.pick<SDK.RejectionReason>([
    "NetworkIdMismatch",
    { ProtectedOutputSignerMissing: { output_index: BigInt(baitIndex) } },
    "FeeBelowMinimum",
    R_INPUT_0,
    R_REQ_SIG_0,
    "EmptyInputs",
  ]);
  return await buildForcedRejectionBlocks({
    ctx,
    world,
    builtTx,
    reason,
    mutationSummary: `non-canonical-cbor-bait(out[${baitIndex.toString()}]=${bait.label})`,
  });
};
