import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import {
  makeEnterpriseAddressBytes,
  makeSyntheticOutRef,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import { distinctHash28 } from "./adversarial-fuzz.mutations-late-helpers.js";
import {
  SCALE_MIN_FEE_B,
  scaleFeeFor,
} from "./adversarial-fuzz.scale.helpers.js";
import type {
  AdversarialBuildContext,
  AdversarialBuiltBlocks,
  CanonicalLedgerEntry,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  type BlockAssemblyEvent,
  computeBlockWindow,
  createFuzzWorld,
  type FuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

const entryLovelace = (entry: CanonicalLedgerEntry): bigint =>
  decodeMidgardTxOutput(entry.output).value.lovelace;

export const DEEP_MPF_LATE_FAULT_FAMILIES = [
  "minFee",
  "minAda",
  "missingSignature",
  "valueNotPreserved",
  "doubleSpend",
  "spendInputSignerMissing",
  "invalidRange",
  "networkId",
] as const satisfies readonly SinglePartyFaultCategory[];

export type DeepMpfLateFaultFamily =
  (typeof DEEP_MPF_LATE_FAULT_FAMILIES)[number];

const buildLateFaultTx = (
  world: FuzzWorld,
  rng: ExtendedRng,
  faultFamily: DeepMpfLateFaultFamily,
  faultEntry: CanonicalLedgerEntry,
  dsTarget: CanonicalLedgerEntry,
  fee: bigint,
  blockSlot: bigint,
) => {
  const lov = entryLovelace(faultEntry);
  const base = {
    spendInputs: [faultEntry.outRef],
    outputs: [makeOutput(lov - fee, world.secondaryKey.addressBytes)],
    fee,
    signers: [world.primaryKey.privateKey],
  };
  switch (faultFamily) {
    case "minFee":
      return makeSignedNativeTx({
        ...base,
        outputs: [makeOutput(lov, world.secondaryKey.addressBytes)],
        fee: 0n,
      });
    case "minAda":
      return makeSignedNativeTx({
        ...base,
        outputs: [
          makeOutput(50_000n, world.secondaryKey.addressBytes),
          makeOutput(lov - fee - 50_000n, world.primaryKey.addressBytes),
        ],
      });
    case "missingSignature":
      return makeSignedNativeTx({
        ...base,
        requiredSignerItems: [distinctHash28(rng, world.primaryKey.keyHash)],
      });
    case "valueNotPreserved":
      return makeSignedNativeTx({
        ...base,
        outputs: [
          makeOutput(lov - fee + 500_000n, world.secondaryKey.addressBytes),
        ],
      });
    case "doubleSpend":
      return makeSignedNativeTx({
        spendInputs: [dsTarget.outRef],
        outputs: [
          makeOutput(
            entryLovelace(dsTarget) - fee,
            world.keys[3]!.addressBytes,
          ),
        ],
        fee,
        signers: [world.primaryKey.privateKey],
      });
    case "spendInputSignerMissing":
      return makeSignedNativeTx({
        ...base,
        signers: [world.secondaryKey.privateKey],
      });
    case "invalidRange":
      return makeSignedNativeTx({
        ...base,
        validityIntervalStart: blockSlot + 100n,
      });
    case "networkId":
      return makeSignedNativeTx({
        ...base,
        outputs: [
          makeOutput(
            lov - fee,
            makeEnterpriseAddressBytes(1, world.secondaryKey.keyHash),
          ),
        ],
      });
  }
};

export const buildDeepMpfLateFaultBlock = async (input: {
  readonly ctx: AdversarialBuildContext;
  readonly rng: ExtendedRng;
  readonly faultFamily: DeepMpfLateFaultFamily;
  readonly extraUtxoCount: number;
}): Promise<AdversarialBuiltBlocks> => {
  const { ctx, rng, faultFamily, extraUtxoCount } = input;
  const base = createFuzzWorld(rng, { minFeeB: SCALE_MIN_FEE_B });
  const extra: CanonicalLedgerEntry[] = Array.from(
    { length: extraUtxoCount },
    (_, i) => ({
      outRef: makeSyntheticOutRef(rng, i % 8),
      output: makeOutput(
        rng.bigintBetween(15_000_000n, 30_000_000n),
        base.primaryKey.addressBytes,
      ),
    }),
  );
  const world = withExtraPredecessorEntries(base, extra);
  const fee = scaleFeeFor(world, 2_000n);
  const [wEntry, fEntry] = [extra[0]!, extra[1]!];
  const honestEntries = extra.slice(2, 6);
  const wDecoded = decodeMidgardSpendInputItem(wEntry.outRef);
  const withdrawal = await ctx.mintWithdrawal({
    l2OutRef: {
      transactionId: Buffer.from(wDecoded.txId).toString("hex"),
      outputIndex: BigInt(wDecoded.outputIndex),
    },
    l2OwnerKey: world.primaryKey.privateKey,
    l2Value: entryLovelace(wEntry),
    l1Address: world.primaryKey.addressData,
  });
  const forcedTx = makeSignedNativeTx({
    spendInputs: [fEntry.outRef],
    outputs: [
      makeOutput(entryLovelace(fEntry) - fee, world.secondaryKey.addressBytes),
    ],
    fee,
    signers: [world.primaryKey.privateKey],
  });
  const forcedOrder = await ctx.mintForcedTxOrder({
    submittedTxCbor: forcedTx.forcedCbor,
  });
  const dep1 = await ctx.mintDeposit({
    l2Address: world.primaryKey.addressBech32,
    lovelace: rng.bigintBetween(2_000_000n, 5_000_000n),
  });
  const dep2 = await ctx.mintDeposit({
    l2Address: world.secondaryKey.addressBech32,
    lovelace: rng.bigintBetween(2_000_000n, 5_000_000n),
  });
  const { startTime, endTime } = await computeBlockWindow(ctx, [
    withdrawal.inclusionTimeMs,
    forcedOrder.inclusionTimeMs,
    dep1.inclusionTimeMs,
    dep2.inclusionTimeMs,
  ]);
  const honestTxs = honestEntries.map((entry) =>
    makeSignedNativeTx({
      spendInputs: [entry.outRef],
      outputs: [
        makeOutput(entryLovelace(entry) - fee, world.keys[2]!.addressBytes),
      ],
      fee,
      signers: [world.primaryKey.privateKey],
    }),
  );
  const faultyTx = buildLateFaultTx(
    world,
    rng,
    faultFamily,
    extra[6]!,
    honestEntries[0]!,
    fee,
    ctx.blockSlotFor(endTime),
  );
  const events: BlockAssemblyEvent[] = [
    {
      kind: "withdrawal",
      withdrawalId: withdrawal.order.event.id,
      withdrawalEvent: withdrawal.order.event,
      outRef: wEntry.outRef,
      applyToLedger: true,
    },
    {
      kind: "forced",
      txOrderId: forcedOrder.txOrderId,
      txId: forcedTx.txId,
      forcedCbor: forcedTx.forcedCbor,
      verdict: "ForcedTxValid",
    },
    ...honestTxs.map(
      (tx): BlockAssemblyEvent => ({
        kind: "l2",
        txId: tx.txId,
        txCbor: tx.txCbor,
      }),
    ),
    { kind: "l2", txId: faultyTx.txId, txCbor: faultyTx.txCbor },
    {
      kind: "deposit",
      depositId: dep1.order.event.id,
      depositEvent: dep1.order.event,
      outRef: dep1.outRefCbor,
      output: dep1.outputCbor,
    },
    {
      kind: "deposit",
      depositId: dep2.order.event.id,
      depositEvent: dep2.order.event,
      outRef: dep2.outRefCbor,
      output: dep2.outputCbor,
    },
  ];
  return await assembleAdversarialBlocks({
    ctx,
    world,
    events,
    startTimeOverride: startTime,
    endTimeOverride: endTime,
    mutationSummary: `deep-MPF(${world.predecessorLedger.length.toString()} UTxOs, 9 events): ${faultFamily} at step 6`,
  });
};
