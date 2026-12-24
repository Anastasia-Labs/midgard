import { decodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import type * as SDK from "@al-ft/midgard-sdk/core";
import { MidgardRedeemerTag } from "@al-ft/midgard-validation/midgard-redeemers";
import {
  makeOutput,
  makeRedeemersCbor,
} from "@al-ft/midgard-validation/tests/validation-fixtures";
import { replayValidationVerdictEvent } from "@al-ft/midgard-validation/validation-machine";
import { Effect } from "effect";

import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import type { AdversarialScenario } from "./adversarial-fuzz.types.js";
import {
  alignToSlotEnd,
  assembleAdversarialBlocks,
  type BlockAssemblyEvent,
  computeBlockWindow,
  createFuzzWorld,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

const entryLovelace = (output: Buffer): bigint =>
  decodeMidgardTxOutput(output).value.lovelace;

const assertReplayAccepted = async (input: {
  readonly ctx: Parameters<AdversarialScenario["build"]>[0];
  readonly simLedger: Map<string, Buffer>;
  readonly canonicalTransactionCbor: Buffer;
  readonly endTime: bigint;
  readonly expectedNetworkId: bigint;
  readonly minFeeA: bigint;
  readonly minFeeB: bigint;
  readonly sourceKind: "normal" | "forced";
  readonly label: string;
}): Promise<void> => {
  const replay = await Effect.runPromise(
    replayValidationVerdictEvent({
      l1SlotConfig: input.ctx.l1SlotConfig,
      canonicalTransactionCbor: input.canonicalTransactionCbor,
      ledgerWitnessEntries: [...input.simLedger.entries()].map(
        ([outRefHex, output]) => ({
          outRef: Buffer.from(outRefHex, "hex"),
          output,
        }),
      ),
      blockTimeMs: Number(input.endTime),
      expectedNetworkId: input.expectedNetworkId,
      minFeeA: input.minFeeA,
      minFeeB: input.minFeeB,
      blockSlot: input.ctx.blockSlotFor(input.endTime),
      sourceKind: input.sourceKind,
    }),
  );
  if (replay.verdict !== "accepted") {
    throw new Error(
      `${input.label}: honest tx rejected during replay pre-check (${replay.rejection?.code ?? "unknown"})`,
    );
  }
  for (const deleted of replay.statePatch.deletedOutRefs) {
    input.simLedger.delete(deleted);
  }
  for (const [key, output] of replay.statePatch.upsertedOutRefs) {
    input.simLedger.set(key, output);
  }
};

export const buildHonestRandomScenario = (
  seed: number,
): AdversarialScenario => ({
  id: `honest-random-${seed.toString()}`,
  label:
    "Honest random multi-tx block (pubkey, multi-asset, script, optional L1)",
  seed,
  family: "honest",
  direction: "honest",
  expectedCategories: [],
  expectHealthy: true,
  mode: "watcher_e2e",
  build: async (ctx) => {
    const rng = makeExtendedRng(seed);
    const world = createFuzzWorld(rng);
    const events: BlockAssemblyEvent[] = [];
    const inclusionTimesMs: number[] = [];
    const summaryParts: string[] = [];

    const txCount = 1 + rng.int(3);
    const pk0 = world.pubkeyEntries[0]!;
    const pk0Lovelace = entryLovelace(pk0.output);
    const fee0 = rng.bigintBetween(0n, 300_000n);
    const tx0 = makeSignedNativeTx({
      spendInputs: [pk0.outRef],
      outputs: [
        makeOutput(pk0Lovelace - fee0, world.secondaryKey.addressBytes),
      ],
      fee: fee0,
      signers: [world.primaryKey.privateKey],
    });
    events.push({ kind: "l2", txId: tx0.txId, txCbor: tx0.txCbor });
    summaryParts.push(`l2-pubkey(fee=${fee0.toString()})`);

    if (txCount >= 2) {
      const maDecoded = decodeMidgardTxOutput(world.multiAssetEntry.output);
      const tx1 = makeSignedNativeTx({
        spendInputs: [world.multiAssetEntry.outRef],
        outputs: [
          makeMultiAssetOutputCbor({
            addressBytes: world.keys[2]!.addressBytes,
            lovelace: maDecoded.value.lovelace,
            assets: maDecoded.value.assets,
          }),
        ],
        signers: [world.primaryKey.privateKey],
      });
      events.push({ kind: "l2", txId: tx1.txId, txCbor: tx1.txCbor });
      summaryParts.push("l2-multi-asset");
    }

    if (txCount >= 3) {
      const usePlutus = rng.int(2) === 0;
      if (usePlutus) {
        const pv3Lovelace = entryLovelace(world.plutusV3Entry.output);
        const tx2 = makeSignedNativeTx({
          spendInputs: [world.plutusV3Entry.outRef],
          outputs: [makeOutput(pv3Lovelace, world.primaryKey.addressBytes)],
          scriptWitnesses: [world.plutusV3Witness],
          redeemerTxWitsPreimageCbor: makeRedeemersCbor([
            { tag: Number(MidgardRedeemerTag.Spend), index: 0n },
          ]),
          scriptLanguages: ["PlutusV3"],
          signers: [world.primaryKey.privateKey],
        });
        events.push({ kind: "l2", txId: tx2.txId, txCbor: tx2.txCbor });
        summaryParts.push("l2-plutus-v3");
      } else {
        const nsLovelace = entryLovelace(world.nativeScriptEntry.output);
        const tx2 = makeSignedNativeTx({
          spendInputs: [world.nativeScriptEntry.outRef],
          outputs: [makeOutput(nsLovelace, world.primaryKey.addressBytes)],
          scriptWitnesses: [world.nativeScriptWitness],
          signers: [world.primaryKey.privateKey],
        });
        events.push({ kind: "l2", txId: tx2.txId, txCbor: tx2.txCbor });
        summaryParts.push("l2-native-script");
      }
    }

    let forcedPrecheck: Buffer | undefined;
    if (rng.int(2) === 0) {
      const pk1 = world.pubkeyEntries[1]!;
      const pk1Lovelace = entryLovelace(pk1.output);
      const forcedTx = makeSignedNativeTx({
        spendInputs: [pk1.outRef],
        outputs: [makeOutput(pk1Lovelace, world.keys[3]!.addressBytes)],
        signers: [world.primaryKey.privateKey],
      });
      const minted = await ctx.mintForcedTxOrder({
        submittedTxCbor: forcedTx.forcedCbor,
      });
      inclusionTimesMs.push(minted.inclusionTimeMs);
      forcedPrecheck = forcedTx.forcedCbor;
      events.push({
        kind: "forced",
        txOrderId: minted.txOrderId,
        txId: forcedTx.txId,
        forcedCbor: forcedTx.forcedCbor,
        verdict: "ForcedTxValid",
      });
      summaryParts.push("forced-valid");
    }

    if (rng.int(2) === 0) {
      const depLovelace = rng.bigintBetween(2_000_000n, 6_000_000n);
      const minted = await ctx.mintDeposit({
        l2Address: world.primaryKey.addressBech32,
        lovelace: depLovelace,
      });
      inclusionTimesMs.push(minted.inclusionTimeMs);
      events.push({
        kind: "deposit",
        depositId: minted.order.event.id,
        depositEvent: minted.order.event,
        outRef: minted.outRefCbor,
        output: minted.outputCbor,
      });
      summaryParts.push(`deposit(${depLovelace.toString()})`);
    }

    const { startTime, endTime } = await computeBlockWindow(
      ctx,
      inclusionTimesMs,
    );
    const simLedger = new Map<string, Buffer>(
      world.predecessorLedger.map((entry) => [
        entry.outRef.toString("hex"),
        entry.output,
      ]),
    );
    if (forcedPrecheck !== undefined) {
      await assertReplayAccepted({
        ctx,
        simLedger,
        canonicalTransactionCbor: forcedPrecheck,
        endTime,
        expectedNetworkId: world.expectedNetworkId,
        minFeeA: world.minFeeA,
        minFeeB: world.minFeeB,
        sourceKind: "forced",
        label: "honest-random-forced",
      });
    }
    for (const event of events) {
      if (event.kind !== "l2") continue;
      await assertReplayAccepted({
        ctx,
        simLedger,
        canonicalTransactionCbor: event.txCbor,
        endTime,
        expectedNetworkId: world.expectedNetworkId,
        minFeeA: world.minFeeA,
        minFeeB: world.minFeeB,
        sourceKind: "normal",
        label: "honest-random-l2",
      });
    }

    return assembleAdversarialBlocks({
      ctx,
      world,
      events,
      startTimeOverride: startTime,
      endTimeOverride: endTime,
      mutationSummary: `honest: ${summaryParts.join(" + ")}`,
    });
  },
});

export const buildCompoundScenarios = (
  seed: number,
): readonly AdversarialScenario[] => {
  const baseRng = makeExtendedRng(seed);
  const sDirA = baseRng.int(0x7fff_ffff);
  const sMasking = baseRng.int(0x7fff_ffff);
  const sOod = baseRng.int(0x7fff_ffff);

  const compoundDirA: AdversarialScenario = {
    id: `compound-dir-a-${sDirA.toString()}`,
    label: "Compound Direction A: simultaneous multi-phase faults across txs",
    seed: sDirA,
    family: "compound",
    direction: "compound",
    expectedCategories: [],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(sDirA);
      const world = createFuzzWorld(rng);
      const { startTime, endTime } = await computeBlockWindow(ctx, []);
      const blockSlot = ctx.blockSlotFor(endTime);
      const pk0 = world.pubkeyEntries[0]!;
      const pk1 = world.pubkeyEntries[1]!;
      const pk2 = world.pubkeyEntries[2]!;
      const l0 = entryLovelace(pk0.output);
      const l1 = entryLovelace(pk1.output);
      const l2 = entryLovelace(pk2.output);
      const useMinFee = rng.int(2) === 0;
      const tx0 = makeSignedNativeTx({
        spendInputs: [pk0.outRef],
        outputs: [makeOutput(l0, world.secondaryKey.addressBytes)],
        fee: 0n,
        validityIntervalStart: useMinFee ? undefined : blockSlot + 100n,
        signers: [world.primaryKey.privateKey],
      });
      const tx1 = makeSignedNativeTx({
        spendInputs: [pk1.outRef],
        outputs: [
          makeOutput(1_000n, world.secondaryKey.addressBytes),
          makeOutput(l1 - 1_000n, world.primaryKey.addressBytes),
        ],
        requiredSignerItems: [world.secondaryKey.keyHash],
        signers: [world.primaryKey.privateKey],
      });
      const tx2 = makeSignedNativeTx({
        spendInputs: [pk2.outRef],
        outputs: [makeOutput(l2 + 1_000_000n, world.keys[2]!.addressBytes)],
        signers: [world.primaryKey.privateKey],
      });
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          { kind: "l2", txId: tx0.txId, txCbor: tx0.txCbor },
          { kind: "l2", txId: tx1.txId, txCbor: tx1.txCbor },
          { kind: "l2", txId: tx2.txId, txCbor: tx2.txCbor },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        minFeeBOverride: useMinFee ? 500_000n : 0n,
        mutationSummary: `compoundDirA: tx0=${useMinFee ? "minFee" : "invalidRange"}, tx1=missingSignature+minAda, tx2=valueNotPreserved`,
      });
    },
  };

  const compoundDirBMasking: AdversarialScenario = {
    id: `compound-dir-b-masking-${sMasking.toString()}`,
    label:
      "Compound Direction B: forced tx with earlier fault rejected with false later reason",
    seed: sMasking,
    family: "compound",
    direction: "compound",
    expectedCategories: [],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(sMasking);
      const world = createFuzzWorld(rng);
      const pk0 = world.pubkeyEntries[0]!;
      const l0 = entryLovelace(pk0.output);
      const earlierKind = rng.int(3);
      const laterKind = rng.int(3);
      const approxSlot = ctx.blockSlotFor(
        alignToSlotEnd(ctx.l1SlotConfig, BigInt(ctx.nowMs()) + 400_000n),
      );
      const tx = makeSignedNativeTx({
        spendInputs: [pk0.outRef],
        outputs: [makeOutput(l0, world.secondaryKey.addressBytes)],
        fee: 0n,
        requiredSignerItems: [world.primaryKey.keyHash],
        signers: [world.primaryKey.privateKey],
        validityIntervalStart:
          earlierKind === 1 ? approxSlot + 1_000n : undefined,
        networkId: earlierKind === 2 ? 1n : undefined,
      });
      const minted = await ctx.mintForcedTxOrder({
        submittedTxCbor: tx.forcedCbor,
      });
      const { startTime, endTime } = await computeBlockWindow(ctx, [
        minted.inclusionTimeMs,
      ]);
      const claimedReason: SDK.RejectionReason =
        laterKind === 0
          ? { RequiredSignerUnsigned: { signer_index: 0n } }
          : laterKind === 1
            ? { OutputBelowMinAda: { output_index: 0n } }
            : "ValueNotPreserved";
      const earlierLabel =
        earlierKind === 0
          ? "FeeBelowMinimum"
          : earlierKind === 1
            ? "ValidityIntervalExcludesBlockSlot"
            : "NetworkIdMismatch";
      const laterLabel =
        laterKind === 0
          ? "RequiredSignerUnsigned(0)"
          : laterKind === 1
            ? "OutputBelowMinAda(0)"
            : "ValueNotPreserved";
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "forced",
            txOrderId: minted.txOrderId,
            txId: tx.txId,
            forcedCbor: tx.forcedCbor,
            verdict: { ForcedTxInvalid: { reason: claimedReason } },
          },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        minFeeBOverride: earlierKind === 0 ? 500_000n : 0n,
        mutationSummary: `compoundDirBMasking: trueEarlier=${earlierLabel}, claimedLater=${laterLabel}`,
      });
    },
  };

  const outOfDomainDirB: AdversarialScenario = {
    id: `out-of-domain-dir-b-${sOod.toString()}`,
    label: "Out-of-domain Direction B: valid forced tx rejected with OOB index",
    seed: sOod,
    family: "compound",
    direction: "compound",
    expectedCategories: [],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(sOod);
      const world = createFuzzWorld(rng);
      const pk0 = world.pubkeyEntries[0]!;
      const l0 = entryLovelace(pk0.output);
      const tx = makeSignedNativeTx({
        spendInputs: [pk0.outRef],
        outputs: [makeOutput(l0, world.secondaryKey.addressBytes)],
        requiredSignerItems: [world.primaryKey.keyHash],
        signers: [world.primaryKey.privateKey],
      });
      const minted = await ctx.mintForcedTxOrder({
        submittedTxCbor: tx.forcedCbor,
      });
      const { startTime, endTime } = await computeBlockWindow(ctx, [
        minted.inclusionTimeMs,
      ]);
      const variant = rng.int(3);
      const oobReason: SDK.RejectionReason =
        variant === 0
          ? { InputNotFound: { source_kind: 0n, input_index: 99n } }
          : variant === 1
            ? { OutputBelowMinAda: { output_index: 7n } }
            : { RequiredSignerUnsigned: { signer_index: 5n } };
      const variantLabel =
        variant === 0
          ? "InputNotFound(0,99)"
          : variant === 1
            ? "OutputBelowMinAda(7)"
            : "RequiredSignerUnsigned(5)";
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "forced",
            txOrderId: minted.txOrderId,
            txId: tx.txId,
            forcedCbor: tx.forcedCbor,
            verdict: { ForcedTxInvalid: { reason: oobReason } },
          },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        mutationSummary: `outOfDomainDirB: valid forced tx rejected with ${variantLabel}`,
      });
    },
  };

  return Object.freeze([compoundDirA, compoundDirBMasking, outOfDomainDirB]);
};
