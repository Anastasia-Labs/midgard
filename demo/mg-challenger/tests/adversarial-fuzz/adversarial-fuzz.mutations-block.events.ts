import {
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardSpendInputItem,
} from "@al-ft/midgard-core/codec";
import type * as SDK from "@al-ft/midgard-sdk/core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import type { AdversarialScenario } from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  computeBlockWindow,
  createFuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

const entryOutRef = (outRefCbor: Buffer): SDK.OutputReference => {
  const decoded = decodeMidgardSpendInputItem(outRefCbor);
  return {
    transactionId: Buffer.from(decoded.txId).toString("hex"),
    outputIndex: BigInt(decoded.outputIndex),
  };
};

const entryLovelace = (output: Buffer): bigint =>
  decodeMidgardTxOutput(output).value.lovelace;

export const buildUserEventBlockScenarios = (seeds: {
  readonly doubleWithdraw: number;
  readonly withdrawalMistag: number;
  readonly withdrawnInput: number;
  readonly withdrawnReferenceInput: number;
  readonly fabricatedDeposit: number;
  readonly fabricatedWithdrawal: number;
}): readonly AdversarialScenario[] => {
  const doubleWithdraw: AdversarialScenario = {
    id: `block-double-withdraw-${seeds.doubleWithdraw.toString()}`,
    label: "Block: doubleWithdraw (two valid withdrawals drain same L2 UTxO)",
    seed: seeds.doubleWithdraw,
    family: "doubleWithdraw",
    direction: "block",
    expectedCategories: ["doubleWithdraw"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seeds.doubleWithdraw);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const l2OutRef = entryOutRef(target.outRef);
      const lovelace = entryLovelace(target.output);
      const w1 = await ctx.mintWithdrawal({
        l2OutRef,
        l2OwnerKey: world.primaryKey.privateKey,
        l2Value: lovelace,
        l1Address: world.primaryKey.addressData,
      });
      const w2 = await ctx.mintWithdrawal({
        l2OutRef,
        l2OwnerKey: world.primaryKey.privateKey,
        l2Value: lovelace,
        l1Address: world.secondaryKey.addressData,
      });
      const { startTime, endTime } = await computeBlockWindow(ctx, [
        w1.inclusionTimeMs,
        w2.inclusionTimeMs,
      ]);
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "withdrawal",
            withdrawalId: w1.order.event.id,
            withdrawalEvent: w1.order.event,
            outRef: target.outRef,
            applyToLedger: true,
            validityOverride: "WithdrawalIsValid",
          },
          {
            kind: "withdrawal",
            withdrawalId: w2.order.event.id,
            withdrawalEvent: w2.order.event,
            outRef: target.outRef,
            applyToLedger: true,
            validityOverride: "WithdrawalIsValid",
          },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        mutationSummary: `doubleWithdraw: two payable withdrawals drain ${l2OutRef.transactionId.slice(0, 12)}#${l2OutRef.outputIndex.toString()}`,
      });
    },
  };

  const withdrawalMistag: AdversarialScenario = {
    id: `block-withdrawal-mistag-${seeds.withdrawalMistag.toString()}`,
    label:
      "Block: withdrawalMistag (operator flips withdrawal validity verdict)",
    seed: seeds.withdrawalMistag,
    family: "withdrawalMistag",
    direction: "block",
    expectedCategories: ["withdrawalMistag"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seeds.withdrawalMistag);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const l2OutRef = entryOutRef(target.outRef);
      const lovelace = entryLovelace(target.output);
      const markValidAsInvalid = rng.int(2) === 0;
      const minted = await ctx.mintWithdrawal({
        l2OutRef,
        l2OwnerKey: world.primaryKey.privateKey,
        l2Value: lovelace,
        l1Address: world.primaryKey.addressData,
        corruptSignature: !markValidAsInvalid,
      });
      const { startTime, endTime } = await computeBlockWindow(ctx, [
        minted.inclusionTimeMs,
      ]);
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "withdrawal",
            withdrawalId: minted.order.event.id,
            withdrawalEvent: minted.order.event,
            outRef: target.outRef,
            applyToLedger: !markValidAsInvalid,
            validityOverride: markValidAsInvalid
              ? "IncorrectWithdrawalSignature"
              : "WithdrawalIsValid",
          },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        mutationSummary: markValidAsInvalid
          ? "withdrawalMistag: valid L1 withdrawal marked IncorrectWithdrawalSignature"
          : "withdrawalMistag: corrupt-signature L1 withdrawal marked WithdrawalIsValid",
      });
    },
  };

  const withdrawnInput: AdversarialScenario = {
    id: `block-withdrawn-input-${seeds.withdrawnInput.toString()}`,
    label: "Block: withdrawnInput (L2 tx spends same-block withdrawn UTxO)",
    seed: seeds.withdrawnInput,
    family: "withdrawnInput",
    direction: "block",
    expectedCategories: ["withdrawnInput"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seeds.withdrawnInput);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const l2OutRef = entryOutRef(target.outRef);
      const lovelace = entryLovelace(target.output);
      const minted = await ctx.mintWithdrawal({
        l2OutRef,
        l2OwnerKey: world.primaryKey.privateKey,
        l2Value: lovelace,
        l1Address: world.primaryKey.addressData,
      });
      const tx = makeSignedNativeTx({
        spendInputs: [target.outRef],
        outputs: [makeOutput(lovelace, world.secondaryKey.addressBytes)],
        signers: [world.primaryKey.privateKey],
      });
      const { startTime, endTime } = await computeBlockWindow(ctx, [
        minted.inclusionTimeMs,
      ]);
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "withdrawal",
            withdrawalId: minted.order.event.id,
            withdrawalEvent: minted.order.event,
            outRef: target.outRef,
            applyToLedger: true,
            validityOverride: "WithdrawalIsValid",
          },
          { kind: "l2", txId: tx.txId, txCbor: tx.txCbor },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        mutationSummary:
          "withdrawnInput: L2 tx spends UTxO withdrawn in same block",
      });
    },
  };

  const withdrawnReferenceInput: AdversarialScenario = {
    id: `block-withdrawn-ref-input-${seeds.withdrawnReferenceInput.toString()}`,
    label:
      "Block: withdrawnReferenceInput (L2 tx references same-block withdrawn UTxO)",
    seed: seeds.withdrawnReferenceInput,
    family: "withdrawnReferenceInput",
    direction: "block",
    expectedCategories: ["withdrawnReferenceInput"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seeds.withdrawnReferenceInput);
      const world = createFuzzWorld(rng);
      const withdrawnTarget = world.pubkeyEntries[0]!;
      const spendTarget = world.pubkeyEntries[1]!;
      const minted = await ctx.mintWithdrawal({
        l2OutRef: entryOutRef(withdrawnTarget.outRef),
        l2OwnerKey: world.primaryKey.privateKey,
        l2Value: entryLovelace(withdrawnTarget.output),
        l1Address: world.primaryKey.addressData,
      });
      const tx = makeSignedNativeTx({
        spendInputs: [spendTarget.outRef],
        referenceInputs: [withdrawnTarget.outRef],
        outputs: [
          makeOutput(
            entryLovelace(spendTarget.output),
            world.secondaryKey.addressBytes,
          ),
        ],
        signers: [world.primaryKey.privateKey],
      });
      const { startTime, endTime } = await computeBlockWindow(ctx, [
        minted.inclusionTimeMs,
      ]);
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "withdrawal",
            withdrawalId: minted.order.event.id,
            withdrawalEvent: minted.order.event,
            outRef: withdrawnTarget.outRef,
            applyToLedger: true,
            validityOverride: "WithdrawalIsValid",
          },
          { kind: "l2", txId: tx.txId, txCbor: tx.txCbor },
        ],
        startTimeOverride: startTime,
        endTimeOverride: endTime,
        mutationSummary:
          "withdrawnReferenceInput: L2 tx references UTxO withdrawn in same block",
      });
    },
  };

  const fabricatedDeposit: AdversarialScenario = {
    id: `block-fabricated-deposit-${seeds.fabricatedDeposit.toString()}`,
    label: "Block: fabricatedDeposit (ghost or mutated L2 recipient deposit)",
    seed: seeds.fabricatedDeposit,
    family: "fabricatedDeposit",
    direction: "block",
    expectedCategories: ["fabricatedDeposit"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seeds.fabricatedDeposit);
      const world = createFuzzWorld(rng);
      const lovelace = rng.bigintBetween(2_000_000n, 8_000_000n);
      if (rng.int(2) === 0) {
        const minted = await ctx.mintDeposit({
          l2Address: world.primaryKey.addressBech32,
          lovelace,
        });
        const mutatedEvent: SDK.DepositEvent = {
          id: minted.order.event.id,
          info: {
            ...minted.order.event.info,
            l2_address: world.secondaryKey.addressData,
          },
        };
        const { startTime, endTime } = await computeBlockWindow(ctx, [
          minted.inclusionTimeMs,
        ]);
        return assembleAdversarialBlocks({
          ctx,
          world,
          events: [
            {
              kind: "deposit",
              depositId: mutatedEvent.id,
              depositEvent: mutatedEvent,
              outRef: minted.outRefCbor,
              output: makeOutput(lovelace, world.secondaryKey.addressBytes),
            },
          ],
          startTimeOverride: startTime,
          endTimeOverride: endTime,
          mutationSummary:
            "fabricatedDeposit: mutated L2 recipient address on real L1 deposit",
        });
      }
      const fakeId: SDK.OutputReference = {
        transactionId: rng.hex(32),
        outputIndex: 0n,
      };
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "deposit",
            depositId: fakeId,
            depositEvent: {
              id: fakeId,
              info: {
                l2_address: world.primaryKey.addressData,
                l2_network_id: 0n,
                l2_datum: null,
              },
            },
            outRef: encodeMidgardSpendInputItem({
              txId: Buffer.from(fakeId.transactionId, "hex"),
              outputIndex: 0,
            }),
            output: makeOutput(lovelace, world.primaryKey.addressBytes),
          },
        ],
        mutationSummary: `fabricatedDeposit: ghost deposit ${fakeId.transactionId.slice(0, 12)}#0 absent from L1`,
      });
    },
  };

  const fabricatedWithdrawal: AdversarialScenario = {
    id: `block-fabricated-withdrawal-${seeds.fabricatedWithdrawal.toString()}`,
    label:
      "Block: fabricatedWithdrawal (ghost or mutated L1 recipient withdrawal)",
    seed: seeds.fabricatedWithdrawal,
    family: "fabricatedWithdrawal",
    direction: "block",
    expectedCategories: ["fabricatedWithdrawal"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(seeds.fabricatedWithdrawal);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const l2OutRef = entryOutRef(target.outRef);
      const lovelace = entryLovelace(target.output);
      if (rng.int(2) === 0) {
        const minted = await ctx.mintWithdrawal({
          l2OutRef,
          l2OwnerKey: world.primaryKey.privateKey,
          l2Value: lovelace,
          l1Address: world.primaryKey.addressData,
          corruptSignature: true,
        });
        const mutatedEvent: SDK.WithdrawalEvent = {
          id: minted.order.event.id,
          info: {
            ...minted.order.event.info,
            body: {
              ...minted.order.event.info.body,
              l1_address: world.secondaryKey.addressData,
            },
            validity: "IncorrectWithdrawalSignature",
          },
        };
        const { startTime, endTime } = await computeBlockWindow(ctx, [
          minted.inclusionTimeMs,
        ]);
        return assembleAdversarialBlocks({
          ctx,
          world,
          events: [
            {
              kind: "withdrawal",
              withdrawalId: mutatedEvent.id,
              withdrawalEvent: mutatedEvent,
              outRef: target.outRef,
              applyToLedger: false,
            },
          ],
          startTimeOverride: startTime,
          endTimeOverride: endTime,
          mutationSummary:
            "fabricatedWithdrawal: mutated L1 payout address on real L1 withdrawal",
        });
      }
      const fakeId: SDK.OutputReference = {
        transactionId: rng.hex(32),
        outputIndex: 0n,
      };
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "withdrawal",
            withdrawalId: fakeId,
            withdrawalEvent: {
              id: fakeId,
              info: {
                body: {
                  l2_outref: l2OutRef,
                  l2_owner: world.primaryKey.keyHashHex,
                  l2_value: new Map([["", new Map([["", lovelace]])]]),
                  l1_address: world.primaryKey.addressData,
                  l1_datum: "NoDatum",
                },
                signature: [rng.hex(32), rng.hex(64)],
                validity: "IncorrectWithdrawalSignature",
              },
            },
            outRef: target.outRef,
            applyToLedger: false,
          },
        ],
        mutationSummary: `fabricatedWithdrawal: ghost withdrawal ${fakeId.transactionId.slice(0, 12)}#0 absent from L1`,
      });
    },
  };

  return Object.freeze([
    doubleWithdraw,
    withdrawalMistag,
    withdrawnInput,
    withdrawnReferenceInput,
    fabricatedDeposit,
    fabricatedWithdrawal,
  ]);
};
