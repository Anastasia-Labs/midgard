import { decodeMidgardTxOutput } from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Data } from "@lucid-evolution/lucid";

import { makeExtendedRng } from "./adversarial-fuzz.config.js";
import { buildUserEventBlockScenarios } from "./adversarial-fuzz.mutations-block.events.js";
import type { AdversarialScenario } from "./adversarial-fuzz.types.js";
import {
  assembleAdversarialBlocks,
  countedHexRoot,
  createFuzzWorld,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export {
  buildCompoundScenarios,
  buildHonestRandomScenario,
} from "./adversarial-fuzz.mutations-block.compound.js";

const entryLovelace = (output: Buffer): bigint =>
  decodeMidgardTxOutput(output).value.lovelace;

export const buildBlockLevelScenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => {
  const seedRng = makeExtendedRng(baseSeed);
  const nextSeed = (): number => seedRng.int(0x7fff_ffff);

  const sDoubleSpend = nextSeed();
  const sL2Mistag = nextSeed();
  const sDoubleWithdraw = nextSeed();
  const sWithdrawalMistag = nextSeed();
  const sWithdrawnInput = nextSeed();
  const sWithdrawnRef = nextSeed();
  const sFabDeposit = nextSeed();
  const sFabWithdrawal = nextSeed();
  const sTransition = nextSeed();
  const sDaHashPreimage = nextSeed();

  const doubleSpend: AdversarialScenario = {
    id: `block-double-spend-${sDoubleSpend.toString()}`,
    label: "Block: doubleSpend (two L2 txs spend same predecessor UTxO)",
    seed: sDoubleSpend,
    family: "doubleSpend",
    direction: "block",
    expectedCategories: ["doubleSpend"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(sDoubleSpend);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const lovelace = entryLovelace(target.output);
      const tx1 = makeSignedNativeTx({
        spendInputs: [target.outRef],
        outputs: [makeOutput(lovelace, world.primaryKey.addressBytes)],
        signers: [world.primaryKey.privateKey],
      });
      const tx2 = makeSignedNativeTx({
        spendInputs: [target.outRef],
        outputs: [makeOutput(lovelace, world.secondaryKey.addressBytes)],
        signers: [world.primaryKey.privateKey],
      });
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          { kind: "l2", txId: tx1.txId, txCbor: tx1.txCbor },
          { kind: "l2", txId: tx2.txId, txCbor: tx2.txCbor },
        ],
        mutationSummary: `doubleSpend: tx1=${tx1.txId.toString("hex").slice(0, 12)} and tx2=${tx2.txId.toString("hex").slice(0, 12)} spend same UTxO`,
      });
    },
  };

  const l2TxMistag: AdversarialScenario = {
    id: `block-l2-tx-mistag-${sL2Mistag.toString()}`,
    label:
      "Block: l2TxMistag (normal transactions_root leaf tagged TxIsInvalid)",
    seed: sL2Mistag,
    family: "l2TxMistag",
    direction: "block",
    expectedCategories: ["l2TxMistag"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(sL2Mistag);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const lovelace = entryLovelace(target.output);
      const tx = makeSignedNativeTx({
        spendInputs: [target.outRef],
        outputs: [makeOutput(lovelace, world.secondaryKey.addressBytes)],
        signers: [world.primaryKey.privateKey],
        validity: "TxIsInvalid",
      });
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          { kind: "l2", txId: tx.txId, txCbor: tx.txCbor, skipReplay: true },
        ],
        mutationSummary: `l2TxMistag: normal tx ${tx.txId.toString("hex").slice(0, 12)} committed with validity=TxIsInvalid`,
      });
    },
  };

  const transitionTrace: AdversarialScenario = {
    id: `block-transition-trace-${sTransition.toString()}`,
    label:
      "Block: transitionTrace (wrong post_utxos_root or post_fees_collected)",
    seed: sTransition,
    family: "transitionTrace",
    direction: "block",
    expectedCategories: ["transitionTrace"],
    mode: "watcher_e2e",
    build: async (ctx) => {
      const rng = makeExtendedRng(sTransition);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const lovelace = entryLovelace(target.output);
      const tx = makeSignedNativeTx({
        spendInputs: [target.outRef],
        outputs: [makeOutput(lovelace, world.secondaryKey.addressBytes)],
        fee: 0n,
        signers: [world.primaryKey.privateKey],
      });
      const mutateFees = rng.int(2) === 0;
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [{ kind: "l2", txId: tx.txId, txCbor: tx.txCbor }],
        mutationSummary: mutateFees
          ? "transitionTrace: inflated step post_fees_collected vs tx fee=0"
          : "transitionTrace: stale step post_utxos_root equal to pre_utxos_root",
        mutateAssembled: async ({ view, header }) => {
          const [stepKeyHex, stepValueHex] = view.transition_trace[0]!;
          const step = Data.from(stepValueHex, SDK.TransitionStep);
          const corrupted: SDK.TransitionStep = mutateFees
            ? { ...step, post_fees_collected: 1_000n }
            : { ...step, post_utxos_root: header.prevUtxosRoot };
          const updatedTrace: readonly [string, string][] = [
            [stepKeyHex, Data.to(corrupted, SDK.TransitionStep)],
          ];
          return {
            view: { ...view, transition_trace: updatedTrace },
            header: {
              ...header,
              utxosRoot: mutateFees ? header.utxosRoot : header.prevUtxosRoot,
              totalFees: mutateFees ? 1_000n : header.totalFees,
              transitionTraceRoot: await countedHexRoot(
                SDK.ROOT_DOMAINS.transitionTrace,
                updatedTrace,
              ),
            },
          };
        },
      });
    },
  };

  const daHashPreimage: AdversarialScenario = {
    id: `block-da-hash-preimage-${sDaHashPreimage.toString()}`,
    label:
      "Block: daHashPreimage (miskeyed or malformed transactions_root leaf)",
    seed: sDaHashPreimage,
    family: "daHashPreimage",
    direction: "block",
    expectedCategories: ["daHashPreimage"],
    mode: "da_hash_preimage_raw",
    build: async (ctx) => {
      const rng = makeExtendedRng(sDaHashPreimage);
      const world = createFuzzWorld(rng);
      const target = world.pubkeyEntries[0]!;
      const lovelace = entryLovelace(target.output);
      const tx = makeSignedNativeTx({
        spendInputs: [target.outRef],
        outputs: [makeOutput(lovelace, world.secondaryKey.addressBytes)],
        signers: [world.primaryKey.privateKey],
      });
      const useMalformed = rng.int(2) === 0;
      const wrongKey = rng.hex(32);
      return assembleAdversarialBlocks({
        ctx,
        world,
        events: [
          {
            kind: "l2",
            txId: tx.txId,
            txCbor: tx.txCbor,
            ...(useMalformed
              ? { leafValueHexOverride: "d8799f00ff" }
              : { leafKeyHexOverride: wrongKey }),
          },
        ],
        mutationSummary: useMalformed
          ? "daHashPreimage: malformed Plutus Data leaf committed in transactions_root"
          : `daHashPreimage: leaf miskeyed under ${wrongKey.slice(0, 12)} != derived txId`,
      });
    },
  };

  const userEventScenarios = buildUserEventBlockScenarios({
    doubleWithdraw: sDoubleWithdraw,
    withdrawalMistag: sWithdrawalMistag,
    withdrawnInput: sWithdrawnInput,
    withdrawnReferenceInput: sWithdrawnRef,
    fabricatedDeposit: sFabDeposit,
    fabricatedWithdrawal: sFabWithdrawal,
  });

  return Object.freeze([
    doubleSpend,
    l2TxMistag,
    ...userEventScenarios,
    transitionTrace,
    daHashPreimage,
  ]);
};
