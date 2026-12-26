import * as CoreCodec from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";
import { Data } from "@lucid-evolution/lucid";

import type { ExtendedRng } from "./adversarial-fuzz.config.js";
import {
  type DifferentialBlockState,
  type DifferentialMutator,
  entryOutRef,
  makePubkeyTxOn,
  type MutableForcedTx,
  safeFeeFor,
  takeEntry,
} from "./adversarial-fuzz.differential.mutators.js";
import { mutateForcedFieldPreimageLength } from "./adversarial-fuzz.mutations-early-tx.js";
import {
  entryValue,
  makeBalancedOutput,
} from "./adversarial-fuzz.tx-helpers.js";
import type {
  AdversarialBuildContext,
  CanonicalLedgerEntry,
} from "./adversarial-fuzz.types.js";
import { countedHexRoot } from "./adversarial-fuzz.world-builder.js";

const FALSE_REASONS: readonly SDK.RejectionReason[] = [
  "FeeBelowMinimum",
  "ValueNotPreserved",
  "NetworkIdMismatch",
  "EmptyInputs",
  { InputNotFound: { source_kind: 0n, input_index: 0n } },
  { OutputBelowMinAda: { output_index: 0n } },
  { OutputNonCanonical: { output_index: 0n } },
  { AddressWitnessSignatureInvalid: { witness_index: 0n } },
  { SpendInputSignerMissing: { input_index: 0n } },
];

const flipByte0 = (hex: string): string =>
  `${(Number.parseInt(hex.slice(0, 2), 16) ^ 0xff).toString(16).padStart(2, "0")}${hex.slice(2)}`;

export const mintDueWithdrawal = async (
  state: DifferentialBlockState,
  ctx: AdversarialBuildContext,
  target: CanonicalLedgerEntry,
  opts: {
    readonly l1Address?: SDK.AddressData;
    readonly commit?: boolean;
    readonly validity?: SDK.WithdrawalValidity;
    readonly applyToLedger?: boolean;
  } = {},
): Promise<void> => {
  const m = await ctx.mintWithdrawal({
    l2OutRef: entryOutRef(target.outRef),
    l2OwnerKey: state.world.primaryKey.privateKey,
    l2Value: entryValue(target).lovelace,
    l1Address: opts.l1Address ?? state.world.primaryKey.addressData,
  });
  state.inclusionTimesMs.push(m.inclusionTimeMs);
  state.dueWithdrawals.push({
    withdrawalId: m.order.event.id,
    withdrawalEvent: m.order.event,
    inclusionTimeMs: m.inclusionTimeMs,
    outRef: target.outRef,
  });
  if (opts.commit !== false) {
    state.withdrawals.push({
      withdrawalId: m.order.event.id,
      withdrawalEvent: m.order.event,
      outRef: target.outRef,
      applyToLedger: opts.applyToLedger ?? true,
      validityOverride: opts.validity ?? "WithdrawalIsValid",
    });
  }
};

export const mintDueDeposit = async (
  state: DifferentialBlockState,
  ctx: AdversarialBuildContext,
  lovelace: bigint,
  commit = true,
): Promise<void> => {
  const dep = await ctx.mintDeposit({
    l2Address: state.world.primaryKey.addressBech32,
    lovelace,
  });
  state.inclusionTimesMs.push(dep.inclusionTimeMs);
  const rec = {
    depositId: dep.order.event.id,
    depositEvent: dep.order.event,
    outRef: dep.outRefCbor,
    output: dep.outputCbor,
  };
  state.dueDeposits.push({ ...rec, inclusionTimeMs: dep.inclusionTimeMs });
  if (commit) state.deposits.push(rec);
};

export const mintDueForced = async (
  state: DifferentialBlockState,
  ctx: AdversarialBuildContext,
  tx: { readonly txId: Buffer; readonly forcedCbor: Buffer },
  verdict: SDK.OperatorVerdict = "ForcedTxValid",
): Promise<MutableForcedTx> => {
  const order = await ctx.mintForcedTxOrder({ submittedTxCbor: tx.forcedCbor });
  state.inclusionTimesMs.push(order.inclusionTimeMs);
  state.dueForcedTxOrders.push({
    txOrderId: order.txOrderId,
    submittedTxCbor: tx.forcedCbor,
    inclusionTimeMs: order.inclusionTimeMs,
  });
  const forced: MutableForcedTx = {
    txOrderId: order.txOrderId,
    txId: tx.txId,
    forcedCbor: tx.forcedCbor,
    verdict,
  };
  state.forcedTxs.push(forced);
  return forced;
};

export const ensureForcedTx = async (
  state: DifferentialBlockState,
  ctx: AdversarialBuildContext,
): Promise<MutableForcedTx> =>
  state.forcedTxs[0] ??
  (await mintDueForced(
    state,
    ctx,
    makePubkeyTxOn(state.world, takeEntry(state.freePubkey, "forced")),
  ));

export const applyBenignFeeShift = (
  state: DifferentialBlockState,
  rng: ExtendedRng,
): string => {
  const idx = state.l2Txs.findIndex(
    (t) => t.kind === "pubkey" && t.entry !== undefined,
  );
  if (idx < 0) throw new Error("Benign fee shift requires a pubkey L2 tx");
  const target = state.l2Txs[idx]!;
  const delta = rng.bigintBetween(1_000n, 150_000n);
  const rebuilt = makePubkeyTxOn(state.world, target.entry!, {
    fee:
      CoreCodec.decodeMidgardNativeTxCanonical(target.txCbor).body.fee + delta,
  });
  state.l2Txs[idx] = {
    ...target,
    txId: rebuilt.txId,
    txCbor: rebuilt.txCbor,
    mutated: true,
  };
  return `benign_fee_shift(+${delta.toString()} lovelace)`;
};

const mut = (
  name: string,
  apply: DifferentialMutator["apply"],
): DifferentialMutator => ({ name, apply });

export const BLOCK_AND_FORCED_MUTATORS: readonly DifferentialMutator[] =
  Object.freeze([
    mut("cbor_corrupt_field_preimage_lengths", async (state, ctx, rng) => {
      await ensureForcedTx(state, ctx);
      const fieldIndex = rng.int(9);
      state.postAssembleHooks.push((a) =>
        mutateForcedFieldPreimageLength({ ...a, fieldIndex }),
      );
      return `forced field_preimage_lengths[${fieldIndex.toString()}] + 1`;
    }),
    mut("blk_double_spend_same_block", async (state) => {
      const target = takeEntry(state.freePubkey, "double-spend");
      const fee = safeFeeFor(state.world);
      const tx1 = makePubkeyTxOn(state.world, target, {
        fee,
        outputs: [
          makeBalancedOutput(target, state.world.primaryKey.addressBytes, fee),
        ],
      });
      const tx2 = makePubkeyTxOn(state.world, target, {
        fee,
        outputs: [
          makeBalancedOutput(
            target,
            state.world.secondaryKey.addressBytes,
            fee,
          ),
        ],
      });
      state.l2Txs.push(
        { txId: tx1.txId, txCbor: tx1.txCbor, kind: "custom", mutated: true },
        { txId: tx2.txId, txCbor: tx2.txCbor, kind: "custom", mutated: true },
      );
      return "same-block double spend";
    }),
    mut("blk_spend_withdrawn_utxo", async (state, ctx) => {
      const target = takeEntry(state.freePubkey, "withdrawn-spend");
      await mintDueWithdrawal(state, ctx, target);
      const spend = makePubkeyTxOn(state.world, target);
      state.l2Txs.push({
        txId: spend.txId,
        txCbor: spend.txCbor,
        kind: "custom",
        mutated: true,
      });
      return "L2 tx spends same-block withdrawn UTxO";
    }),
    mut("blk_double_withdraw", async (state, ctx) => {
      const target = takeEntry(state.freePubkey, "double-withdraw");
      await mintDueWithdrawal(state, ctx, target, {
        l1Address: state.world.primaryKey.addressData,
      });
      await mintDueWithdrawal(state, ctx, target, {
        l1Address: state.world.secondaryKey.addressData,
      });
      return "double withdrawal draining same L2 UTxO";
    }),
    mut("blk_flip_withdrawal_validity", async (state, ctx) => {
      if (state.withdrawals.length > 0) {
        state.withdrawals[0]!.validityOverride = "IncorrectWithdrawalSignature";
        state.withdrawals[0]!.applyToLedger = false;
        return "flipped base withdrawal validity";
      }
      await mintDueWithdrawal(
        state,
        ctx,
        takeEntry(state.freePubkey, "flip-w"),
        {
          validity: "IncorrectWithdrawalSignature",
          applyToLedger: false,
        },
      );
      return "flipped valid L1 withdrawal validity";
    }),
    mut("blk_fabricate_deposit_or_withdrawal", async (state, _ctx, rng) => {
      const fakeId: SDK.OutputReference = {
        transactionId: rng.hex(32),
        outputIndex: 0n,
      };
      if (rng.int(2) === 0) {
        state.deposits.push({
          depositId: fakeId,
          depositEvent: {
            id: fakeId,
            info: {
              l2_address: state.world.primaryKey.addressData,
              l2_network_id: 0n,
              l2_datum: null,
            },
          },
          outRef: CoreCodec.encodeMidgardSpendInputItem({
            txId: Buffer.from(fakeId.transactionId, "hex"),
            outputIndex: 0,
          }),
          output: makeOutput(
            rng.bigintBetween(2_000_000n, 6_000_000n),
            state.world.primaryKey.addressBytes,
          ),
        });
        return "fabricated ghost deposit";
      }
      const target = state.world.pubkeyEntries[0]!;
      state.withdrawals.push({
        withdrawalId: fakeId,
        withdrawalEvent: {
          id: fakeId,
          info: {
            body: {
              l2_outref: entryOutRef(target.outRef),
              l2_owner: state.world.primaryKey.keyHashHex,
              l2_value: new Map([
                ["", new Map([["", entryValue(target).lovelace]])],
              ]),
              l1_address: state.world.primaryKey.addressData,
              l1_datum: "NoDatum",
            },
            signature: [rng.hex(32), rng.hex(64)],
            validity: "IncorrectWithdrawalSignature",
          },
        },
        outRef: target.outRef,
        applyToLedger: false,
      });
      return "fabricated ghost withdrawal";
    }),
    mut("blk_omit_due_deposit_or_withdrawal", async (state, ctx, rng) => {
      if (rng.int(2) === 0) {
        await mintDueDeposit(
          state,
          ctx,
          rng.bigintBetween(2_000_000n, 5_000_000n),
          false,
        );
        return "omitted due L1 deposit";
      }
      await mintDueWithdrawal(
        state,
        ctx,
        takeEntry(state.freePubkey, "omit-w"),
        {
          commit: false,
        },
      );
      return "omitted due L1 withdrawal";
    }),
    mut("blk_corrupt_transition_trace", async (state, _ctx, rng) => {
      const mutateFees = rng.int(2) === 0;
      state.postAssembleHooks.push(async ({ view, header }) => {
        const lastIdx = view.transition_trace.length - 1;
        let newRoot = header.utxosRoot;
        let newFees = header.totalFees;
        const updated = view.transition_trace.map(
          ([k, v], i): [string, string] => {
            if (i !== lastIdx) return [k, v];
            const step = Data.from(v, SDK.TransitionStep);
            const next: SDK.TransitionStep = mutateFees
              ? {
                  ...step,
                  post_fees_collected: step.post_fees_collected + 1_000n,
                }
              : { ...step, post_utxos_root: flipByte0(step.post_utxos_root) };
            newRoot = next.post_utxos_root;
            newFees = next.post_fees_collected;
            return [k, Data.to(next, SDK.TransitionStep)];
          },
        );
        return {
          view: { ...view, transition_trace: updated },
          header: {
            ...header,
            utxosRoot: newRoot,
            totalFees: newFees,
            transitionTraceRoot: await countedHexRoot(
              SDK.ROOT_DOMAINS.transitionTrace,
              updated,
            ),
          },
        };
      });
      return mutateFees
        ? "inflated post_fees_collected"
        : "corrupted post_utxos_root";
    }),
    mut("blk_corrupt_event_to_step", async (state) => {
      state.postAssembleHooks.push(async ({ view, header }) => {
        const updated = view.event_to_step.map(
          ([k, v], i): [string, string] => {
            if (i !== 0) return [k, v];
            const ets = Data.from(v, SDK.EventToStepValue);
            return [
              k,
              Data.to(
                { ...ets, step_index: ets.step_index + 1n },
                SDK.EventToStepValue,
              ),
            ];
          },
        );
        return {
          view: { ...view, event_to_step: updated },
          header: {
            ...header,
            eventToStepRoot: await countedHexRoot(
              SDK.ROOT_DOMAINS.eventToStep,
              updated,
            ),
          },
        };
      });
      return "corrupted event_to_step[0].step_index";
    }),
    mut("blk_l2_tx_mistag_or_forced_verdict", async (state, ctx, rng) => {
      const mode = rng.int(3);
      if (mode === 0) {
        const tx = makePubkeyTxOn(
          state.world,
          takeEntry(state.freePubkey, "mistag"),
          { validity: "TxIsInvalid" },
        );
        state.l2Txs.push({
          txId: tx.txId,
          txCbor: tx.txCbor,
          kind: "custom",
          mutated: true,
          skipReplay: true,
        });
        return "L2 tx tagged TxIsInvalid";
      }
      if (mode === 1) {
        const entry = takeEntry(state.freePubkey, "forced-bad");
        const badTx = makePubkeyTxOn(state.world, entry, {
          fee: 0n,
          outputs: [
            makeBalancedOutput(entry, state.world.primaryKey.addressBytes, 0n),
          ],
        });
        await mintDueForced(state, ctx, badTx, "ForcedTxValid");
        return "underpaid forced tx accepted as ForcedTxValid";
      }
      const forced = await ensureForcedTx(state, ctx);
      const reason = FALSE_REASONS[rng.int(FALSE_REASONS.length)]!;
      forced.verdict = { ForcedTxInvalid: { reason } };
      return `valid forced tx falsely rejected (${SDK.rejectionReasonArmOf(reason)})`;
    }),
  ]);
