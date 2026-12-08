import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  ledgerTipBackdatedValidFromMs,
  SUBMIT_SLOT_VALIDITY_BUFFER,
} from "@al-ft/midgard-core/ogmios-slot";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDK from "@al-ft/midgard-sdk/users";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type IntentJournal,
  unjournaledSubmission,
} from "../services/intent-journal.js";
import { observedLedgerTip } from "./ledger-tip-lower-bound.js";
import {
  TxConfirmError,
  TxSignError,
  TxSubmitError,
} from "./utils.await-required-output-visibility.js";
import { handleSignSubmit } from "./utils.await-submitted-transaction-confirmation.js";
import { TxExpiredError } from "./utils.tx-expiry.js";
import { readSelectedWalletViewInputs } from "./utils.wallet-view.js";

export {
  __reservePayoutTest,
  type AbsorbConfirmedDepositConfig,
  type AbsorbDepositsBatchConfig,
  type AbsorbDepositsBatchItem,
  type AbsorbDepositsBatchLayout,
  assetsToValue,
  buildAbsorbConfirmedDepositToReserveTxProgram,
  buildAbsorbDepositsBatchTxProgram,
  buildConsolidateReserveTxProgram,
  buildRefundInvalidWithdrawalTxProgram,
  buildSettleWithdrawalsBatchTxProgram,
  buildSettleWithdrawalTxProgram,
  type BuiltReservePayoutTx,
  type ConsolidateReserveConfig,
  type ConsolidateReserveLayout,
  planReserveConsolidation,
  type RefundInvalidWithdrawalConfig,
  type ReservePayoutReferenceScripts,
  ReservePayoutTxError,
  selectReserveFundingInputs,
  type SettleWithdrawalBatchItem,
  type SettleWithdrawalConfig,
  type SettleWithdrawalsBatchConfig,
  type SettleWithdrawalsBatchLayout,
  valueToAssets,
} from "@al-ft/midgard-sdk/users";

type ReservePayoutSubmitError =
  | SDK.ReservePayoutTxError
  | SDKCore.HubOracleError
  | SDKCore.LucidError
  | SDKCore.Bech32DeserializationError
  | SDKStateQueue.StateQueueError
  | TxSubmitError
  | TxConfirmError
  | TxExpiredError
  | TxSignError;

type ReservePayoutStep =
  | "absorb_deposit"
  | "settle_withdrawal"
  | "consolidate_reserve";

const fundedFromView = <C extends { readonly walletInputs?: readonly UTxO[] }>(
  lucid: LucidEvolution,
  config: C,
  step: ReservePayoutStep,
): Effect.Effect<C, SDK.ReservePayoutTxError, IntentJournal> =>
  readSelectedWalletViewInputs(lucid, `the reserve ${step} step`).pipe(
    Effect.mapError(
      (cause) =>
        new SDK.ReservePayoutTxError({
          message: `Failed to read the wallet view to fund the reserve ${step} step: ${cause.message}`,
          cause,
        }),
    ),
    Effect.map((walletInputs) => ({ ...config, walletInputs })),
  );

export const retirementClockAtTip = <C extends { readonly nowMs?: number }>(
  lucid: LucidEvolution,
  config: C,
): Effect.Effect<C, SDK.ReservePayoutTxError> =>
  config.nowMs !== undefined
    ? Effect.succeed(config)
    : observedLedgerTip(lucid).pipe(
        Effect.mapError(
          (cause) =>
            new SDK.ReservePayoutTxError({
              message: `The history retirement needs the observed L1 ledger tip: ${formatUnknownError(cause)}`,
              cause,
            }),
        ),
        Effect.map((tip) => ({
          ...config,
          nowMs: ledgerTipBackdatedValidFromMs({
            lucid,
            submitSlotSnapshot: tip,
            backdateMs: SUBMIT_SLOT_VALIDITY_BUFFER * tip.slotLengthMs,
          }),
        })),
      );

export const submitAbsorbConfirmedDepositToReserveProgram = (
  lucid: LucidEvolution,
  contracts: SDKCore.MidgardValidators,
  config: SDK.AbsorbConfirmedDepositConfig,
): Effect.Effect<string, ReservePayoutSubmitError, IntentJournal> =>
  Effect.gen(function* () {
    const built = yield* SDK.buildAbsorbConfirmedDepositToReserveTxProgram(
      lucid,
      contracts,
      yield* fundedFromView(
        lucid,
        yield* retirementClockAtTip(lucid, config),
        "absorb_deposit",
      ),
    );
    return yield* handleSignSubmit(
      lucid,
      built.tx,
      unjournaledSubmission(
        "no_follower",
        `absorb_deposit:${config.deposit.idCbor.toString("hex")}`,
      ),
      {
        requiredOutputIndexes: [
          Number(built.layout.consolidatedReserveOutputIndex),
        ],
      },
    );
  });

export const submitSettleWithdrawalProgram = (
  lucid: LucidEvolution,
  contracts: SDKCore.MidgardValidators,
  config: SDK.SettleWithdrawalConfig,
): Effect.Effect<string, ReservePayoutSubmitError, IntentJournal> =>
  Effect.gen(function* () {
    const built = yield* SDK.buildSettleWithdrawalTxProgram(
      lucid,
      contracts,
      yield* fundedFromView(
        lucid,
        yield* retirementClockAtTip(lucid, config),
        "settle_withdrawal",
      ),
    );
    return yield* handleSignSubmit(
      lucid,
      built.tx,
      unjournaledSubmission(
        "no_follower",
        `settle_withdrawal:${config.withdrawal.idCbor.toString("hex")}`,
      ),
      {
        requiredOutputIndexes: built.layout.fundsOutputIndices.map(Number),
      },
    );
  });

export const submitRefundInvalidWithdrawalProgram = (
  lucid: LucidEvolution,
  contracts: SDKCore.MidgardValidators,
  config: SDK.RefundInvalidWithdrawalConfig,
): Effect.Effect<string, ReservePayoutSubmitError, IntentJournal> =>
  Effect.gen(function* () {
    const built = yield* SDK.buildRefundInvalidWithdrawalTxProgram(
      lucid,
      contracts,
      yield* fundedFromView(
        lucid,
        yield* retirementClockAtTip(lucid, config),
        "settle_withdrawal",
      ),
    );
    return yield* handleSignSubmit(
      lucid,
      built.tx,
      unjournaledSubmission(
        "no_follower",
        `refund_invalid_withdrawal:${config.withdrawal.idCbor.toString("hex")}`,
      ),
      {
        requiredOutputIndexes: built.layout.fundsOutputIndices.map(Number),
      },
    );
  });

export const submitConsolidateReserveProgram = (
  lucid: LucidEvolution,
  contracts: SDKCore.MidgardValidators,
  config: SDK.ConsolidateReserveConfig,
): Effect.Effect<string, ReservePayoutSubmitError, IntentJournal> =>
  Effect.gen(function* () {
    const built = yield* SDK.buildConsolidateReserveTxProgram(
      lucid,
      contracts,
      yield* fundedFromView(lucid, config, "consolidate_reserve"),
    );
    return yield* handleSignSubmit(
      lucid,
      built.tx,
      unjournaledSubmission(
        "no_follower",
        `consolidate_reserve:${built.tx.toHash()}`,
      ),
      {
        requiredOutputIndexes: built.layout.reserveOutputIndices.map(Number),
      },
    );
  });
