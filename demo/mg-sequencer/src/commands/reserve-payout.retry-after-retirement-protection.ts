import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  alignedUnixTimeStrictlyAfter,
  SUBMIT_SLOT_LENGTH_MS,
} from "@al-ft/midgard-core/ogmios-slot";
import { outRefLabel } from "@al-ft/midgard-core/out-ref";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { mergeReferenceScripts } from "@al-ft/midgard-sdk/users";
import {
  Data as LucidData,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Clock, Effect } from "effect";

import { inFollowerSnapshot } from "../database/follower-schema.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { eventOrderOrPrunedByIdIn } from "../l1-events/event-by-id.js";
import { Database } from "../services/index.js";
import type { IntentJournal } from "../services/intent-journal.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { awaitLedgerTipAtLowerBound } from "../transactions/ledger-tip-lower-bound.js";
import {
  fetchReferenceScriptUtxosProgram,
  type ReferenceScriptTarget,
} from "../transactions/reference-scripts.js";
import { alignUnixTimeMsToSlotBoundary } from "../transactions/register-active-operator/clock.js";
import {
  type ReservePayoutReferenceScripts,
  submitAbsorbConfirmedDepositToReserveProgram,
  submitConsolidateReserveProgram,
  submitRefundInvalidWithdrawalProgram,
  submitSettleWithdrawalProgram,
} from "../transactions/reserve-payout.js";
import { parseEventId } from "./command-utils.js";
import {
  type EventSettlementProofResolution,
  resolveEventSettlementProofProgram,
} from "./event-settlement-proof.js";

export type EventIdConfig = {
  readonly eventId: string;
};

export type PayoutCommandResult = {
  readonly txHash: string;
  readonly eventId: string;
  readonly details: Record<string, unknown>;
};

const slotBoundaryAtOrAfter = (
  lucid: LucidEvolution,
  unixTimeMs: bigint,
): bigint => {
  const aligned = alignUnixTimeMsToSlotBoundary(lucid, unixTimeMs);
  return aligned >= unixTimeMs
    ? aligned
    : BigInt(alignedUnixTimeStrictlyAfter(lucid, Number(unixTimeMs)));
};

export const retryAfterRetirementProtection = <A, E, R>(
  lucid: LucidEvolution,
  retirement: Effect.Effect<A, E, R>,
): Effect.Effect<A, E | Error, R> => {
  const protection = (
    error: E,
  ): SDKUsers.HistoryRetirementProtectedError | undefined =>
    error instanceof SDKUsers.ReservePayoutTxError &&
    error.cause instanceof SDKUsers.HistoryRetirementProtectedError
      ? error.cause
      : undefined;
  const stillProtected = (until: bigint, cause: unknown) =>
    new Error(
      `History retirement is still protected; protected_until=${until.toString()}`,
      { cause },
    );
  return retirement.pipe(
    Effect.catchIf(
      (error) => protection(error) !== undefined,
      (error) =>
        Effect.gen(function* () {
          const { protectedUntilMs, protectionDurationMs } = protection(error)!;
          const waitMs =
            Number(protectedUntilMs) +
            SUBMIT_SLOT_LENGTH_MS -
            (yield* Clock.currentTimeMillis);
          const maxWaitMs =
            Number(SDK.MAX_VALIDITY_RANGE_LENGTH_MS + protectionDurationMs) +
            SUBMIT_SLOT_LENGTH_MS;
          if (waitMs > maxWaitMs)
            return yield* Effect.fail(stillProtected(protectedUntilMs, error));
          yield* Effect.logInfo(
            `History retirement is protected until ${protectedUntilMs.toString()}; waiting for the L1 ledger tip to pass it before rebuilding`,
          );
          yield* Effect.mapError(
            awaitLedgerTipAtLowerBound(
              lucid,
              slotBoundaryAtOrAfter(lucid, protectedUntilMs),
              "history retirement",
            ),
            (cause) =>
              new Error(
                `History retirement needs the observed L1 ledger tip to pass protected_until=${protectedUntilMs.toString()}: ${formatUnknownError(cause)}`,
                { cause },
              ),
          );
          return yield* retirement.pipe(
            Effect.catchIf(
              (retry) => protection(retry) !== undefined,
              (retry) =>
                Effect.fail(
                  stillProtected(protection(retry)!.protectedUntilMs, retry),
                ),
            ),
          );
        }),
    ),
  );
};

export const submitAbsorbAfterProtectionProgram = (
  ...submission: Parameters<typeof submitAbsorbConfirmedDepositToReserveProgram>
) =>
  retryAfterRetirementProtection(
    submission[0],
    submitAbsorbConfirmedDepositToReserveProgram(...submission),
  );

export const submitSettleWithdrawalAfterProtectionProgram = (
  ...submission: Parameters<typeof submitSettleWithdrawalProgram>
) =>
  retryAfterRetirementProtection(
    submission[0],
    submitSettleWithdrawalProgram(...submission),
  );

export const submitRefundInvalidWithdrawalAfterProtectionProgram = (
  ...submission: Parameters<typeof submitRefundInvalidWithdrawalProgram>
) =>
  retryAfterRetirementProtection(
    submission[0],
    submitRefundInvalidWithdrawalProgram(...submission),
  );

const fetchReferenceScripts = (
  targets: readonly ReferenceScriptTarget[],
): Effect.Effect<
  ReservePayoutReferenceScripts,
  SDKStateQueue.StateQueueError,
  Lucid | MidgardContracts
> =>
  Effect.gen(function* () {
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const resolved = yield* fetchReferenceScriptUtxosProgram(
      lucidService.api,
      lucidService.referenceScriptsAddress,
      targets,
      contracts.referenceScriptAuth,
    );
    return mergeReferenceScripts(undefined, resolved);
  });

const readEventOrderById = (
  kind: "deposit" | "withdrawal",
  eventId: Buffer,
): Effect.Effect<
  Readonly<{ order: UTxO; retained: readonly UTxO[] }>,
  Error,
  Database | MidgardContracts
> =>
  Effect.gen(function* () {
    const contracts = yield* MidgardContracts;
    const policyId =
      SDKUsers.requireEventHistoryContracts(contracts)[kind].list.policyId;
    const read = yield* inFollowerSnapshot((tx) =>
      eventOrderOrPrunedByIdIn(tx, { kind, policyId }, eventId),
    ).pipe(
      Effect.mapError(
        (cause) =>
          new Error(`The ${kind} event projection is unreadable`, { cause }),
      ),
    );
    const label = `${kind === "deposit" ? "Deposit" : "Withdrawal"} UTxO for event ${eventId.toString("hex")}`;
    if (read.kind === "absent")
      return yield* Effect.fail(
        new Error(`${label} is not live at the follower's tip.`),
      );
    if (read.kind === "pruned")
      return yield* Effect.fail(
        new Error(
          `${label} was retired more than k deep; the follower keeps only its key.`,
        ),
      );
    if (read.kind === "retired")
      return yield* Effect.fail(
        new Error(
          `${label} was retired by ${read.retirement.txHash.toString("hex")} (depth ${read.retirement.depth.toString()}).`,
        ),
      );
    if (read.kind === "unavailable")
      return yield* Effect.fail(
        new Error(`${label} is unreadable: ${read.detail}.`),
      );
    return read;
  });

const eventDeployment = (
  contracts: SDK.MidgardValidators,
  kind: "deposit" | "withdrawal",
) =>
  SDKUsers.eventHistoryDeploymentFromContracts(
    SDKUsers.requireEventHistoryContracts(contracts)[kind],
  );

const fetchDepositUtxoByEventId = (
  eventId: Buffer,
): Effect.Effect<
  SDKUsers.DepositUTxO,
  SDK.LucidError | Error,
  Database | MidgardContracts
> =>
  Effect.gen(function* () {
    const contracts = yield* MidgardContracts;
    const { order, retained } = yield* readEventOrderById("deposit", eventId);
    return yield* SDKUsers.orderToDepositUTxO(
      order,
      retained,
      eventDeployment(contracts, "deposit"),
    );
  });

const fetchWithdrawalUtxoByEventId = (
  eventId: Buffer,
): Effect.Effect<
  SDKUsers.WithdrawalUTxO,
  SDK.LucidError | Error,
  Database | MidgardContracts
> =>
  Effect.gen(function* () {
    const contracts = yield* MidgardContracts;
    const { order, retained } = yield* readEventOrderById(
      "withdrawal",
      eventId,
    );
    return yield* SDKUsers.orderToWithdrawalUTxO(
      order,
      retained,
      eventDeployment(contracts, "withdrawal"),
    );
  });

const requireResolution = <Kind extends EventSettlementProofResolution["kind"]>(
  resolution: EventSettlementProofResolution,
  kind: Kind,
): Extract<EventSettlementProofResolution, { readonly kind: Kind }> => {
  if (resolution.kind !== kind) {
    throw new Error(`Expected ${kind} event settlement proof resolution.`);
  }
  return resolution as Extract<
    EventSettlementProofResolution,
    { readonly kind: Kind }
  >;
};

export const absorbConfirmedDepositToReserveProgram = (
  config: EventIdConfig,
): Effect.Effect<
  PayoutCommandResult,
  unknown,
  Database | Lucid | MidgardContracts | IntentJournal
> =>
  Effect.gen(function* () {
    const eventId = parseEventId(config.eventId, "--deposit-event-id");
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    yield* lucidService.switchToOperatorsMainWallet;
    const resolution = requireResolution(
      yield* resolveEventSettlementProofProgram({
        kind: "deposit",
        eventId,
      }),
      "deposit",
    );
    const deposit = yield* fetchDepositUtxoByEventId(eventId);
    const history = SDKUsers.requireEventHistoryContracts(contracts);
    const refs = yield* fetchReferenceScripts([
      { name: "deposit spending", script: history.deposit.list.spendingScript },
      {
        name: "deposit history retirement",
        script: history.deposit.retirement.withdrawalScript,
      },
    ]);
    const txHash = yield* submitAbsorbAfterProtectionProgram(
      lucidService.api,
      contracts,
      {
        deposit,
        settlementRefInput: resolution.settlementRefInput,
        membershipProof: resolution.proof,
        referenceScripts: refs,
      },
    );
    return {
      txHash,
      eventId: eventId.toString("hex"),
      details: {
        settlementOutRef: outRefLabel(resolution.settlementRefInput),
        depositOutRef: outRefLabel(deposit.utxo),
        depositAssets: deposit.utxo.assets,
      },
    };
  });

export const settleWithdrawalProgram = (
  config: EventIdConfig,
): Effect.Effect<
  PayoutCommandResult,
  unknown,
  Database | Lucid | MidgardContracts | IntentJournal
> =>
  Effect.gen(function* () {
    const eventId = parseEventId(config.eventId, "--withdrawal-event-id");
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    yield* lucidService.switchToOperatorsMainWallet;
    const resolution = requireResolution(
      yield* resolveEventSettlementProofProgram({
        kind: "withdrawal",
        eventId,
      }),
      "withdrawal",
    );
    const withdrawal = yield* fetchWithdrawalUtxoByEventId(eventId);
    const history = SDKUsers.requireEventHistoryContracts(contracts);
    const isValid =
      resolution.validity === WithdrawalsDB.Validity.WithdrawalIsValid;
    const refs = yield* fetchReferenceScripts([
      {
        name: "withdrawal spending",
        script: history.withdrawal.list.spendingScript,
      },
      {
        name: "withdrawal history retirement",
        script: history.withdrawal.retirement.withdrawalScript,
      },
      ...(isValid
        ? [
            {
              name: "reserve spending",
              script: contracts.reserve.spendingScript,
            },
            {
              name: "reserve observer",
              script: contracts.reserve.withdrawalScript,
            },
          ]
        : []),
    ]);
    const invalidValidity = isValid
      ? undefined
      : (() => {
          const infoBuf =
            resolution.entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
          if (infoBuf === null) {
            throw new Error(
              `Invalid withdrawal ${eventId.toString("hex")} is missing settlement_event_info`,
            );
          }
          const decoded = LucidData.from(
            plutusConstrFieldCbor(infoBuf.toString("hex"), [2]),
            SDK.WithdrawalValidity,
          );
          if (decoded === "WithdrawalIsValid") {
            throw new Error(
              `Invalid withdrawal ${eventId.toString("hex")} carries WithdrawalIsValid in settlement_event_info`,
            );
          }
          return decoded;
        })();
    const txHash = isValid
      ? yield* submitSettleWithdrawalAfterProtectionProgram(
          lucidService.api,
          contracts,
          {
            withdrawal,
            settlementRefInput: resolution.settlementRefInput,
            membershipProof: resolution.proof,
            referenceScripts: refs,
          },
        )
      : yield* submitRefundInvalidWithdrawalAfterProtectionProgram(
          lucidService.api,
          contracts,
          {
            withdrawal,
            settlementRefInput: resolution.settlementRefInput,
            membershipProof: resolution.proof,
            validityOverride: invalidValidity!,
            referenceScripts: refs,
          },
        );
    return {
      txHash,
      eventId: eventId.toString("hex"),
      details: {
        kind: isValid ? "direct_payout" : "refund_invalid",
        settlementOutRef: outRefLabel(resolution.settlementRefInput),
        withdrawalOutRef: outRefLabel(withdrawal.utxo),
      },
    };
  });

export const consolidateReserveProgram: Effect.Effect<
  Readonly<{ txHash: string | null; inputCount: number; outputCount: number }>,
  unknown,
  Lucid | MidgardContracts | IntentJournal
> = Effect.gen(function* () {
  const lucidService = yield* Lucid;
  const contracts = yield* MidgardContracts;
  yield* lucidService.switchToOperatorsMainWallet;
  const utxos = yield* Effect.tryPromise({
    try: () =>
      lucidService.api.utxosAt(contracts.reserve.spendingScriptAddress),
    catch: (cause) =>
      new SDK.LucidError({ message: "Failed to fetch reserve UTxOs", cause }),
  });
  const consolidation = SDKUsers.planReserveConsolidation(
    utxos,
    BigInt(MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte),
  );
  if (consolidation === undefined) {
    return { txHash: null, inputCount: 0, outputCount: 0 };
  }
  const refs = yield* fetchReferenceScripts([
    { name: "reserve spending", script: contracts.reserve.spendingScript },
    { name: "reserve observer", script: contracts.reserve.withdrawalScript },
  ]);
  const txHash = yield* submitConsolidateReserveProgram(
    lucidService.api,
    contracts,
    {
      reserveInputs: consolidation.inputs,
      reserveOutputs: consolidation.outputs,
      referenceScripts: refs,
    },
  );
  return {
    txHash,
    inputCount: consolidation.inputs.length,
    outputCount: consolidation.outputs.length,
  };
});
