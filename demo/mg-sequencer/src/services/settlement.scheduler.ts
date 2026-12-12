import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import type { PendingTransaction } from "@al-ft/midgard-l1-follower/mempool";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  type Assets,
  Data as LucidData,
  type LucidEvolution,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { WithdrawalSettlementProofResolution } from "../commands/event-settlement-proof.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { signOverSpentOutputs } from "../transactions/utils.wallet-view.js";
import { IntentJournalWithoutFollower } from "./intent-journal.js";
import {
  type PlannedSettlementAction,
  planNextSettlementAction,
  type ReadyWithdrawalCandidate,
} from "./settlement.planner.js";
import {
  countOwnInFlightSettlementTxs,
  fetchConfirmedRoot,
  readReadyLiveOrders,
  resolveCachedReferenceScripts,
  type SettlementReferenceBundle,
  type SettlementReferenceCache,
} from "./settlement.read.js";
import {
  MAX_IN_FLIGHT_SETTLEMENT_TXS,
  SETTLEMENT_MAX_DEPOSITS_PER_BATCH,
  SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH,
} from "./settlement.types.js";
import { settlementCall } from "./settlement-call.js";

export {
  countOwnInFlightSettlementTxs,
  type SettlementReferenceCache,
} from "./settlement.read.js";

export type SettlementTickProofs = Readonly<{
  resolveWithdrawalProof: (
    eventId: Buffer,
  ) => Effect.Effect<WithdrawalSettlementProofResolution | null, unknown>;
  resolveWithdrawalProofs?: (
    eventIds: readonly Buffer[],
    confirmed: Readonly<{ utxo: UTxO; state: SDKCore.ConfirmedState }>,
  ) => Effect.Effect<
    ReadonlyMap<string, WithdrawalSettlementProofResolution | null>,
    unknown
  >;
}>;

export type SettlementTickEnv = Readonly<{
  lucid: LucidEvolution;
  contracts: SDKCore.MidgardValidators;
  walletAddress: string;
  referenceScriptsAddress: string;
  readPendingTxs: () => Promise<readonly PendingTransaction[]>;
  readNowMs: () => Effect.Effect<number, unknown>;
  proofs: SettlementTickProofs;
  refCache: SettlementReferenceCache;
  maxInFlight?: number;
  coinsPerUtxoByte?: bigint;
}>;

export type SettlementTickOutcome = Readonly<{
  submittedTxHashes: readonly string[];
  inFlightTxs: number;
  readyWithdrawals: number;
  readyDeposits: number;
  lastAction: PlannedSettlementAction["kind"];
}>;

/**
 * Builds the largest prefix of `items` (at least `minSize`) that fits within
 * Cardano's live tx size and Plutus V3 ExUnit limits: tries the full batch
 * first (1-build fast path), then binary-searches `[floor, n - 1]` on failure.
 */
export const buildLargestFittingBatch = <T>(
  items: readonly T[],
  build: (slice: readonly T[]) => Effect.Effect<TxSignBuilder, unknown>,
  minSize = 1,
): Effect.Effect<TxSignBuilder, unknown> =>
  Effect.gen(function* () {
    if (items.length === 0) {
      return yield* Effect.fail(
        new Error("Cannot build empty settlement batch"),
      );
    }
    const floor = Math.max(1, Math.min(minSize, items.length));
    const fullAttempt = yield* Effect.either(build(items));
    if (fullAttempt._tag === "Right") return fullAttempt.right;
    if (items.length === floor) return yield* Effect.fail(fullAttempt.left);

    let lo = floor;
    let hi = items.length - 1;
    let best: TxSignBuilder | undefined;
    let lastError: unknown = fullAttempt.left;

    while (lo <= hi) {
      const mid = Math.floor((lo + hi) / 2);
      const attempt = yield* Effect.either(build(items.slice(0, mid)));
      if (attempt._tag === "Right") {
        best = attempt.right;
        lo = mid + 1;
      } else {
        lastError = attempt.left;
        hi = mid - 1;
      }
    }
    if (best !== undefined) return best;
    return yield* Effect.fail(lastError);
  });

const buildActionTx = (
  env: SettlementTickEnv,
  action: Exclude<PlannedSettlementAction, { readonly kind: "idle" }>,
  refs: SettlementReferenceBundle,
  confirmedRefInput: UTxO,
  reserveUtxos: readonly UTxO[],
  walletInputs: readonly UTxO[],
  nowMs: number,
  coinsPerUtxoByte: bigint,
): Effect.Effect<TxSignBuilder | null, unknown> =>
  Effect.gen(function* () {
    if (action.kind === "consolidate_reserve") {
      return yield* buildLargestFittingBatch(
        action.inputs,
        (slice) =>
          SDKUsers.buildConsolidateReserveTxProgram(env.lucid, env.contracts, {
            reserveInputs: slice,
            reserveOutputs:
              slice.length === action.inputs.length
                ? action.outputs
                : [
                    SDKUsers.compactedReserveOutput(slice, coinsPerUtxoByte)
                      .output,
                  ],
            referenceScripts: refs.reserve,
            walletInputs,
          }).pipe(Effect.map((built) => built.tx)),
        action.reason === "overpacked_split" ? action.inputs.length : 2,
      );
    }

    if (action.kind === "settle_withdrawals") {
      const allBatchItems: SDKUsers.SettleWithdrawalBatchItem[] =
        action.items.map((item) =>
          item.kind === "direct_payout"
            ? {
                kind: "direct_payout",
                withdrawal: item.withdrawal,
                blockProof: item.blockProof,
                membershipProof: item.membershipProof,
              }
            : {
                kind: "refund_invalid",
                withdrawal: item.withdrawal,
                blockProof: item.blockProof,
                membershipProof: item.membershipProof,
                validityOverride: item.validityOverride!,
              },
        );
      let spendableReserve: readonly UTxO[] | undefined;
      return yield* buildLargestFittingBatch(action.items, (slice) => {
        let reserve:
          | Readonly<{
              reserveInputs: readonly UTxO[];
              reserveChangeOutputs: readonly Assets[];
            }>
          | undefined;
        if (slice.length === action.items.length) {
          if (action.reserveInputs.length > 0) {
            reserve = {
              reserveInputs: action.reserveInputs,
              reserveChangeOutputs: action.reserveChangeOutputs,
            };
          }
        } else {
          const sliceDeficit = SDKUsers.normalizeAssets(
            slice.reduce<Assets>(
              (acc, item) => SDKUsers.addAssets(acc, item.deficit),
              {},
            ),
          );
          if (SDKUsers.hasNonZeroAssetQuantity(sliceDeficit)) {
            spendableReserve ??= reserveUtxos.filter(
              (u) => SDKUsers.reserveInputShapeRejection(u) === undefined,
            );
            const sel = SDKUsers.selectReserveFundingInputs(
              spendableReserve,
              sliceDeficit,
              coinsPerUtxoByte,
            );
            if (!sel.ok) return Effect.fail(new Error(sel.reason));
            reserve = {
              reserveInputs: sel.inputs,
              reserveChangeOutputs: sel.changeOutputs,
            };
          }
        }
        return SDKUsers.buildSettleWithdrawalsBatchTxProgram(
          env.lucid,
          env.contracts,
          {
            items: allBatchItems.slice(0, slice.length),
            confirmedRefInput,
            ...reserve,
            referenceScripts: refs.withdrawal,
            walletInputs,
            nowMs,
          },
        ).pipe(Effect.map((built) => built.tx));
      });
    }

    // Tier 1 Zero-MPF Deposit Absorption: no deposit MPF proof or settlement UTxO needed.
    if (action.deposits.length === 0) return null;
    return yield* buildLargestFittingBatch(action.deposits, (slice) =>
      SDKUsers.buildAbsorbDepositsBatchTxProgram(env.lucid, env.contracts, {
        deposits: slice,
        confirmedRefInput,
        referenceScripts: refs.deposit,
        walletInputs,
        nowMs,
      }).pipe(Effect.map((built) => built.tx)),
    );
  });

/**
 * Stateless mempool-overlay settlement tick.
 * Derives all work from L1 chain + mempool overlay + confirmed event proofs,
 * and chains up to `MAX_IN_FLIGHT_SETTLEMENT_TXS` (default 4) txs per tick.
 */
export const settlementTick = (
  env: SettlementTickEnv,
): Effect.Effect<SettlementTickOutcome, unknown> =>
  Effect.gen(function* () {
    const maxInFlight = env.maxInFlight ?? MAX_IN_FLIGHT_SETTLEMENT_TXS;
    const coinsPerUtxoByte =
      env.coinsPerUtxoByte ?? BigInt(MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte);
    const history = SDKUsers.requireEventHistoryContracts(env.contracts);
    const submittedTxHashes: string[] = [];
    let lastAction: PlannedSettlementAction["kind"] = "idle";
    let readyWithdrawalsCount = 0;
    let readyDepositsCount = 0;

    let pendingTxs = yield* settlementCall("read mempool at tip", () =>
      env.readPendingTxs(),
    );
    let inFlight = countOwnInFlightSettlementTxs(pendingTxs, env.walletAddress);
    // Tick-local memo keyed by ConfirmedState.mmrRoot so chaining iterations
    // 2..N reuse unchanged proofs while never serving stale MMR witnesses if a
    // merge lands mid-tick.
    const withdrawalProofCache = new Map<
      string,
      WithdrawalSettlementProofResolution | null
    >();
    let cachedMmrRoot: string | undefined;

    while (inFlight < maxInFlight && submittedTxHashes.length < maxInFlight) {
      const confirmed = yield* fetchConfirmedRoot(env.lucid, env.contracts);
      if (cachedMmrRoot !== confirmed.state.mmrRoot) {
        withdrawalProofCache.clear();
        cachedMmrRoot = confirmed.state.mmrRoot;
      }
      const nowMs = yield* env.readNowMs();
      const nowBig = BigInt(nowMs);

      const [liveWithdrawals, liveDeposits, reserveUtxos] =
        yield* settlementCall("read overlaid settlement state", () =>
          Promise.all([
            readReadyLiveOrders(
              env.lucid,
              history.withdrawal,
              "Withdrawal",
              confirmed.endTime,
              nowBig,
            ),
            readReadyLiveOrders(
              env.lucid,
              history.deposit,
              "Deposit",
              confirmed.endTime,
              nowBig,
            ),
            env.lucid.utxosAt(env.contracts.reserve.spendingScriptAddress),
          ]),
        );

      readyDepositsCount = liveDeposits.length;

      const orderedLiveWithdrawals = [...liveWithdrawals].sort((a, b) => {
        const dt = a.facts.inclusion_time - b.facts.inclusion_time;
        if (dt !== 0n) return dt < 0n ? -1 : 1;
        return a.assetName < b.assetName
          ? -1
          : a.assetName > b.assetName
            ? 1
            : 0;
      });
      const readyWithdrawals: ReadyWithdrawalCandidate[] = [];
      for (
        let offset = 0;
        offset < orderedLiveWithdrawals.length &&
        readyWithdrawals.length < SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH * 2;
        offset += SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH * 2
      ) {
        const window = orderedLiveWithdrawals.slice(
          offset,
          offset + SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH * 2,
        );
        if (env.proofs.resolveWithdrawalProofs !== undefined) {
          const uncached = window.filter(
            (w) => !withdrawalProofCache.has(w.idCbor.toString("hex")),
          );
          if (uncached.length > 0) {
            const batch = yield* env.proofs.resolveWithdrawalProofs(
              uncached.map((w) => w.idCbor),
              confirmed,
            );
            for (const w of uncached) {
              const key = w.idCbor.toString("hex");
              withdrawalProofCache.set(key, batch.get(key) ?? null);
            }
          }
        }
        for (const withdrawal of window) {
          if (
            readyWithdrawals.length >=
            SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH * 2
          ) {
            break;
          }
          const cacheKey = withdrawal.idCbor.toString("hex");
          let proof = withdrawalProofCache.get(cacheKey);
          if (proof === undefined && !withdrawalProofCache.has(cacheKey)) {
            proof = yield* env.proofs.resolveWithdrawalProof(withdrawal.idCbor);
            withdrawalProofCache.set(cacheKey, proof);
          }
          if (!proof || proof.validity === null) continue;
          if (proof.validity === WithdrawalsDB.Validity.WithdrawalIsValid) {
            const target = SDKUsers.valueToAssets(
              withdrawal.event.info.body.l2_value,
            );
            readyWithdrawals.push({
              withdrawal,
              kind: "direct_payout",
              blockProof: proof.blockProof,
              membershipProof: proof.proof,
              deficit: SDKUsers.normalizeAssets(
                SDKUsers.subtractAssets(target, withdrawal.originalAssets),
              ),
            });
          } else {
            const infoBuf =
              proof.entry[WithdrawalsDB.Columns.SETTLEMENT_EVENT_INFO];
            if (infoBuf === null) continue;
            const validityOverride = LucidData.from(
              plutusConstrFieldCbor(infoBuf.toString("hex"), [2]),
              SDKCore.WithdrawalValidity,
            );
            if (validityOverride === "WithdrawalIsValid") continue;
            readyWithdrawals.push({
              withdrawal,
              kind: "refund_invalid",
              validityOverride,
              blockProof: proof.blockProof,
              membershipProof: proof.proof,
              deficit: {},
            });
          }
        }
      }
      readyWithdrawalsCount = readyWithdrawals.length;

      const action = planNextSettlementAction({
        readyWithdrawals,
        liveReadyDeposits: liveDeposits,
        reserveUtxos,
        coinsPerUtxoByte,
        maxWithdrawalsPerBatch: SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH,
        maxDepositsPerBatch: SETTLEMENT_MAX_DEPOSITS_PER_BATCH,
      });
      lastAction = action.kind;
      if (action.kind === "idle") break;

      const [refs, walletUtxos] = yield* Effect.all([
        resolveCachedReferenceScripts(
          env.lucid,
          env.contracts,
          env.referenceScriptsAddress,
          env.refCache,
        ),
        settlementCall("read settlement wallet UTxOs", () =>
          env.lucid.utxosAt(env.walletAddress),
        ),
      ]);
      const builtTx = yield* buildActionTx(
        env,
        action,
        refs,
        confirmed.utxo,
        reserveUtxos,
        walletUtxos,
        nowMs,
        coinsPerUtxoByte,
      ).pipe(
        Effect.catchAll((error) => {
          env.refCache.refs = undefined;
          return Effect.fail(error);
        }),
      );
      if (builtTx === null) break;

      const signed = yield* signOverSpentOutputs(
        env.lucid,
        builtTx,
        walletUtxos,
      ).pipe(
        Effect.provide(IntentJournalWithoutFollower),
        Effect.flatMap((witnessed) =>
          settlementCall("sign settlement transaction", () =>
            witnessed.complete(),
          ),
        ),
      );
      const txHash = yield* settlementCall(
        "submit settlement transaction",
        () => signed.submit(),
      );
      submittedTxHashes.push(txHash);

      pendingTxs = yield* settlementCall("refresh mempool at tip", () =>
        env.readPendingTxs(),
      );
      inFlight = countOwnInFlightSettlementTxs(pendingTxs, env.walletAddress);
    }

    return {
      submittedTxHashes,
      inFlightTxs: inFlight,
      readyWithdrawals: readyWithdrawalsCount,
      readyDeposits: readyDepositsCount,
      lastAction,
    };
  });
