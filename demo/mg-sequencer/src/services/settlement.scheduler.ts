import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import type { PendingTransaction } from "@al-ft/midgard-l1-follower/mempool";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import {
  CML,
  Data as LucidData,
  getAddressDetails,
  type LucidEvolution,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { EventSettlementProofResolution } from "../commands/event-settlement-proof.js";
import * as WithdrawalsDB from "../database/withdrawals.js";
import { signOverSpentOutputs } from "../transactions/utils.wallet-view.js";
import { IntentJournalWithoutFollower } from "./intent-journal.js";
import {
  type PlannedSettlementAction,
  planNextSettlementAction,
  type ReadyWithdrawalCandidate,
} from "./settlement.planner.js";
import {
  fetchConfirmedRoot,
  measureTxBudget,
  readReadyLiveOrders,
  resolveCachedReferenceScripts,
  type SettlementReferenceBundle,
  type SettlementReferenceCache,
} from "./settlement.read.js";
import {
  MAX_IN_FLIGHT_SETTLEMENT_TXS,
  SETTLEMENT_MAX_DEPOSITS_PER_BATCH,
  SETTLEMENT_MAX_WITHDRAWALS_PER_BATCH,
  SETTLEMENT_TX_MEM_LIMIT,
  SETTLEMENT_TX_SIZE_LIMIT_BYTES,
} from "./settlement.types.js";
import { settlementCall } from "./settlement-call.js";

export type { SettlementReferenceCache } from "./settlement.read.js";

export type SettlementTickProofs = Readonly<{
  resolveDepositProof: (
    eventId: Buffer,
  ) => Effect.Effect<
    Extract<
      EventSettlementProofResolution,
      { readonly kind: "deposit" }
    > | null,
    unknown
  >;
  resolveWithdrawalProof: (
    eventId: Buffer,
  ) => Effect.Effect<
    Extract<
      EventSettlementProofResolution,
      { readonly kind: "withdrawal" }
    > | null,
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

const txHasPaymentKeyWitness = (
  witnessSetCbor: string,
  paymentKeyHash: string,
): boolean => {
  if (witnessSetCbor === "") return false;
  let witnessSet: CML.TransactionWitnessSet | undefined;
  let vkeys: CML.VkeywitnessList | undefined;
  try {
    witnessSet = CML.TransactionWitnessSet.from_cbor_hex(witnessSetCbor);
    vkeys = witnessSet.vkeywitnesses();
    if (vkeys === undefined) return false;
    for (let i = 0; i < vkeys.len(); i += 1) {
      const witness = vkeys.get(i);
      const vkey = witness.vkey();
      const hash = vkey.hash();
      const match = hash.to_hex().toLowerCase() === paymentKeyHash;
      hash.free();
      vkey.free();
      witness.free();
      if (match) return true;
    }
    return false;
  } catch {
    return false;
  } finally {
    vkeys?.free();
    witnessSet?.free();
  }
};

/**
 * Counts mempool transactions signed by this settlement wallet's payment key.
 * Relying on the wallet's verified VKey witness (checked by `cardano-node` on
 * mempool admission) makes the count immune to third-party dust payments sent
 * directly to `walletAddress` while accurately counting chained own txs even
 * under a mempool-overlaid UTxO view.
 */
export const countOwnInFlightSettlementTxs = (
  pendingTxs: readonly PendingTransaction[],
  walletAddress: string,
): number => {
  const cred = getAddressDetails(walletAddress).paymentCredential;
  if (cred === undefined || cred.type !== "Key") return 0;
  const paymentKeyHash = cred.hash.toLowerCase();
  let count = 0;
  for (const tx of pendingTxs) {
    if (txHasPaymentKeyWitness(tx.witnessSetCbor, paymentKeyHash)) {
      count += 1;
    }
  }
  return count;
};

export const buildWithDynamicHalving = <T>(
  items: readonly T[],
  build: (slice: readonly T[]) => Effect.Effect<TxSignBuilder, unknown>,
  minSize = 1,
  measure: (
    tx: TxSignBuilder,
  ) => Readonly<{ bytes: number; mem: bigint }> = measureTxBudget,
): Effect.Effect<TxSignBuilder, unknown> =>
  Effect.gen(function* () {
    const floor = Math.min(minSize, items.length);
    let size = items.length;
    for (;;) {
      const slice = items.slice(0, size);
      const attempt = yield* Effect.either(build(slice));
      if (attempt._tag === "Right") {
        if (size === floor) return attempt.right;
        const { bytes, mem } = measure(attempt.right);
        if (
          bytes <= SETTLEMENT_TX_SIZE_LIMIT_BYTES &&
          mem <= SETTLEMENT_TX_MEM_LIMIT
        ) {
          return attempt.right;
        }
        size = Math.max(floor, Math.floor(size / 2));
        continue;
      }
      if (size === floor) return yield* Effect.fail(attempt.left);
      size = Math.max(floor, Math.floor(size / 2));
    }
  });

const buildActionTx = (
  env: SettlementTickEnv,
  action: Exclude<PlannedSettlementAction, { readonly kind: "idle" }>,
  refs: SettlementReferenceBundle,
  confirmedRefInput: UTxO,
  walletInputs: readonly UTxO[],
  nowMs: number,
  coinsPerUtxoByte: bigint,
): Effect.Effect<TxSignBuilder | null, unknown> =>
  Effect.gen(function* () {
    if (action.kind === "consolidate_reserve") {
      return yield* buildWithDynamicHalving(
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
      return yield* buildWithDynamicHalving(action.items, (slice) =>
        Effect.gen(function* () {
          const isFullBatch = slice.length === action.items.length;
          const batchItems: SDKUsers.SettleWithdrawalBatchItem[] = slice.map(
            (item) =>
              item.kind === "direct_payout"
                ? {
                    kind: "direct_payout",
                    withdrawal: item.withdrawal,
                    settlementRefInput: item.settlementRefInput,
                    membershipProof: item.membershipProof,
                  }
                : {
                    kind: "refund_invalid",
                    withdrawal: item.withdrawal,
                    settlementRefInput: item.settlementRefInput,
                    membershipProof: item.membershipProof,
                    validityOverride: item.validityOverride!,
                  },
          );
          const built = yield* SDKUsers.buildSettleWithdrawalsBatchTxProgram(
            env.lucid,
            env.contracts,
            {
              items: batchItems,
              confirmedRefInput,
              ...(isFullBatch
                ? {
                    reserveInputs: action.reserveInputs,
                    reserveChangeOutputs: action.reserveChangeOutputs,
                  }
                : {}),
              referenceScripts: refs.withdrawal,
              walletInputs,
              nowMs,
            },
          );
          return built.tx;
        }),
      );
    }

    // Resolve deposit proofs ONLY for the selected batch.
    const provedItems: SDKUsers.AbsorbDepositsBatchItem[] = [];
    for (const deposit of action.deposits) {
      const proof = yield* env.proofs.resolveDepositProof(deposit.idCbor);
      if (proof === null) continue;
      provedItems.push({
        deposit,
        settlementRefInput: proof.settlementRefInput,
        membershipProof: proof.proof,
      });
    }
    if (provedItems.length === 0) return null;

    return yield* buildWithDynamicHalving(provedItems, (slice) =>
      SDKUsers.buildAbsorbDepositsBatchTxProgram(env.lucid, env.contracts, {
        items: slice,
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
    // Tick-local memo so chaining iterations 2..N don't re-prove unchanged events.
    const withdrawalProofCache = new Map<
      string,
      Extract<
        EventSettlementProofResolution,
        { readonly kind: "withdrawal" }
      > | null
    >();

    while (inFlight < maxInFlight && submittedTxHashes.length < maxInFlight) {
      const confirmed = yield* fetchConfirmedRoot(env.lucid, env.contracts);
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

      const orderedLiveWithdrawals = [...liveWithdrawals].sort((a, b) =>
        a.facts.inclusion_time !== b.facts.inclusion_time
          ? a.facts.inclusion_time < b.facts.inclusion_time
            ? -1
            : 1
          : a.assetName < b.assetName
            ? -1
            : a.assetName > b.assetName
              ? 1
              : 0,
      );
      const readyWithdrawals: ReadyWithdrawalCandidate[] = [];
      for (const withdrawal of orderedLiveWithdrawals) {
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
        if (proof === null || proof === undefined || proof.validity === null) {
          continue;
        }
        const isValid =
          proof.validity === WithdrawalsDB.Validity.WithdrawalIsValid;
        if (isValid) {
          const target = SDKUsers.valueToAssets(
            withdrawal.event.info.body.l2_value,
          );
          const deficit = SDKUsers.normalizeAssets(
            SDKUsers.subtractAssets(target, withdrawal.originalAssets),
          );
          readyWithdrawals.push({
            withdrawal,
            kind: "direct_payout",
            settlementRefInput: proof.settlementRefInput,
            membershipProof: proof.proof,
            deficit,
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
            settlementRefInput: proof.settlementRefInput,
            membershipProof: proof.proof,
            deficit: {},
          });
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
