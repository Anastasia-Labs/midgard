import { MIDGARD_CONSENSUS_LIMITS } from "@al-ft/midgard-core/consensus-profile";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { compareOutRefs, outRefLabel } from "@al-ft/midgard-core/out-ref";
import {
  type Assets,
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "./cardano-addresses.js";
import { type MidgardValidators } from "./common.js";
import {
  encodeFeeAccountNodeDatum,
  type FeeAccountNode,
  FeeAccountsError,
  FeeAccountsSpendRedeemer,
  feeAccountUnit,
  requireOperatorFeeAccountNode,
} from "./fee-accounts.js";
import { ReserveObserverRedeemer } from "./reserve.js";
import {
  addAssets,
  assetsEqual,
  isPureAdaUtxo,
  subtractAssets,
} from "./reserve-payout/assets.js";
import {
  minReserveLovelace,
  partitionReserveChangeOutputs,
  RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS,
  reserveInputShapeRejection,
  sumUtxoAssets,
} from "./reserve-payout/reserve-inputs.js";
import { completeTxWithLocalUPLCEvalProgram } from "./tx-completion.js";
import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireSpendRedeemerIndex,
  requireUniqueOutputIndex,
} from "./tx-context-redeemer.js";
import { outputHasNoDatum, outputMatchesElement } from "./tx-output-utils.js";

const DEFAULT_COINS_PER_UTXO_BYTE = BigInt(
  MIDGARD_CONSENSUS_LIMITS.coinsPerUtxoByte,
);

const isCleanReserveUtxo = (utxo: UTxO, reserveAddress: string): boolean =>
  utxo.address === reserveAddress &&
  reserveInputShapeRejection(utxo) === undefined;

/**
 * Selects clean `reserve_addr` UTxOs to fund `claimedAmount` lovelace for
 * `ClaimL2Fees` with **zero operator top-up** (`topUpLovelace === 0n`) and
 * `<= maxInputs` inputs (default 24).
 *
 * Phase 1 uses pure-ADA reserve UTxOs exclusively (exact match first, then
 * largest-first) so multi-asset reserve UTxOs are left undisturbed whenever
 * pure-ADA liquidity suffices. Phase 2 falls back to ranking all clean UTxOs
 * by positive net withdrawable ADA surplus (`ada - minUTxO`) descending
 * (pure-ADA preferred on ties), partitioning multi-asset change across
 * `<= inputs.length` outputs below `2,400 B` Plutus Value CBOR, and returning
 * `null` rather than silently donating operator ADA back into `reserve_addr`.
 */
export const selectReserveInputsForL2FeeClaim = (
  reserveUtxos: readonly UTxO[],
  reserveAddress: string,
  claimedAmount: bigint,
  coinsPerUtxoByte: bigint = DEFAULT_COINS_PER_UTXO_BYTE,
  options?: { readonly maxInputs?: number },
): readonly UTxO[] | null => {
  if (claimedAmount <= 0n) return null;
  const maxInputs = options?.maxInputs ?? RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS;
  if (maxInputs <= 0) return null;

  const clean = reserveUtxos.filter((u) =>
    isCleanReserveUtxo(u, reserveAddress),
  );
  const pureAda = clean.filter(isPureAdaUtxo).sort((a, b) => {
    const diff = (b.assets.lovelace ?? 0n) - (a.assets.lovelace ?? 0n);
    return diff === 0n ? compareOutRefs(a, b) : diff > 0n ? 1 : -1;
  });

  // Phase 1: pure-ADA UTxOs only (exact-drain single UTxO first).
  const exactPureAda = pureAda.find(
    (u) => (u.assets.lovelace ?? 0n) === claimedAmount,
  );
  if (exactPureAda !== undefined) return [exactPureAda];

  const minPureAdaChange = minReserveLovelace(
    coinsPerUtxoByte,
    reserveAddress,
    { lovelace: 1_000_000n },
  );
  const pureSelected: UTxO[] = [];
  let pureSum = 0n;
  for (const candidate of pureAda) {
    if (pureSelected.length >= maxInputs) break;
    pureSelected.push(candidate);
    pureSum += candidate.assets.lovelace ?? 0n;
    const rem = pureSum - claimedAmount;
    if (rem === 0n || rem >= minPureAdaChange) {
      return pureSelected;
    }
  }

  // Phase 2: mixed fallback ranked by positive net withdrawable ADA surplus.
  const ranked = clean
    .map((utxo) => {
      const pure = isPureAdaUtxo(utxo);
      const ada = utxo.assets.lovelace ?? 0n;
      const surplus = pure
        ? ada
        : ada -
          minReserveLovelace(coinsPerUtxoByte, reserveAddress, utxo.assets);
      return { utxo, pure, surplus };
    })
    .filter((entry) => entry.surplus > 0n)
    .sort((a, b) => {
      const diff = b.surplus - a.surplus;
      if (diff !== 0n) return diff > 0n ? 1 : -1;
      if (a.pure !== b.pure) return a.pure ? -1 : 1;
      return compareOutRefs(a.utxo, b.utxo);
    });

  const deficit: Assets = { lovelace: claimedAmount };
  const selected: UTxO[] = [];
  let collected: Assets = {};
  for (const { utxo } of ranked) {
    if (selected.length >= maxInputs) break;
    selected.push(utxo);
    collected = addAssets(collected, utxo.assets);
    if ((collected.lovelace ?? 0n) < claimedAmount) continue;
    const rawChange = subtractAssets(collected, deficit);
    const partitioned = partitionReserveChangeOutputs(
      rawChange,
      selected.length,
      reserveAddress,
      coinsPerUtxoByte,
    );
    if (partitioned.topUpLovelace === 0n) {
      return selected;
    }
  }
  return null;
};

export type ClaimL2FeesReferenceScripts = {
  readonly feeAccountsSpending?: UTxO;
  readonly reserveSpending?: UTxO;
  readonly reserveObserver?: UTxO;
};

export type BuildClaimL2FeesTxParams = {
  readonly lucid: LucidEvolution;
  readonly contracts: Pick<
    MidgardValidators,
    "hubOracle" | "feeAccounts" | "reserve"
  >;
  readonly operatorKeyHash: string;
  readonly feeAccountNode: FeeAccountNode;
  readonly reserveInputs: readonly UTxO[];
  readonly hubOracleRefInput: UTxO;
  readonly referenceScripts?: ClaimL2FeesReferenceScripts;
  readonly payoutAddress?: string;
  readonly presetWalletInputs?: readonly UTxO[];
};

export type ClaimL2FeesTxResult = {
  readonly tx: TxSignBuilder;
  readonly claimedAmount: bigint;
  readonly feeAccountOutputIndex: number;
};

/**
 * Builds the operator-signed `ClaimL2Fees` transaction: sweeps 100% of the
 * operator's accrued L2 fees (`accrued_lovelace -> 0`) from their
 * `fee_accounts` node and withdraws the exact ADA amount from L1 `reserve_addr`
 * via `reserve_observer / ClaimL2Fees` while preserving 100% of native tokens.
 */
export const buildClaimL2FeesTxProgram = ({
  lucid,
  contracts,
  operatorKeyHash,
  feeAccountNode,
  reserveInputs,
  hubOracleRefInput,
  referenceScripts,
  payoutAddress,
  presetWalletInputs,
}: BuildClaimL2FeesTxParams): Effect.Effect<
  ClaimL2FeesTxResult,
  FeeAccountsError
> =>
  Effect.gen(function* () {
    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message:
            "Cannot build ClaimL2Fees without a configured Lucid network",
          cause: "lucid.config().network is undefined",
        }),
      );
    }
    const { operator, feeAccount } = yield* requireOperatorFeeAccountNode(
      feeAccountNode,
      operatorKeyHash,
    );
    const claimedAmount = feeAccount.accrued_lovelace;
    if (claimedAmount <= 0n) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message: "Cannot claim L2 fees from a zero-balance fee account",
          cause: `operator=${operator},accrued_lovelace=${claimedAmount.toString()}`,
        }),
      );
    }
    if (reserveInputs.length === 0) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message: "ClaimL2Fees requires at least one reserve input",
          cause: "reserveInputs is empty",
        }),
      );
    }
    const reserveAddress = contracts.reserve.spendingScriptAddress;
    for (const reserveInput of reserveInputs) {
      if (!isCleanReserveUtxo(reserveInput, reserveAddress)) {
        return yield* Effect.fail(
          new FeeAccountsError({
            message:
              "ClaimL2Fees reserve input must be at reserve_addr with NoDatum and no reference script",
            cause: outRefLabel(reserveInput),
          }),
        );
      }
    }

    const totalReserveIn = sumUtxoAssets(reserveInputs);
    const reserveAda = totalReserveIn.lovelace ?? 0n;
    if (reserveAda < claimedAmount) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message: "Selected reserve inputs hold less ADA than claimedAmount",
          cause: `reserveAda=${reserveAda.toString()},claimedAmount=${claimedAmount.toString()}`,
        }),
      );
    }

    const coinsPerUtxoByte =
      lucid.config().protocolParameters?.coinsPerUtxoByte ??
      DEFAULT_COINS_PER_UTXO_BYTE;
    if (payoutAddress !== undefined) {
      const minPayout = minReserveLovelace(coinsPerUtxoByte, payoutAddress, {
        lovelace: claimedAmount,
      });
      if (claimedAmount < minPayout) {
        return yield* Effect.fail(
          new FeeAccountsError({
            message:
              "Claimed L2 fees are below Cardano min-UTxO for a dedicated payoutAddress output (omit --payout-address to absorb into operator change)",
            cause: `claimedAmount=${claimedAmount.toString()},minPayout=${minPayout.toString()}`,
          }),
        );
      }
    }

    const rawReserveChange = subtractAssets(totalReserveIn, {
      lovelace: claimedAmount,
    });
    const partitionedChange = partitionReserveChangeOutputs(
      rawReserveChange,
      reserveInputs.length,
      reserveAddress,
      coinsPerUtxoByte,
    );
    if (partitionedChange.topUpLovelace > 0n) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message:
            "Selected reserve inputs cannot self-fund reserve change min-UTxO without donating operator ADA",
          cause: `topUpLovelace=${partitionedChange.topUpLovelace.toString()},claimedAmount=${claimedAmount.toString()}`,
        }),
      );
    }

    const unit = feeAccountUnit(contracts.feeAccounts.policyId, operator);
    const zeroedDatumCbor = encodeFeeAccountNodeDatum(
      operator,
      feeAccountNode.datum.next,
      0n,
    );

    let resolvedFeeAccountOutputIndex: number | undefined;
    const claimFeesSpendRedeemer: BuildTxWithRedeemer = (ctx) => {
      requireOwnSpendPurpose(
        ctx,
        feeAccountNode.utxo,
        "fee-accounts ClaimFees spend",
      );
      const feeAccountOutputIndex = requireUniqueOutputIndex(
        ctx.outputs,
        (output) =>
          outputMatchesElement({
            output,
            address: contracts.feeAccounts.spendingScriptAddress,
            datum: zeroedDatumCbor,
            unit,
          }),
        "fee-accounts ClaimFees continued output",
      );
      resolvedFeeAccountOutputIndex = Number(feeAccountOutputIndex);
      return Data.to(
        {
          ClaimFees: {
            fee_account_output_index: feeAccountOutputIndex,
          },
        },
        FeeAccountsSpendRedeemer,
      );
    };

    const reserveObserverRedeemer: BuildTxWithRedeemer = (ctx) => {
      const hubRefInputIndex = requireReferenceInputIndex(
        ctx,
        hubOracleRefInput,
        "ClaimL2Fees hub oracle",
      );
      const feeAccountInputIndex = requireInputIndex(
        ctx,
        feeAccountNode.utxo,
        "ClaimL2Fees fee account input",
      );
      const feeAccountRedeemerIndex = requireSpendRedeemerIndex(
        ctx,
        feeAccountNode.utxo,
        "ClaimL2Fees fee account spend",
      );
      const claimedOutputIndices = new Set<number>();
      const reserveOutputIndices: bigint[] = [];
      for (const expectedChange of partitionedChange.outputs) {
        const idx = ctx.outputs.findIndex(
          (output, outputIdx) =>
            !claimedOutputIndices.has(outputIdx) &&
            output.address === reserveAddress &&
            outputHasNoDatum(output) &&
            output.scriptRef == null &&
            assetsEqual(output.assets, expectedChange),
        );
        if (idx < 0) {
          throw new Error(
            "ClaimL2Fees could not locate partitioned reserve change output",
          );
        }
        claimedOutputIndices.add(idx);
        reserveOutputIndices.push(BigInt(idx));
      }
      return Data.to(
        {
          ClaimL2Fees: {
            hub_ref_input_index: hubRefInputIndex,
            fee_account_input_index: feeAccountInputIndex,
            fee_account_redeemer_index: feeAccountRedeemerIndex,
            authorized_fee_lovelace: claimedAmount,
            reserve_output_indices: reserveOutputIndices,
          },
        },
        ReserveObserverRedeemer,
      );
    };

    const refInputs = [
      hubOracleRefInput,
      ...(referenceScripts?.feeAccountsSpending === undefined
        ? []
        : [referenceScripts.feeAccountsSpending]),
      ...(referenceScripts?.reserveSpending === undefined
        ? []
        : [referenceScripts.reserveSpending]),
      ...(referenceScripts?.reserveObserver === undefined
        ? []
        : [referenceScripts.reserveObserver]),
    ];

    let tx = lucid
      .newTx()
      .readFrom(refInputs)
      .collectFrom([feeAccountNode.utxo], claimFeesSpendRedeemer)
      .collectFrom([...reserveInputs], Data.void())
      .pay.ToContract(
        contracts.feeAccounts.spendingScriptAddress,
        { kind: "inline", value: zeroedDatumCbor },
        { lovelace: feeAccountNode.utxo.assets.lovelace, [unit]: 1n },
      )
      .withdraw(
        scriptRewardAddress(network, contracts.reserve.withdrawalScript),
        0n,
        reserveObserverRedeemer,
      )
      .addSignerKey(operator);

    for (const changeOut of partitionedChange.outputs) {
      tx = tx.pay.ToAddress(reserveAddress, changeOut);
    }
    if (payoutAddress !== undefined) {
      tx = tx.pay.ToAddress(payoutAddress, { lovelace: claimedAmount });
    }
    if (referenceScripts?.feeAccountsSpending === undefined) {
      tx = tx.attach.Script(contracts.feeAccounts.spendingScript);
    }
    if (referenceScripts?.reserveSpending === undefined) {
      tx = tx.attach.Script(contracts.reserve.spendingScript);
    }
    if (referenceScripts?.reserveObserver === undefined) {
      tx = tx.attach.Script(contracts.reserve.withdrawalScript);
    }

    const built = yield* completeTxWithLocalUPLCEvalProgram(
      tx,
      (cause) =>
        new FeeAccountsError({
          message: "Failed to build ClaimL2Fees transaction",
          cause: formatUnknownError(cause),
        }),
      presetWalletInputs,
    );
    if (resolvedFeeAccountOutputIndex === undefined) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message:
            "ClaimL2Fees completed without resolving fee_account_output_index",
          cause: "claimFeesSpendRedeemer was not evaluated",
        }),
      );
    }
    return {
      tx: built,
      claimedAmount,
      feeAccountOutputIndex: resolvedFeeAccountOutputIndex,
    };
  });
