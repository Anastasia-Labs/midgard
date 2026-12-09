import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import { compareOutRefs } from "@al-ft/midgard-core/out-ref";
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
  preserveOrRaiseFeeAccountLovelace,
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
  selectReserveFundingInputs,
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
import { outputDatumCborMatches } from "./tx-output-utils.js";

/** Cardano Conway mainnet/preprod `utxoCostPerByte` fallback when Lucid has no protocol parameters loaded. */
export const DEFAULT_RESERVE_COINS_PER_UTXO_BYTE = 4_310n;

const outRefKey = (utxo: UTxO): string =>
  `${utxo.txHash}#${utxo.outputIndex.toString()}`;

const isCleanReserveUtxo = (utxo: UTxO, reserveAddress: string): boolean =>
  utxo.address === reserveAddress &&
  reserveInputShapeRejection(utxo) === undefined;

/**
 * Selects clean `reserve_addr` UTxOs to fund `claimedAmount` lovelace for
 * `ClaimL2Fees` with **zero operator top-up** (`topUpLovelace === 0n`) and
 * `<= maxInputs` inputs (default 24). Prefers pure-ADA reserve UTxOs first,
 * partitions multi-asset change across `<= inputs.length` outputs below
 * `2,400 B` Plutus Value CBOR, and returns `null` rather than silently donating
 * operator ADA back into `reserve_addr` when remaining reserve ADA cannot cover
 * exact Cardano min-UTxO on reserve change.
 */
export const selectReserveInputsForL2FeeClaim = (
  reserveUtxos: readonly UTxO[],
  reserveAddress: string,
  claimedAmount: bigint,
  coinsPerUtxoByte: bigint = DEFAULT_RESERVE_COINS_PER_UTXO_BYTE,
  options?: { readonly maxInputs?: number },
): readonly UTxO[] | null => {
  if (claimedAmount <= 0n) return null;
  const maxInputs = options?.maxInputs ?? RESERVE_DIRECT_WITHDRAWAL_MAX_INPUTS;
  const clean = reserveUtxos.filter((u) =>
    isCleanReserveUtxo(u, reserveAddress),
  );
  const deficit: Assets = { lovelace: claimedAmount };
  const selection = selectReserveFundingInputs(
    clean,
    deficit,
    coinsPerUtxoByte,
    { maxInputs },
  );
  if (!selection.ok) return null;
  if (selection.topUpLovelace === 0n) return selection.inputs;

  // `selectReserveFundingInputs` tries at most one extra pure-ADA UTxO; pull
  // further surplus-bearing UTxOs (pure ADA first, then positive net-surplus
  // token UTxOs) up to `maxInputs` until reserve change is self-funded.
  const selected: UTxO[] = [...selection.inputs];
  const chosen = new Set(selected.map(outRefKey));
  let rawChange = subtractAssets(sumUtxoAssets(selected), deficit);
  let topUp = selection.topUpLovelace;

  const remainingCandidates = clean
    .filter((u) => !chosen.has(outRefKey(u)))
    .map((utxo) => {
      const pureAda = isPureAdaUtxo(utxo);
      const ada = utxo.assets.lovelace ?? 0n;
      const surplus = pureAda
        ? ada
        : ada -
          minReserveLovelace(coinsPerUtxoByte, reserveAddress, utxo.assets);
      return { utxo, pureAda, surplus };
    })
    .filter((entry) => entry.surplus > 0n)
    .sort((a, b) => {
      if (a.pureAda !== b.pureAda) return a.pureAda ? -1 : 1;
      const diff = b.surplus - a.surplus;
      return diff === 0n ? compareOutRefs(a.utxo, b.utxo) : diff > 0n ? 1 : -1;
    });

  for (const { utxo } of remainingCandidates) {
    if (topUp === 0n || selected.length >= maxInputs) break;
    const trialChange = addAssets(rawChange, utxo.assets);
    const trial = partitionReserveChangeOutputs(
      trialChange,
      selected.length + 1,
      reserveAddress,
      coinsPerUtxoByte,
    );
    if (trial.topUpLovelace < topUp) {
      selected.push(utxo);
      rawChange = trialChange;
      topUp = trial.topUpLovelace;
    }
  }

  return topUp === 0n ? selected : null;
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
            cause: outRefKey(reserveInput),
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
      DEFAULT_RESERVE_COINS_PER_UTXO_BYTE;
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
    const continuedFeeAccountLovelace = preserveOrRaiseFeeAccountLovelace(
      lucid,
      contracts.feeAccounts.spendingScriptAddress,
      unit,
      zeroedDatumCbor,
      feeAccountNode.utxo.assets.lovelace,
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
          output.address === contracts.feeAccounts.spendingScriptAddress &&
          outputDatumCborMatches(output, zeroedDatumCbor) &&
          (output.assets[unit] ?? 0n) === 1n,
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
            output.datum == null &&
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
        { lovelace: continuedFeeAccountLovelace, [unit]: 1n },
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
