import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  type Assets,
  type Credential,
  credentialToAddress,
  Data,
  type LucidEvolution,
  type Network,
  type OutputDatum,
  type TxBuilder,
  type TxOutput,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { MAX_VALIDITY_RANGE_LENGTH_MS } from "./protocol-parameters.js";
import { assetsEqual } from "./reserve-payout/assets.js";
import { fail, ReservePayoutTxError } from "./reserve-payout/errors.js";
import * as SDK from "./reserve-payout/primitives.js";
import { type ReservePayoutReferenceScripts } from "./reserve-payout/references.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

export type CommonBuilderConfig = {
  readonly hubOracleRefInput?: UTxO;
  readonly feeInput?: UTxO;
  /**
   * The submitting wallet's coins, as the caller's view holds them. When
   * given, the fee input, coin selection and collateral come from exactly
   * these and the provider is never read.
   */
  readonly walletInputs?: readonly UTxO[];
  readonly referenceScripts?: ReservePayoutReferenceScripts;
  readonly referenceScriptsAddress?: string;
};

export type AbsorbDepositsBatchItem = {
  readonly deposit: SDK.DepositUTxO;
  readonly settlementRefInput: UTxO;
  readonly membershipProof: SDK.RawRootMembershipProof;
};

export type AbsorbDepositsBatchConfig = CommonBuilderConfig & {
  readonly items: readonly AbsorbDepositsBatchItem[];
  readonly confirmedRefInput?: UTxO;
  readonly nowMs?: number;
};

export type AbsorbConfirmedDepositConfig = CommonBuilderConfig & {
  readonly deposit: SDK.DepositUTxO;
  readonly settlementRefInput: UTxO;
  readonly membershipProof: SDK.RawRootMembershipProof;
  readonly confirmedRefInput?: UTxO;
  readonly nowMs?: number;
};

export type SettleWithdrawalBatchItem =
  | {
      readonly kind: "direct_payout";
      readonly withdrawal: SDK.WithdrawalUTxO;
      readonly settlementRefInput: UTxO;
      readonly membershipProof: SDK.RawRootMembershipProof;
    }
  | {
      readonly kind: "refund_invalid";
      readonly withdrawal: SDK.WithdrawalUTxO;
      readonly settlementRefInput: UTxO;
      readonly membershipProof: SDK.RawRootMembershipProof;
      readonly validityOverride: Exclude<
        SDK.WithdrawalValidity,
        "WithdrawalIsValid"
      >;
    };

export type SettleWithdrawalsBatchConfig = CommonBuilderConfig & {
  readonly items: readonly SettleWithdrawalBatchItem[];
  /** Reserve UTxOs to spend when total batch deficit > 0. If omitted,
   * selected automatically from live `reserve.spendingScriptAddress` UTxOs. */
  readonly reserveInputs?: readonly UTxO[];
  /** Optional explicit reserve change outputs (defaults to single consolidated
   * reserve change output when `totalReserveIn > totalDeficit`). */
  readonly reserveChangeOutputs?: readonly Assets[];
  readonly confirmedRefInput?: UTxO;
  readonly nowMs?: number;
};

export type SettleWithdrawalConfig = CommonBuilderConfig & {
  readonly withdrawal: SDK.WithdrawalUTxO;
  readonly settlementRefInput: UTxO;
  readonly membershipProof: SDK.RawRootMembershipProof;
  readonly reserveInputs?: readonly UTxO[];
  readonly reserveChangeOutputs?: readonly Assets[];
  readonly confirmedRefInput?: UTxO;
  readonly nowMs?: number;
};

export type RefundInvalidWithdrawalConfig = CommonBuilderConfig & {
  readonly withdrawal: SDK.WithdrawalUTxO;
  readonly settlementRefInput: UTxO;
  readonly membershipProof: SDK.RawRootMembershipProof;
  readonly confirmedRefInput?: UTxO;
  readonly nowMs?: number;
  readonly validityOverride: Exclude<
    SDK.WithdrawalValidity,
    "WithdrawalIsValid"
  >;
};

export type ConsolidateReserveConfig = CommonBuilderConfig & {
  readonly reserveInputs: readonly UTxO[];
  readonly reserveOutputs: readonly Assets[];
  readonly validTo?: number;
};

export const requireNetwork = (
  lucid: LucidEvolution,
): Effect.Effect<Network, ReservePayoutTxError> =>
  Effect.gen(function* () {
    const network = lucid.config().network;
    if (network === undefined) {
      return yield* fail(
        "Cardano network not found while preparing reserve/settlement transaction",
        "Lucid network configuration is undefined",
      );
    }
    return network;
  });

const credentialFromAddressData = (credential: SDK.CredentialD): Credential => {
  if ("PublicKeyCredential" in credential) {
    return { type: "Key", hash: credential.PublicKeyCredential[0] };
  }
  return { type: "Script", hash: credential.ScriptCredential[0] };
};

export const addressDataToBech32 = (
  network: Network,
  address: SDK.AddressData,
): string => {
  const paymentCredential = credentialFromAddressData(
    address.paymentCredential,
  );
  if (address.stakeCredential === null) {
    return credentialToAddress(network, paymentCredential);
  }
  if ("Inline" in address.stakeCredential) {
    return credentialToAddress(
      network,
      paymentCredential,
      credentialFromAddressData(address.stakeCredential.Inline[0]),
    );
  }
  throw new Error(
    "Pointer stake credentials are not supported by node builders",
  );
};

export const cardanoDatumCborToOutputDatum = (
  datumCbor: string,
): OutputDatum | undefined => {
  const datum = Data.from(datumCbor, SDK.CardanoDatum);
  if (datum === "NoDatum") {
    return undefined;
  }
  if ("DatumHash" in datum) {
    return {
      kind: "hash",
      value: datum.DatumHash.hash,
    };
  }
  return {
    kind: "inline",
    value: plutusConstrFieldCbor(datumCbor, [0]),
  };
};

export const payToAddressWithCardanoDatum = (
  tx: TxBuilder,
  address: string,
  datumCbor: string,
  assets: Assets,
): TxBuilder => {
  const outputDatum = cardanoDatumCborToOutputDatum(datumCbor);
  return outputDatum === undefined
    ? tx.pay.ToAddress(address, assets)
    : tx.pay.ToAddressWithData(address, outputDatum, assets);
};

export const outputHasNoDatum = (output: TxOutput): boolean =>
  output.datum == null && output.datumHash == null;

/**
 * Claims the lowest unused output index satisfying `predicate` and records it
 * in `usedIndices`. Supports batches containing identical recipient outputs
 * (e.g., two withdrawals with identical `(address, datum, value)`) as well as
 * `l1_address == reserve_addr` without false ambiguity errors.
 */
export const claimDistinctOutputIndex = (
  outputs: readonly TxOutput[],
  usedIndices: Set<number>,
  predicate: (output: TxOutput) => boolean,
  label: string,
): bigint => {
  for (let i = 0; i < outputs.length; i++) {
    if (usedIndices.has(i)) continue;
    if (predicate(outputs[i]!)) {
      usedIndices.add(i);
      return BigInt(i);
    }
  }
  throw new Error(`No unused transaction output matched ${label}.`);
};

export const claimReserveOutputIndex = (
  outputs: readonly TxOutput[],
  usedIndices: Set<number>,
  reserveAddress: string,
  reserveAssets: Assets,
  label: string,
): bigint =>
  claimDistinctOutputIndex(
    outputs,
    usedIndices,
    (output) =>
      output.address === reserveAddress &&
      outputHasNoDatum(output) &&
      output.scriptRef === undefined &&
      assetsEqual(output.assets, reserveAssets),
    label,
  );

export const claimOutputWithCardanoDatumIndex = (
  outputs: readonly TxOutput[],
  usedIndices: Set<number>,
  address: string,
  datumCbor: string,
  assets: Assets,
  label: string,
): bigint => {
  // Parse `CardanoDatum` once outside the output scan rather than per candidate.
  const datum = Data.from(datumCbor, SDK.CardanoDatum);
  const expectedInlineCbor =
    datum !== "NoDatum" && !("DatumHash" in datum)
      ? plutusConstrFieldCbor(datumCbor, [0])
      : undefined;
  return claimDistinctOutputIndex(
    outputs,
    usedIndices,
    (output) =>
      output.address === address &&
      output.scriptRef === undefined &&
      (datum === "NoDatum"
        ? outputHasNoDatum(output)
        : "DatumHash" in datum
          ? output.datumHash === datum.DatumHash.hash && output.datum == null
          : outputDatumCborMatches(output, expectedInlineCbor!)) &&
      assetsEqual(output.assets, assets),
    label,
  );
};

export const requireResolvedLayout = <L>(
  layout: L | undefined,
  label: string,
): L => {
  if (layout === undefined) {
    throw new Error(`BuildTxWithRedeemer did not resolve ${label} layout.`);
  }
  return layout;
};

/** The continued predecessor stays protected until this window's upper bound
 * plus the deployment duration, so a short window lets the next retirement on
 * the same list follow soon after, as it does after an admission. */
export const HISTORY_RETIREMENT_VALIDITY_RANGE_MS = Math.min(
  180_000,
  Number(MAX_VALIDITY_RANGE_LENGTH_MS),
);

export const __reservePayoutTest = Object.freeze({
  cardanoDatumCborToOutputDatum,
});
