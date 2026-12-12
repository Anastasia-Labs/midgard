import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import type { LucidEvolution, UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  type IntentJournal,
  journaledIntent,
  openPlan,
} from "../../services/intent-journal.js";
import type { NodeWalletView } from "../../services/intent-journal.wallet-view.js";
import { Lucid } from "../../services/lucid.js";
import { MidgardContracts } from "../../services/midgard-contracts.make-midgard-contract-runtime.js";
import { resolveOwnOperatorKeyHashProgram } from "../operators/takeover.js";
import {
  fetchReferenceScriptUtxosProgram,
  referenceScriptByName,
  utxoOutRefKey,
} from "../reference-scripts.js";
import {
  handleSignSubmit,
  handleSignSubmitNoConfirmation,
} from "../utils.await-submitted-transaction-confirmation.js";
import {
  readWalletView,
  requireWalletViewInputs,
} from "../utils.wallet-view.js";

const mapErr =
  (prefix: string) =>
  (cause: unknown): Error =>
    new Error(
      `${prefix}: ${cause instanceof Error ? cause.message : String(cause)}`,
    );

const fetchOwnFeeAccountState = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.MidgardValidators, "feeAccounts">,
  operatorMainAddress: string,
): Effect.Effect<
  Readonly<{
    operatorKeyHash: string;
    nodes: readonly SDK.FeeAccountNode[];
    ownNode: SDK.FeeAccountNode | undefined;
  }>,
  Error
> =>
  Effect.gen(function* () {
    const operatorKeyHash =
      yield* resolveOwnOperatorKeyHashProgram(operatorMainAddress);
    const nodes = yield* SDK.fetchFeeAccountNodesProgram(lucid, {
      feeAccountsAddress: contracts.feeAccounts.spendingScriptAddress,
      feeAccountsPolicyId: contracts.feeAccounts.policyId,
    }).pipe(Effect.mapError(mapErr("Failed to fetch fee accounts")));
    return {
      operatorKeyHash,
      nodes,
      ownNode: SDK.findFeeAccountNodeByOperator(nodes, operatorKeyHash),
    };
  });

const readOperatorWalletView = (
  lucid: LucidEvolution,
  operatorMainAddress: string,
): Effect.Effect<NodeWalletView, Error, IntentJournal> =>
  readWalletView(lucid, operatorMainAddress).pipe(
    Effect.mapError(mapErr("Failed to read operator wallet view")),
  );

const selectAvailableReserveInputs = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.MidgardValidators, "reserve">,
  held: ReadonlySet<string>,
  accrued: bigint,
): Effect.Effect<readonly UTxO[] | null, Error> =>
  Effect.tryPromise({
    try: () => lucid.utxosAt(contracts.reserve.spendingScriptAddress),
    catch: mapErr("Failed to fetch reserve UTxOs"),
  }).pipe(
    Effect.map((reserveUtxos) =>
      SDKOperators.selectReserveInputsForL2FeeClaim(
        reserveUtxos.filter((u) => !held.has(utxoOutRefKey(u))),
        contracts.reserve.spendingScriptAddress,
        accrued,
        lucid.config().protocolParameters?.coinsPerUtxoByte,
      ),
    ),
  );

export type ClaimL2FeesResult =
  | Readonly<{
      status: "skipped_no_accrued_fees";
      operatorKeyHash: string;
      accruedLovelace: string;
    }>
  | Readonly<{
      status: "skipped_below_threshold";
      operatorKeyHash: string;
      accruedLovelace: string;
      thresholdLovelace: string;
    }>
  | Readonly<{
      status: "skipped_in_flight";
      operatorKeyHash: string;
      accruedLovelace: string;
    }>
  | Readonly<{
      status: "skipped_insufficient_reserve_liquidity";
      operatorKeyHash: string;
      accruedLovelace: string;
    }>
  | Readonly<{
      status: "claimed";
      operatorKeyHash: string;
      claimedLovelace: string;
      txHash: string;
    }>;

export type CloseFeeAccountResult =
  | Readonly<{
      status: "skipped_no_fee_account";
      operatorKeyHash: string;
    }>
  | Readonly<{
      status: "skipped_nonzero_accrued_fees";
      operatorKeyHash: string;
      accruedLovelace: string;
    }>
  | Readonly<{
      status: "skipped_in_flight";
      operatorKeyHash: string;
    }>
  | Readonly<{
      status: "closed";
      operatorKeyHash: string;
      txHash: string;
    }>;

export type OwnL2FeeClaimReadiness =
  | Readonly<{ status: "not_due" }>
  | Readonly<{ status: "claimable" }>
  | Readonly<{
      status: "insufficient_reserve_liquidity";
      accruedLovelace: string;
    }>;

/**
 * Read-only readiness check used by `l2FeeClaimFiber` before acquiring
 * `L1_CONTROL_PLANE`: avoids wallet-view reads, wallet switching, or taking the
 * control plane on idle ticks when no claim is due, an own intent already holds
 * the fee account, or clean reserve liquidity cannot self-fund the sweep.
 */
export const checkOwnL2FeeClaimReadinessProgram = (
  thresholdLovelace?: bigint,
): Effect.Effect<
  OwnL2FeeClaimReadiness,
  Error,
  Lucid | MidgardContracts | IntentJournal
> =>
  Effect.gen(function* () {
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const { ownNode } = yield* fetchOwnFeeAccountState(
      lucidService.api,
      contracts,
      lucidService.operatorMainAddress,
    );
    const accrued = ownNode?.feeAccount?.accrued_lovelace ?? 0n;
    if (
      ownNode === undefined ||
      accrued <= 0n ||
      (thresholdLovelace !== undefined && accrued < thresholdLovelace)
    ) {
      return { status: "not_due" } satisfies OwnL2FeeClaimReadiness;
    }
    const walletView = yield* readOperatorWalletView(
      lucidService.api,
      lucidService.operatorMainAddress,
    );
    if (walletView.held.has(utxoOutRefKey(ownNode.utxo))) {
      return { status: "not_due" } satisfies OwnL2FeeClaimReadiness;
    }
    const reserveInputs = yield* selectAvailableReserveInputs(
      lucidService.api,
      contracts,
      walletView.held,
      accrued,
    );
    return reserveInputs === null
      ? ({
          status: "insufficient_reserve_liquidity",
          accruedLovelace: accrued.toString(),
        } satisfies OwnL2FeeClaimReadiness)
      : ({ status: "claimable" } satisfies OwnL2FeeClaimReadiness);
  });

/**
 * Checks this operator's L2 fee account and, when accrued fees meet the
 * optional threshold and L1 reserve holds sufficient clean ADA UTxOs, submits
 * an operator-signed `ClaimL2Fees` sweep (`accrued_lovelace -> 0`).
 */
export const claimOwnL2FeesProgram = (
  options: {
    readonly thresholdLovelace?: bigint;
    readonly payoutAddress?: string;
    readonly awaitConfirmation?: boolean;
  } = {},
): Effect.Effect<
  ClaimL2FeesResult,
  Error,
  Lucid | MidgardContracts | IntentJournal
> =>
  Effect.gen(function* () {
    const plan = yield* openPlan;
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const lucid = lucidService.api;
    yield* lucidService.switchToOperatorsMainWallet;

    const { operatorKeyHash, ownNode } = yield* fetchOwnFeeAccountState(
      lucid,
      contracts,
      lucidService.operatorMainAddress,
    );
    const accrued = ownNode?.feeAccount?.accrued_lovelace ?? 0n;
    if (ownNode === undefined || accrued <= 0n) {
      return {
        status: "skipped_no_accrued_fees",
        operatorKeyHash,
        accruedLovelace: accrued.toString(),
      } satisfies ClaimL2FeesResult;
    }
    if (
      options.thresholdLovelace !== undefined &&
      accrued < options.thresholdLovelace
    ) {
      return {
        status: "skipped_below_threshold",
        operatorKeyHash,
        accruedLovelace: accrued.toString(),
        thresholdLovelace: options.thresholdLovelace.toString(),
      } satisfies ClaimL2FeesResult;
    }
    const walletView = yield* readOperatorWalletView(
      lucid,
      lucidService.operatorMainAddress,
    );
    if (walletView.held.has(utxoOutRefKey(ownNode.utxo))) {
      return {
        status: "skipped_in_flight",
        operatorKeyHash,
        accruedLovelace: accrued.toString(),
      } satisfies ClaimL2FeesResult;
    }

    const reserveInputs = yield* selectAvailableReserveInputs(
      lucid,
      contracts,
      walletView.held,
      accrued,
    );
    if (reserveInputs === null) {
      return {
        status: "skipped_insufficient_reserve_liquidity",
        operatorKeyHash,
        accruedLovelace: accrued.toString(),
      } satisfies ClaimL2FeesResult;
    }

    const presetWalletInputs = yield* requireWalletViewInputs(
      walletView,
      "claim-l2-fees",
    ).pipe(
      Effect.mapError(mapErr("Failed to fund claim-l2-fees from wallet view")),
    );

    const [hubOracleRefInput, resolvedRefs] = yield* Effect.all(
      [
        SDK.fetchHubOracleUTxOProgram(lucid, {
          hubOracleAddress: contracts.hubOracle.spendingScriptAddress,
          hubOraclePolicyId: contracts.hubOracle.policyId,
        }).pipe(Effect.mapError(mapErr("Failed to fetch hub oracle UTxO"))),
        fetchReferenceScriptUtxosProgram(
          lucid,
          lucidService.referenceScriptsAddress,
          [
            {
              name: "fee-accounts spending",
              script: contracts.feeAccounts.spendingScript,
            },
            {
              name: "reserve spending",
              script: contracts.reserve.spendingScript,
            },
            {
              name: "reserve observer",
              script: contracts.reserve.withdrawalScript,
            },
          ],
          contracts.referenceScriptAuth,
        ).pipe(
          Effect.mapError(
            mapErr("Failed to fetch ClaimL2Fees reference scripts"),
          ),
        ),
      ],
      { concurrency: "unbounded" },
    );

    const built = yield* SDKOperators.buildClaimL2FeesTxProgram({
      lucid,
      contracts,
      operatorKeyHash,
      feeAccountNode: ownNode,
      reserveInputs,
      hubOracleRefInput: hubOracleRefInput.utxo,
      referenceScripts: {
        feeAccountsSpending: referenceScriptByName(
          resolvedRefs,
          "fee-accounts spending",
        ),
        reserveSpending: referenceScriptByName(
          resolvedRefs,
          "reserve spending",
        ),
        reserveObserver: referenceScriptByName(
          resolvedRefs,
          "reserve observer",
        ),
      },
      ...(options.payoutAddress === undefined
        ? {}
        : { payoutAddress: options.payoutAddress }),
      presetWalletInputs,
    }).pipe(Effect.mapError(mapErr("Failed to build ClaimL2Fees tx")));

    const intent = journaledIntent(
      "claim_l2_fees",
      `claim_l2_fees:${operatorKeyHash}:${utxoOutRefKey(ownNode.utxo)}`,
      plan,
    );
    const txHash =
      options.awaitConfirmation === false
        ? yield* handleSignSubmitNoConfirmation(lucid, built.tx, intent).pipe(
            Effect.mapError(mapErr("Failed to submit ClaimL2Fees tx")),
          )
        : yield* handleSignSubmit(lucid, built.tx, intent, {
            requiredOutputIndexes: [built.feeAccountOutputIndex],
          }).pipe(Effect.mapError(mapErr("Failed to submit ClaimL2Fees tx")));

    return {
      status: "claimed",
      operatorKeyHash,
      claimedLovelace: built.claimedAmount.toString(),
      txHash,
    } satisfies ClaimL2FeesResult;
  });

/**
 * Closes this operator's zero-balance L2 fee account node, burning its node
 * NFT and reclaiming its min-ADA back to the operator wallet.
 */
export const closeOwnEmptyFeeAccountProgram = (): Effect.Effect<
  CloseFeeAccountResult,
  Error,
  Lucid | MidgardContracts | IntentJournal
> =>
  Effect.gen(function* () {
    const plan = yield* openPlan;
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const lucid = lucidService.api;
    yield* lucidService.switchToOperatorsMainWallet;

    const { operatorKeyHash, nodes, ownNode } = yield* fetchOwnFeeAccountState(
      lucid,
      contracts,
      lucidService.operatorMainAddress,
    );
    if (ownNode === undefined || ownNode.feeAccount === null) {
      return {
        status: "skipped_no_fee_account",
        operatorKeyHash,
      } satisfies CloseFeeAccountResult;
    }
    if (ownNode.feeAccount.accrued_lovelace !== 0n) {
      return {
        status: "skipped_nonzero_accrued_fees",
        operatorKeyHash,
        accruedLovelace: ownNode.feeAccount.accrued_lovelace.toString(),
      } satisfies CloseFeeAccountResult;
    }
    const anchorNode = SDK.findFeeAccountRemoveAnchor(nodes, operatorKeyHash);
    if (anchorNode === undefined) {
      return yield* Effect.fail(
        new Error(
          `Could not locate predecessor anchor for fee account ${operatorKeyHash}`,
        ),
      );
    }
    const walletView = yield* readOperatorWalletView(
      lucid,
      lucidService.operatorMainAddress,
    );
    if (
      walletView.held.has(utxoOutRefKey(ownNode.utxo)) ||
      walletView.held.has(utxoOutRefKey(anchorNode.utxo))
    ) {
      return {
        status: "skipped_in_flight",
        operatorKeyHash,
      } satisfies CloseFeeAccountResult;
    }

    const presetWalletInputs = yield* requireWalletViewInputs(
      walletView,
      "close-fee-account",
    ).pipe(
      Effect.mapError(
        mapErr("Failed to fund close-fee-account from wallet view"),
      ),
    );

    const resolvedRefs = yield* fetchReferenceScriptUtxosProgram(
      lucid,
      lucidService.referenceScriptsAddress,
      [
        {
          name: "fee-accounts spending",
          script: contracts.feeAccounts.spendingScript,
        },
        {
          name: "fee-accounts minting",
          script: contracts.feeAccounts.mintingScript,
        },
      ],
      contracts.referenceScriptAuth,
    ).pipe(
      Effect.mapError(
        mapErr("Failed to fetch CloseEmptyAccount reference scripts"),
      ),
    );

    const builtTx = yield* SDKOperators.buildCloseEmptyFeeAccountTxProgram({
      lucid,
      contracts,
      operatorKeyHash,
      anchorNode,
      feeAccountNode: ownNode,
      referenceScripts: {
        feeAccountsSpending: referenceScriptByName(
          resolvedRefs,
          "fee-accounts spending",
        ),
        feeAccountsMinting: referenceScriptByName(
          resolvedRefs,
          "fee-accounts minting",
        ),
      },
      presetWalletInputs,
    }).pipe(Effect.mapError(mapErr("Failed to build CloseEmptyAccount tx")));

    const txHash = yield* handleSignSubmit(
      lucid,
      builtTx,
      journaledIntent(
        "close_fee_account",
        `close_fee_account:${operatorKeyHash}:${utxoOutRefKey(ownNode.utxo)}`,
        plan,
      ),
    ).pipe(Effect.mapError(mapErr("Failed to submit CloseEmptyAccount tx")));

    return {
      status: "closed",
      operatorKeyHash,
      txHash,
    } satisfies CloseFeeAccountResult;
  });
