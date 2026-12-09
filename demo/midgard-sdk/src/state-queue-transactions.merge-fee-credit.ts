import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type RedeemerContext,
  toUnit,
  type TxBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type MidgardValidators } from "./common.js";
import {
  encodeContinuedFeeAccountElementDatum,
  encodeFeeAccountNodeDatum,
  FeeAccountsMintRedeemer,
  FeeAccountsSpendRedeemer,
  feeAccountUnit,
  isValidFeeAccountInsertAnchor,
  type MergeFeeCreditPlan,
  preserveOrRaiseFeeAccountLovelace,
  requireOperatorFeeAccountNode,
} from "./fee-accounts.js";
import { type FeeCreditApproach, StateQueueError } from "./state-queue.js";
import {
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnMintPurpose,
  requireOwnSpendPurpose,
  requireSpendRedeemerIndex,
  requireUniqueOutputIndex,
} from "./tx-context-redeemer.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

export type MergeFeeCreditWiring = {
  readonly applyToTx: (tx: TxBuilder) => TxBuilder;
  readonly resolveApproach: (ctx: RedeemerContext) => FeeCreditApproach | null;
  readonly referenceScripts: readonly UTxO[];
};

export const prepareMergeFeeCreditProgram = ({
  lucid,
  contracts,
  stateQueuePolicyId,
  operatorVkey,
  totalFees,
  feeCredit,
  feeAccountsSpendingRefScript,
  feeAccountsMintingRefScript,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: Pick<MidgardValidators, "feeAccounts">;
  readonly stateQueuePolicyId: string;
  readonly operatorVkey: string;
  readonly totalFees: bigint;
  readonly feeCredit: MergeFeeCreditPlan | null;
  readonly feeAccountsSpendingRefScript?: UTxO;
  readonly feeAccountsMintingRefScript?: UTxO;
}): Effect.Effect<MergeFeeCreditWiring, StateQueueError> => {
  if (totalFees === 0n) {
    if (feeCredit !== null) {
      return Effect.fail(
        new StateQueueError({
          message:
            "E_MERGE_UNEXPECTED_FEE_CREDIT: Zero-fee block must not attach a feeCredit plan",
          cause: { operatorVkey },
        }),
      );
    }
    return Effect.succeed({
      applyToTx: (tx) => tx,
      resolveApproach: () => null,
      referenceScripts: [],
    });
  }

  if (feeCredit === null) {
    return Effect.fail(
      new StateQueueError({
        message:
          "E_MERGE_FEE_CREDIT_REQUIRED: Fee-bearing block requires feeCredit plan",
        cause: { operatorVkey, totalFees: totalFees.toString() },
      }),
    );
  }

  const operator = operatorVkey.toLowerCase();
  const feeAccountsAddress = contracts.feeAccounts.spendingScriptAddress;
  const feeAccountsPolicyId = contracts.feeAccounts.policyId;

  if (feeCredit.kind === "credit-existing") {
    const node = feeCredit.feeAccountNode;
    return Effect.gen(function* () {
      const { feeAccount } = yield* requireOperatorFeeAccountNode(
        node,
        operator,
      ).pipe(
        Effect.mapError(
          (err) =>
            new StateQueueError({
              message: `E_MERGE_INVALID_FEE_ACCOUNT: ${err.message}`,
              cause: err.cause,
            }),
        ),
      );
      const unit = feeAccountUnit(feeAccountsPolicyId, operator);
      const updatedAccrued = feeAccount.accrued_lovelace + totalFees;
      const updatedDatumCbor = encodeFeeAccountNodeDatum(
        operator,
        node.datum.next,
        updatedAccrued,
      );
      const continuedLovelace = preserveOrRaiseFeeAccountLovelace(
        lucid,
        feeAccountsAddress,
        unit,
        updatedDatumCbor,
        node.utxo.assets.lovelace,
      );

      const creditSpendRedeemer: BuildTxWithRedeemer = (ctx) => {
        requireOwnSpendPurpose(ctx, node.utxo, "fee-accounts CreditFees spend");
        const feeAccountOutputIndex = requireUniqueOutputIndex(
          ctx.outputs,
          (output) =>
            output.address === feeAccountsAddress &&
            outputDatumCborMatches(output, updatedDatumCbor) &&
            (output.assets[unit] ?? 0n) === 1n,
          "fee-accounts CreditFees continued output",
        );
        const stateQueueMintRedeemerIndex = requireMintRedeemerIndex(
          ctx,
          stateQueuePolicyId,
          "state-queue merge mint",
        );
        return Data.to(
          {
            CreditFees: {
              credited_amount: totalFees,
              fee_account_output_index: feeAccountOutputIndex,
              state_queue_mint_redeemer_index: stateQueueMintRedeemerIndex,
            },
          },
          FeeAccountsSpendRedeemer,
        );
      };

      return {
        referenceScripts:
          feeAccountsSpendingRefScript === undefined
            ? []
            : [feeAccountsSpendingRefScript],
        applyToTx: (tx) => {
          let nextTx = tx
            .collectFrom([node.utxo], creditSpendRedeemer)
            .pay.ToContract(
              feeAccountsAddress,
              { kind: "inline", value: updatedDatumCbor },
              { lovelace: continuedLovelace, [unit]: 1n },
            );
          if (feeAccountsSpendingRefScript === undefined) {
            nextTx = nextTx.attach.Script(contracts.feeAccounts.spendingScript);
          }
          return nextTx;
        },
        resolveApproach: (ctx) => ({
          CreditExistingFeeAccount: {
            fee_account_input_index: requireInputIndex(
              ctx,
              node.utxo,
              "fee-accounts CreditFees input",
            ),
            fee_account_redeemer_index: requireSpendRedeemerIndex(
              ctx,
              node.utxo,
              "fee-accounts CreditFees spend",
            ),
          },
        }),
      };
    });
  }

  // kind === "create-and-credit"
  const anchor = feeCredit.anchorNode;
  if (!isValidFeeAccountInsertAnchor(anchor, operator)) {
    return Effect.fail(
      new StateQueueError({
        message:
          "E_MERGE_INVALID_FEE_ACCOUNT_ANCHOR: Anchor node does not bracket operator in ascending fee_accounts order",
        cause: { operatorVkey: operator, assetName: anchor.assetName },
      }),
    );
  }
  const anchorUnit = toUnit(feeAccountsPolicyId, anchor.assetName);
  const newNodeUnit = feeAccountUnit(feeAccountsPolicyId, operator);
  const continuedAnchorDatumCbor = encodeContinuedFeeAccountElementDatum(
    anchor,
    { Key: { key: operator } },
  );
  const newNodeDatumCbor = encodeFeeAccountNodeDatum(
    operator,
    anchor.datum.next,
    totalFees,
  );
  const continuedAnchorLovelace = preserveOrRaiseFeeAccountLovelace(
    lucid,
    feeAccountsAddress,
    anchorUnit,
    continuedAnchorDatumCbor,
    anchor.utxo.assets.lovelace,
  );

  const createMintRedeemer: BuildTxWithRedeemer = (ctx) => {
    requireOwnMintPurpose(
      ctx,
      feeAccountsPolicyId,
      "fee-accounts CreateAndCredit mint",
    );
    const anchorOutputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      (output) =>
        output.address === feeAccountsAddress &&
        outputDatumCborMatches(output, continuedAnchorDatumCbor) &&
        (output.assets[anchorUnit] ?? 0n) === 1n,
      "fee-accounts CreateAndCredit continued anchor",
    );
    const insertedNodeOutputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      (output) =>
        output.address === feeAccountsAddress &&
        outputDatumCborMatches(output, newNodeDatumCbor) &&
        (output.assets[newNodeUnit] ?? 0n) === 1n,
      "fee-accounts CreateAndCredit inserted node",
    );
    const stateQueueMintRedeemerIndex = requireMintRedeemerIndex(
      ctx,
      stateQueuePolicyId,
      "state-queue merge mint",
    );
    return Data.to(
      {
        CreateAndCredit: {
          operator,
          credited_amount: totalFees,
          anchor_element_output_index: anchorOutputIndex,
          inserted_node_output_index: insertedNodeOutputIndex,
          state_queue_mint_redeemer_index: stateQueueMintRedeemerIndex,
        },
      },
      FeeAccountsMintRedeemer,
    );
  };

  return Effect.succeed({
    referenceScripts: [
      ...(feeAccountsSpendingRefScript === undefined
        ? []
        : [feeAccountsSpendingRefScript]),
      ...(feeAccountsMintingRefScript === undefined
        ? []
        : [feeAccountsMintingRefScript]),
    ],
    applyToTx: (tx) => {
      let nextTx = tx
        .collectFrom(
          [anchor.utxo],
          Data.to("ListStateTransition", FeeAccountsSpendRedeemer),
        )
        .pay.ToContract(
          feeAccountsAddress,
          { kind: "inline", value: continuedAnchorDatumCbor },
          { lovelace: continuedAnchorLovelace, [anchorUnit]: 1n },
        )
        .pay.ToContract(
          feeAccountsAddress,
          { kind: "inline", value: newNodeDatumCbor },
          { [newNodeUnit]: 1n },
        )
        .mintAssets({ [newNodeUnit]: 1n }, createMintRedeemer);
      if (feeAccountsSpendingRefScript === undefined) {
        nextTx = nextTx.attach.Script(contracts.feeAccounts.spendingScript);
      }
      if (feeAccountsMintingRefScript === undefined) {
        nextTx = nextTx.attach.Script(contracts.feeAccounts.mintingScript);
      }
      return nextTx;
    },
    resolveApproach: (ctx) => ({
      CreateAndCreditFeeAccount: {
        fee_accounts_mint_redeemer_index: requireMintRedeemerIndex(
          ctx,
          feeAccountsPolicyId,
          "fee-accounts CreateAndCredit mint",
        ),
      },
    }),
  });
};
