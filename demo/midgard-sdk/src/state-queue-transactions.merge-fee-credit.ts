import {
  type BuildTxWithRedeemer,
  Data,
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
import { outputMatchesElement } from "./tx-output-utils.js";

export type MergeFeeCreditWiring = {
  readonly applyToTx: (tx: TxBuilder) => TxBuilder;
  readonly resolveApproach: (ctx: RedeemerContext) => FeeCreditApproach | null;
  readonly referenceScripts: readonly UTxO[];
};

export const prepareMergeFeeCreditProgram = ({
  contracts,
  stateQueuePolicyId,
  operatorVkey,
  totalFees,
  feeCredit,
  feeAccountsSpendingRefScript,
  feeAccountsMintingRefScript,
}: {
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

      const creditSpendRedeemer: BuildTxWithRedeemer = (ctx) => {
        requireOwnSpendPurpose(ctx, node.utxo, "fee-accounts CreditFees spend");
        const feeAccountOutputIndex = requireUniqueOutputIndex(
          ctx.outputs,
          (output) =>
            outputMatchesElement({
              output,
              address: feeAccountsAddress,
              datum: updatedDatumCbor,
              unit,
            }),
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
              { lovelace: node.utxo.assets.lovelace, [unit]: 1n },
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

  const createMintRedeemer: BuildTxWithRedeemer = (ctx) => {
    requireOwnMintPurpose(
      ctx,
      feeAccountsPolicyId,
      "fee-accounts CreateAndCredit mint",
    );
    const anchorOutputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      (output) =>
        outputMatchesElement({
          output,
          address: feeAccountsAddress,
          datum: continuedAnchorDatumCbor,
          unit: anchorUnit,
        }),
      "fee-accounts CreateAndCredit continued anchor",
    );
    const insertedNodeOutputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      (output) =>
        outputMatchesElement({
          output,
          address: feeAccountsAddress,
          datum: newNodeDatumCbor,
          unit: newNodeUnit,
        }),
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
          { lovelace: anchor.utxo.assets.lovelace, [anchorUnit]: 1n },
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
