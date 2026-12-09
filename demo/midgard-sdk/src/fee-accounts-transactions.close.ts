import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type MidgardValidators, outputReferenceFromUTxO } from "./common.js";
import {
  encodeContinuedFeeAccountElementDatum,
  type FeeAccountNode,
  FeeAccountsError,
  FeeAccountsMintRedeemer,
  FeeAccountsSpendRedeemer,
  feeAccountUnit,
  preserveOrRaiseFeeAccountLovelace,
  requireOperatorFeeAccountNode,
} from "./fee-accounts.js";
import { completeTxWithLocalUPLCEvalProgram } from "./tx-completion.js";
import {
  requireOwnMintPurpose,
  requireUniqueOutputIndex,
} from "./tx-context-redeemer.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

export type CloseEmptyFeeAccountReferenceScripts = {
  readonly feeAccountsSpending?: UTxO;
  readonly feeAccountsMinting?: UTxO;
};

export type BuildCloseEmptyFeeAccountTxParams = {
  readonly lucid: LucidEvolution;
  readonly contracts: Pick<MidgardValidators, "feeAccounts">;
  readonly operatorKeyHash: string;
  readonly anchorNode: FeeAccountNode;
  readonly feeAccountNode: FeeAccountNode;
  readonly referenceScripts?: CloseEmptyFeeAccountReferenceScripts;
  readonly presetWalletInputs?: readonly UTxO[];
};

/**
 * Builds the operator-signed `CloseEmptyAccount` transaction: burns the
 * operator's zero-balance `fee_accounts` node NFT, relinks its predecessor
 * anchor, and reclaims the node's min-ADA.
 */
export const buildCloseEmptyFeeAccountTxProgram = ({
  lucid,
  contracts,
  operatorKeyHash,
  anchorNode,
  feeAccountNode,
  referenceScripts,
  presetWalletInputs,
}: BuildCloseEmptyFeeAccountTxParams): Effect.Effect<
  TxSignBuilder,
  FeeAccountsError
> =>
  Effect.gen(function* () {
    const { operator, feeAccount } = yield* requireOperatorFeeAccountNode(
      feeAccountNode,
      operatorKeyHash,
    );
    if (feeAccount.accrued_lovelace !== 0n) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message:
            "Cannot close a fee account with a non-zero accrued balance; claim fees first",
          cause: `accrued_lovelace=${feeAccount.accrued_lovelace.toString()}`,
        }),
      );
    }
    if (
      anchorNode.datum.next === "Empty" ||
      anchorNode.datum.next.Key.key.toLowerCase() !== operator
    ) {
      return yield* Effect.fail(
        new FeeAccountsError({
          message:
            "Provided anchor node does not link to the operator fee account",
          cause: `operator=${operator}`,
        }),
      );
    }

    const anchorUnit = toUnit(
      contracts.feeAccounts.policyId,
      anchorNode.assetName,
    );
    const removedUnit = feeAccountUnit(
      contracts.feeAccounts.policyId,
      operator,
    );
    const continuedAnchorDatumCbor = encodeContinuedFeeAccountElementDatum(
      anchorNode,
      feeAccountNode.datum.next,
    );
    const continuedAnchorLovelace = preserveOrRaiseFeeAccountLovelace(
      lucid,
      contracts.feeAccounts.spendingScriptAddress,
      anchorUnit,
      continuedAnchorDatumCbor,
      anchorNode.utxo.assets.lovelace,
    );

    const closeMintRedeemer: BuildTxWithRedeemer = (ctx) => {
      requireOwnMintPurpose(
        ctx,
        contracts.feeAccounts.policyId,
        "fee-accounts CloseEmptyAccount mint",
      );
      const anchorElementOutputIndex = requireUniqueOutputIndex(
        ctx.outputs,
        (output) =>
          output.address === contracts.feeAccounts.spendingScriptAddress &&
          outputDatumCborMatches(output, continuedAnchorDatumCbor) &&
          (output.assets[anchorUnit] ?? 0n) === 1n,
        "fee-accounts CloseEmptyAccount continued anchor",
      );
      return Data.to(
        {
          CloseEmptyAccount: {
            anchor_element_input_outref: outputReferenceFromUTxO(
              anchorNode.utxo,
            ),
            anchor_element_output_index: anchorElementOutputIndex,
          },
        },
        FeeAccountsMintRedeemer,
      );
    };

    const refInputs = [
      ...(referenceScripts?.feeAccountsSpending === undefined
        ? []
        : [referenceScripts.feeAccountsSpending]),
      ...(referenceScripts?.feeAccountsMinting === undefined
        ? []
        : [referenceScripts.feeAccountsMinting]),
    ];

    let tx = lucid
      .newTx()
      .collectFrom(
        [anchorNode.utxo, feeAccountNode.utxo],
        Data.to("ListStateTransition", FeeAccountsSpendRedeemer),
      )
      .pay.ToContract(
        contracts.feeAccounts.spendingScriptAddress,
        { kind: "inline", value: continuedAnchorDatumCbor },
        { lovelace: continuedAnchorLovelace, [anchorUnit]: 1n },
      )
      .mintAssets({ [removedUnit]: -1n }, closeMintRedeemer)
      .addSignerKey(operator);

    if (refInputs.length > 0) {
      tx = tx.readFrom(refInputs);
    }
    if (referenceScripts?.feeAccountsSpending === undefined) {
      tx = tx.attach.Script(contracts.feeAccounts.spendingScript);
    }
    if (referenceScripts?.feeAccountsMinting === undefined) {
      tx = tx.attach.Script(contracts.feeAccounts.mintingScript);
    }

    return yield* completeTxWithLocalUPLCEvalProgram(
      tx,
      (cause) =>
        new FeeAccountsError({
          message: "Failed to build CloseEmptyAccount transaction",
          cause: formatUnknownError(cause),
        }),
      presetWalletInputs,
    );
  });
