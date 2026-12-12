import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  type BuildTxWithRedeemer,
  type LucidEvolution,
  type TxBuilder,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type {
  AuthenticatedValidator,
  StateQueueValidator,
  WithdrawalValidator,
} from "./common.js";
import { type DaCommitProof, daVerifierWithdrawal } from "./da-commit-proof.js";
import { type Header } from "./ledger-state.js";
import {
  encodeStateQueueYieldRedeemer,
  StateQueueError,
  type StateQueueUTxO,
} from "./state-queue.js";
import {
  encodeStateQueueCommitRedeemer,
  encodeStateQueueLinkedListMutationSpendRedeemer,
  requireOperatorWalletInputs,
  requireUniqueContextOutputIndex,
  type StateQueueCommitLayout,
  type StateQueueCommitWitnessContext,
} from "./state-queue-transactions.commit-layout-fields.js";
import { completeOptionsWithLocalEval } from "./tx-completion.js";
import { requireReferenceInputIndex as requireContextReferenceInputIndex } from "./tx-context-redeemer.js";
import { dedupeAndSortUtxos } from "./tx-out-ref-order.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

const deriveCommitLayoutFromRedeemerContext = ({
  ctx,
  schedulerRefInput,
  activeOperatorRefInput,
  stateQueueCommitYieldScriptRef,
  stateQueueAddress,
  headerNodeUnit,
  headerNodeDatum,
  previousHeaderNodeDatum,
}: {
  readonly ctx: Parameters<BuildTxWithRedeemer>[0];
  readonly schedulerRefInput: UTxO;
  readonly activeOperatorRefInput: UTxO;
  readonly stateQueueCommitYieldScriptRef: UTxO;
  readonly stateQueueAddress: string;
  readonly headerNodeUnit: string;
  readonly headerNodeDatum: string;
  readonly previousHeaderNodeDatum: string;
}): StateQueueCommitLayout => ({
  yieldToRefInputIndex: requireContextReferenceInputIndex(
    ctx,
    stateQueueCommitYieldScriptRef,
    "state-queue commit yield target",
  ),
  schedulerRefInputIndex: requireContextReferenceInputIndex(
    ctx,
    schedulerRefInput,
    "state-queue commit scheduler",
  ),
  newBlockOutputIndex: requireUniqueContextOutputIndex(
    ctx.outputs,
    (output) =>
      output.address === stateQueueAddress &&
      outputDatumCborMatches(output, headerNodeDatum) &&
      (output.assets[headerNodeUnit] ?? 0n) === 1n,
    "state-queue commit new header",
  ),
  continuedLatestBlockOutputIndex: requireUniqueContextOutputIndex(
    ctx.outputs,
    (output) =>
      output.address === stateQueueAddress &&
      outputDatumCborMatches(output, previousHeaderNodeDatum),
    "state-queue commit continued latest header",
  ),
  activeOperatorRefInputIndex: requireContextReferenceInputIndex(
    ctx,
    activeOperatorRefInput,
    "state-queue commit active operator",
  ),
});

export type DeterministicCommitTxBuilderInput = {
  readonly contracts: CommitBlockHeaderParams["contracts"];
  readonly witness: StateQueueCommitWitnessContext;
  readonly daCommitProofs: readonly DaCommitProof[];
  readonly daVerifierRewardAddress: string;
  readonly headerNodeUnit: string;
  readonly appendedNodeDatumCbor: string;
  readonly previousHeaderNodeDatumCbor: string;
  readonly commitMintAssets: Readonly<Record<string, bigint>>;
  readonly yieldRewardAddress: string;
  readonly makeBaseCommitTx: (
    stateQueueCommitSpendRedeemer: BuildTxWithRedeemer | string,
  ) => TxBuilder;
};

export const buildDeterministicCommitTxBuilder = ({
  contracts,
  witness,
  daCommitProofs,
  daVerifierRewardAddress,
  headerNodeUnit,
  appendedNodeDatumCbor,
  previousHeaderNodeDatumCbor,
  commitMintAssets,
  yieldRewardAddress,
  makeBaseCommitTx,
}: DeterministicCommitTxBuilderInput): Effect.Effect<
  TxSignBuilder,
  StateQueueError
> =>
  Effect.gen(function* () {
    const presetWalletInputs = yield* requireOperatorWalletInputs(
      witness.operatorWalletInputs,
      "state_queue commit tx",
    );

    const referenceInputs = dedupeAndSortUtxos([
      witness.schedulerRefInput,
      witness.correctionLockRefInput.utxo,
      witness.activeOperatorRefInput,
      witness.stateQueueCommitYieldScriptRef,
      ...(witness.stateQueueSpendingScriptRef === undefined
        ? []
        : [witness.stateQueueSpendingScriptRef]),
      ...(witness.stateQueueMintingScriptRef === undefined
        ? []
        : [witness.stateQueueMintingScriptRef]),
      ...(witness.daVerifierScriptRef === undefined
        ? []
        : [witness.daVerifierScriptRef]),
      ...(witness.daVerifierExtraRefInputs ?? []),
    ]);

    const layoutFromContext = (
      ctx: Parameters<BuildTxWithRedeemer>[0],
    ): StateQueueCommitLayout =>
      deriveCommitLayoutFromRedeemerContext({
        ctx,
        schedulerRefInput: witness.schedulerRefInput,
        activeOperatorRefInput: witness.activeOperatorRefInput,
        stateQueueCommitYieldScriptRef: witness.stateQueueCommitYieldScriptRef,
        stateQueueAddress: contracts.stateQueue.spendingScriptAddress,
        headerNodeUnit,
        headerNodeDatum: appendedNodeDatumCbor,
        previousHeaderNodeDatum: previousHeaderNodeDatumCbor,
      });
    const stateQueueCommitSpendRedeemer = (() =>
      encodeStateQueueLinkedListMutationSpendRedeemer()) satisfies BuildTxWithRedeemer;
    const stateQueueCommitMintRedeemer = ((ctx) =>
      encodeStateQueueCommitRedeemer(
        witness.operatorKeyHash,
        layoutFromContext(ctx),
      )) satisfies BuildTxWithRedeemer;

    const makeCommitTx = () => {
      let tx = makeBaseCommitTx(stateQueueCommitSpendRedeemer)
        .readFrom(referenceInputs)
        .addSignerKey(witness.operatorKeyHash);
      const extraSigners = new Set(
        daCommitProofs.flatMap((proof) => proof.extraRequiredSigners ?? []),
      );
      for (const signerKeyHash of extraSigners) {
        if (signerKeyHash !== witness.operatorKeyHash) {
          tx = tx.addSignerKey(signerKeyHash);
        }
      }
      tx = tx
        .mintAssets(commitMintAssets, stateQueueCommitMintRedeemer)
        .withdraw(yieldRewardAddress, 0n, (() =>
          encodeStateQueueYieldRedeemer()) satisfies BuildTxWithRedeemer)
        .withdraw(
          daVerifierRewardAddress,
          0n,
          daVerifierWithdrawal(daCommitProofs),
        );
      const withStateQueueSpendingScript =
        witness.stateQueueSpendingScriptRef === undefined
          ? tx.attach.Script(contracts.stateQueue.spendingScript)
          : tx;
      const withStateQueueMintingScript =
        witness.stateQueueMintingScriptRef === undefined
          ? withStateQueueSpendingScript.attach.Script(
              contracts.stateQueue.mintingScript,
            )
          : withStateQueueSpendingScript;
      return witness.daVerifierScriptRef === undefined
        ? withStateQueueMintingScript.attach.Script(
            contracts.daVerifier.withdrawalScript,
          )
        : withStateQueueMintingScript;
    };

    return yield* Effect.tryPromise({
      try: () =>
        makeCommitTx().complete(
          completeOptionsWithLocalEval({ presetWalletInputs }),
        ),
      catch: (cause) =>
        new StateQueueError({
          message: `Failed to build block header commitment transaction with final redeemer context: ${formatUnknownError(
            cause,
          )}`,
          cause,
        }),
    });
  });

export type CommitBlockHeaderParams = {
  readonly lucid: LucidEvolution;
  readonly contracts: {
    readonly stateQueue: AuthenticatedValidator & {
      readonly yields: Pick<StateQueueValidator["yields"], "commit">;
    };
    readonly daVerifier: WithdrawalValidator;
  };
  readonly latestBlock: StateQueueUTxO;
  /** Ordered by predecessor, from the first new block through the new tail. */
  readonly blocks: readonly {
    readonly header: Header;
    readonly daCommitProof: DaCommitProof;
  }[];
  readonly validFrom: number;
  readonly validTo: number;
  readonly witness: StateQueueCommitWitnessContext;
};

export type CommitBlockHeaderResult = {
  readonly tx: TxSignBuilder;
  readonly newHeaderHashes: readonly string[];
  /** Ordered like the headers, including links to successors in this append. */
  readonly newNodeDatumCbors: readonly string[];
};
