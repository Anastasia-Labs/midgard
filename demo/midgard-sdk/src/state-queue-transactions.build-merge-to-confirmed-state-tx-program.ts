import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  type Assets,
  type BuildTxWithRedeemer,
  Data,
  getAddressDetails,
  type LucidEvolution,
  toUnit,
  type TxSignBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "./cardano-addresses.js";
import type {
  DataCoercionError,
  HashingError,
  MidgardValidators,
} from "./common.js";
import {
  CorrectionLockDatum,
  type CorrectionLockUTxO,
} from "./correction-lock.js";
import type { MergeFeeCreditPlan } from "./fee-accounts.js";
import {
  castConfirmedStateToData,
  type ConfirmedState,
  confirmedStateNextHeaderProtocolVersion,
  getStateQueueNodeFromStateQueueDatum,
  hashBlockHeader,
} from "./ledger-state.js";
import {
  encodeLinkedListNodeView,
  type LinkedListNodeView,
} from "./linked-list.js";
import {
  headerNeedsMmrEntry,
  mmrAppendBatchRoot,
  type MmrAppendWitness,
  toMmrAppendWitnessData,
} from "./mmr.js";
import {
  encodeStateQueueYieldRedeemer,
  getConfirmedStateFromStateQueueDatum,
  StateQueueError,
  type StateQueueFetchConfig,
  StateQueueRedeemer,
  type StateQueueUTxO,
} from "./state-queue.js";
import {
  encodeStateQueueLinkedListMutationSpendRedeemer,
  requireUniqueContextOutputIndex,
} from "./state-queue-transactions.commit-layout-fields.js";
import { prepareMergeFeeCreditProgram } from "./state-queue-transactions.merge-fee-credit.js";
import { completeOptionsWithLocalEval } from "./tx-completion.js";
import {
  requireInputIndex,
  requireOwnMintPurpose,
  requireReferenceInputIndex,
} from "./tx-context-redeemer.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

export type StateQueueMergeReferenceScripts = {
  readonly stateQueueSpending?: UTxO;
  readonly stateQueueMinting?: UTxO;
  readonly feeAccountsSpending?: UTxO;
  readonly feeAccountsMinting?: UTxO;
};

export type MergeToConfirmedStateParams = {
  readonly lucid: LucidEvolution;
  readonly fetchConfig: StateQueueFetchConfig;
  readonly contracts: MidgardValidators;
  readonly confirmedUTxO: StateQueueUTxO;
  readonly blocks: readonly [StateQueueUTxO, ...StateQueueUTxO[]];
  readonly validFrom: number;
  readonly presetWalletInputs?: readonly UTxO[];
  /** Authenticated deployment singleton; merge is permitted only while Idle. */
  readonly correctionLockRefInput: CorrectionLockUTxO;
  readonly stateQueueMergeYieldRefInput: UTxO;
  readonly referenceScripts?: StateQueueMergeReferenceScripts;
  /**
   * Required when any merged header has non-empty `withdrawalsRoot` or
   * `forcedTransactionsRoot`; must be `null` or omitted otherwise.
   */
  readonly mmrAppendWitness?: MmrAppendWitness | null;
  /** One plan per fee-bearing producer, keyed by verification key hash. */
  readonly feeCredits?: ReadonlyMap<string, MergeFeeCreditPlan>;
  /** Producer keys that sign during priority. Defaults to the active wallet. */
  readonly producerSigners?: readonly string[];
};

export type MergeToConfirmedStateResult = {
  readonly tx: TxSignBuilder;
};

const makeJsonSafe = (value: unknown): unknown => {
  try {
    return JSON.parse(
      JSON.stringify(value, (_key, nestedValue) =>
        typeof nestedValue === "bigint" ? nestedValue.toString() : nestedValue,
      ),
    ) as unknown;
  } catch {
    return formatUnknownError(value);
  }
};

const mergeStateQueueError = (
  errorCode: string,
  message: string,
  cause: unknown,
): StateQueueError =>
  new StateQueueError({
    message: `${errorCode}: ${message}`,
    cause: {
      error_code: errorCode,
      details: makeJsonSafe(cause),
    },
  });

export const buildMergeToConfirmedStateTxProgram = ({
  lucid,
  fetchConfig,
  contracts,
  confirmedUTxO,
  blocks,
  validFrom,
  presetWalletInputs,
  correctionLockRefInput,
  stateQueueMergeYieldRefInput,
  referenceScripts,
  mmrAppendWitness = null,
  feeCredits = new Map<string, MergeFeeCreditPlan>(),
  producerSigners,
}: MergeToConfirmedStateParams): Effect.Effect<
  MergeToConfirmedStateResult,
  StateQueueError | DataCoercionError | HashingError
> =>
  Effect.gen(function* () {
    if (correctionLockRefInput.datum !== "Idle") {
      return yield* Effect.fail(
        new StateQueueError({
          message: "Refusing to merge while state correction is locked",
          cause: Data.to(correctionLockRefInput.datum, CorrectionLockDatum),
        }),
      );
    }
    const { data: confirmedStateData } =
      yield* getConfirmedStateFromStateQueueDatum(confirmedUTxO.datum);
    const protocolVersion =
      confirmedStateNextHeaderProtocolVersion(confirmedStateData);
    if (protocolVersion === null) {
      return yield* Effect.fail(
        new StateQueueError({
          message: "Failed to build merge transaction",
          cause: `invalid confirmed state protocol identity version=${confirmedStateData.protocolVersion.toString()},header_hash=${confirmedStateData.headerHash}`,
        }),
      );
    }
    const headers = yield* Effect.forEach(blocks, (block) =>
      Effect.gen(function* () {
        const node = yield* getStateQueueNodeFromStateQueueDatum(block.datum);
        if (node.proven_fraud !== null) {
          return yield* Effect.fail(
            new StateQueueError({
              message: "Refusing to merge a header with completed fraud",
              cause: node.proven_fraud,
            }),
          );
        }
        const key = yield* hashBlockHeader(node.header);
        if (block.datum.key === "Empty" || block.datum.key.Key.key !== key) {
          return yield* Effect.fail(
            new StateQueueError({
              message:
                "Failed to build merge transaction: queued block key/hash mismatch",
              cause: key,
            }),
          );
        }
        return { ...node.header, key };
      }),
    );
    const blockHeader = headers.at(-1)!;
    const events = headers.filter((h) =>
      headerNeedsMmrEntry(h.withdrawalsRoot, h.forcedTransactionsRoot),
    );
    if ((events.length === 0) !== (mmrAppendWitness === null)) {
      return yield* Effect.fail(
        mergeStateQueueError(
          events.length === 0
            ? "E_MERGE_UNEXPECTED_MMR_WITNESS"
            : "E_MERGE_MMR_WITNESS_REQUIRED",
          "Supply one MMR witness exactly when merging event blocks",
          { events: events.length },
        ),
      );
    }
    const nextMmrRoot =
      mmrAppendWitness === null
        ? confirmedStateData.mmrRoot
        : yield* Effect.try({
            try: () =>
              mmrAppendBatchRoot(
                confirmedStateData.eventBlocksCount,
                confirmedStateData.mmrRoot,
                events,
                mmrAppendWitness,
              ),
            catch: (cause) =>
              mergeStateQueueError(
                "E_MERGE_INVALID_MMR_WITNESS",
                "Failed to advance ConfirmedState MMR",
                formatUnknownError(cause),
              ),
          });

    const updatedConfirmedState: ConfirmedState = {
      headerHash: blockHeader.key,
      prevHeaderHash: headers.at(-2)?.key ?? confirmedStateData.headerHash,
      utxoRoot: blockHeader.utxosRoot,
      startTime: confirmedStateData.startTime,
      endTime: blockHeader.endTime,
      protocolVersion,
      eventBlocksCount:
        confirmedStateData.eventBlocksCount + BigInt(events.length),
      mmrRoot: nextMmrRoot,
    };
    const updatedConfirmedNodeDatum: LinkedListNodeView = {
      ...confirmedUTxO.datum,
      data: castConfirmedStateToData(
        updatedConfirmedState,
      ) as LinkedListNodeView["data"],
      next: blocks.at(-1)!.datum.next,
    };

    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        mergeStateQueueError(
          "E_MERGE_NETWORK_UNDEFINED",
          "Cannot build a state-queue merge yield without a configured Lucid network",
          "lucid.config().network is undefined",
        ),
      );
    }

    const signers =
      producerSigners ??
      (yield* Effect.tryPromise(() => lucid.wallet().address()).pipe(
        Effect.map((address) => getAddressDetails(address).paymentCredential),
        Effect.map((cred) =>
          cred?.type === "Key" &&
          headers.some((h) => h.operatorVkey === cred.hash)
            ? [cred.hash]
            : [],
        ),
        Effect.catchAll(() => Effect.succeed([])),
      ));

    const totals = new Map<string, bigint>();
    for (const { operatorVkey, totalFees } of headers) {
      if (totalFees > 0n)
        totals.set(operatorVkey, (totals.get(operatorVkey) ?? 0n) + totalFees);
    }
    const wiring = yield* Effect.forEach(
      [...totals.keys()].sort(),
      (operatorVkey) =>
        prepareMergeFeeCreditProgram({
          contracts,
          stateQueuePolicyId: fetchConfig.stateQueuePolicyId,
          operatorVkey,
          totalFees: totals.get(operatorVkey)!,
          feeCredit: feeCredits.get(operatorVkey) ?? null,
          feeAccountsSpendingRefScript: referenceScripts?.feeAccountsSpending,
          feeAccountsMintingRefScript: referenceScripts?.feeAccountsMinting,
        }),
    );

    const confirmedStateUnit = toUnit(
      fetchConfig.stateQueuePolicyId,
      confirmedUTxO.assetName,
    );
    const stateQueueAssetsToBurn: Assets = Object.fromEntries(
      blocks.map((block) => [
        toUnit(fetchConfig.stateQueuePolicyId, block.assetName),
        -1n,
      ]),
    );
    const encodedConfirmedNodeDatum = encodeLinkedListNodeView(
      updatedConfirmedNodeDatum,
    );
    const mergeReferenceInputs = [
      correctionLockRefInput.utxo,
      stateQueueMergeYieldRefInput,
      ...(referenceScripts?.stateQueueSpending === undefined
        ? []
        : [referenceScripts.stateQueueSpending]),
      ...(referenceScripts?.stateQueueMinting === undefined
        ? []
        : [referenceScripts.stateQueueMinting]),
      ...new Set(wiring.flatMap((w) => w.referenceScripts)),
    ];

    const stateQueueMergeRedeemer = ((ctx) => {
      requireOwnMintPurpose(
        ctx,
        fetchConfig.stateQueuePolicyId,
        "state-queue merge state_queue mint",
      );
      const yieldToRefInputIndex = requireReferenceInputIndex(
        ctx,
        stateQueueMergeYieldRefInput,
        "state-queue merge yield target",
      );
      const confirmedStateOutputIndex = requireUniqueContextOutputIndex(
        ctx.outputs,
        (output) =>
          output.address === fetchConfig.stateQueueAddress &&
          outputDatumCborMatches(output, encodedConfirmedNodeDatum) &&
          (output.assets[confirmedStateUnit] ?? 0n) === 1n,
        "state-queue merge confirmed state",
      );
      return Data.to(
        {
          MergeToConfirmedStateV1: {
            yield_to_ref_input_index: yieldToRefInputIndex,
            header_input_indices: blocks
              .map((block) => {
                const index = requireInputIndex(ctx, block.utxo, "merge block");
                if (index > 255n)
                  throw new Error("Merge input index exceeds one byte");
                return index.toString(16).padStart(2, "0");
              })
              .join(""),
            confirmed_state_input_index: requireInputIndex(
              ctx,
              confirmedUTxO.utxo,
              "confirmed root",
            ),
            confirmed_state_output_index: confirmedStateOutputIndex,
            mmr_append_witness:
              mmrAppendWitness === null
                ? null
                : toMmrAppendWitnessData(mmrAppendWitness),
            fee_credits: wiring.map((w) => w.resolveApproach(ctx)),
          },
        },
        StateQueueRedeemer,
      );
    }) satisfies BuildTxWithRedeemer;

    let tx = lucid
      .newTx()
      .validFrom(validFrom)
      .collectFrom(
        [confirmedUTxO.utxo, ...blocks.map((block) => block.utxo)],
        encodeStateQueueLinkedListMutationSpendRedeemer(),
      )
      .readFrom(mergeReferenceInputs)
      .pay.ToContract(
        fetchConfig.stateQueueAddress,
        { kind: "inline", value: encodedConfirmedNodeDatum },
        { [confirmedStateUnit]: 1n },
      )
      .mintAssets(stateQueueAssetsToBurn, stateQueueMergeRedeemer)
      .withdraw(
        scriptRewardAddress(
          network,
          contracts.stateQueue.yields.merge.withdrawalScript,
        ),
        0n,
        encodeStateQueueYieldRedeemer(),
      );
    for (const credit of wiring) tx = credit.applyToTx(tx);
    for (const signer of new Set(signers)) {
      tx = tx.addSignerKey(signer);
    }
    if (referenceScripts?.stateQueueSpending === undefined) {
      tx = tx.attach.Script(contracts.stateQueue.spendingScript);
    }
    if (referenceScripts?.stateQueueMinting === undefined) {
      tx = tx.attach.Script(contracts.stateQueue.mintingScript);
    }

    const txBuilder = yield* Effect.tryPromise({
      try: () =>
        tx.complete(completeOptionsWithLocalEval({ presetWalletInputs })),
      catch: (cause) =>
        mergeStateQueueError(
          "E_MERGE_UPLC_EVAL_FAILED",
          "Failed to finalize the state queue merge",
          { remote: formatUnknownError(cause) },
        ),
    });
    return { tx: txBuilder };
  });
