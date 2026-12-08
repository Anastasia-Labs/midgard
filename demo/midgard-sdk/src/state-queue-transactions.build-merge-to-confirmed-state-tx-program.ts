import { assetsEqual } from "@al-ft/midgard-core/assets";
import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  type Assets,
  type BuildTxWithRedeemer,
  credentialToAddress,
  Data,
  getAddressDetails,
  keyHashToCredential,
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
import { OutputReference, outputReferenceFromUTxO } from "./common.js";
import {
  CorrectionLockDatum,
  type CorrectionLockUTxO,
} from "./correction-lock.js";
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
  mmrAppendRoot,
  type MmrAppendWitness,
  toMmrAppendWitnessData,
} from "./mmr.js";
import {
  encodeStateQueueYieldRedeemer,
  getConfirmedStateFromStateQueueDatum,
  MERGE_BOUNTY_CAP_LOVELACE,
  StateQueueError,
  type StateQueueFetchConfig,
  StateQueueRedeemer,
  type StateQueueUTxO,
} from "./state-queue.js";
import {
  encodeStateQueueLinkedListMutationSpendRedeemer,
  requireUniqueContextOutputIndex,
} from "./state-queue-transactions.commit-layout-fields.js";
import { completeOptionsWithLocalEval } from "./tx-completion.js";
import {
  requireOwnMintPurpose,
  requireReferenceInputIndex,
} from "./tx-context-redeemer.js";
import { outputDatumCborMatches } from "./tx-output-utils.js";

export type StateQueueMergeReferenceScripts = {
  readonly stateQueueSpending?: UTxO;
  readonly stateQueueMinting?: UTxO;
};

export type MergeToConfirmedStateParams = {
  readonly lucid: LucidEvolution;
  readonly fetchConfig: StateQueueFetchConfig;
  readonly contracts: MidgardValidators;
  readonly confirmedUTxO: StateQueueUTxO;
  readonly firstBlockUTxO: StateQueueUTxO;
  readonly validFrom: number;
  readonly presetWalletInputs?: readonly UTxO[];
  /** Authenticated deployment singleton; merge is permitted only while Idle. */
  readonly correctionLockRefInput: CorrectionLockUTxO;
  readonly stateQueueMergeYieldRefInput: UTxO;
  readonly referenceScripts?: StateQueueMergeReferenceScripts;
  /**
   * Required when the merged header has non-empty `withdrawalsRoot` or
   * `forcedTransactionsRoot`; must be `null` or omitted otherwise.
   */
  readonly mmrAppendWitness?: MmrAppendWitness | null;
  /**
   * Whether the committing block producer (`header.operatorVkey`) signs this
   * merge tx. Defaults to inspecting the active Lucid wallet payment key hash.
   */
  readonly producerSigns?: boolean;
  /**
   * Optional explicit reimbursement paid to the producer on permissionless
   * merges (must be >= `inputHeaderLovelace - MERGE_BOUNTY_CAP_LOVELACE`).
   */
  readonly producerReimbursementLovelace?: bigint;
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
  firstBlockUTxO,
  validFrom,
  presetWalletInputs,
  correctionLockRefInput,
  stateQueueMergeYieldRefInput,
  referenceScripts,
  mmrAppendWitness = null,
  producerSigns,
  producerReimbursementLovelace,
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
    if (confirmedStateNextHeaderProtocolVersion(confirmedStateData) === null) {
      return yield* Effect.fail(
        new StateQueueError({
          message: "Failed to build merge transaction",
          cause: `invalid confirmed state protocol identity version=${confirmedStateData.protocolVersion.toString()},header_hash=${confirmedStateData.headerHash}`,
        }),
      );
    }
    const firstBlockNode = yield* getStateQueueNodeFromStateQueueDatum(
      firstBlockUTxO.datum,
    );
    if (firstBlockNode.proven_fraud !== null) {
      return yield* Effect.fail(
        new StateQueueError({
          message: "Refusing to merge a header with completed fraud",
          cause: `proof=${firstBlockNode.proven_fraud}; state correction is required`,
        }),
      );
    }
    const blockHeader = firstBlockNode.header;
    if (firstBlockUTxO.datum.key === "Empty") {
      return yield* Effect.fail(
        new StateQueueError({
          message: "Failed to build merge transaction",
          cause: "first queued block cannot be a root node",
        }),
      );
    }
    const headerNodeKey = firstBlockUTxO.datum.key.Key.key;
    const recomputedHeaderHash = yield* hashBlockHeader(blockHeader);
    if (recomputedHeaderHash !== headerNodeKey) {
      return yield* Effect.fail(
        new StateQueueError({
          message:
            "Failed to build merge transaction: queued block key/hash mismatch",
          cause: `datumKey=${headerNodeKey},computed=${recomputedHeaderHash}`,
        }),
      );
    }

    const needsMmr = headerNeedsMmrEntry(
      blockHeader.withdrawalsRoot,
      blockHeader.forcedTransactionsRoot,
    );
    if (needsMmr && mmrAppendWitness === null) {
      return yield* Effect.fail(
        mergeStateQueueError(
          "E_MERGE_MMR_WITNESS_REQUIRED",
          "Block carries withdrawals or forced tx orders and requires mmrAppendWitness",
          {
            headerNodeKey,
            withdrawalsRoot: blockHeader.withdrawalsRoot,
            forcedTransactionsRoot: blockHeader.forcedTransactionsRoot,
          },
        ),
      );
    }
    if (!needsMmr && mmrAppendWitness !== null) {
      return yield* Effect.fail(
        mergeStateQueueError(
          "E_MERGE_UNEXPECTED_MMR_WITNESS",
          "Pure-L2 or deposit-only block must not pass an mmrAppendWitness",
          { headerNodeKey },
        ),
      );
    }

    const nextEventBlocksCount = needsMmr
      ? confirmedStateData.eventBlocksCount + 1n
      : confirmedStateData.eventBlocksCount;
    const nextMmrRoot = needsMmr
      ? yield* Effect.try({
          try: () =>
            mmrAppendRoot(
              confirmedStateData.eventBlocksCount,
              confirmedStateData.mmrRoot,
              blockHeader.withdrawalsRoot,
              blockHeader.forcedTransactionsRoot,
              mmrAppendWitness!,
            ),
          catch: (cause) =>
            mergeStateQueueError(
              "E_MERGE_INVALID_MMR_WITNESS",
              "Failed to advance ConfirmedState MMR root from mmrAppendWitness",
              { remote: formatUnknownError(cause) },
            ),
        })
      : confirmedStateData.mmrRoot;

    const updatedConfirmedState: ConfirmedState = {
      headerHash: headerNodeKey,
      prevHeaderHash: confirmedStateData.headerHash,
      utxoRoot: blockHeader.utxosRoot,
      startTime: confirmedStateData.startTime,
      endTime: blockHeader.endTime,
      protocolVersion: blockHeader.protocolVersion,
      eventBlocksCount: nextEventBlocksCount,
      mmrRoot: nextMmrRoot,
    };
    const updatedConfirmedNodeDatum: LinkedListNodeView = {
      ...confirmedUTxO.datum,
      data: castConfirmedStateToData(
        updatedConfirmedState,
      ) as LinkedListNodeView["data"],
      next: firstBlockUTxO.datum.next,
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

    const walletIsProducer =
      producerSigns ??
      (yield* Effect.tryPromise({
        try: async () => {
          const walletAddress = await lucid.wallet().address();
          const paymentCred =
            getAddressDetails(walletAddress).paymentCredential;
          return (
            paymentCred?.type === "Key" &&
            paymentCred.hash === blockHeader.operatorVkey
          );
        },
        catch: () => false,
      }).pipe(Effect.catchAll(() => Effect.succeed(false))));

    const inputHeaderLovelace = firstBlockUTxO.utxo.assets.lovelace ?? 0n;
    const minReimbursementLovelace =
      inputHeaderLovelace > MERGE_BOUNTY_CAP_LOVELACE
        ? inputHeaderLovelace - MERGE_BOUNTY_CAP_LOVELACE
        : 0n;
    const reimbursementLovelace =
      producerReimbursementLovelace ?? minReimbursementLovelace;
    if (!walletIsProducer && reimbursementLovelace < minReimbursementLovelace) {
      return yield* Effect.fail(
        mergeStateQueueError(
          "E_MERGE_REIMBURSEMENT_BELOW_FLOOR",
          "Permissionless merge producer reimbursement is below inputHeaderLovelace - MERGE_BOUNTY_CAP_LOVELACE",
          {
            reimbursementLovelace,
            minReimbursementLovelace,
            inputHeaderLovelace,
          },
        ),
      );
    }

    const producerReimbursement = walletIsProducer
      ? null
      : {
          address: credentialToAddress(
            network,
            keyHashToCredential(blockHeader.operatorVkey),
          ),
          lovelace: reimbursementLovelace,
          datumCbor: Data.to(
            outputReferenceFromUTxO(firstBlockUTxO.utxo),
            OutputReference,
          ),
        };

    const stateQueueAssetsToBurn: Assets = {
      [toUnit(fetchConfig.stateQueuePolicyId, firstBlockUTxO.assetName)]: -1n,
    };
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
          assetsEqual(output.assets, confirmedUTxO.utxo.assets),
        "state-queue merge confirmed state",
      );
      const producerReimbursementOutputIndex =
        producerReimbursement === null
          ? null
          : requireUniqueContextOutputIndex(
              ctx.outputs,
              (output) =>
                output.address === producerReimbursement.address &&
                outputDatumCborMatches(
                  output,
                  producerReimbursement.datumCbor,
                ) &&
                output.scriptRef === undefined &&
                assetsEqual(output.assets, {
                  lovelace: producerReimbursement.lovelace,
                }),
              "state-queue merge producer reimbursement",
            );
      return Data.to(
        {
          MergeToConfirmedStateV1: {
            yield_to_ref_input_index: yieldToRefInputIndex,
            header_node_key: headerNodeKey,
            confirmed_state_input_outref: outputReferenceFromUTxO(
              confirmedUTxO.utxo,
            ),
            confirmed_state_output_index: confirmedStateOutputIndex,
            mmr_append_witness:
              mmrAppendWitness === null
                ? null
                : toMmrAppendWitnessData(mmrAppendWitness),
            producer_reimbursement_output_index:
              producerReimbursementOutputIndex,
          },
        },
        StateQueueRedeemer,
      );
    }) satisfies BuildTxWithRedeemer;

    let tx = lucid
      .newTx()
      .validFrom(validFrom)
      .collectFrom(
        [confirmedUTxO.utxo, firstBlockUTxO.utxo],
        encodeStateQueueLinkedListMutationSpendRedeemer(),
      )
      .readFrom(mergeReferenceInputs)
      .pay.ToContract(
        fetchConfig.stateQueueAddress,
        { kind: "inline", value: encodedConfirmedNodeDatum },
        confirmedUTxO.utxo.assets,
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
    if (walletIsProducer) {
      tx = tx.addSignerKey(blockHeader.operatorVkey);
    } else if (producerReimbursement !== null) {
      tx = tx.pay.ToAddressWithData(
        producerReimbursement.address,
        { kind: "inline", value: producerReimbursement.datumCbor },
        { lovelace: producerReimbursement.lovelace },
      );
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
          "Failed to finalize the transaction for merging oldest block into confirmed state",
          { remote: formatUnknownError(cause) },
        ),
    });
    return { tx: txBuilder };
  });
