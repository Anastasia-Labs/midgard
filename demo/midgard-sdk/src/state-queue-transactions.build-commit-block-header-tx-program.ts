import { type BuildTxWithRedeemer, Data, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { castActiveOperatorDatumToData } from "./active-operators.js";
import { scriptRewardAddress } from "./cardano-addresses.js";
import type { HashingError } from "./common.js";
import { CorrectionLockDatum } from "./correction-lock.js";
import { castStateQueueNodeToData, hashBlockHeader } from "./ledger-state.js";
import {
  ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX,
  encodeLinkedListNodeView,
  LinkedListDatum,
  linkedListDatumToNodeView,
  type LinkedListNodeView,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
} from "./linked-list.js";
import { StateQueueError } from "./state-queue.js";
import {
  buildDeterministicCommitTxBuilder,
  type CommitBlockHeaderParams,
  type CommitBlockHeaderResult,
} from "./state-queue-transactions.build-deterministic-commit-tx-builder.js";
import {
  ACTIVE_OPERATOR_MATURITY_DURATION_MS,
  COMMIT_MAX_VALIDITY_RANGE_MS,
  commitBlockTimeOfValidTo,
  commitHeaderFitsBlockTime,
  decodeActiveOperatorDatum,
  isCommitValidityInterval,
} from "./state-queue-transactions.commit-layout-fields.js";

export const buildCommitBlockHeaderTxProgram = ({
  lucid,
  contracts,
  latestBlock,
  updatedNodeDatum,
  newHeader,
  daCommitProof,
  validFrom,
  validTo,
  witness,
  headerNodeLovelace,
  activeOperatorMaturityDurationMs = ACTIVE_OPERATOR_MATURITY_DURATION_MS,
}: CommitBlockHeaderParams): Effect.Effect<
  CommitBlockHeaderResult,
  StateQueueError | HashingError
> =>
  Effect.gen(function* () {
    if (witness.correctionLockRefInput.datum !== "Idle") {
      return yield* Effect.fail(
        new StateQueueError({
          message: "Refusing to append while state correction is locked",
          cause: Data.to(
            witness.correctionLockRefInput.datum,
            CorrectionLockDatum,
          ),
        }),
      );
    }
    const blockTime = commitBlockTimeOfValidTo(validTo);
    if (!isCommitValidityInterval({ validFrom, validTo })) {
      return yield* Effect.fail(
        new StateQueueError({
          message:
            "Refusing to build a commit transaction with an invalid bounded validity interval",
          cause: `valid_from_ms=${String(validFrom)},valid_to_ms=${String(validTo)},max_range_ms=${COMMIT_MAX_VALIDITY_RANGE_MS.toString()}`,
        }),
      );
    }
    if (!commitHeaderFitsBlockTime({ header: newHeader, blockTime })) {
      return yield* Effect.fail(
        new StateQueueError({
          message:
            "Refusing to build a commit transaction whose header window does not end by its block time (the inclusive validity upper bound), or that carries L2 transactions without ending at it",
          cause: `header_start_time_ms=${newHeader.startTime.toString()},header_end_time_ms=${newHeader.endTime.toString()},block_time_ms=${blockTime.toString()},l2_transaction_count=${newHeader.l2TransactionCount.toString()},valid_to_ms=${validTo.toString()}`,
        }),
      );
    }
    if (
      daCommitProof.verifierScriptHash !==
      contracts.daVerifier.withdrawalScriptHash
    ) {
      return yield* Effect.fail(
        new StateQueueError({
          message:
            "Refusing to build a commit transaction whose DA commit proof targets a different da_verifier script hash",
          cause: `proof_verifier=${daCommitProof.verifierScriptHash},deployment_verifier=${contracts.daVerifier.withdrawalScriptHash}`,
        }),
      );
    }
    const newHeaderHash = yield* hashBlockHeader(newHeader);
    const headerNodeUnit = toUnit(
      contracts.stateQueue.policyId,
      STATE_QUEUE_NODE_ASSET_NAME_PREFIX + newHeaderHash,
    );
    const commitMintAssets = { [headerNodeUnit]: 1n };
    const headerNodeOutputAssets =
      headerNodeLovelace === undefined
        ? commitMintAssets
        : {
            lovelace: headerNodeLovelace,
            ...commitMintAssets,
          };
    const continuedAnchorAssets = {
      [toUnit(contracts.stateQueue.policyId, latestBlock.assetName)]: 1n,
    };
    const appendedNodeDatum: LinkedListNodeView = {
      key: updatedNodeDatum.next,
      next: "Empty",
      data: castStateQueueNodeToData({
        header: newHeader,
        block_time: blockTime,
        da_commitment: daCommitProof.daCommitment.toString("hex"),
        availability_challenge: null,
        proven_fraud: null,
      }) as LinkedListNodeView["data"],
    };
    const appendedNodeDatumCbor = encodeLinkedListNodeView(appendedNodeDatum);
    const updatedNodeDatumCbor = encodeLinkedListNodeView(updatedNodeDatum);
    const updatedActiveOperatorDatumCbor = yield* Effect.try({
      try: () => {
        const activeOperatorLinkedListDatum = Data.from(
          witness.activeOperatorInput.datum,
          LinkedListDatum,
        );
        const activeOperatorNodeView = linkedListDatumToNodeView(
          activeOperatorLinkedListDatum,
          ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX + witness.operatorKeyHash,
        );
        const activeOperatorDatum = decodeActiveOperatorDatum(
          activeOperatorNodeView.data,
        );
        return encodeLinkedListNodeView({
          ...activeOperatorNodeView,
          data: castActiveOperatorDatumToData({
            ...activeOperatorDatum,
            bond_unlock_time: blockTime + activeOperatorMaturityDurationMs,
          }) as LinkedListNodeView["data"],
        });
      },
      catch: (cause) =>
        new StateQueueError({
          message:
            "Failed to update active-operator bond-hold datum for commit tx",
          cause,
        }),
    });

    const makeBaseCommitTx = (
      stateQueueCommitRedeemer: BuildTxWithRedeemer | string,
    ) =>
      lucid
        .newTx()
        .validFrom(validFrom)
        .validTo(validTo)
        .collectFrom([latestBlock.utxo], stateQueueCommitRedeemer)
        .pay.ToContract(
          contracts.stateQueue.spendingScriptAddress,
          {
            kind: "inline",
            value: appendedNodeDatumCbor,
          },
          headerNodeOutputAssets,
        )
        .pay.ToContract(
          contracts.stateQueue.spendingScriptAddress,
          {
            kind: "inline",
            value: updatedNodeDatumCbor,
          },
          continuedAnchorAssets,
        );

    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        new StateQueueError({
          message:
            "Cannot build a state-queue commit yield without a configured Lucid network",
          cause: "lucid.config().network is undefined",
        }),
      );
    }
    const tx = yield* buildDeterministicCommitTxBuilder({
      contracts,
      witness,
      daCommitProof,
      daVerifierRewardAddress: scriptRewardAddress(
        network,
        contracts.daVerifier.withdrawalScript,
      ),
      headerNodeUnit,
      appendedNodeDatumCbor,
      previousHeaderNodeDatumCbor: updatedNodeDatumCbor,
      updatedActiveOperatorDatumCbor,
      commitMintAssets,
      yieldRewardAddress: scriptRewardAddress(
        network,
        contracts.stateQueue.yields.commit.withdrawalScript,
      ),
      makeBaseCommitTx,
    });

    return { tx, newHeaderHash };
  });
