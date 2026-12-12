import { type BuildTxWithRedeemer, Data, toUnit } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { scriptRewardAddress } from "./cardano-addresses.js";
import type { HashingError } from "./common.js";
import { CorrectionLockDatum } from "./correction-lock.js";
import { MAX_COMMIT_BLOCKS } from "./da-commit-proof.js";
import { castStateQueueNodeToData, hashBlockHeader } from "./ledger-state.js";
import {
  encodeLinkedListNodeView,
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
  COMMIT_MAX_VALIDITY_RANGE_MS,
  commitBlockTimeOfValidTo,
  commitContinuationFitsBlockTime,
  commitHeaderFitsBlockTime,
  isCommitValidityInterval,
} from "./state-queue-transactions.commit-layout-fields.js";

export const buildCommitBlockHeaderTxProgram = ({
  lucid,
  contracts,
  latestBlock,
  blocks,
  validFrom,
  validTo,
  witness,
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
    if (!isCommitValidityInterval({ validFrom, validTo })) {
      return yield* Effect.fail(
        new StateQueueError({
          message:
            "Refusing to build a commit transaction with an invalid bounded validity interval",
          cause: `valid_from_ms=${String(validFrom)},valid_to_ms=${String(validTo)},max_range_ms=${COMMIT_MAX_VALIDITY_RANGE_MS.toString()}`,
        }),
      );
    }
    const blockTime = commitBlockTimeOfValidTo(validTo);
    if (blocks.length < 1 || blocks.length > MAX_COMMIT_BLOCKS) {
      return yield* Effect.fail(
        new StateQueueError({
          message: `Expected 1 to ${String(MAX_COMMIT_BLOCKS)} blocks in a commit`,
          cause: blocks.length,
        }),
      );
    }
    const newHeaderHashes: string[] = [];
    for (const [index, { header, daCommitProof }] of blocks.entries()) {
      if (
        daCommitProof.verifierScriptHash !==
        contracts.daVerifier.withdrawalScriptHash
      ) {
        return yield* Effect.fail(
          new StateQueueError({
            message:
              "Refusing to build a commit transaction whose DA commit proof targets a different da_verifier script hash",
            cause: `block=${String(index)},proof_verifier=${daCommitProof.verifierScriptHash},deployment_verifier=${contracts.daVerifier.withdrawalScriptHash}`,
          }),
        );
      }
      const fits =
        index === 0
          ? commitHeaderFitsBlockTime({ header, blockTime })
          : header.prevHeaderHash === newHeaderHashes[index - 1] &&
            commitContinuationFitsBlockTime({
              header,
              previousHeader: blocks[index - 1]!.header,
              blockTime,
            });
      if (!fits) {
        return yield* Effect.fail(
          new StateQueueError({
            message:
              "Invalid header window or predecessor for state queue append",
            cause: `block=${String(index)},header_start_time_ms=${header.startTime.toString()},header_end_time_ms=${header.endTime.toString()},block_time_ms=${blockTime.toString()}`,
          }),
        );
      }
      newHeaderHashes.push(yield* hashBlockHeader(header));
    }
    const link = (hash: string | undefined): LinkedListNodeView["next"] =>
      hash === undefined ? "Empty" : { Key: { key: hash } };
    const children = blocks.map(({ header, daCommitProof }, index) => ({
      unit: toUnit(
        contracts.stateQueue.policyId,
        STATE_QUEUE_NODE_ASSET_NAME_PREFIX + newHeaderHashes[index]!,
      ),
      datum: encodeLinkedListNodeView({
        key: link(newHeaderHashes[index]),
        next: link(newHeaderHashes[index + 1]),
        data: castStateQueueNodeToData({
          header,
          block_time: blockTime,
          da_commitment: daCommitProof.daCommitment.toString("hex"),
          availability_challenge: null,
          proven_fraud: null,
        }) as LinkedListNodeView["data"],
      }),
    }));
    const updatedNodeDatumCbor = encodeLinkedListNodeView({
      ...latestBlock.datum,
      next: link(newHeaderHashes[0]),
    });
    const makeBaseCommitTx = (
      stateQueueCommitRedeemer: BuildTxWithRedeemer | string,
    ) => {
      let tx = lucid
        .newTx()
        .validFrom(validFrom)
        .validTo(validTo)
        .collectFrom([latestBlock.utxo], stateQueueCommitRedeemer);
      for (const { unit, datum } of children) {
        tx = tx.pay.ToContract(
          contracts.stateQueue.spendingScriptAddress,
          { kind: "inline", value: datum },
          { [unit]: 1n },
        );
      }
      return tx.pay.ToContract(
        contracts.stateQueue.spendingScriptAddress,
        { kind: "inline", value: updatedNodeDatumCbor },
        { [toUnit(contracts.stateQueue.policyId, latestBlock.assetName)]: 1n },
      );
    };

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
      daCommitProofs: blocks.map(({ daCommitProof }) => daCommitProof),
      daVerifierRewardAddress: scriptRewardAddress(
        network,
        contracts.daVerifier.withdrawalScript,
      ),
      headerNodeUnit: children[0]!.unit,
      appendedNodeDatumCbor: children[0]!.datum,
      previousHeaderNodeDatumCbor: updatedNodeDatumCbor,
      commitMintAssets: Object.fromEntries(
        children.map(({ unit }) => [unit, 1n]),
      ),
      yieldRewardAddress: scriptRewardAddress(
        network,
        contracts.stateQueue.yields.commit.withdrawalScript,
      ),
      makeBaseCommitTx,
    });

    return {
      tx,
      newHeaderHashes,
      newNodeDatumCbors: children.map(({ datum }) => datum),
    };
  });
