import { Data, toUnit } from "@lucid-evolution/lucid";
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
import { protocolParamsUnit } from "./protocol-parameters.js";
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
  encodeStateQueueLinkedListMutationSpendRedeemer,
  isCommitValidityInterval,
} from "./state-queue-transactions.commit-layout-fields.js";
import { fitQueuePrefix } from "./state-queue-transactions.fit-prefix.js";

const prepareCommit = ({
  lucid,
  contracts,
  latestBlock,
  blocks,
  validFrom,
  validTo,
  witness,
}: CommitBlockHeaderParams) =>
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
    const children = blocks.map(({ header, daCommitProof }, index) => {
      const node = {
        key: link(newHeaderHashes[index]),
        next: link(newHeaderHashes[index + 1]),
        data: castStateQueueNodeToData({
          header,
          block_time: blockTime,
          da_commitment: daCommitProof.daCommitment.toString("hex"),
          availability_challenge: null,
          proven_fraud: null,
        }) as LinkedListNodeView["data"],
      };
      return {
        unit: toUnit(
          contracts.stateQueue.policyId,
          STATE_QUEUE_NODE_ASSET_NAME_PREFIX + newHeaderHashes[index]!,
        ),
        node,
        datum: encodeLinkedListNodeView(node),
        daCommitProof,
      };
    });
    const updatedNodeDatumCbor = encodeLinkedListNodeView({
      ...latestBlock.datum,
      next: link(newHeaderHashes[0]),
    });
    const daVerifierRewardAddress = scriptRewardAddress(
      network,
      contracts.daVerifier.withdrawalScript,
    );
    const yieldRewardAddress = scriptRewardAddress(
      network,
      contracts.stateQueue.yields.commit.withdrawalScript,
    );
    const paramsRef = yield* Effect.tryPromise({
      try: () =>
        lucid.utxoByUnit(protocolParamsUnit(contracts.protocolParams.policyId)),
      catch: (cause) =>
        new StateQueueError({
          message: "Failed to fetch protocol parameters",
          cause,
        }),
    });
    // For a shorter append only the new tail loses its successor. Reuse the
    // other serialized outputs and hashes across all sizing attempts.
    return (count: number) =>
      Effect.gen(function* () {
        const prefix = children.slice(0, count);
        const newNodeDatumCbors = prefix.map(({ datum }) => datum);
        if (count < children.length)
          newNodeDatumCbors[count - 1] = encodeLinkedListNodeView({
            ...prefix[count - 1]!.node,
            next: "Empty",
          });
        let baseTx = lucid
          .newTx()
          .readFrom([paramsRef])
          .validFrom(validFrom)
          .validTo(validTo)
          .collectFrom(
            [latestBlock.utxo],
            encodeStateQueueLinkedListMutationSpendRedeemer(),
          );
        const commitMintAssets: Record<string, bigint> = {};
        for (const [index, { unit }] of prefix.entries()) {
          commitMintAssets[unit] = 1n;
          baseTx = baseTx.pay.ToContract(
            contracts.stateQueue.spendingScriptAddress,
            { kind: "inline", value: newNodeDatumCbors[index]! },
            { [unit]: 1n },
          );
        }
        baseTx = baseTx.pay.ToContract(
          contracts.stateQueue.spendingScriptAddress,
          { kind: "inline", value: updatedNodeDatumCbor },
          {
            [toUnit(contracts.stateQueue.policyId, latestBlock.assetName)]: 1n,
          },
        );
        const built = yield* buildDeterministicCommitTxBuilder({
          contracts,
          witness,
          baseTx,
          daVerifierRewardAddress,
          yieldRewardAddress,
          commitMintAssets,
          daCommitProofs: prefix.map(({ daCommitProof }) => daCommitProof),
          headerNodeUnit: prefix[0]!.unit,
          appendedNodeDatumCbor: newNodeDatumCbors[0]!,
          previousHeaderNodeDatumCbor: updatedNodeDatumCbor,
        });
        return {
          ...built,
          newHeaderHashes: newHeaderHashes.slice(0, count),
          newNodeDatumCbors,
        };
      });
  });

export const buildCommitBlockHeaderTxProgram = (
  params: CommitBlockHeaderParams,
): Effect.Effect<CommitBlockHeaderResult, StateQueueError | HashingError> =>
  Effect.flatMap(prepareCommit(params), (build) => build(params.blocks.length));

export const buildFittingCommitBlockHeaderTxProgram = (
  params: CommitBlockHeaderParams,
) =>
  Effect.flatMap(prepareCommit(params), (build) =>
    fitQueuePrefix(
      params.blocks.length,
      (count) =>
        Effect.gen(function* () {
          const built = yield* build(count);
          // Each signer adds a [32-byte key, 64-byte signature] witness plus
          // the set key and tagged array header. The operator funds the inputs.
          const txSize = built.tx.toTransaction().to_cbor_bytes().length;
          const signedSize = txSize + 5 + 101 * built.signers.length;
          const limit = params.lucid.config().protocolParameters!.maxTxSize;
          if (signedSize > limit)
            return yield* Effect.fail(
              new StateQueueError({
                message: `Max transaction size of ${limit.toString()} exceeded by signed commit`,
                cause: signedSize,
              }),
            );
          return { ...built, txSize };
        }),
      // The sequencer probes one header beyond its last known fit.
      // If that fails, try the known prefix before bisecting.
      "drop_one",
    ),
  );
