import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import type { SqlClient } from "@effect/sql";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import { historyCommitTimingBudget } from "../../services/history-commit-window.js";
import {
  landedStateQueueTail,
  requireLandedStateQueueBoundary,
  stateQueueContractOf,
} from "../../services/landed-state-queue.js";
import type { CommitBlock } from "./build-unsigned-tx.types.js";

// The sibling SDK is built in its own TypeScript program, so its exported
// `Effect` values can carry a distinct branded generator identity during DTS
// emit. Normalize SDK helpers once at the worker boundary.
export const localizeSdkEffect = <A, E, R = never>(
  effect: unknown,
): Effect.Effect<A, E, R> => effect as Effect.Effect<A, E, R>;

export const getConfirmedStateFromStateQueueDatumLocal = (
  nodeDatum: SDK.LinkedListNodeView,
): Effect.Effect<
  { readonly data: SDK.ConfirmedState; readonly link: unknown },
  SDK.DataCoercionError
> =>
  localizeSdkEffect(
    SDKStateQueue.getConfirmedStateFromStateQueueDatum(nodeDatum),
  );

export const getHeaderFromStateQueueDatumLocal = (
  nodeDatum: SDK.LinkedListNodeView,
): Effect.Effect<SDK.Header, SDK.DataCoercionError> =>
  localizeSdkEffect(SDK.getHeaderFromStateQueueDatum(nodeDatum));

export const hashBlockHeaderLocal = (
  header: SDK.Header,
): Effect.Effect<string, SDK.HashingError> =>
  localizeSdkEffect(SDK.hashBlockHeader(header));

export const updateLatestBlocksDatumAndGetTheNewHeaderLocal = (
  lucid: Parameters<
    typeof SDKStateQueue.updateLatestBlocksDatumAndGetTheNewHeaderProgram
  >[0],
  latestBlocksDatum: SDK.LinkedListNodeView,
  newUTxOsRoot: string,
  transactionsRoot: string,
  depositsRoot: string,
  withdrawalsRoot: string,
  transitionCommitments: SDK.HeaderTransitionCommitments,
  endTime: bigint,
  validationContext: Pick<
    SDK.Header,
    "blockSlot" | "expectedNetworkId" | "minFeeA" | "minFeeB" | "totalFees"
  >,
): Effect.Effect<
  {
    readonly nodeDatum: SDK.LinkedListNodeView;
    readonly header: SDK.Header;
  },
  | SDK.DataCoercionError
  | SDK.HeaderTransitionCommitmentsError
  | SDK.LucidError
  | SDK.HashingError
> =>
  localizeSdkEffect(
    SDKStateQueue.updateLatestBlocksDatumAndGetTheNewHeaderProgram(
      lucid,
      latestBlocksDatum,
      newUTxOsRoot,
      transactionsRoot,
      depositsRoot,
      withdrawalsRoot,
      transitionCommitments,
      endTime,
      validationContext,
    ),
  );

/** Each proof covers the final header, including its immediate parent hash. */
export const prepareCommitBlocks = <E, R>(
  lucid: Pick<LucidEvolution, "utxosByOutRef">,
  firstHeader: SDK.Header,
  candidates: readonly CommitBlock<E, R>[],
  blockEndTimeMs: number,
  blockTimeMs: number,
  nowMs: () => number,
) =>
  Effect.gen(function* () {
    const blocks: { header: SDK.Header; daCommitProof: SDK.DaCommitProof }[] =
      [];
    let header = firstHeader;
    let newHeaderHash = yield* hashBlockHeaderLocal(header);
    const references = new Map<
      string,
      { txHash: string; outputIndex: number }
    >();
    for (const [index, candidate] of candidates.entries()) {
      if (index !== 0) {
        header = {
          ...header,
          ...candidate.transitionCommitments,
          prevHeaderHash: newHeaderHash,
          prevUtxosRoot: header.utxosRoot,
          startTime: header.endTime,
          utxosRoot: candidate.utxosRoot,
          transactionsRoot: candidate.txsRoot,
          depositsRoot: candidate.depositsRoot,
          withdrawalsRoot: candidate.withdrawalsRoot,
          totalFees: candidate.totalFees,
        };
        newHeaderHash = yield* hashBlockHeaderLocal(header);
      }
      const prepare = candidate.prepareDaCommitProof({
        headerHash: newHeaderHash,
        header,
        blockEndTimeMs,
        blockTimeMs,
      });
      // A slow optional publication must not consume the budget to build
      // and submit already proven headers. Either backend can be interrupted.
      let proof;
      if (index === 0) {
        proof = yield* prepare;
      } else {
        const budget = historyCommitTimingBudget({
          checkpoint: "pre_build",
          resolvedEndTimeMs: blockTimeMs + 1,
          nowMs: nowMs(),
        });
        const available = budget.remainingBudgetMs - budget.minimumBudgetMs;
        if (available <= 0) break;
        const result = yield* Effect.timeoutOption(prepare, available);
        if (Option.isNone(result)) break;
        proof = result.value;
      }
      const { daCommitProof } = proof;
      blocks.push({ header, daCommitProof });
      for (const ref of daCommitProof.extraRefInputs)
        references.set(`${ref.txHash}#${ref.outputIndex.toString()}`, ref);
    }
    const daVerifierExtraRefInputs =
      references.size === 0
        ? []
        : yield* Effect.tryPromise({
            try: () => lucid.utxosByOutRef([...references.values()]),
            catch: (cause) =>
              new SDK.LucidError({
                message: "Failed to resolve DA verifier extra reference inputs",
                cause,
              }),
          });
    return { blocks, daVerifierExtraRefInputs };
  });

export const getLatestBlockDatumEndTime = (
  latestBlocksDatum: SDK.LinkedListNodeView,
): Effect.Effect<Date, SDK.DataCoercionError> =>
  latestBlocksDatum.key === "Empty"
    ? getConfirmedStateFromStateQueueDatumLocal(latestBlocksDatum).pipe(
        Effect.map(
          ({ data: confirmedState }) =>
            new Date(Number(confirmedState.endTime)),
        ),
      )
    : getHeaderFromStateQueueDatumLocal(latestBlocksDatum).pipe(
        Effect.map((latestHeader) => new Date(Number(latestHeader.endTime))),
      );

export const stateQueueOutRef = (block: SDKStateQueue.StateQueueUTxO): string =>
  `${block.utxo.txHash}#${block.utxo.outputIndex.toString()}`;

export const stateQueueBaseHeaderHash = (
  block: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<string, SDK.DataCoercionError | SDK.HashingError, never> =>
  Effect.gen(function* () {
    if (block.datum.key === "Empty") {
      const { data } = yield* getConfirmedStateFromStateQueueDatumLocal(
        block.datum,
      );
      return data.headerHash;
    }
    const header = yield* getHeaderFromStateQueueDatumLocal(block.datum);
    return yield* hashBlockHeaderLocal(header);
  });

/** The landed queue's tail: the latest committed block. */
export const fetchLatestCommittedBlockLocal = (
  fetchConfig: SDKStateQueue.StateQueueFetchConfig,
): Effect.Effect<
  SDKStateQueue.StateQueueUTxO,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  landedStateQueueTail(
    stateQueueContractOf(fetchConfig),
    "the latest committed block",
  );

/**
 * Confirms `expectedTail` is still the canonical landed tail immediately
 * before building a commit transaction so stale bases abort before journaling.
 */
export const verifyCommitTailUnchangedLocal = (
  fetchConfig: SDKStateQueue.StateQueueFetchConfig,
  expectedTail: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<void, SDKStateQueue.StateQueueError, SqlClient.SqlClient> =>
  Effect.gen(function* () {
    const boundary = yield* requireLandedStateQueueBoundary(
      stateQueueContractOf(fetchConfig),
      "the commit tail check",
    );
    if (boundary.hasProvenFraud) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Live state queue holds a proven-fraud block; aborting block build before creating a pending journal",
          cause: "proven_fraud_present",
        }),
      );
    }
    const canonicalTail = boundary.tail?.element;
    if (canonicalTail === undefined) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message: "Canonical state queue is empty",
          cause: "missing confirmed-state root",
        }),
      );
    }
    if (stateQueueOutRef(canonicalTail) !== stateQueueOutRef(expectedTail)) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Commit base is stale; aborting block build before creating a pending journal",
          cause: `expected_tail=${stateQueueOutRef(expectedTail)},canonical_tail=${stateQueueOutRef(canonicalTail)}`,
        }),
      );
    }
  });

/**
 * Revalidates a known state-queue tail against the landed queue in O(1).
 * Appending or merging can recreate the same logical node at a new out-ref, so
 * a replacement under the same NFT is still accepted while it is the tail.
 */
export const fetchExpectedStateQueueTailLocal = (
  fetchConfig: SDKStateQueue.StateQueueFetchConfig,
  expectedTail: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<
  SDKStateQueue.StateQueueUTxO,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.gen(function* () {
    const boundary = yield* requireLandedStateQueueBoundary(
      stateQueueContractOf(fetchConfig),
      "the commit base revalidation",
    );
    if (boundary.hasProvenFraud) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Live state queue holds a proven-fraud block; aborting block build before creating a pending journal",
          cause: "proven_fraud_present",
        }),
      );
    }
    const candidate = boundary.tail?.element;
    if (
      candidate === undefined ||
      candidate.assetName !== expectedTail.assetName
    ) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Commit base is stale; aborting block build before creating a pending journal",
          cause: `expected_asset_name=${expectedTail.assetName},tail_asset_name=${candidate?.assetName ?? "none"}`,
        }),
      );
    }
    if (
      candidate.utxo.txHash === expectedTail.utxo.txHash &&
      candidate.utxo.outputIndex === expectedTail.utxo.outputIndex
    ) {
      return expectedTail;
    }
    return candidate;
  });
