import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import type { SqlClient } from "@effect/sql";
import { type LucidEvolution } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  landedStateQueueTail,
  landedStateQueueUTxOs,
  requireLandedStateQueue,
  stateQueueContractOf,
} from "../../services/landed-state-queue.js";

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
    "blockSlot" | "expectedNetworkId" | "minFeeA" | "minFeeB"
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

export type CommitAppendFenceReferences = {
  readonly confirmedStateRefInput?: SDKStateQueue.StateQueueUTxO["utxo"];
  readonly headStateQueueNodeRefInput?: SDKStateQueue.StateQueueUTxO["utxo"];
};

/**
 * With publish-before-L1-commit, every queued node already carries its
 * `da_commitment`, so there is no unattested append-fence deadline cap.
 */
export const resolveCommitAppendFenceEndTimeCapLocal = (
  _lucid: LucidEvolution,
  fetchConfig: SDKStateQueue.StateQueueFetchConfig,
): Effect.Effect<
  number | undefined,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  landedStateQueueUTxOs(
    stateQueueContractOf(fetchConfig),
    "the commit append fence",
  ).pipe(Effect.as(undefined));

/**
 * Resolves the exact singleton root/current-head reference inputs required by
 * The append fence. The landed queue is read again immediately before the
 * transaction is built; if the expected tail changed, this attempt aborts and
 * the caller rebuilds from canonical state instead of journaling a stale
 * append.
 */
export const resolveCommitAppendFenceReferencesLocal = (
  _lucid: LucidEvolution,
  fetchConfig: SDKStateQueue.StateQueueFetchConfig,
  expectedTail: SDKStateQueue.StateQueueUTxO,
): Effect.Effect<
  CommitAppendFenceReferences,
  SDKStateQueue.StateQueueError,
  SqlClient.SqlClient
> =>
  Effect.gen(function* () {
    const ordered = yield* landedStateQueueUTxOs(
      stateQueueContractOf(fetchConfig),
      "the commit append fence",
    );
    const canonicalTail = ordered.at(-1);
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
    if (ordered.length === 1) {
      if (canonicalTail.datum.key !== "Empty") {
        return yield* Effect.fail(
          new SDKStateQueue.StateQueueError({
            message: "Canonical state queue is missing its root",
            cause: `tail=${stateQueueOutRef(canonicalTail)}`,
          }),
        );
      }
      return {};
    }

    const root = ordered[0];
    const head = ordered[1];
    if (
      root === undefined ||
      head === undefined ||
      root.datum.key !== "Empty" ||
      canonicalTail.datum.key === "Empty"
    ) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message: "Canonical state-queue topology is malformed",
          cause: `nodes=${ordered.length.toString()}`,
        }),
      );
    }
    return {
      confirmedStateRefInput: root.utxo,
      ...(stateQueueOutRef(head) === stateQueueOutRef(canonicalTail)
        ? {}
        : { headStateQueueNodeRefInput: head.utxo }),
    };
  });

/**
 * Revalidates a known state-queue tail against the landed queue. Appending
 * or merging can recreate the same logical node at a new out-ref, so a
 * replacement under the same NFT is still accepted while it is the tail.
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
    const queue = yield* requireLandedStateQueue(
      stateQueueContractOf(fetchConfig),
      "the commit base revalidation",
    );
    const element = [
      ...(queue.root === null ? [] : [queue.root]),
      ...queue.nodes,
    ].find(({ element }) => element.assetName === expectedTail.assetName);
    if (element === undefined) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Commit base is stale; aborting block build before creating a pending journal",
          cause: `expected_asset_name=${expectedTail.assetName},matches=0`,
        }),
      );
    }
    const candidate = element.element;
    if (
      candidate.utxo.txHash === expectedTail.utxo.txHash &&
      candidate.utxo.outputIndex === expectedTail.utxo.outputIndex
    ) {
      return expectedTail;
    }
    if (candidate.datum.next !== "Empty") {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Commit base is stale; aborting block build before creating a pending journal",
          cause: `asset_name=${expectedTail.assetName},outref=${stateQueueOutRef(candidate)}`,
        }),
      );
    }
    return candidate;
  });
