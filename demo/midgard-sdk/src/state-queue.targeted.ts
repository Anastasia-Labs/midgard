import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { LucidError, makeReturn } from "./common.js";
import { StateQueueNode } from "./ledger-state.js";
import {
  LinkedListError,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
} from "./linked-list.js";
import { StateQueueError } from "./state-queue.build-state-queue-removal-tx.js";
import {
  type StateQueueFetchConfig,
  utxosToStateQueueUTxOs,
} from "./state-queue.emulator-state-queue-commit-block-header-params.js";
import { type StateQueueUTxO } from "./state-queue.state-queue-redeemer-schema.js";
import { fetchConfirmedStateUTxOProgram } from "./state-queue.update-latest-blocks-datum-and-get-the-new-header-program.js";

/**
 * Targeted O(1) lookup of a single state-queue block node by its `headerHash`
 * using `utxosAtWithUnit`, without scanning `stateQueueAddress`.
 */
export const fetchStateQueueNodeByHeaderHashProgram = (
  lucid: Pick<LucidEvolution, "utxosAtWithUnit">,
  config: StateQueueFetchConfig,
  headerHash: string,
): Effect.Effect<StateQueueUTxO | undefined, LucidError | StateQueueError> =>
  Effect.gen(function* () {
    const normalized = headerHash.toLowerCase();
    const unit =
      config.stateQueuePolicyId +
      STATE_QUEUE_NODE_ASSET_NAME_PREFIX +
      normalized;
    const raw = yield* Effect.tryPromise({
      try: () => lucid.utxosAtWithUnit(config.stateQueueAddress, unit),
      catch: (e) =>
        new LucidError({
          message: `Failed to fetch state queue node ${normalized} at: ${config.stateQueueAddress}`,
          cause: e,
        }),
    });
    const atAddress = raw.filter(
      (u) => u.address === config.stateQueueAddress && u.assets[unit] === 1n,
    );
    const decoded = yield* utxosToStateQueueUTxOs(
      atAddress,
      config.stateQueuePolicyId,
    );
    const matches = decoded.filter(
      (entry) =>
        entry.datum.key !== "Empty" && entry.datum.key.Key.key === normalized,
    );
    if (matches.length > 1) {
      return yield* Effect.fail(
        new StateQueueError({
          message: `Duplicate authentic state-queue UTxOs found for header ${normalized}`,
          cause: `count=${matches.length}`,
        }),
      );
    }
    return matches[0];
  });

export const fetchStateQueueNodeByHeaderHash = (
  lucid: Pick<LucidEvolution, "utxosAtWithUnit">,
  config: StateQueueFetchConfig,
  headerHash: string,
) =>
  makeReturn(
    fetchStateQueueNodeByHeaderHashProgram(lucid, config, headerHash),
  ).unsafeRun();

export type StateQueueTailWalkResult = Readonly<{
  /** The current live tail node (`datum.next === "Empty"`). */
  tail: StateQueueUTxO;
  /** Number of nodes from `startNode` to `tail`, inclusive (`>= 1`). */
  nodesFromStartToTail: number;
}>;

/**
 * Walks forward from `startNode` along linked-list `next` pointers using
 * targeted `utxosAtWithUnit` lookups until reaching the live tail
 * (`datum.next === "Empty"`). Never scans `stateQueueAddress`.
 *
 * When `startNode` is already the tail, performs zero L1 reads. When
 * `knownDescendant` is provided from an existing snapshot, skips fetching the
 * immediate successor. Only a follower's authenticated, ordered queue for
 * the same snapshot may supply `finalizedHeaders` to skip its known links.
 */
export const walkStateQueueToTailFromNodeProgram = (
  lucid: Pick<LucidEvolution, "utxosAtWithUnit">,
  config: StateQueueFetchConfig,
  startNode: StateQueueUTxO,
  knownDescendant?: StateQueueUTxO,
  finalizedHeaders?: readonly { readonly headerHash: string }[],
): Effect.Effect<
  StateQueueTailWalkResult,
  LucidError | StateQueueError | LinkedListError
> =>
  Effect.gen(function* () {
    // The follower has already authenticated the linked prefix in queue order.
    // Re-read its tail at the live tip to include subsequent appends.
    const start = startNode.datum.key;
    if (finalizedHeaders?.length && start !== "Empty") {
      const index = finalizedHeaders.findIndex(
        (h) => h.headerHash === start.Key.key,
      );
      if (index < 0)
        return yield* Effect.fail(
          new LinkedListError({
            message: "Challenge node missing from finalized queue",
            cause: start.Key.key,
          }),
        );
      const last = finalizedHeaders[finalizedHeaders.length - 1]!;
      const live = yield* fetchStateQueueNodeByHeaderHashProgram(
        lucid,
        config,
        last.headerHash,
      );
      if (live === undefined)
        return yield* Effect.fail(
          new LinkedListError({
            message: "Finalized queue tail no longer live",
            cause: last.headerHash,
          }),
        );
      const suffix = yield* walkStateQueueToTailFromNodeProgram(
        lucid,
        config,
        live,
      );
      return {
        tail: suffix.tail,
        nodesFromStartToTail:
          finalizedHeaders.length - 1 - index + suffix.nodesFromStartToTail,
      };
    }
    const visited = new Set<string>();
    if (startNode.datum.key !== "Empty") {
      visited.add(startNode.datum.key.Key.key);
    }
    let current = startNode;
    let count = 1;
    while (current.datum.next !== "Empty") {
      const nextKey = current.datum.next.Key.key;
      if (visited.has(nextKey)) {
        return yield* Effect.fail(
          new LinkedListError({
            message: "Cycle detected while walking state queue to tail",
            cause: `headerHash=${nextKey}`,
          }),
        );
      }
      visited.add(nextKey);
      if (
        count === 1 &&
        knownDescendant !== undefined &&
        knownDescendant.datum.key !== "Empty" &&
        knownDescendant.datum.key.Key.key === nextKey
      ) {
        current = knownDescendant;
      } else {
        const fetched = yield* fetchStateQueueNodeByHeaderHashProgram(
          lucid,
          config,
          nextKey,
        );
        if (fetched === undefined) {
          return yield* Effect.fail(
            new LinkedListError({
              message: "Failed to find linked state-queue successor UTxO",
              cause: `missingHeaderHash=${nextKey}`,
            }),
          );
        }
        current = fetched;
      }
      count += 1;
    }
    return { tail: current, nodesFromStartToTail: count };
  });

export const walkStateQueueToTailFromNode = (
  lucid: Pick<LucidEvolution, "utxosAtWithUnit">,
  config: StateQueueFetchConfig,
  startNode: StateQueueUTxO,
  knownDescendant?: StateQueueUTxO,
  finalizedHeaders?: readonly { readonly headerHash: string }[],
) =>
  makeReturn(
    walkStateQueueToTailFromNodeProgram(
      lucid,
      config,
      startNode,
      knownDescendant,
      finalizedHeaders,
    ),
  ).unsafeRun();

/**
 * Fetches the live state-queue tail (`datum.next === "Empty"`) starting from
 * the authenticated confirmed-state root using targeted `utxosAtWithUnit`
 * lookups, without scanning `stateQueueAddress`.
 *
 * Prefer the indexed follower DB (`landedStateQueueTail` / `Globals.OPERATOR_SET`)
 * whenever a node database is available.
 */
export const fetchStateQueueTailTargetedProgram = (
  lucid: Pick<LucidEvolution, "utxosAtWithUnit">,
  config: StateQueueFetchConfig,
): Effect.Effect<
  StateQueueUTxO,
  LucidError | StateQueueError | LinkedListError
> =>
  Effect.gen(function* () {
    const confirmed = yield* fetchConfirmedStateUTxOProgram(lucid, config);
    const { tail } = yield* walkStateQueueToTailFromNodeProgram(
      lucid,
      config,
      confirmed.utxo,
    );
    return tail;
  });

export type StateQueueTargetedSummary = Readonly<{
  rootUtxo: UTxO;
  totalNodes: number;
  unmergedBlockCount: number;
  challengedBlockCount: number;
  fraudulentBlockCount: number;
}>;

/**
 * Computes the state-queue inspection summary using targeted `utxosAtWithUnit`
 * lookups starting from the authenticated root (1 RPC on an empty queue, never
 * calling `utxosAt(stateQueueAddress)`). Prefer the indexed follower DB reader
 * when a node database is available.
 */
export const fetchStateQueueTargetedSummaryProgram = (
  lucid: Pick<LucidEvolution, "utxosAtWithUnit">,
  config: StateQueueFetchConfig,
): Effect.Effect<
  StateQueueTargetedSummary,
  LucidError | StateQueueError | LinkedListError
> =>
  Effect.gen(function* () {
    const confirmed = yield* fetchConfirmedStateUTxOProgram(lucid, config);
    let unmergedBlockCount = 0;
    let challengedBlockCount = 0;
    let fraudulentBlockCount = 0;
    const visited = new Set<string>();
    let next = confirmed.link;
    while (next !== "Empty") {
      const nextKey = next.Key.key;
      if (visited.has(nextKey)) {
        return yield* Effect.fail(
          new LinkedListError({
            message: "Cycle detected while inspecting state queue",
            cause: `headerHash=${nextKey}`,
          }),
        );
      }
      visited.add(nextKey);
      const node = yield* fetchStateQueueNodeByHeaderHashProgram(
        lucid,
        config,
        nextKey,
      );
      if (node === undefined) {
        return yield* Effect.fail(
          new LinkedListError({
            message: "Missing state-queue block during targeted inspection",
            cause: `headerHash=${nextKey}`,
          }),
        );
      }
      unmergedBlockCount += 1;
      const inner = Data.castFrom(node.datum.data as never, StateQueueNode);
      if (
        inner.availability_challenge !== null &&
        typeof inner.availability_challenge === "object" &&
        "Challenged" in inner.availability_challenge
      ) {
        challengedBlockCount += 1;
      }
      if (inner.proven_fraud !== null) fraudulentBlockCount += 1;
      next = node.datum.next;
    }
    return {
      rootUtxo: confirmed.utxo.utxo,
      totalNodes: 1 + unmergedBlockCount,
      unmergedBlockCount,
      challengedBlockCount,
      fraudulentBlockCount,
    };
  });
