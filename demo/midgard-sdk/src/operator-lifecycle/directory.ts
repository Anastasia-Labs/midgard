/**
 * One consistent read of the operator directory: the three operator linked
 * lists (registered, active, retired), the scheduler, the hub oracle, and the
 * state-queue tail. Every operator-lifecycle builder and status query derives
 * its witnesses from this snapshot so that they all agree on the same chain
 * view.
 */
import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  ActiveOperatorDatum,
  type ActiveOperatorDatum as ActiveOperatorDatumType,
} from "../active-operators.js";
import { type MidgardValidators, utxosAtByNFTPolicyId } from "../common.js";
import {
  DataCoercionError,
  type LucidError,
  type MissingDatumError,
} from "../errors.js";
import {
  fetchHubOracleUTxOProgram,
  type HubOracleError,
  type HubOracleUTxO,
} from "../hub-oracle.js";
import {
  ConfirmedState,
  getHeaderFromStateQueueDatum,
} from "../ledger-state.js";
import {
  getLinkedListNodeViewFromUTxO,
  type LinkedListNodeView,
  type NodeKey,
} from "../linked-list.js";
import {
  RegisteredOperatorDatum,
  type RegisteredOperatorDatum as RegisteredOperatorDatumType,
} from "../registered-operators.js";
import {
  RetiredOperatorDatum,
  type RetiredOperatorDatum as RetiredOperatorDatumType,
} from "../retired-operators.js";
import {
  fetchSchedulerUTxOProgram,
  type SchedulerError,
  type SchedulerUTxO,
} from "../scheduler.js";
import {
  fetchStateQueueTailTargetedProgram,
  StateQueueError,
  type StateQueueUTxO,
} from "../state-queue.js";
import { castDatum } from "./datum.js";
import type { NodeWithDatum } from "./layout.js";

/**
 * A registered-operators list node. `registered` is `null` for the root.
 */
export type RegisteredOperatorNode = NodeWithDatum & {
  readonly registered: RegisteredOperatorDatumType | null;
};

/**
 * An active-operators list node. `active` is `null` for the root.
 */
export type ActiveOperatorNode = NodeWithDatum & {
  readonly active: ActiveOperatorDatumType | null;
};

/**
 * A retired-operators list node. `retired` is `null` for the root.
 */
export type RetiredOperatorNode = NodeWithDatum & {
  readonly retired: RetiredOperatorDatumType | null;
};

export type StateQueueTail = {
  readonly utxo: UTxO;
  readonly datum: LinkedListNodeView;
  /** `end_time` of the latest committed block (or of the confirmed state when the queue is empty). */
  readonly endTime: bigint;
  /** Whether the tail is the root, i.e. no block is currently committed. */
  readonly isRoot: boolean;
};

export type OperatorDirectorySnapshot = {
  readonly registered: readonly RegisteredOperatorNode[];
  readonly active: readonly ActiveOperatorNode[];
  readonly retired: readonly RetiredOperatorNode[];
  readonly scheduler: SchedulerUTxO;
  readonly hubOracle: HubOracleUTxO;
  readonly stateQueueTail: StateQueueTail;
};

export type OperatorDirectorySnapshotError =
  | LucidError
  | DataCoercionError
  | MissingDatumError
  | SchedulerError
  | HubOracleError
  | StateQueueError;

export type OperatorDirectoryValidators = Pick<
  MidgardValidators,
  | "registeredOperators"
  | "activeOperators"
  | "retiredOperators"
  | "scheduler"
  | "hubOracle"
  | "stateQueue"
>;

/**
 * Where an operator key currently lives in the directory.
 */
const decodeNodeData = <TDatum>(
  view: LinkedListNodeView,
  schema: unknown,
  label: string,
): Effect.Effect<TDatum | null, DataCoercionError> =>
  view.key === "Empty"
    ? Effect.succeed(null)
    : Effect.try({
        try: () => castDatum<TDatum>(view.data, schema),
        catch: (cause) =>
          new DataCoercionError({
            message: `Failed decoding a ${label} node datum`,
            cause,
          }),
      });

const listNodeFromUTxO = <TDatum>(
  utxo: UTxO,
  assetName: string,
  schema: unknown,
  label: string,
): Effect.Effect<
  NodeWithDatum & { readonly decoded: TDatum | null },
  DataCoercionError | MissingDatumError
> =>
  Effect.gen(function* () {
    const datum = yield* getLinkedListNodeViewFromUTxO(utxo);
    const decoded = yield* decodeNodeData<TDatum>(datum, schema, label);
    return { utxo, datum, assetName, decoded };
  });

/**
 * One registered-operators output as its list node, given the asset name it
 * holds under the list policy (the root's or a node's).
 */
export const registeredOperatorNodeFromUTxO = (
  utxo: UTxO,
  assetName: string,
): Effect.Effect<
  RegisteredOperatorNode,
  DataCoercionError | MissingDatumError
> =>
  Effect.map(
    listNodeFromUTxO<RegisteredOperatorDatumType>(
      utxo,
      assetName,
      RegisteredOperatorDatum,
      "registered operator",
    ),
    ({ decoded, ...node }) => ({ ...node, registered: decoded }),
  );

/** One active-operators output as its list node (see the registered one). */
export const activeOperatorNodeFromUTxO = (
  utxo: UTxO,
  assetName: string,
): Effect.Effect<ActiveOperatorNode, DataCoercionError | MissingDatumError> =>
  Effect.map(
    listNodeFromUTxO<ActiveOperatorDatumType>(
      utxo,
      assetName,
      ActiveOperatorDatum,
      "active operator",
    ),
    ({ decoded, ...node }) => ({ ...node, active: decoded }),
  );

/** One retired-operators output as its list node (see the registered one). */
export const retiredOperatorNodeFromUTxO = (
  utxo: UTxO,
  assetName: string,
): Effect.Effect<RetiredOperatorNode, DataCoercionError | MissingDatumError> =>
  Effect.map(
    listNodeFromUTxO<RetiredOperatorDatumType>(
      utxo,
      assetName,
      RetiredOperatorDatum,
      "retired operator",
    ),
    ({ decoded, ...node }) => ({ ...node, retired: decoded }),
  );

const fetchListNodes = <TNode>(
  lucid: LucidEvolution,
  address: string,
  policyId: string,
  fromUTxO: (
    utxo: UTxO,
    assetName: string,
  ) => Effect.Effect<TNode, DataCoercionError | MissingDatumError>,
): Effect.Effect<
  readonly TNode[],
  LucidError | DataCoercionError | MissingDatumError
> =>
  Effect.gen(function* () {
    const beacons = yield* utxosAtByNFTPolicyId(lucid, address, policyId);
    return yield* Effect.all(
      beacons.map(({ utxo, assetName }) => fromUTxO(utxo, assetName)),
    );
  });

export const decodeStateQueueTail = (
  tail: StateQueueUTxO,
): Effect.Effect<StateQueueTail, DataCoercionError> =>
  Effect.gen(function* () {
    if (tail.datum.key === "Empty") {
      const confirmed = yield* Effect.try({
        try: () => Data.castFrom(tail.datum.data as never, ConfirmedState),
        catch: (cause) =>
          new DataCoercionError({
            message: "Failed decoding the state-queue root confirmed state",
            cause,
          }),
      });
      return {
        utxo: tail.utxo,
        datum: tail.datum,
        endTime: confirmed.endTime,
        isRoot: true,
      };
    }
    const header = yield* getHeaderFromStateQueueDatum(tail.datum);
    return {
      utxo: tail.utxo,
      datum: tail.datum,
      endTime: header.endTime,
      isRoot: false,
    };
  });

export type OperatorDirectoryCoreSnapshot = Omit<
  OperatorDirectorySnapshot,
  "stateQueueTail"
>;

/**
 * Fetches the operator directory lists, scheduler, and hub oracle without
 * scanning `state_queue`. Use when the caller does not need `stateQueueTail`.
 */
export const fetchOperatorDirectoryCoreProgram = (
  lucid: LucidEvolution,
  validators: Omit<OperatorDirectoryValidators, "stateQueue">,
): Effect.Effect<
  OperatorDirectoryCoreSnapshot,
  OperatorDirectorySnapshotError
> =>
  Effect.gen(function* () {
    const [registered, active, retired, scheduler, hubOracle] =
      yield* Effect.all(
        [
          fetchListNodes(
            lucid,
            validators.registeredOperators.spendingScriptAddress,
            validators.registeredOperators.policyId,
            registeredOperatorNodeFromUTxO,
          ),
          fetchListNodes(
            lucid,
            validators.activeOperators.spendingScriptAddress,
            validators.activeOperators.policyId,
            activeOperatorNodeFromUTxO,
          ),
          fetchListNodes(
            lucid,
            validators.retiredOperators.spendingScriptAddress,
            validators.retiredOperators.policyId,
            retiredOperatorNodeFromUTxO,
          ),
          fetchSchedulerUTxOProgram(lucid, {
            schedulerAddress: validators.scheduler.spendingScriptAddress,
            schedulerPolicyId: validators.scheduler.policyId,
          }),
          fetchHubOracleUTxOProgram(lucid, {
            hubOracleAddress: validators.hubOracle.spendingScriptAddress,
            hubOraclePolicyId: validators.hubOracle.policyId,
          }),
        ],
        { concurrency: "unbounded" },
      );
    return {
      registered,
      active,
      retired,
      scheduler,
      hubOracle,
    };
  });

/**
 * Fetches the operator directory lists, scheduler, and hub oracle, pairing
 * them with an already-resolved `stateQueueTail` (for example from the O(1)
 * indexed follower DB) without querying `state_queue` on L1.
 */
export const fetchOperatorDirectoryWithTailProgram = (
  lucid: LucidEvolution,
  validators: Omit<OperatorDirectoryValidators, "stateQueue">,
  stateQueueTail: StateQueueTail,
): Effect.Effect<OperatorDirectorySnapshot, OperatorDirectorySnapshotError> =>
  Effect.map(fetchOperatorDirectoryCoreProgram(lucid, validators), (core) => ({
    ...core,
    stateQueueTail,
  }));

/**
 * Fetches the operator directory core together with the live `stateQueueTail`
 * via targeted `utxosAtWithUnit` traversal from the confirmed root, never
 * calling `utxosAt(stateQueueAddress)` or `utxosAtByNFTPolicyId(stateQueue)`.
 *
 * Prefer `fetchOperatorDirectoryWithTailProgram` with the indexed follower DB
 * tail whenever a node database is available.
 */
export const fetchOperatorDirectoryTargetedProgram = (
  lucid: LucidEvolution,
  validators: OperatorDirectoryValidators,
): Effect.Effect<OperatorDirectorySnapshot, OperatorDirectorySnapshotError> =>
  Effect.gen(function* () {
    const [core, tail] = yield* Effect.all(
      [
        fetchOperatorDirectoryCoreProgram(lucid, validators),
        fetchStateQueueTailTargetedProgram(lucid, {
          stateQueueAddress: validators.stateQueue.spendingScriptAddress,
          stateQueuePolicyId: validators.stateQueue.policyId,
        }).pipe(
          Effect.mapError((cause) =>
            cause._tag === "LinkedListError"
              ? new StateQueueError({
                  message: "Failed to resolve state-queue tail",
                  cause,
                })
              : cause,
          ),
        ),
      ],
      { concurrency: "unbounded" },
    );
    const stateQueueTail = yield* decodeStateQueueTail(tail);
    return {
      ...core,
      stateQueueTail,
    };
  });

/**
 * Fetches the whole operator directory in one pass.
 *
 * Legacy alias retained for test callers; production callers should use
 * `fetchOperatorDirectoryCoreProgram` (when `stateQueueTail` is unused),
 * `fetchOperatorDirectoryWithTailProgram` (with an O(1) follower DB tail), or
 * `fetchOperatorDirectoryTargetedProgram`.
 */
export const fetchOperatorDirectorySnapshotProgram = (
  lucid: LucidEvolution,
  validators: OperatorDirectoryValidators,
): Effect.Effect<OperatorDirectorySnapshot, OperatorDirectorySnapshotError> =>
  fetchOperatorDirectoryTargetedProgram(lucid, validators);

// Node-key helpers

/**
 * Encodes a POSIX time (ms) as the big-endian byte key used by the
 * registered-operators list.
 */
export const posixTimeToRegisteredNodeKey = (posixTime: bigint): string => {
  if (posixTime < 0n) {
    throw new Error("Registered-operator activation time cannot be negative");
  }
  const hex = posixTime.toString(16);
  return hex.length % 2 === 0 ? hex : `0${hex}`;
};

/**
 * Decodes a registered-operators node key back to its activation POSIX time.
 * Returns `undefined` for the root.
 */
export const registeredNodeKeyToPosixTime = (
  key: NodeKey,
): bigint | undefined => {
  if (key === "Empty") {
    return undefined;
  }
  return key.Key.key.length === 0 ? 0n : BigInt(`0x${key.Key.key}`);
};

export const nodeKeyHex = (key: NodeKey): string | null =>
  key === "Empty" ? null : key.Key.key;

// List traversal helpers (generic over the three node kinds)

/**
 * Returns the root node (key `Empty`) of a list, if present.
 */
export const findRootNode = <TNode extends NodeWithDatum>(
  nodes: readonly TNode[],
): TNode | undefined => nodes.find((node) => node.datum.key === "Empty");

/**
 * Returns the tail node (link `Empty`) of a list, if present. For a list
 * holding only the root, the root is the tail.
 */
export const findTailNode = <TNode extends NodeWithDatum>(
  nodes: readonly TNode[],
): TNode | undefined => nodes.find((node) => node.datum.next === "Empty");

/**
 * Returns the node whose own key equals `keyHex`.
 */
export const findNodeByKey = <TNode extends NodeWithDatum>(
  nodes: readonly TNode[],
  keyHex: string,
): TNode | undefined =>
  nodes.find(
    (node) => node.datum.key !== "Empty" && node.datum.key.Key.key === keyHex,
  );

/**
 * Returns the node whose `next` link points at `keyHex` (the removal anchor
 * for that key).
 */
export const findAnchorNodeForKey = <TNode extends NodeWithDatum>(
  nodes: readonly TNode[],
  keyHex: string,
): TNode | undefined =>
  nodes.find(
    (node) => node.datum.next !== "Empty" && node.datum.next.Key.key === keyHex,
  );

/**
 * The operator currently holding the shift according to the scheduler, or
 * `null` when the scheduler says there are no active operators.
 */
export const schedulerCurrentOperator = (
  scheduler: SchedulerUTxO,
): { readonly operator: string; readonly startTime: bigint } | null =>
  scheduler.datum === "NoActiveOperators"
    ? null
    : {
        operator: scheduler.datum.ActiveOperator.operator,
        startTime: scheduler.datum.ActiveOperator.start_time,
      };
