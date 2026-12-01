import { Context, Data, Effect, Layer, pipe, type Scope } from "effect";

import { ConfigError, NodeConfig } from "../services/config.make-config.js";
import { Database, DatabaseInitializationError } from "../services/database.js";
import {
  type IntentJournal,
  IntentJournalLive,
} from "../services/intent-journal.js";
import { FollowerLucidLive } from "../services/l1-adapter.follower.js";
import type { L1ChainParameters } from "../services/l1-adapter.js";
import { Lucid } from "../services/lucid.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
  MidgardContractServices,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";

export const EXPLICIT_COMMIT_CONFIRMATION_TIMEOUT_MS = 120_000;

export const EXPLICIT_COMMIT_CONFIRMATION_POLL_INTERVAL_MS = 5_000;

export const EXPLICIT_COMMIT_BLOCK_VISIBILITY_DELAY = "5 seconds";

export const EXPLICIT_COMMIT_BLOCK_VISIBILITY_RETRIES = 18;

export class CommitWorkerInvariantError extends Data.TaggedError(
  "CommitWorkerInvariantError",
)<{
  readonly message: string;
}> {}

export type CommitBlockWorkerServices =
  | MidgardContracts
  | ContractDeploymentIdentity
  | Database
  | NodeConfig
  | IntentJournal;

/**
 * Composed layer for the commit worker's long-lived services (`NodeConfig`,
 * Postgres worker pool, derived contracts, and intent journal).
 */
export const commitBlockWorkerServicesLayer = (
  chainParameters: Layer.Layer<L1ChainParameters>,
): Layer.Layer<
  CommitBlockWorkerServices,
  ConfigError | DatabaseInitializationError,
  never
> => {
  const base = Layer.provideMerge(Database.workerLayer, NodeConfig.layer);
  const contracts = MidgardContractServices.pipe(
    Layer.provide(chainParameters),
  );
  return Layer.mergeAll(
    base,
    Layer.provide(contracts, base),
    Layer.provide(IntentJournalLive, base),
  );
};

/**
 * The commit program's services. `chainParameters` is what a derived
 * contract bundle reads its slot mapping through: the local node's ledger
 * in the worker thread `listen` starts, a tool access in a probe or command.
 */
export const provideCommitBlockWorkerServices = <A, E>(
  effect: Effect.Effect<A, E, CommitBlockWorkerServices>,
  chainParameters: Layer.Layer<L1ChainParameters>,
): Effect.Effect<A, E | ConfigError | DatabaseInitializationError, never> =>
  pipe(effect, Effect.provide(commitBlockWorkerServicesLayer(chainParameters)));

/**
 * The Lucid a commit program builds and submits with. There is no default:
 * every caller chooses, so a role's follower Lucid is never built in a
 * command by omission. The commit worker thread `listen` starts
 * passes `followerCommitLucidFactory`.
 */
export type CommitLucidFactory = () => Effect.Effect<Lucid, ConfigError>;

/**
 * A factory that builds `layer`'s Lucid in the caller's scope, over the
 * caller's services `layer` requires. The Lucid's L1 access (its store pool
 * and node transport) stays open until that scope closes; a Lucid provided
 * and returned out of its own scope would read through a closed access, so
 * its L1 slot would never be known.
 */
export const scopedCommitLucidFactory = <R>(
  layer: Layer.Layer<Lucid, ConfigError, R>,
): Effect.Effect<CommitLucidFactory, never, Scope.Scope | R> =>
  Effect.map(
    Effect.all([Effect.scope, Effect.context<R>()]),
    ([scope, context]): CommitLucidFactory =>
      () =>
        Effect.map(
          Effect.provide(Layer.buildWithScope(layer, scope), context),
          (built) => Context.get(built, Lucid),
        ),
  );

/** The role factory: the commit worker thread's follower Lucid over its
 * contracts, open for the worker run's scope. */
export const followerCommitLucidFactory: Effect.Effect<
  CommitLucidFactory,
  never,
  Scope.Scope | MidgardContracts | ContractDeploymentIdentity
> = scopedCommitLucidFactory(FollowerLucidLive);
