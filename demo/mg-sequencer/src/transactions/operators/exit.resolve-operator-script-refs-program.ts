import { formatUnknownError } from "@al-ft/midgard-core/error-format";
import {
  alignedUnixTimeStrictlyAfter,
  ledgerTipBackdatedValidFromMs,
} from "@al-ft/midgard-core/ogmios-slot";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKOperators from "@al-ft/midgard-sdk/operators";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect, Either, Option, Ref } from "effect";

import {
  configuredContractDeploymentInfoPath,
  readFinalizedDeploymentIdentity,
  verifyConfiguredDeploymentManifestProgram,
} from "../../commands/contract-deployment-info.build-deployment-manifest.js";
import { stateQueueTailOf } from "../../l1-operator-set/snapshot.js";
import { Globals } from "../../services/globals.globals.js";
import { type NodeConfig } from "../../services/index.js";
import {
  type IntentJournal,
  type IntentPlan,
  openPlan,
} from "../../services/intent-journal.js";
import { readLandedStateQueueBoundary } from "../../services/landed-state-queue.reads.js";
import { observedLedgerTip } from "../ledger-tip-lower-bound.js";
import {
  fetchReferenceScriptUtxosProgram,
  referenceScriptTargetsForFamily,
} from "../reference-scripts.js";
import { currentTimeMsForLucidOrEmulatorFallback } from "../register-active-operator/clock.js";
import {
  type TxConfirmError,
  type TxSignError,
  type TxSubmitError,
} from "../utils.js";
import {
  OperatorFundingShortfall,
  OperatorWalletInputsEmpty,
} from "./funding-preflight.js";

// ---------------------------------------------------------------------------
// Economics
// ---------------------------------------------------------------------------

/**
 * The deployment's operator economics, read from the finalized deployment
 * manifest so every verb uses the same bond and penalties the validators were
 * parameterized with.
 */
export type OperatorEconomics = {
  readonly requiredBondLovelace: bigint;
  readonly slashingPenaltyLovelace: bigint;
  readonly inactivitySlashingPenaltyLovelace: bigint;
  /** The bounty a duplicate-registration slash pays its claimant. */
  readonly fraudProverRewardLovelace: bigint;
};

export const configuredOperatorEconomicsProgram: Effect.Effect<
  OperatorEconomics,
  Error,
  NodeConfig
> = Effect.gen(function* () {
  const verification = yield* verifyConfiguredDeploymentManifestProgram;
  if (!verification.ok) {
    return yield* Effect.fail(
      new Error(
        `Operator lifecycle refused deployment manifest drift: ${verification.mismatches.join("; ")}`,
      ),
    );
  }
  const identity = yield* Effect.try({
    try: () =>
      readFinalizedDeploymentIdentity(configuredContractDeploymentInfoPath()),
    catch: (cause) =>
      new Error(
        `Failed to load finalized deployment economics: ${String(cause)}`,
      ),
  });
  const economics = identity.manifest.economics;
  return {
    requiredBondLovelace: BigInt(economics.requiredBondLovelace),
    slashingPenaltyLovelace: BigInt(economics.slashingPenaltyLovelace),
    inactivitySlashingPenaltyLovelace: BigInt(
      economics.inactivitySlashingPenaltyLovelace,
    ),
    fraudProverRewardLovelace: BigInt(economics.fraudProverRewardLovelace),
  };
});

// ---------------------------------------------------------------------------
// Shared plumbing
// ---------------------------------------------------------------------------

export type OperatorExitError =
  | SDKOperators.OperatorDirectorySnapshotError
  | SDKStateQueue.StateQueueError
  | SDKOperators.OperatorExitError
  | OperatorFundingShortfall
  | OperatorWalletInputsEmpty
  | OperatorExitRefusal
  | TxSignError
  | TxSubmitError
  | TxConfirmError
  | Error;

/**
 * A local refusal: the directory shows the transaction could not be accepted,
 * so nothing is built. The message is meant to be printed as-is.
 */
export class OperatorExitRefusal extends Error {
  override readonly name = "OperatorExitRefusal";
  readonly operatorKeyHash: string;
  readonly detail: Readonly<Record<string, string | number | boolean | null>>;

  constructor(
    message: string,
    operatorKeyHash: string,
    detail: Readonly<Record<string, string | number | boolean | null>> = {},
  ) {
    super(message);
    this.operatorKeyHash = operatorKeyHash;
    this.detail = detail;
  }
}

export type OperatorScriptFamily =
  | "scheduler"
  | "registered-operators"
  | "active-operators"
  | "retired-operators";

/**
 * The published reference scripts an operator transaction reads. `family`
 * lists every publication of a validator family (spending, minting, ...);
 * `spending` holds each requested family's spending script, resolved up front
 * so a missing publication fails the program instead of the build.
 */
export type OperatorScriptRefs<F extends OperatorScriptFamily> = {
  readonly family: (
    family: F,
  ) => readonly SDKOperators.ReferenceScriptPublication[];
  readonly spending: Readonly<Record<F, UTxO>>;
};

export const resolveOperatorScriptRefsProgram = <
  F extends OperatorScriptFamily,
>(
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  referenceScriptsAddress: string,
  families: readonly F[],
): Effect.Effect<OperatorScriptRefs<F>, SDKStateQueue.StateQueueError> =>
  Effect.gen(function* () {
    const resolved = yield* fetchReferenceScriptUtxosProgram(
      lucid,
      referenceScriptsAddress,
      families.flatMap((family) =>
        referenceScriptTargetsForFamily(contracts, family),
      ),
      contracts.referenceScriptAuth,
    );
    const spending: Partial<Record<F, UTxO>> = {};
    for (const family of families) {
      const published = resolved.find(
        ({ name }) => name === `${family} spending`,
      );
      if (published === undefined) {
        return yield* Effect.fail(
          new SDKStateQueue.StateQueueError({
            message: `Missing the published ${family} spending script`,
            cause: undefined,
          }),
        );
      }
      spending[family] = published.utxo;
    }
    return {
      family: (family) =>
        resolved
          .filter(({ name }) => name.startsWith(`${family} `))
          .map(({ name, utxo }) => ({ name, utxo })),
      spending: spending as Readonly<Record<F, UTxO>>,
    };
  });

export type ExitValidityWindow = {
  readonly nowMs: bigint;
  readonly validFrom: bigint;
  readonly validTo: bigint;
};

/** Operator transactions look sixty slots back and two minutes ahead. */
export const EXIT_VALIDITY_LOOKBACK_SLOTS = 60;

export const OPERATOR_TX_VALIDITY_WINDOW_MS = 120_000n;

/**
 * A closed validity range short enough for the on-chain range-length check
 * and aligned to slot boundaries so Lucid does not widen it. The lower bound
 * looks back from the observed L1 ledger tip, not the wall clock, so it is
 * open at the tip however long ago the last block landed; it is clamped at
 * the chain's first slot, and never so early that the range outgrows the
 * longest the validators accept. The upper bound runs from `nowMs`.
 */
export const exitValidityWindow = (
  lucid: LucidEvolution,
  nowMs: bigint = currentTimeMsForLucidOrEmulatorFallback(lucid),
): Effect.Effect<ExitValidityWindow, Error> =>
  Effect.gen(function* () {
    const tip = yield* Effect.mapError(
      observedLedgerTip(lucid),
      (cause) =>
        new Error(
          `Operator transaction validity needs the observed L1 ledger tip: ${formatUnknownError(cause)}`,
          { cause },
        ),
    );
    const validTo = alignedUnixTimeStrictlyAfter(
      lucid,
      Number(nowMs + OPERATOR_TX_VALIDITY_WINDOW_MS),
    );
    const validFrom = ledgerTipBackdatedValidFromMs({
      lucid,
      submitSlotSnapshot: tip,
      backdateMs: EXIT_VALIDITY_LOOKBACK_SLOTS * tip.slotLengthMs,
      rangeFloorMs: validTo - Number(SDK.MAX_VALIDITY_RANGE_LENGTH_MS),
    });
    return {
      nowMs,
      validFrom: BigInt(validFrom),
      validTo: BigInt(validTo),
    };
  });

/** Lifts a throwing SDK witness derivation into the error channel. */
export const deriveWitnesses = <A>(derive: () => A): Effect.Effect<A, Error> =>
  Effect.try({
    try: derive,
    catch: (cause) =>
      cause instanceof Error ? cause : new Error(String(cause)),
  });

// ---------------------------------------------------------------------------
// Planning
// ---------------------------------------------------------------------------

/**
 * Where an exit's directory snapshot comes from: the caller's,
 * with the plan opened before the caller read it, or none, and the program
 * opens a plan and then reads its own core directory (without scanning
 * `state_queue`, which exit flows never use).
 */
export type PlannedSnapshot =
  | Readonly<{ snapshot?: undefined; intentPlan?: undefined }>
  | Readonly<{
      snapshot: SDKOperators.OperatorDirectoryCoreSnapshot;
      intentPlan: IntentPlan;
    }>;

/** The core directory snapshot an exit plans from, and the plan it records under. */
export const plannedSnapshotProgram = (
  lucid: LucidEvolution,
  contracts: Omit<SDKOperators.OperatorDirectoryValidators, "stateQueue">,
  input: PlannedSnapshot,
): Effect.Effect<
  Readonly<{
    snapshot: SDKOperators.OperatorDirectoryCoreSnapshot;
    intentPlan: IntentPlan;
  }>,
  SDKOperators.OperatorDirectorySnapshotError,
  IntentJournal
> =>
  input.snapshot === undefined
    ? Effect.gen(function* () {
        const intentPlan = yield* openPlan;
        const snapshot = yield* SDKOperators.fetchOperatorDirectoryCoreProgram(
          lucid,
          contracts,
        );
        return { snapshot, intentPlan };
      })
    : Effect.succeed({
        snapshot: input.snapshot,
        intentPlan: input.intentPlan,
      });

/**
 * Resolves a full `OperatorDirectorySnapshot` without performing an unbounded
 * `state_queue` L1 scan. Prefers an explicit `stateQueueTail`, then the live
 * `Globals.OPERATOR_SET` tail, then an O(1) indexed follower DB boundary read
 * when `SqlClient` is available, and finally falls back to targeted
 * `utxosAtWithUnit` traversal from the confirmed root.
 */
export const resolveOperatorDirectorySnapshotProgram = (
  lucid: LucidEvolution,
  contracts: SDKOperators.OperatorDirectoryValidators,
  explicitTail?: SDKOperators.StateQueueTail,
): Effect.Effect<
  SDKOperators.OperatorDirectorySnapshot,
  SDKOperators.OperatorDirectorySnapshotError
> =>
  Effect.gen(function* () {
    let tail: SDKOperators.StateQueueTail | null = explicitTail ?? null;
    if (tail === null) {
      const globals = yield* Effect.serviceOption(Globals);
      if (Option.isSome(globals)) {
        const published = yield* Ref.get(globals.value.OPERATOR_SET);
        tail = published?.stateQueueTail ?? null;
      }
    }
    if (tail === null) {
      const sqlOpt = yield* Effect.serviceOption(SqlClient.SqlClient);
      if (Option.isSome(sqlOpt)) {
        const read = yield* readLandedStateQueueBoundary(
          contracts.stateQueue,
        ).pipe(
          Effect.provideService(SqlClient.SqlClient, sqlOpt.value),
          Effect.either,
        );
        if (Either.isRight(read) && read.right.kind === "ok") {
          tail = stateQueueTailOf(read.right.queue);
        }
      }
    }
    return tail !== null
      ? yield* SDKOperators.fetchOperatorDirectoryWithTailProgram(
          lucid,
          contracts,
          tail,
        )
      : yield* SDKOperators.fetchOperatorDirectoryTargetedProgram(
          lucid,
          contracts,
        );
  });

// ---------------------------------------------------------------------------
// Retirement
// ---------------------------------------------------------------------------

export type RetirementSubmission = {
  readonly txHash: string;
  readonly operatorKeyHash: string;
  readonly mode: SDKOperators.RetirementMode;
  /** Lovelace now held by the retired node. */
  readonly retiredBondLovelace: bigint;
  readonly inactivityStrikes: bigint;
  readonly bondUnlockTime: bigint;
  /** How the scheduler was kept consistent. */
  readonly schedulerRoute: "OperatorIsInactive" | "GoToNext" | "Rewind";
};

export const schedulerRouteOf = (
  sync: SDKOperators.RetireSchedulerSync,
): RetirementSubmission["schedulerRoute"] =>
  sync.kind === "OperatorIsInactive"
    ? "OperatorIsInactive"
    : sync.removingOperatorsAnchorElementKey === null
      ? "Rewind"
      : "GoToNext";
