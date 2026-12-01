import type { SubmitSlotSnapshot } from "@al-ft/midgard-core/ogmios-slot";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  credentialToAddress,
  type LucidEvolution,
  scriptHashToCredential,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { type IntentJournal, openPlan } from "../../services/intent-journal.js";
import {
  fetchReferenceScriptUtxosProgram,
  referenceScriptByName,
  type ReferenceScriptResolved,
} from "../../transactions/reference-scripts.js";
import { getOperatorKeyHash } from "../../transactions/register-active-operator.fetch-hub-oracle-ref-input.js";
import {
  type TxSignError,
  type TxSubmitError,
} from "../../transactions/utils.js";
import { readSelectedWalletView } from "../../transactions/utils.wallet-view.js";
import { ensureSchedulerAlignedForCommit } from "./scheduler-refresh.ensure-scheduler-aligned-for-commit.js";
import {
  fetchActiveOperatorUtxos,
  fetchFreshActiveOperatorInputForCommit,
  getSchedulerDatumFromUTxO,
  requireExistingSchedulerWitnessUtxo,
} from "./scheduler-refresh.fetch-fresh-active-operator-input-for-commit.js";
import {
  activeSchedulerState,
  type CommitTimingDueWork,
  type RealStateQueueWitnessContext,
  type SchedulerAlignmentResult,
  schedulerStateCoversCommitTarget,
} from "./scheduler-refresh.scheduler-refresh-due-work-from-no-inline-submit-defer.js";

type CachedWitnessState = {
  readonly referenceScriptsByKey: Map<
    string,
    readonly ReferenceScriptResolved[]
  >;
  readonly hubOracleByKey: Map<string, UTxO>;
};

const witnessCache = new WeakMap<LucidEvolution, CachedWitnessState>();

const getOrCreateWitnessCache = (lucid: LucidEvolution): CachedWitnessState => {
  let entry = witnessCache.get(lucid);
  if (entry === undefined) {
    entry = {
      referenceScriptsByKey: new Map(),
      hubOracleByKey: new Map(),
    };
    witnessCache.set(lucid, entry);
  }
  return entry;
};

/** Clears cached immutable reference scripts and hub-oracle witness for `lucid`. */
export const invalidateStateQueueWitnessCache = (
  lucid: LucidEvolution,
): void => {
  witnessCache.delete(lucid);
};

export function fetchRealStateQueueWitnessContext(
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  alignedEndTime: number,
  referenceScriptsAddress?: string,
  submitSlotSnapshot?: () => Effect.Effect<SubmitSlotSnapshot, unknown>,
  allowSchedulerRefresh?: boolean,
  successorHoldsAllPending?: (successor: string) => Effect.Effect<boolean>,
  options?: { readonly alignmentOnly?: false },
): Effect.Effect<
  RealStateQueueWitnessContext | CommitTimingDueWork,
  SDKStateQueue.StateQueueError | TxSignError | TxSubmitError,
  IntentJournal
>;
export function fetchRealStateQueueWitnessContext(
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  alignedEndTime: number,
  referenceScriptsAddress: string | undefined,
  submitSlotSnapshot:
    | (() => Effect.Effect<SubmitSlotSnapshot, unknown>)
    | undefined,
  allowSchedulerRefresh: boolean,
  successorHoldsAllPending:
    | ((successor: string) => Effect.Effect<boolean>)
    | undefined,
  options: { readonly alignmentOnly: true },
): Effect.Effect<
  SchedulerAlignmentResult,
  SDKStateQueue.StateQueueError | TxSignError | TxSubmitError,
  IntentJournal
>;
export function fetchRealStateQueueWitnessContext(
  lucid: LucidEvolution,
  contracts: SDK.MidgardValidators,
  alignedEndTime: number,
  referenceScriptsAddress?: string,
  submitSlotSnapshot?: () => Effect.Effect<SubmitSlotSnapshot, unknown>,
  allowSchedulerRefresh: boolean = true,
  successorHoldsAllPending?: (successor: string) => Effect.Effect<boolean>,
  options?: { readonly alignmentOnly?: boolean },
): Effect.Effect<
  RealStateQueueWitnessContext | SchedulerAlignmentResult,
  SDKStateQueue.StateQueueError | TxSignError | TxSubmitError,
  IntentJournal
> {
  return Effect.gen(function* () {
    // The plan opens before the reads a scheduler refresh rests on.
    const plan = yield* openPlan;
    const cache = getOrCreateWitnessCache(lucid);
    const refScriptTargets = [
      {
        name: "scheduler spending",
        script: contracts.scheduler.spendingScript,
      },
      {
        name: "active-operators spending",
        script: contracts.activeOperators.spendingScript,
      },
      {
        name: "state-queue spending",
        script: contracts.stateQueue.spendingScript,
      },
      {
        name: "state-queue minting",
        script: contracts.stateQueue.mintingScript,
      },
      {
        name: "state-queue commit withdrawal",
        script: contracts.stateQueue.yields.commit.withdrawalScript,
      },
    ];
    const refScriptsCacheKey =
      referenceScriptsAddress === undefined
        ? undefined
        : `${referenceScriptsAddress}:${contracts.scheduler.policyId}:${contracts.activeOperators.policyId}:${contracts.stateQueue.policyId}:${contracts.referenceScriptAuth?.policyId ?? ""}`;
    const resolveReferenceScripts =
      referenceScriptsAddress === undefined || refScriptsCacheKey === undefined
        ? Effect.succeed<readonly ReferenceScriptResolved[]>([])
        : Effect.suspend(() => {
            const cached = cache.referenceScriptsByKey.get(refScriptsCacheKey);
            if (cached !== undefined) return Effect.succeed(cached);
            return fetchReferenceScriptUtxosProgram(
              lucid,
              referenceScriptsAddress,
              refScriptTargets,
              contracts.referenceScriptAuth,
            ).pipe(
              Effect.tap((resolved) =>
                Effect.sync(() => {
                  if (resolved.length === refScriptTargets.length) {
                    cache.referenceScriptsByKey.set(
                      refScriptsCacheKey,
                      resolved,
                    );
                  }
                }),
              ),
            );
          });

    const fetchBeaconUtxos = (
      address: string,
      policyId: string,
      message: string,
    ) =>
      SDK.utxosAtByNFTPolicyId(lucid, address, policyId).pipe(
        Effect.map((beacons) => beacons.map((beacon) => beacon.utxo)),
        Effect.mapError(
          (cause) => new SDKStateQueue.StateQueueError({ message, cause }),
        ),
      );

    // Fetch only the scheduler witness first; active/registered operator lists
    // are only needed when the scheduler actually requires a refresh.
    const [operatorKeyHash, schedulerUtxos] = yield* Effect.all(
      [
        getOperatorKeyHash(lucid),
        fetchBeaconUtxos(
          contracts.scheduler.spendingScriptAddress,
          contracts.scheduler.policyId,
          "Failed to fetch scheduler UTxOs for state_queue commit",
        ),
      ],
      { concurrency: "unbounded" },
    );
    const schedulerWitnessUnit = toUnit(
      contracts.scheduler.policyId,
      SDK.SCHEDULER_ASSET_NAME,
    );
    const initialSchedulerRefInput = yield* requireExistingSchedulerWitnessUtxo(
      schedulerUtxos,
      schedulerWitnessUnit,
    );
    const initialSchedulerDatum = yield* getSchedulerDatumFromUTxO(
      initialSchedulerRefInput,
    );
    let resolvedReferenceScripts:
      | readonly ReferenceScriptResolved[]
      | undefined;
    let schedulerRefInput: SchedulerAlignmentResult;
    if (
      schedulerStateCoversCommitTarget({
        currentSchedulerState: activeSchedulerState(initialSchedulerDatum),
        operatorKeyHash,
        targetStartTime: BigInt(alignedEndTime),
      })
    ) {
      schedulerRefInput = { schedulerRefInput: initialSchedulerRefInput };
    } else {
      const [
        refScripts,
        activeOperatorUtxosForRefresh,
        registeredOperatorUtxos,
      ] = yield* Effect.all(
        [
          resolveReferenceScripts,
          fetchActiveOperatorUtxos(
            lucid,
            contracts,
            "Failed to fetch active-operators UTxOs for state_queue commit",
          ),
          fetchBeaconUtxos(
            contracts.registeredOperators.spendingScriptAddress,
            contracts.registeredOperators.policyId,
            "Failed to fetch registered-operators UTxOs for scheduler refresh",
          ),
        ],
        { concurrency: "unbounded" },
      );
      resolvedReferenceScripts = refScripts;
      const schedulerSpendingScriptRef =
        referenceScriptsAddress === undefined
          ? undefined
          : referenceScriptByName(refScripts, "scheduler spending");
      schedulerRefInput = yield* ensureSchedulerAlignedForCommit(
        lucid,
        contracts,
        operatorKeyHash,
        initialSchedulerRefInput,
        activeOperatorUtxosForRefresh,
        registeredOperatorUtxos,
        alignedEndTime,
        schedulerWitnessUnit,
        plan,
        schedulerSpendingScriptRef,
        submitSlotSnapshot,
        allowSchedulerRefresh,
        successorHoldsAllPending,
      ).pipe(
        Effect.tapError(() =>
          Effect.sync(() => invalidateStateQueueWitnessCache(lucid)),
        ),
      );
    }
    if ("dueWork" in schedulerRefInput || options?.alignmentOnly === true) {
      return schedulerRefInput;
    }

    const resolveHubOracleRefInput = Effect.gen(function* () {
      const cached = cache.hubOracleByKey.get(contracts.hubOracle.policyId);
      if (cached !== undefined) return cached;
      const network = lucid.config().network;
      if (network === undefined) {
        return yield* Effect.fail(
          new SDKStateQueue.StateQueueError({
            message:
              "Failed to resolve Cardano network for hub-oracle witness lookup",
            cause: "lucid.config().network is undefined",
          }),
        );
      }
      const hubOracleAddress = credentialToAddress(
        network,
        scriptHashToCredential(contracts.hubOracle.policyId),
      );
      const hubOracleUnit = toUnit(
        contracts.hubOracle.policyId,
        SDK.HUB_ORACLE_ASSET_NAME,
      );
      const hubOracleWitnessUtxos = yield* Effect.tryPromise({
        try: () => lucid.utxosAtWithUnit(hubOracleAddress, hubOracleUnit),
        catch: (cause) =>
          new SDKStateQueue.StateQueueError({
            message:
              "Failed to fetch hub-oracle UTxOs for state_queue commit witness",
            cause,
          }),
      });
      if (hubOracleWitnessUtxos.length !== 1) {
        return yield* Effect.fail(
          new SDKStateQueue.StateQueueError({
            message:
              "Failed to resolve unique hub-oracle UTxO for state_queue commit witness",
            cause: `expected=1,found=${hubOracleWitnessUtxos.length},address=${hubOracleAddress},unit=${hubOracleUnit}`,
          }),
        );
      }
      const utxo = hubOracleWitnessUtxos[0]!;
      cache.hubOracleByKey.set(contracts.hubOracle.policyId, utxo);
      return utxo;
    });

    // Read after scheduler alignment: a refresh submitted above is a live
    // own intent (or landed) by now, and the view follows it.
    const [
      finalReferenceScripts,
      hubOracleRefInput,
      correctionLockRefInput,
      operatorWalletView,
    ] = yield* Effect.all(
      [
        resolvedReferenceScripts !== undefined
          ? Effect.succeed(resolvedReferenceScripts)
          : resolveReferenceScripts,
        resolveHubOracleRefInput,
        SDK.fetchCorrectionLockUTxOProgram(lucid, {
          correctionLockAddress: contracts.correctionLock.spendingScriptAddress,
          hubOraclePolicyId: contracts.hubOracle.policyId,
        }).pipe(
          Effect.mapError(
            (cause) =>
              new SDKStateQueue.StateQueueError({
                message:
                  "Failed to fetch authenticated correction-lock witness for state_queue commit",
                cause,
              }),
          ),
        ),
        readSelectedWalletView(lucid).pipe(
          Effect.mapError(
            (cause) =>
              new SDKStateQueue.StateQueueError({
                message: `Failed to read the operator wallet view for the state_queue commit: ${cause.message}`,
                cause,
              }),
          ),
        ),
      ],
      { concurrency: "unbounded" },
    );
    const optionalReferenceScript = (name: string): UTxO | undefined =>
      referenceScriptsAddress === undefined
        ? undefined
        : referenceScriptByName(finalReferenceScripts, name);
    const activeOperatorsSpendingScriptRef = optionalReferenceScript(
      "active-operators spending",
    );
    const stateQueueSpendingScriptRef = optionalReferenceScript(
      "state-queue spending",
    );
    const stateQueueMintingScriptRef = optionalReferenceScript(
      "state-queue minting",
    );
    const stateQueueCommitYieldScriptRef = referenceScriptByName(
      finalReferenceScripts,
      "state-queue commit withdrawal",
    );
    const activeOperatorInput = yield* fetchFreshActiveOperatorInputForCommit(
      lucid,
      contracts,
      operatorKeyHash,
      operatorWalletView.held,
    );

    return {
      operatorKeyHash,
      schedulerRefInput: schedulerRefInput.schedulerRefInput,
      hubOracleRefInput,
      correctionLockRefInput,
      activeOperatorInput,
      activeOperatorsSpendingScript: contracts.activeOperators.spendingScript,
      activeOperatorsSpendingScriptRef,
      stateQueueSpendingScriptRef,
      stateQueueMintingScriptRef,
      stateQueueCommitYieldScriptRef,
      operatorWalletInputs: operatorWalletView.utxos,
    };
  });
}
