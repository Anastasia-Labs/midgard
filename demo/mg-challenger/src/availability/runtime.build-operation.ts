import type { openAvailabilityOperationJournal } from "@al-ft/midgard-core/availability-operation-journal";
import type { WatcherAuthenticatedStateQueueObservation } from "@al-ft/midgard-replica/state-queue";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  Data,
  type LucidEvolution,
  type TxSignBuilder,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { WatcherProcessConfig } from "../runtime/process-config.fault-proof-infrastructure.js";
import type { WatcherAvailabilityAction } from "./action.js";
import { minimumWatcherAvailabilityChange } from "./runtime.protocol-parameter-refresh.js";
import {
  DA_CHALLENGE_WINDOW_MS,
  required,
  WatcherAvailabilityCapitalShortfall,
  WatcherAvailabilityTimeoutPoolUnavailable,
  WatcherAvailabilityValidityNotAdmissible,
} from "./runtime.release-watcher-availability-workflows.js";
import {
  selectWatcherAvailabilityFunding,
  watcherAvailabilityTimeoutCollateralLovelace,
} from "./runtime.select-watcher-availability-funding.js";

/**
 * The validity interval of an availability step, measured from the observed
 * L1 ledger tip (`SDK.daAvailabilityValidityWindow`) and kept inside the
 * action's on-chain window (`limits`). The ledger would refuse an interval
 * the tip has not reached, or one the window leaves no room for, so such a
 * step is never built: it fails with `WatcherAvailabilityValidityNotAdmissible`
 * and is deferred to a later reconciliation, never waited for inline.
 */
const watcherAvailabilityValidity = async (
  lucid: LucidEvolution,
  action: string,
  ledgerTipSlot: () => Promise<number>,
  limits?: SDKDa.DaAvailabilityValidityLimits,
): Promise<{ validFrom: bigint; validTo: bigint }> => {
  const tipSlot = await ledgerTipSlot();
  const window = SDKDa.daAvailabilityValidityWindow({
    lucid,
    tip: { currentSlot: tipSlot, ledgerTipSlot: tipSlot },
    nowMs: Date.now(),
    ...(limits === undefined ? {} : { limits }),
  });
  if (window.status === "ready")
    return { validFrom: window.validFrom, validTo: window.validTo };
  if (window.status === "not_due")
    throw new WatcherAvailabilityValidityNotAdmissible(
      "ledger-tip-behind",
      `Availability ${action}: the L1 ledger tip at slot ${window.tipSlot.toString()} has not reached slot ${window.dueSlot.toString()}, which the lower bound needs`,
    );
  throw new WatcherAvailabilityValidityNotAdmissible(
    window.reason === "window_closed"
      ? "validity-window-closed"
      : "no-validity-interval",
    `Availability ${action}: ${window.detail}`,
  );
};

export const buildWatcherAvailabilityOperation = async (
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot,
  action: WatcherAvailabilityAction,
  observation: WatcherAuthenticatedStateQueueObservation,
  commitment: SDKDa.DaAvailabilityCommitment | undefined,
  buildLucid: LucidEvolution,
  context: {
    deployment: SDKDa.DaAvailabilityDeployment;
    walletAddress: string;
    actor: string;
    config: WatcherProcessConfig;
    journal: ReturnType<typeof openAvailabilityOperationJournal>;
    proverWalletAddress: string;
    /** The observed L1 ledger tip's slot. */
    ledgerTipSlot: () => Promise<number>;
  },
  scope?: SDKDa.DaAvailabilityReadScope,
): Promise<{
  action: string;
  completesWorkflow?: boolean;
  build(): Promise<TxSignBuilder | SDKDa.DaAvailabilityOperationBuild>;
}> => {
  const {
    deployment,
    walletAddress,
    actor,
    config,
    journal,
    proverWalletAddress,
    ledgerTipSlot,
  } = context;
  const parameters = deployment.parameters;
  const queueTopUpLovelace =
    action.action === "open" && snapshot.queue !== undefined
      ? SDKDa.daAvailabilityOpenQueueTopUpLovelace(buildLucid, snapshot.queue)
      : 0n;
  const openingLovelace =
    parameters.challenger_bond_lovelace +
    parameters.challenge_record_lovelace +
    parameters.max_open_fee_lovelace +
    queueTopUpLovelace;
  const feeLovelace =
    action.action === "open"
      ? parameters.max_open_fee_lovelace
      : action.action === "settle"
        ? parameters.max_settlement_fee_lovelace
        : action.action === "close"
          ? parameters.max_close_fee_lovelace
          : parameters.max_timeout_fee_lovelace;
  const protocol = required(
    buildLucid.config().protocolParameters,
    "live protocol parameters",
  );
  const tailWalk =
    action.action === "timeout" && snapshot.queue !== undefined
      ? await Effect.runPromise(
          SDKStateQueue.walkStateQueueToTailFromNodeProgram(
            buildLucid,
            {
              stateQueueAddress:
                deployment.contracts.stateQueue.spendingScriptAddress,
              stateQueuePolicyId: deployment.contracts.stateQueue.policyId,
            },
            snapshot.queue,
            snapshot.descendant,
            observation.finalizedHeaders,
          ),
        )
      : undefined;
  // Anyone may TopUp the one shared pool and every Timeout spends it, so a
  // Timeout reads it at the tip rather than from the finalized snapshot,
  // which lags the tip. Without an authentic pool there the Timeout is
  // skipped this reconciliation, never built against the snapshot's pool.
  let livePool: Awaited<ReturnType<typeof SDKDa.fetchDaBondPool>> | undefined;
  if (action.action === "timeout") {
    try {
      livePool = await SDKDa.fetchDaBondPool(buildLucid, {
        policyId: deployment.contracts.daBondPool.policyId,
        address: deployment.contracts.daBondPool.spendingScriptAddress,
      });
    } catch (cause) {
      throw new WatcherAvailabilityTimeoutPoolUnavailable(
        cause instanceof Error ? cause.message : String(cause),
      );
    }
  }
  const minChange = minimumWatcherAvailabilityChange(protocol, walletAddress);
  const removalReserve =
    BigInt(
      tailWalk?.nodesFromStartToTail ?? observation.finalizedHeaders.length + 1,
    ) *
      parameters.max_timeout_fee_lovelace +
    minChange;
  const configured = BigInt(config.availability?.minimumFundingLovelace ?? "0");
  const requiredWorking =
    action.action === "open"
      ? openingLovelace + removalReserve
      : action.action === "timeout" ||
          action.action === "prune" ||
          action.action === "remove"
        ? removalReserve
        : 0n;
  // An Open is only worth taking when its Timeout stays reachable, and
  // the Timeout's fee includes the slashed penalty.
  const collateralRequired =
    action.action === "open" || action.action === "timeout"
      ? watcherAvailabilityTimeoutCollateralLovelace({
          parameters,
          collateralPercentage: protocol.collateralPercentage,
          minimumReturnLovelace: minChange,
        })
      : (feeLovelace * BigInt(protocol.collateralPercentage) + 99n) / 100n +
        minChange;
  // An Open (and its preparation) is taken only while the wallet also holds
  // the queue-bounded removal reserve and one Timeout collateral set, once
  // per wallet: removals are serialized by the correction lock and every
  // Timeout removes the head and prunes its descendants, so all live
  // challenges share one removal path. Bonds already opened sit on chain.
  const funds = selectWatcherAvailabilityFunding({
    utxos: await buildLucid.wallet().getUtxos(),
    reservedOutRefs: new Set(journal.reservedOutRefs(actor)),
    collateralLovelace: collateralRequired,
    openingLovelace,
    minimumChangeLovelace: minChange,
    requiredWorkingLovelace:
      action.action === "open" && configured > requiredWorking
        ? configured
        : requiredWorking,
  });
  if (action.action === "open" && funds.openFunding === undefined) {
    const preparing =
      openingLovelace + parameters.max_open_fee_lovelace + removalReserve;
    const spendable = funds.spending.reduce(
      (sum, utxo) => sum + utxo.assets.lovelace,
      0n,
    );
    if (spendable < preparing) {
      throw new WatcherAvailabilityCapitalShortfall(
        `Availability funding needs unreserved ADA-only coins of at least ${preparing.toString()} lovelace to consolidate an opening input (${openingLovelace.toString()} + preparation fee ${parameters.max_open_fee_lovelace.toString()} + removal reserve ${removalReserve.toString()}); available is ${spendable.toString()}`,
        preparing,
        spendable,
        "preparation-input",
      );
    }
    const validity = await watcherAvailabilityValidity(
      buildLucid,
      "prepare",
      ledgerTipSlot,
    );
    return {
      action: "prepare",
      build: async () =>
        SDKDa.buildDaAvailabilityFundingPreparationTx(
          buildLucid,
          {
            walletInputs: funds.spending,
            outputLovelace: openingLovelace,
            feeLovelace: parameters.max_open_fee_lovelace,
            ...validity,
          },
          scope,
        ),
    };
  }
  // The interval is taken when the step is admitted, so a step the tip does
  // not admit yet is deferred with the other admission refusals. The Open's
  // inclusive upper bound must stay before the header's block_time +
  // da_challenge_window_ms; settling an expired (Active) tranche, and the
  // Timeout with the correction lock it takes, need a lower bound at or past
  // the response deadline.
  const pastDeadline =
    action.action === "timeout" ||
    (action.action === "settle" &&
      action.tranche !== undefined &&
      "Active" in action.tranche.datum);
  const validity = await watcherAvailabilityValidity(
    buildLucid,
    action.action,
    ledgerTipSlot,
    action.action === "open"
      ? {
          upperLimitMs:
            Data.castFrom(
              required(snapshot.queue, "queue").datum.data,
              SDK.StateQueueNode,
            ).block_time + DA_CHALLENGE_WINDOW_MS,
        }
      : pastDeadline
        ? {
            lowerLimitMs: required(snapshot.recordDatum, "challenge record")
              .response_deadline,
          }
        : undefined,
  );
  return {
    action: action.action,
    ...(action.action === "timeout"
      ? { completesWorkflow: snapshot.descendant === undefined }
      : {}),
    build: async () => {
      const resources = {
        collateralInputs: funds.collateral,
        feeLovelace,
        ...validity,
      };
      if (action.action === "open") {
        return (
          await Effect.runPromise(
            SDKDa.buildOpenDaAvailabilityChallengeTxProgram(
              buildLucid,
              deployment,
              {
                ...resources,
                commitment: required(commitment, "attested commitment"),
                queue: required(snapshot.queue, "queue").utxo,
                challengerFunding: required(
                  funds.openFunding,
                  "challenger opening funding",
                ),
                challenger: actor,
                daChallengeWindowMs: DA_CHALLENGE_WINDOW_MS,
              },
            ),
          )
        ).tx;
      }
      if (action.action === "settle") {
        const tranche = required(action.tranche, "next tranche");
        return (
          await Effect.runPromise(
            SDKDa.buildSettleDaAvailabilityTrancheTxProgram(
              buildLucid,
              deployment,
              {
                ...resources,
                record: required(snapshot.record, "challenge record"),
                terminal: required(snapshot.terminal, "terminal accumulator"),
                thread: tranche.utxo,
                ...(tranche.carrier === undefined
                  ? {}
                  : { carrier: tranche.carrier }),
              },
            ),
          )
        ).tx;
      }
      if (action.action === "close")
        return (
          await Effect.runPromise(
            SDKDa.buildCloseDaAvailabilityChallengeTxProgram(
              buildLucid,
              deployment,
              {
                ...resources,
                record: required(snapshot.record, "challenge record"),
                terminal: required(snapshot.terminal, "terminal accumulator"),
                ...(snapshot.terminalDatum?.detached
                  ? {}
                  : { queue: required(snapshot.queue, "queue").utxo }),
              },
            ),
          )
        ).tx;
      const removalTarget = {
        collateralInputs: resources.collateralInputs,
        validFrom: resources.validFrom,
        validTo: resources.validTo,
        queue: required(snapshot.queue, "queue").utxo,
        predecessor: (snapshot.predecessor ?? snapshot.confirmedState).utxo,
        correctionLock: snapshot.correctionLock,
        ...(snapshot.descendant === undefined
          ? {}
          : { descendant: snapshot.descendant.utxo }),
        ...(snapshot.descendantTerminal === undefined
          ? {}
          : { descendantTerminal: snapshot.descendantTerminal }),
        challengeAssetName: required(
          action.challengeAssetName,
          "challenge identity",
        ),
        headerHash: snapshot.headerHash,
        rentRefundAddress: proverWalletAddress,
      };
      if (action.action === "timeout") {
        // The record, terminal and pool pay the exact fee
        // min(penalty, taken) + c, so no wallet coin funds it. The
        // pool is the one read at the tip for this step.
        const built = await Effect.runPromise(
          SDKDa.buildTimeoutDaAvailabilityChallengeTxProgram(
            buildLucid,
            deployment,
            {
              ...removalTarget,
              fundingQueueTailRefInput: required(
                tailWalk?.tail,
                "live funding queue tail",
              ).utxo,
              record: required(snapshot.record, "challenge record"),
              terminal: required(snapshot.terminal, "terminal accumulator"),
              pool: required(livePool, "tip DA bond pool").utxo,
            },
          ),
        );
        return {
          tx: built.tx,
          timeoutFeePartLovelace: required(
            built.timeoutFeePartLovelace,
            "timeout fee part",
          ),
        };
      }
      const removal = {
        ...removalTarget,
        feeLovelace,
        feeFunding: required(funds.spending.at(-1), "removal fee funding"),
      };
      return (
        await Effect.runPromise(
          action.action === "prune"
            ? SDKDa.buildPruneDaUnavailableBlockDescendantTxProgram(
                buildLucid,
                deployment,
                removal,
              )
            : SDKDa.buildRemoveDaUnavailableBlockTxProgram(
                buildLucid,
                deployment,
                removal,
              ),
        )
      ).tx;
    },
  };
};
