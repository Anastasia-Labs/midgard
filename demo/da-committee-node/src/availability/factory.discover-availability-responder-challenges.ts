import * as SDK from "@al-ft/midgard-sdk/da";
import { type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import type { CommitteeL1Time } from "../l1/follower/l1-clock.js";
import {
  availabilityResponderCollateral,
  type AvailabilityResponderSkippedRecord,
  DACH_SUFFIX_HEX_LENGTH,
} from "./factory.availability-responder-operations.js";
import {
  type AvailabilityResponderAction,
  type AvailabilityResponderChallenge,
} from "./responder.js";
import { AvailabilityResponderValidityDeferredError } from "./validity-deferred-error.js";

/** Production reads the challenged header by key. The emulator reads by address. */
export type AvailabilityStateQueueOutputs =
  | ((headerHash: string) => Promise<readonly UTxO[]>)
  | "address";

const message = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

/**
 * Every live availability challenge, read from its challenge record
 * (`ChallengeRecordV1`). A record is the UTxO at the availability script that
 * holds a 32-byte DACH token under the availability policy; its datum is parsed
 * canonically against the deployment's parameters, and the SDK snapshot of its
 * header, over the state-queue outputs `stateQueue` gives for it, then
 * authenticates the record against the `Challenged` state-queue node, the
 * terminal accumulator and every unsettled tranche. Ordered by response
 * deadline, then header hash.
 *
 * The authenticated terminal can instead name a challenge detached by
 * correction. Its tranches still settle and the challenger gets a refund.
 * Report malformed or missing state per record. Read failures fail discovery.
 */
export const discoverAvailabilityResponderChallenges = async (
  lucid: LucidEvolution,
  deployment: SDK.DaAvailabilityDeployment,
  stateQueue: AvailabilityStateQueueOutputs,
  onSkipped: (skipped: AvailabilityResponderSkippedRecord) => void = () => {},
): Promise<readonly AvailabilityResponderChallenge[]> => {
  const [availabilityUtxos, addressQueueUtxos, correctionLockUtxos] =
    await Promise.all([
      lucid.utxosAt(
        deployment.contracts.availabilityChallenge.spendingScriptAddress,
      ),
      stateQueue === "address"
        ? lucid.utxosAt(deployment.contracts.stateQueue.spendingScriptAddress)
        : undefined,
      lucid.utxosAt(deployment.contracts.correctionLock.spendingScriptAddress),
    ]);
  /** The state-queue outputs the snapshot of `headerHash` is taken over. */
  const stateQueueOf = (headerHash: string): Promise<readonly UTxO[]> =>
    stateQueue === "address"
      ? Promise.resolve(addressQueueUtxos!)
      : stateQueue(headerHash);
  const recordUnitPrefix =
    deployment.contracts.availabilityChallenge.policyId +
    SDK.DA_AVAILABILITY_CHALLENGE_ASSET_NAME_PREFIX;
  const detached = new Set(
    SDK.listDaAvailabilityDetachedChallenges(deployment, availabilityUtxos).map(
      ({ challengeAssetName }) => challengeAssetName,
    ),
  );
  const result: AvailabilityResponderChallenge[] = [];
  for (const utxo of availabilityUtxos) {
    const recordUnit = Object.keys(utxo.assets).find(
      (unit) =>
        unit.length === recordUnitPrefix.length + DACH_SUFFIX_HEX_LENGTH &&
        unit.startsWith(recordUnitPrefix),
    );
    if (recordUnit === undefined) continue;
    const skip = (stranded: boolean, reason: string) =>
      onSkipped({
        outRef: `${utxo.txHash}#${utxo.outputIndex}`,
        stranded,
        reason,
      });
    const challengeAssetName = recordUnit.slice(
      deployment.contracts.availabilityChallenge.policyId.length,
    );
    let record: SDK.DaAvailabilityChallengeRecord;
    try {
      if (typeof utxo.datum !== "string")
        throw new Error(
          "Authenticated availability challenge record has no inline datum",
        );
      record = SDK.parseDaAvailabilityChallengeRecordCbor(
        utxo.datum,
        deployment.parameters,
      );
      if (record.challenge_asset_name !== challengeAssetName)
        throw new Error(
          "Availability challenge record datum names a different challenge than its token",
        );
    } catch (error) {
      skip(false, message(error));
      continue;
    }
    const stateQueueUtxos = await stateQueueOf(record.commitment.header_hash);
    try {
      const snapshot = await SDK.daAvailabilityChallengeSnapshotFromUtxos(
        deployment,
        record.commitment.header_hash,
        {
          availabilityUtxos,
          stateQueueUtxos,
          correctionLockUtxos,
        },
        detached.has(challengeAssetName) ? challengeAssetName : undefined,
      );
      if (
        (!snapshot.queue && !snapshot.terminalDatum?.detached) ||
        !snapshot.record ||
        !snapshot.recordDatum ||
        snapshot.record.txHash !== utxo.txHash ||
        snapshot.record.outputIndex !== utxo.outputIndex ||
        snapshot.recordDatum.challenge_asset_name !== challengeAssetName
      ) {
        skip(
          true,
          "Availability challenge record is not the one its state-queue node is challenged by",
        );
        continue;
      }
      if (!snapshot.terminal || !snapshot.terminalDatum) {
        throw new Error(
          "Authenticated availability challenge has incomplete live state",
        );
      }
      result.push({
        record: { utxo: snapshot.record, datum: snapshot.recordDatum },
        terminal: { utxo: snapshot.terminal, datum: snapshot.terminalDatum },
        ...(snapshot.queue ? { queue: snapshot.queue.utxo } : {}),
        tranches: snapshot.tranches,
      });
    } catch (error) {
      skip(false, message(error));
    }
  }
  return result.sort((a, b) => {
    const left = a.record.datum,
      right = b.record.datum;
    return left.response_deadline === right.response_deadline
      ? left.commitment.header_hash.localeCompare(right.commitment.header_hash)
      : left.response_deadline < right.response_deadline
        ? -1
        : 1;
  });
};

/**
 * The limits the action's validator puts on its validity interval:
 *
 * - Publish: the inclusive upper bound is at or before the response deadline
 *   (`validate_advance_tranche`), so `validTo <= response_deadline + 1`.
 * - Settle of an Active tranche (an expired one): the inclusive lower bound
 *   is at or after the response deadline (`validate_settlement_status`).
 * - Settle of a published tranche (a Receipt), and Close: none. They are
 *   completion work, which the response deadline cannot bound.
 */
export const availabilityResponderValidityLimits = (
  action: AvailabilityResponderAction,
): SDK.DaAvailabilityValidityLimits | undefined => {
  const deadline = action.challenge.record.datum.response_deadline;
  if (action.kind === "publish") return { upperLimitMs: deadline + 1n };
  if (action.kind === "settle" && "Active" in action.tranche.datum)
    return { lowerLimitMs: deadline };
  return undefined;
};

const publicationDeadlinePassed = (
  action: AvailabilityResponderAction,
  time: CommitteeL1Time,
): boolean =>
  action.kind === "publish" &&
  BigInt(time.nowMs) >= action.challenge.record.datum.response_deadline;

/**
 * The action's validity interval (`SDK.daAvailabilityValidityWindow`): the
 * lower bound is measured from the observed follower tip and the upper bound
 * from `nowMs`, never from the committee's wall clock. A window that is
 * not admissible defers the action before anything is built, signed or
 * journaled (`AvailabilityResponderValidityDeferredError`); a closed
 * publication window is a missed deadline only once the L1 clock says so.
 *
 * A signed transaction that has not landed keeps its exact bytes until
 * canonical reconciliation authorizes release. With every input canonically
 * unspent, that is once its validity has passed, and
 * tests/availability-response-budget.test.ts counts that wait against the
 * response window. Validity expiry alone does not authorize replacement while
 * an input's fate is unresolved.
 */
const availabilityResponderValidity = (
  lucid: LucidEvolution,
  action: AvailabilityResponderAction,
  time: CommitteeL1Time,
): Readonly<{ validFrom: bigint; validTo: bigint }> => {
  const limits = availabilityResponderValidityLimits(action);
  const window = SDK.daAvailabilityValidityWindow({
    lucid,
    tip: { currentSlot: time.tipSlot, ledgerTipSlot: time.tipSlot },
    nowMs: time.nowMs,
    ...(limits === undefined ? {} : { limits }),
  });
  switch (window.status) {
    case "ready":
      return { validFrom: window.validFrom, validTo: window.validTo };
    case "not_due":
      throw new AvailabilityResponderValidityDeferredError(
        "ledger_tip_behind",
        `the ledger tip (slot ${window.tipSlot.toString()}) has not reached the interval's lower bound (due at slot ${window.dueSlot.toString()})`,
      );
    case "refused":
      throw new AvailabilityResponderValidityDeferredError(
        window.reason === "window_closed" &&
        publicationDeadlinePassed(action, time)
          ? "deadline_passed"
          : "no_validity_interval",
        window.detail,
      );
  }
};

/** Publication has the authenticated response upper bound. Settle and Close
 * are completion work; this response deadline cannot bound their recovery. */
export const availabilityResponderPublicationDeadlineMs = (
  action: AvailabilityResponderAction,
): number | undefined =>
  action.kind === "publish"
    ? Number(action.challenge.record.datum.response_deadline)
    : undefined;

/**
 * The operation the SDK runner signs. It carries no `unsignedDeadlineMs`:
 * the runner measures that on its context's wall clock, which would refuse a
 * publication the L1 clock still admits whenever the wall runs ahead. The
 * deadline is the committee's, on its L1 clock: the responder's next-action
 * choice, the validity window's classification, and `buildTime` read again
 * just before the build returns, so a publication whose deadline passed on
 * the L1 clock meanwhile is never handed to the runner to sign. The caller's
 * read scope ends build reads at the deadline on the same clock. On chain,
 * the window's upper limit (`response_deadline + 1`) bounds the rest.
 */
export const availabilityResponderTransactionOperation = (
  lucid: LucidEvolution,
  deployment: SDK.DaAvailabilityDeployment,
  action: AvailabilityResponderAction,
  buildTime: () => CommitteeL1Time,
): Parameters<typeof SDK.runDaAvailabilityOperation>[1] => ({
  action: action.kind,
  headerHash: action.challenge.record.datum.commitment.header_hash,
  build: async (signal) => {
    signal.throwIfAborted();
    const { tx } = await buildAvailabilityResponderTransaction(
      lucid,
      deployment,
      action,
      buildTime(),
      signal,
    );
    if (publicationDeadlinePassed(action, buildTime()))
      throw new AvailabilityResponderValidityDeferredError(
        "deadline_passed",
        "the response deadline passed on the committee's L1 clock while the publication was built",
      );
    return tx;
  },
});

export const buildAvailabilityResponderTransaction = async (
  lucid: LucidEvolution,
  deployment: SDK.DaAvailabilityDeployment,
  action: AvailabilityResponderAction,
  time: CommitteeL1Time,
  signal?: AbortSignal,
): Promise<SDK.BuiltDaAvailabilityTransaction> => {
  signal?.throwIfAborted();
  const p = deployment.parameters;
  const feeLovelace =
    action.kind === "publish"
      ? p.max_publication_fee_lovelace
      : action.kind === "settle"
        ? p.max_settlement_fee_lovelace
        : p.max_close_fee_lovelace;
  const { validFrom, validTo } = availabilityResponderValidity(
    lucid,
    action,
    time,
  );
  const resources = {
    feeLovelace,
    validFrom,
    validTo,
    collateralInputs: await availabilityResponderCollateral(lucid, feeLovelace),
  };
  signal?.throwIfAborted();
  switch (action.kind) {
    case "publish":
      return Effect.runPromise(
        SDK.buildPublishDaAvailabilityChunkTxProgram(lucid, deployment, {
          ...resources,
          thread: action.tranche.utxo,
          previousCarrier: action.tranche.carrier,
          publication: action.publication,
        }),
        { signal },
      );
    case "settle":
      return Effect.runPromise(
        SDK.buildSettleDaAvailabilityTrancheTxProgram(lucid, deployment, {
          ...resources,
          record: action.challenge.record.utxo,
          terminal: action.challenge.terminal.utxo,
          thread: action.tranche.utxo,
          carrier: action.tranche.carrier,
        }),
        { signal },
      );
    case "close":
      return Effect.runPromise(
        SDK.buildCloseDaAvailabilityChallengeTxProgram(lucid, deployment, {
          ...resources,
          record: action.challenge.record.utxo,
          terminal: action.challenge.terminal.utxo,
          ...(action.challenge.queue ? { queue: action.challenge.queue } : {}),
        }),
        { signal },
      );
  }
};
