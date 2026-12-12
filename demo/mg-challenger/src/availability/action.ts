import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

export type WatcherAvailabilityAction = Readonly<{
  action: "open" | "settle" | "close" | "timeout" | "prune" | "remove";
  challengeAssetName?: string;
  tranche?: SDKDa.DaAvailabilityChallengeSnapshot["tranches"][number];
}>;

/**
 * The Open deadline: `OpenChallenge` admits only an inclusive upper validity
 * bound strictly before `node.block_time + da_challenge_window_ms`.
 */
export type WatcherAvailabilityOpenWindow = Readonly<{
  /** The inclusive upper bound of the transaction the watcher would build. */
  inclusiveValidityUpper: bigint;
  daChallengeWindowMs: bigint;
}>;

/** The DA commitment, challenge status, and block time the queue node carries, decoded once from its authenticated datum. */
export const watcherAvailabilityNodeBinding = (
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot,
):
  | Readonly<{
      daCommitment: string;
      availabilityChallenge: SDK.DaAvailabilityChallengeStatus | null;
      blockTime: bigint;
    }>
  | undefined => {
  if (snapshot.queue === undefined) return undefined;
  const node = Data.castFrom(snapshot.queue.datum.data, SDK.StateQueueNode);
  return {
    daCommitment: node.da_commitment,
    availabilityChallenge: node.availability_challenge,
    blockTime: node.block_time,
  };
};

const openDeadlinePassedAt = (
  blockTime: bigint,
  window: WatcherAvailabilityOpenWindow,
): boolean =>
  window.inclusiveValidityUpper >= blockTime + window.daChallengeWindowMs;

/** A fresh authenticated snapshot determines every next step, including restart. */
export const selectWatcherAvailabilityAction = (
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot,
  publiclyAvailable: boolean,
  inclusiveValidityLower: bigint,
  openWindow: WatcherAvailabilityOpenWindow,
): WatcherAvailabilityAction | null => {
  if (snapshot.correctionLock.datum == null)
    throw new Error("Availability snapshot omitted correction lock datum");
  const lock = Data.from(
    snapshot.correctionLock.datum,
    SDK.CorrectionLockDatum,
  );
  // The authenticated detached pair settles independently of the queue
  // and of any further correction. It can never start another removal.
  if (snapshot.terminalDatum?.detached)
    return settleOrClose(snapshot, inclusiveValidityLower);
  if (lock !== "Idle") {
    // A live removal prunes every later queue node, so no other header needs
    // (or can safely take) an availability step until it finishes.
    const identity = lock.Locked.correction_identity;
    if (
      lock.Locked.target_header_hash !== snapshot.headerHash ||
      typeof identity !== "object" ||
      !("AvailabilityChallenge" in identity)
    )
      return null;
    if (snapshot.record !== undefined)
      throw new Error(
        "Availability removal lock still has a live challenge record",
      );
    if (snapshot.queue === undefined)
      throw new Error("Availability removal lock lost its target queue node");
    return {
      action: snapshot.descendant === undefined ? "remove" : "prune",
      challengeAssetName: identity.AvailabilityChallenge.challenge_asset_name,
    };
  }
  const binding = watcherAvailabilityNodeBinding(snapshot);
  if (binding === undefined) return null;
  const challenge = binding.availabilityChallenge;
  if (challenge !== null && "Published" in challenge) return null;
  if (challenge === null) {
    if (snapshot.record !== undefined)
      throw new Error(
        "Unchallenged availability header has a challenge record",
      );
    if (publiclyAvailable) return null;
    // Past the deadline no Open can land; the header merges unchallenged.
    if (openDeadlinePassedAt(binding.blockTime, openWindow)) return null;
    return { action: "open" };
  }
  return settleOrClose(snapshot, inclusiveValidityLower, {
    name: challenge.Challenged.challenge_asset_name,
    commitment: binding.daCommitment,
  });
};

const settleOrClose = (
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot,
  inclusiveValidityLower: bigint,
  attached?: { name: string; commitment: string },
): WatcherAvailabilityAction | null => {
  const record = snapshot.recordDatum;
  if (record === undefined || snapshot.record === undefined)
    throw new Error("Challenged availability header has no challenge record");
  if (
    attached !== undefined &&
    (record.challenge_asset_name !== attached.name ||
      SDKDa.daAvailabilityCommitmentHash(record.commitment) !==
        attached.commitment)
  )
    throw new Error(
      "Challenge record differs from the queue node's Challenged status",
    );
  const terminal = snapshot.terminalDatum;
  if (terminal === undefined || snapshot.terminal === undefined)
    throw new Error("Live availability challenge has no terminal accumulator");
  if (
    terminal.next_tranche_index ===
    BigInt(record.commitment.tranche_descriptors.length)
  ) {
    return {
      action:
        terminal.has_timed_out_tranche && !terminal.detached
          ? "timeout"
          : "close",
      challengeAssetName: record.challenge_asset_name,
    };
  }
  const tranche = snapshot.tranches.find(
    ({ datum }) =>
      ("Active" in datum ? datum.Active : datum.Receipt).descriptor
        .tranche_index === terminal.next_tranche_index,
  );
  if (tranche === undefined)
    throw new Error(
      "Live availability challenge lost its next unsettled tranche",
    );
  if (
    "Receipt" in tranche.datum ||
    inclusiveValidityLower >= record.response_deadline
  ) {
    return {
      action: "settle",
      tranche,
      challengeAssetName: record.challenge_asset_name,
    };
  }
  return null;
};

/**
 * Every header's next step, independently: a live challenge on
 * one withheld header never suppresses the Open of another, whose own
 * deadline could otherwise pass unchallenged.
 */
export const selectWatcherAvailabilityActions = (
  candidates: readonly Readonly<{
    snapshot: SDKDa.DaAvailabilityChallengeSnapshot;
    publiclyAvailable: boolean;
  }>[],
  inclusiveValidityLower: bigint,
  openWindow: WatcherAvailabilityOpenWindow,
): readonly Readonly<{
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot;
  action: WatcherAvailabilityAction;
}>[] =>
  candidates.flatMap(({ snapshot, publiclyAvailable }) => {
    const action = selectWatcherAvailabilityAction(
      snapshot,
      publiclyAvailable,
      inclusiveValidityLower,
      openWindow,
    );
    return action === null ? [] : [{ snapshot, action }];
  });

/**
 * An Attested header whose payload is withheld but whose Open deadline has
 * passed under an Idle lock: it merges unchallenged. Reported, never actuated.
 */
export const watcherAvailabilityOpenDeadlineMissed = (
  snapshot: SDKDa.DaAvailabilityChallengeSnapshot,
  publiclyAvailable: boolean,
  openWindow: WatcherAvailabilityOpenWindow,
): boolean => {
  if (publiclyAvailable || snapshot.correctionLock.datum == null) return false;
  const binding = watcherAvailabilityNodeBinding(snapshot);
  return (
    binding !== undefined &&
    binding.availabilityChallenge === null &&
    Data.from(snapshot.correctionLock.datum, SDK.CorrectionLockDatum) ===
      "Idle" &&
    openDeadlinePassedAt(binding.blockTime, openWindow)
  );
};

/**
 * Actuation order for one reconciliation: Opens first, earliest Open deadline
 * (node block_time) first, then every other step in queue order.
 */
export const orderWatcherAvailabilityActions = <
  T extends Readonly<{
    snapshot: SDKDa.DaAvailabilityChallengeSnapshot;
    action: WatcherAvailabilityAction;
  }>,
>(
  selected: readonly T[],
): readonly T[] => {
  const opens = selected
    .map((entry, index) => ({
      entry,
      index,
      blockTime:
        entry.action.action === "open"
          ? Data.castFrom(entry.snapshot.queue!.datum.data, SDK.StateQueueNode)
              .block_time
          : 0n,
    }))
    .filter(({ entry }) => entry.action.action === "open")
    .sort((left, right) =>
      left.blockTime === right.blockTime
        ? left.index - right.index
        : left.blockTime < right.blockTime
          ? -1
          : 1,
    )
    .map(({ entry }) => entry);
  return [
    ...opens,
    ...selected.filter((entry) => entry.action.action !== "open"),
  ];
};
