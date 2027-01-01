import type { EagerLandedTipSyncResult } from "@al-ft/midgard-replica";

/**
 * How long the replica may go without reaching the landed tip before
 * `/readyz` fails. A block normally applies seconds after it lands, so this
 * leaves room for a slow DA fetch or a restart.
 */
export const MAX_LANDED_LAG_MS = 10 * 60 * 1_000;

/** A landed block this node replayed and refused. */
export type MgNodeDispute = Readonly<{
  headerHash: string;
  kind: string;
  detail: string;
}>;

/** What one sync attempt says about the replica's position. */
export type SyncOutcome =
  | Readonly<{ kind: "current" }>
  | Readonly<{ kind: "refused"; dispute: MgNodeDispute }>
  | Readonly<{
      kind: "behind";
      /** The next landed block, which the node has not been able to replay yet. */
      waitingForHeaderHash?: string;
    }>;

/** `followerReady`: whether the L1 state the sync read was known to be current. */
export const syncOutcome = (
  result: EagerLandedTipSyncResult,
  followerReady: boolean,
): SyncOutcome => {
  if (!followerReady) return { kind: "behind" };
  switch (result.status) {
    case "synced":
      return { kind: "current" };
    case "refused":
      return {
        kind: "refused",
        dispute: {
          headerHash: result.refusal.headerHash,
          kind: result.refusal.kind,
          detail: result.refusal.detail,
        },
      };
    case "pending":
      return {
        kind: "behind",
        waitingForHeaderHash: result.waitingForHeaderHash,
      };
    case "unready":
    case "rewound":
      return { kind: "behind" };
  }
};

export type MgNodeSyncHealth = Readonly<{
  observe(outcome: SyncOutcome): void;
  dispute(): MgNodeDispute | undefined;
  /**
   * Time since the replica last held every valid landed block; `undefined`
   * until it first does after a start.
   */
  lagMs(): number | undefined;
  readiness(): Readonly<{ ready: boolean; reasons: readonly string[] }>;
}>;

/**
 * Tracks whether the replica keeps up with the landed chain.
 *
 * A refused block does not count as falling behind: the node already holds
 * the last valid state, and every honest node refuses the same block, so
 * failing readiness would take all of them out of rotation at once. It is
 * reported as a dispute until the chain drops the block. The soft feed is never
 * gated on for the same reason: every node hears the same operator.
 */
export const createSyncHealth = (
  options: Readonly<{
    /** Why the L1 follower is not ready; empty while it is. */
    followerReasons?: () => readonly string[];
    nowMs?: () => number;
    onDisputed?: (dispute: MgNodeDispute) => void;
  }> = {},
): MgNodeSyncHealth => {
  const nowMs = options.nowMs ?? (() => performance.now());
  let currentAtMs: number | undefined;
  let dispute: MgNodeDispute | undefined;
  const lagMs = (): number | undefined =>
    currentAtMs === undefined ? undefined : Math.max(0, nowMs() - currentAtMs);
  return Object.freeze({
    observe: (outcome) => {
      if (outcome.kind === "behind") {
        // The replay stops at a refused block, so waiting for another one
        // means the chain dropped it.
        if (
          outcome.waitingForHeaderHash !== undefined &&
          outcome.waitingForHeaderHash !== dispute?.headerHash
        )
          dispute = undefined;
        return;
      }
      currentAtMs = nowMs();
      if (outcome.kind === "current") {
        dispute = undefined;
        return;
      }
      const isNew = dispute?.headerHash !== outcome.dispute.headerHash;
      dispute = outcome.dispute;
      if (isNew) options.onDisputed?.(outcome.dispute);
    },
    dispute: () => dispute,
    lagMs,
    readiness: () => {
      const reasons = [...(options.followerReasons?.() ?? [])];
      const lag = lagMs();
      if (lag === undefined)
        reasons.push(
          "landed_lag: not caught up with the landed chain since the start",
        );
      else if (lag > MAX_LANDED_LAG_MS)
        reasons.push(
          `landed_lag: not caught up with the landed chain for ${Math.floor(lag / 1_000).toString()} s`,
        );
      return { ready: reasons.length === 0, reasons };
    },
  });
};

/** How current every answer is, and which landed block the node refuses. */
export const formatLandedHead = (health: MgNodeSyncHealth): string => {
  const dispute = health.dispute();
  const lagMs = health.lagMs();
  const lag = `lag=${lagMs === undefined ? "unknown" : Math.floor(lagMs / 1_000).toString()}`;
  return dispute === undefined
    ? lag
    : `${lag}; disputed=${dispute.headerHash}; reason=${dispute.kind}`;
};
