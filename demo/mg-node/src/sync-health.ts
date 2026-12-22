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
  | Readonly<{ kind: "behind" }>;

export const syncOutcome = (result: EagerLandedTipSyncResult): SyncOutcome => {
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
    case "unready":
    case "rewound":
      return { kind: "behind" };
  }
};

export type MgNodeSyncHealth = Readonly<{
  observe(outcome: SyncOutcome): void;
  dispute(): MgNodeDispute | undefined;
  /** Time since the replica last held every valid landed block. */
  lagMs(): number;
  /** Why the replica is too far behind to serve, or `undefined`. */
  notReadyReason(): string | undefined;
}>;

/**
 * Tracks whether the replica keeps up with the landed chain.
 *
 * A refused block does not count as falling behind: the node already holds
 * the last valid state, and every honest node refuses the same block, so
 * failing readiness would take all of them out of rotation at once. It is
 * reported as a dispute until the chain drops the block.
 */
export const createSyncHealth = (
  options: Readonly<{
    nowMs?: () => number;
    onDisputed?: (dispute: MgNodeDispute) => void;
  }> = {},
): MgNodeSyncHealth => {
  const nowMs = options.nowMs ?? (() => performance.now());
  let currentAtMs = nowMs();
  let dispute: MgNodeDispute | undefined;
  const lagMs = (): number => Math.max(0, nowMs() - currentAtMs);
  return Object.freeze({
    observe: (outcome) => {
      if (outcome.kind === "behind") return;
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
    notReadyReason: () => {
      const lag = lagMs();
      return lag <= MAX_LANDED_LAG_MS
        ? undefined
        : `landed_lag: not caught up with the landed chain for ${Math.floor(lag / 1_000).toString()} s`;
    },
  });
};

/** How current every answer is, and which landed block the node refuses. */
export const formatLandedHead = (health: MgNodeSyncHealth): string => {
  const dispute = health.dispute();
  const lag = `lag=${Math.floor(health.lagMs() / 1_000).toString()}`;
  return dispute === undefined
    ? lag
    : `${lag}; disputed=${dispute.headerHash}; reason=${dispute.kind}`;
};
