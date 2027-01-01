import type { WatcherFollowerRuntime } from "@al-ft/midgard-replica/l1-follower";
import type { WatcherL1Degradation } from "@al-ft/midgard-replica/l1-follower";

import type { WatcherProofMaterialsViews } from "../fault-proofs/proof-materials-views.js";
import type {
  WatcherDecisionDriver,
  WatcherDecisionReadiness,
} from "./watcher-runtime.decision-driver.js";

/** The proof-materials sweep is closed: informational, never readiness. */
export const PROOF_MATERIALS_SWEEP_CLOSED = "proof_materials_sweep_closed";

/**
 * The prover wallet holds no coin a proof can spend (plain ADA with no
 * reference script), so no proof of this watcher can be paid for. Named
 * before any fault asks for one; `prover_funding_unavailable` names an
 * objective a coin that is there does not cover.
 */
export const PROVER_WALLET_EMPTY = "prover_wallet_empty";

/**
 * The watcher's L1 readiness, as /readyz reads it: the follower's reasons
 * (an intervention, catching up, an unhealthy view) and then the decision
 * driver's. /readyz reads synchronously, so the follower's reasons are a
 * cache that `refresh` renews (on every follower change, after every
 * decision pass, and on a timer); the driver's are read live. The prover
 * wallet's coins are counted from the follower's view on the same refresh;
 * a count that cannot be read keeps the last one read, and before any is
 * read names nothing, as the follower's own reasons say why. The
 * follower's degradations (status and metrics only, never readiness) are
 * cached alongside, followed by why the proof-materials sweep is closed,
 * read live.
 */
export const createWatcherL1Readiness = (
  input: Readonly<{
    follower: Pick<WatcherFollowerRuntime, "readiness" | "degradations">;
    driver: () => Pick<WatcherDecisionDriver, "readiness"> | undefined;
    proofMaterials?: Pick<WatcherProofMaterialsViews, "sweepClosed">;
    /** The prover's funding address and its spendable coins, counted. */
    proverWallet?: Readonly<{ address: string; coins: () => Promise<number> }>;
  }>,
) => {
  let followerReadiness: readonly WatcherDecisionReadiness[] = [
    {
      reason: "l1_follower_catching_up",
      detail: "the follower has not reported a status yet",
    },
  ];
  let degradations: readonly WatcherL1Degradation[] = [];
  let proverWalletEmpty = false;
  let refreshing: Promise<void> | null = null;
  const refresh = (): Promise<void> => {
    refreshing ??= Promise.all([
      input.follower.readiness(),
      input.follower.degradations().then(
        (next) => {
          degradations = next;
        },
        () => {
          degradations = [];
        },
      ),
      input.proverWallet?.coins().then(
        (coins) => {
          proverWalletEmpty = coins === 0;
        },
        () => undefined,
      ),
    ])
      .then(([reasons]) => reasons)
      .then(
        (reasons) => {
          followerReadiness = reasons;
        },
        (error: unknown) => {
          followerReadiness = [
            {
              reason: "l1_follower_store_unreadable",
              detail: error instanceof Error ? error.message : String(error),
            },
          ];
        },
      )
      .finally(() => {
        refreshing = null;
      });
    return refreshing;
  };
  const read = (): readonly WatcherDecisionReadiness[] => [
    ...followerReadiness,
    ...(proverWalletEmpty
      ? [
          {
            reason: PROVER_WALLET_EMPTY,
            detail: `${input.proverWallet!.address} holds no plain-ADA coin: no proof can be paid for`,
          },
        ]
      : []),
    ...(input.driver()?.readiness() ?? [
      {
        reason: "watcher_decision_pending",
        detail: "the decision driver has not started",
      },
    ]),
  ];
  const sweepClosed = (): readonly WatcherL1Degradation[] =>
    (input.proofMaterials?.sweepClosed() ?? []).map((detail) => ({
      reason: PROOF_MATERIALS_SWEEP_CLOSED,
      count: 1,
      detail,
    }));
  return Object.freeze({
    refresh,
    read,
    degradations: () => [...degradations, ...sweepClosed()],
  });
};
