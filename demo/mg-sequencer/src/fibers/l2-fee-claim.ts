import { Effect, Option, type Schedule } from "effect";

import { Globals } from "../services/globals.globals.js";
import { withL1ControlPlaneIfAvailable } from "../services/globals.with-l1-control-plane-held.js";
import { NodeConfig } from "../services/index.js";
import type { IntentJournal } from "../services/intent-journal.js";
import { Lucid } from "../services/lucid.js";
import { MidgardContracts } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import {
  checkOwnL2FeeClaimReadinessProgram,
  claimOwnL2FeesProgram,
} from "../transactions/fee-accounts/claim-l2-fees.js";

/**
 * Periodically checks this operator's L2 fee account and sweeps accrued L2
 * fees from L1 reserve once `accrued_lovelace >= FEE_CLAIM_THRESHOLD_LOVELACE`.
 *
 * Readiness polling runs outside `L1_CONTROL_PLANE`; the control plane is
 * acquired only when a claim is due and immediately released after submission
 * (`awaitConfirmation: false`, tracked by `IntentJournal`), so block commits
 * are never delayed waiting on L1 confirmation.
 */
export const l2FeeClaimFiber = (
  schedule: Schedule.Schedule<number>,
): Effect.Effect<
  void,
  never,
  Lucid | MidgardContracts | Globals | NodeConfig | IntentJournal
> =>
  Effect.gen(function* () {
    yield* Effect.logInfo("💰 L2 fee-claim fiber started.");
    const globals = yield* Globals;
    const nodeConfig = yield* NodeConfig;
    const tick = Effect.gen(function* () {
      const readiness = yield* checkOwnL2FeeClaimReadinessProgram(
        nodeConfig.FEE_CLAIM_THRESHOLD_LOVELACE,
      );
      if (readiness.status === "not_due") return;
      if (readiness.status === "insufficient_reserve_liquidity") {
        yield* Effect.logWarning(
          `💰 Deferring L2 fee claim of ${readiness.accruedLovelace} lovelace: insufficient clean reserve liquidity.`,
        );
        return;
      }
      yield* withL1ControlPlaneIfAvailable(
        globals,
        { scope: "l2_fee_claim" },
        Effect.gen(function* () {
          const result = yield* claimOwnL2FeesProgram({
            thresholdLovelace: nodeConfig.FEE_CLAIM_THRESHOLD_LOVELACE,
            awaitConfirmation: false,
          });
          if (result.status === "claimed") {
            yield* Effect.logInfo(
              `💰 Submitted L2 fee claim of ${result.claimedLovelace} lovelace (operator=${result.operatorKeyHash}, tx=${result.txHash}).`,
            );
          } else if (
            result.status === "skipped_insufficient_reserve_liquidity"
          ) {
            yield* Effect.logWarning(
              `💰 Deferring L2 fee claim of ${result.accruedLovelace} lovelace: insufficient clean reserve liquidity.`,
            );
          }
        }),
      ).pipe(Effect.map(Option.getOrUndefined));
    }).pipe(
      Effect.withSpan("l2-fee-claim-fiber"),
      Effect.catchAllCause((cause) =>
        Effect.logWarning(`💰 L2 fee-claim tick failed: ${String(cause)}`),
      ),
    );
    yield* Effect.repeat(tick, schedule);
  });
