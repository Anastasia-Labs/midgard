import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import {
  type LucidEvolution,
  validatorToRewardAddress,
} from "@lucid-evolution/lucid";
import { Data, Effect } from "effect";

import { journaledIntent, openPlan } from "../services/intent-journal.js";
import { handleSignSubmit } from "./utils.await-submitted-transaction-confirmation.js";
import { buildRewardRegistrationsTx } from "./utils.reward-registration-funding.js";
import { readSelectedWalletFunding } from "./utils.wallet-view.js";

/** An availability-challenge yield's reward account is not registered: a
 * deployment verdict, which reading again does not change. */
export class AvailabilityRewardAccountUnregisteredError extends Data.TaggedError(
  "AvailabilityRewardAccountUnregisteredError",
)<SDK.GenericErrorFields> {}

/** The reserve observer's reward account is not registered. */
export class ReserveObserverRewardAccountUnregisteredError extends Data.TaggedError(
  "ReserveObserverRewardAccountUnregisteredError",
)<SDK.GenericErrorFields> {}

/** Verifies the reserve withdraw-zero observer's reward account is registered. */
export const assertReserveObserverRewardAccountRegisteredProgram = (
  lucid: Pick<LucidEvolution, "config" | "rewardAccountAt">,
  contracts: Pick<SDK.MidgardValidators, "reserve">,
): Effect.Effect<
  void,
  SDKStateQueue.StateQueueError | ReserveObserverRewardAccountUnregisteredError
> =>
  Effect.gen(function* () {
    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Reserve observer reward-account readiness requires a configured network",
          cause: "lucid.config().network is undefined",
        }),
      );
    }
    const rewardAddress = validatorToRewardAddress(
      network,
      contracts.reserve.withdrawalScript,
    );
    const account = yield* Effect.tryPromise({
      try: () => lucid.rewardAccountAt(rewardAddress),
      catch: (cause) =>
        new SDKStateQueue.StateQueueError({
          message:
            "Failed to inspect reserve observer reward-account readiness",
          cause,
        }),
    });
    if (!account.registered) {
      return yield* Effect.fail(
        new ReserveObserverRewardAccountUnregisteredError({
          message:
            "Reserve observer reward account is not registered; complete protocol initialization before using this deployment",
          cause: `rewardAddress=${rewardAddress},scriptHash=${contracts.reserve.withdrawalScriptHash}`,
        }),
      );
    }
  });

/** Check ledger readiness without changing deployment or wallet state. */
export const assertAvailabilityChallengeRewardAccountsRegisteredProgram = (
  lucid: Pick<LucidEvolution, "config" | "rewardAccountAt">,
  contracts: Pick<SDK.CommitteeMidgardValidators, "availabilityChallenge">,
  actions: readonly (keyof SDK.AvailabilityChallengeYieldValidators)[] = [
    "open",
    "settle",
    "close",
    "timeout",
  ],
): Effect.Effect<
  void,
  SDKStateQueue.StateQueueError | AvailabilityRewardAccountUnregisteredError
> =>
  Effect.gen(function* () {
    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        new SDKStateQueue.StateQueueError({
          message:
            "Availability challenge reward-account readiness requires a configured network",
          cause: "lucid.config().network is undefined",
        }),
      );
    }
    for (const action of actions) {
      const validator = contracts.availabilityChallenge.yields[action];
      const rewardAddress = validatorToRewardAddress(
        network,
        validator.withdrawalScript,
      );
      const account = yield* Effect.tryPromise({
        try: () => lucid.rewardAccountAt(rewardAddress),
        catch: (cause) =>
          new SDKStateQueue.StateQueueError({
            message: `Failed to inspect availability challenge ${action} reward-account readiness`,
            cause,
          }),
      });
      if (!account.registered) {
        return yield* Effect.fail(
          new AvailabilityRewardAccountUnregisteredError({
            message: `Availability challenge ${action} reward account is not registered; complete protocol initialization before using this deployment`,
            cause: `rewardAddress=${rewardAddress},scriptHash=${validator.withdrawalScriptHash}`,
          }),
        );
      }
    }
  });

/** Register each deployed availability yield before any challenge can invoke it. */
export const ensureAvailabilityChallengeRewardAccountsRegisteredProgram = (
  lucid: LucidEvolution,
  contracts: Pick<SDK.CommitteeMidgardValidators, "availabilityChallenge">,
) =>
  Effect.gen(function* () {
    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        new SDK.UnspecifiedNetworkError({
          message:
            "Cannot register availability challenge yields without a configured network",
          cause: "lucid.config().network is undefined",
        }),
      );
    }
    const registrations: {
      action: string;
      rewardAddress: string;
      scriptHash: string;
      txHash: string | null;
    }[] = [];
    for (const [action, validator] of Object.entries(
      contracts.availabilityChallenge.yields,
    )) {
      const rewardAddress = validatorToRewardAddress(
        network,
        validator.withdrawalScript,
      );
      const query = () =>
        Effect.tryPromise({
          try: () => lucid.rewardAccountAt(rewardAddress),
          catch: (cause) =>
            new SDK.LucidError({
              message: `Failed to query availability challenge ${action} reward account`,
              cause,
            }),
        });
      let txHash: string | null = null;
      // The plan opens before the registration read it is built on.
      const plan = yield* openPlan;
      if (!(yield* query()).registered) {
        // It follows protocol initialization, which has consumed the
        // deployment's initialization nonces, so none is reserved here.
        const funding = yield* readSelectedWalletFunding(
          lucid,
          `availability challenge ${action} reward registration`,
        ).pipe(
          Effect.mapError(
            (cause) =>
              new SDK.LucidError({
                message: `Failed to fund availability challenge ${action} reward registration`,
                cause,
              }),
          ),
        );
        const tx = yield* Effect.tryPromise({
          try: () =>
            buildRewardRegistrationsTx(
              lucid,
              funding,
              [rewardAddress],
              `the availability challenge ${action} reward registration`,
            ),
          catch: (cause) =>
            new SDK.LucidError({
              message: `Failed to build availability challenge ${action} reward registration`,
              cause,
            }),
        });
        // Requery on submission failure too: another initializer may register this
        // credential concurrently. Only authoritative ledger registration recovers it.
        const submitted = yield* Effect.either(
          handleSignSubmit(
            lucid,
            tx,
            journaledIntent(
              "script_reward_registration",
              `script_reward_registration:availability_challenge:${action}`,
              plan,
            ),
          ),
        );
        if (submitted._tag === "Left") {
          if (!(yield* query()).registered)
            return yield* Effect.fail(submitted.left);
        } else {
          txHash = submitted.right;
          if (!(yield* query()).registered) {
            return yield* Effect.fail(
              new SDK.LucidError({
                message: `Availability challenge ${action} reward registration is not visible after confirmation`,
                cause: txHash,
              }),
            );
          }
        }
      }
      registrations.push({
        action,
        rewardAddress,
        scriptHash: validator.withdrawalScriptHash,
        txHash,
      });
    }
    return registrations;
  });
