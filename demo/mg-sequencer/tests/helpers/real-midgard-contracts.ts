import {
  type L1SlotConfig,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import { AlwaysSucceedsContract } from "../../src/services/always-succeeds.always-succeeds-contract.js";
import { withRealStateQueueAndOperatorContracts } from "../../src/services/midgard-contracts.with-real-state-queue-and-operator-contracts.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./availability-challenge.js";

export type TestOneShotOutRef = {
  readonly txHash: string;
  readonly outputIndex: number;
};

const TEST_EVENT_HISTORY_BOUNDS = {
  inlineLimitBytes: 512n,
  maxPayloadBytes: 5000n,
  maxPayloadNodes: 512n,
} as const;

const loadRealContractsWithPlaceholder = (
  oneShotOutRef: TestOneShotOutRef,
  params: Readonly<{
    daScheme?: "committee-v1" | "celestia-v1";
    referenceScriptAuth?: SDK.MintingValidator;
    eventHistoryProtectionDurationMs: bigint;
    l1SlotConfig: L1SlotConfig;
    availabilityChallengeParameters?: typeof TEST_AVAILABILITY_PARAMETERS;
    disputeBondLovelace?: bigint;
  }>,
): Promise<SDK.MidgardValidators> =>
  Effect.runPromise(
    Effect.gen(function* () {
      const placeholder = yield* AlwaysSucceedsContract;
      return yield* withRealStateQueueAndOperatorContracts(
        "Preprod",
        placeholder,
        oneShotOutRef,
        {
          daScheme: params.daScheme,
          l1SlotConfig: params.l1SlotConfig,
          referenceScriptAuth:
            params.referenceScriptAuth ?? placeholder.referenceScriptAuth,
          availabilityChallengeParameters:
            params.availabilityChallengeParameters,
          disputeBondLovelace: params.disputeBondLovelace,
          eventHistoryProtectionDurationMs:
            params.eventHistoryProtectionDurationMs,
          eventHistoryBounds: TEST_EVENT_HISTORY_BOUNDS,
        },
      );
    }).pipe(Effect.provide(AlwaysSucceedsContract.Default)),
  );

export const loadRealMidgardContractsForTest = async (
  oneShotOutRef: TestOneShotOutRef,
  referenceScriptAuth?: SDK.MintingValidator,
  eventHistoryProtectionDurationMs = 2_000n,
  l1SlotConfig: L1SlotConfig = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  availabilityChallengeParameters = TEST_AVAILABILITY_PARAMETERS,
): Promise<SDK.CommitteeMidgardValidators> =>
  SDK.requireCommitteeMidgardValidators(
    await loadRealContractsWithPlaceholder(oneShotOutRef, {
      referenceScriptAuth,
      eventHistoryProtectionDurationMs,
      l1SlotConfig,
      availabilityChallengeParameters,
    }),
  );

export const loadRealCelestiaMidgardContractsForTest = (
  oneShotOutRef: TestOneShotOutRef,
  referenceScriptAuth?: SDK.MintingValidator,
  eventHistoryProtectionDurationMs = 2_000n,
  l1SlotConfig: L1SlotConfig = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  disputeBondLovelace = TEST_AVAILABILITY_PARAMETERS.challenger_bond_lovelace,
): Promise<SDK.MidgardValidators> =>
  loadRealContractsWithPlaceholder(oneShotOutRef, {
    daScheme: "celestia-v1",
    referenceScriptAuth,
    eventHistoryProtectionDurationMs,
    l1SlotConfig,
    disputeBondLovelace,
  });
