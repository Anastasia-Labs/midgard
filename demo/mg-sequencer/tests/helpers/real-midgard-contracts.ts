import {
  type L1SlotConfig,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import type { RealContractDeploymentParameters } from "../../src/services/midgard-contracts.build-real-hub-oracle-validator.js";
import { withRealStateQueueAndOperatorContracts } from "../../src/services/midgard-contracts.with-real-state-queue-and-operator-contracts.js";
import { AlwaysSucceedsContract } from "./always-succeeds.always-succeeds-contract.js";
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
  buildParams: (
    placeholder: SDK.MidgardValidators,
  ) => RealContractDeploymentParameters,
): Promise<SDK.MidgardValidators> =>
  Effect.runPromise(
    Effect.gen(function* () {
      const placeholder = yield* AlwaysSucceedsContract;
      return yield* withRealStateQueueAndOperatorContracts(
        "Preprod",
        oneShotOutRef,
        buildParams(placeholder),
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
    await loadRealContractsWithPlaceholder(oneShotOutRef, (placeholder) => ({
      daScheme: "committee-v1",
      l1SlotConfig,
      referenceScriptAuth:
        referenceScriptAuth ?? placeholder.referenceScriptAuth,
      availabilityChallengeParameters,
      eventHistoryProtectionDurationMs,
      eventHistoryBounds: TEST_EVENT_HISTORY_BOUNDS,
    })),
  );

export const loadRealCelestiaMidgardContractsForTest = (
  oneShotOutRef: TestOneShotOutRef,
  referenceScriptAuth?: SDK.MintingValidator,
  eventHistoryProtectionDurationMs = 2_000n,
  l1SlotConfig: L1SlotConfig = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  disputeBondLovelace = TEST_AVAILABILITY_PARAMETERS.challenger_bond_lovelace,
  celestiaAuthorityKeyHash = "cc".repeat(28),
): Promise<SDK.MidgardValidators> =>
  loadRealContractsWithPlaceholder(oneShotOutRef, (placeholder) => ({
    daScheme: "celestia-v1",
    l1SlotConfig,
    referenceScriptAuth: referenceScriptAuth ?? placeholder.referenceScriptAuth,
    disputeBondLovelace,
    celestiaAuthorityKeyHash,
    eventHistoryProtectionDurationMs,
    eventHistoryBounds: TEST_EVENT_HISTORY_BOUNDS,
  }));
