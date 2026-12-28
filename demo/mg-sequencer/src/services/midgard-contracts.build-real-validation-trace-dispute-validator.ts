import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import type { OutRefLike } from "@al-ft/midgard-core/out-ref";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDK from "@al-ft/midgard-sdk/deployment";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import type * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Network } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { loadRealBlueprint } from "./midgard-contracts.load-reference-script-auth-validator.js";

export const buildRealAvailabilityChallengeValidator = (
  network: Network,
  hubOraclePolicyId: string,
  referenceScriptAuthPolicyId: string,
  daBondPoolPolicyId: string,
  parameters: SDKDa.DaAvailabilityParameters,
): Effect.Effect<SDKCore.AvailabilityChallengeValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDK.buildAvailabilityChallengeValidator(
          blueprint,
          network,
          hubOraclePolicyId,
          referenceScriptAuthPolicyId,
          daBondPoolPolicyId,
          parameters,
        ),
      catch: (cause) =>
        new Error("Failed to build AvailabilityChallengeValidator", { cause }),
    });
  });

export const expectDerivedScriptHash = (
  label: string,
  expected: string,
  actual: string,
): Effect.Effect<void, Error> =>
  expected === actual
    ? Effect.void
    : Effect.fail(
        new Error(
          `${label} mismatch while deriving real fault-proof contracts: expected=${expected}, actual=${actual}`,
        ),
      );

export const buildRealFaultProofContracts = (
  network: Network,
  contracts: Pick<
    SDKCore.MidgardValidators,
    | "hubOracle"
    | "protocolParams"
    | "fraudProofCatalogue"
    | "referenceScriptAuth"
  >,
  computationThread: SDKCore.MintingValidator,
  fraudProof: SDKCore.AuthenticatedValidator,
  eventHistoryBounds: SDKUsers.EventHistoryPayloadBounds,
  l1SlotConfig: L1SlotConfig,
  disputeBondLovelace: bigint,
  caseConfigInitializationNonce: OutRefLike,
): Effect.Effect<
  SDKFraudProof.FaultProofContractChains &
    Pick<SDKFraudProof.FaultProofContracts, "scriptDecode">,
  Error
> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    const derived = yield* SDKFraudProof.buildFaultProofContracts({
      eventHistoryBounds,
      l1SlotConfig,
      disputeBondLovelace,
      caseConfigInitializationNonce,
      blueprint,
      network,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      protocolParamsPolicyId: contracts.protocolParams.policyId,
      fraudProofCataloguePolicyId: contracts.fraudProofCatalogue.policyId,
      referenceScriptAuthPolicyId: contracts.referenceScriptAuth.policyId,
    });

    yield* expectDerivedScriptHash(
      "computation-thread policy",
      computationThread.policyId,
      derived.computationThread.policyId,
    );
    yield* expectDerivedScriptHash(
      "fraud-proof policy",
      fraudProof.policyId,
      derived.fraudProof.policyId,
    );
    yield* expectDerivedScriptHash(
      "fraud-proof spend",
      fraudProof.spendingScriptHash,
      derived.fraudProof.spendingScriptHash,
    );

    return derived;
  });
