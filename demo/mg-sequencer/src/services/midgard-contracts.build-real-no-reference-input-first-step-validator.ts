import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDeployment from "@al-ft/midgard-sdk/deployment";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { Network } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { loadRealBlueprint } from "./midgard-contracts.load-reference-script-auth-validator.js";

/**
 * Builds only the real state-queue minting policy so `fee_accounts.mint` can
 * derive its policy ID before `state_queue_yields.merge` is instantiated.
 */
export const buildRealStateQueueMintPolicy = (
  contracts: Pick<SDK.MidgardValidators, "hubOracle" | "correctionLock">,
  referenceScriptAuthPolicyId: string,
): Effect.Effect<SDK.MintingValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* SDK.buildStateQueueMintPolicy({
      blueprint,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      correctionLockScriptHash: contracts.correctionLock.spendingScriptHash,
      referenceScriptAuthPolicyId,
    });
  });

/**
 * Builds the real state-queue authenticated validator.
 */
export const buildRealStateQueueValidator = (
  network: Network,
  contracts: Pick<
    SDK.MidgardValidators,
    | "hubOracle"
    | "correctionLock"
    | "activeOperators"
    | "retiredOperators"
    | "scheduler"
    | "fraudProof"
    | "daVerifier"
    | "protocolParams"
  >,
  referenceScriptAuthPolicyId: string,
  availabilityChallengePolicyId: string | null,
  feeAccountsPolicyId: string,
): Effect.Effect<SDK.StateQueueValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* SDK.buildStateQueueValidator({
      blueprint,
      network,
      hubOraclePolicyId: contracts.hubOracle.policyId,
      correctionLockScriptHash: contracts.correctionLock.spendingScriptHash,
      activeOperatorsPolicyId: contracts.activeOperators.policyId,
      retiredOperatorsPolicyId: contracts.retiredOperators.policyId,
      schedulerPolicyId: contracts.scheduler.policyId,
      fraudProofPolicyId: contracts.fraudProof.policyId,
      daVerifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
      availabilityChallengePolicyId,
      referenceScriptAuthPolicyId,
      feeAccountsPolicyId,
      protocolParamsPolicyId: contracts.protocolParams.policyId,
    });
  });

export const buildRealCorrectionLockValidator = (
  network: Network,
  hubOraclePolicyId: string,
  availabilityChallengePolicyId: string | null,
): Effect.Effect<SDK.SpendingValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* SDK.buildCorrectionLockValidator({
      blueprint,
      network,
      hubOraclePolicyId,
      availabilityChallengePolicyId,
    });
  });

/**
 * Builds the real registered-operators authenticated validator.
 */
export const buildRealRegisteredOperatorsValidator = (
  network: Network,
  contracts: Pick<
    SDK.MidgardValidators,
    "hubOracle" | "retiredOperators" | "protocolParams"
  >,
): Effect.Effect<SDK.AuthenticatedValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKDeployment.buildRegisteredOperatorsValidator(
          blueprint,
          network,
          contracts,
        ),
      catch: (cause) =>
        new Error("Failed to build RegisteredOperatorsValidator", { cause }),
    });
  });

/**
 * Builds the real active-operators authenticated validator.
 */
export const buildRealActiveOperatorsValidator = (
  network: Network,
  contracts: Pick<
    SDK.MidgardValidators,
    | "hubOracle"
    | "protocolParams"
    | "registeredOperators"
    | "retiredOperators"
    | "fraudProofContracts"
  >,
): Effect.Effect<SDK.AuthenticatedValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKDeployment.buildActiveOperatorsValidator(
          blueprint,
          network,
          contracts,
        ),
      catch: (cause) =>
        new Error("Failed to build ActiveOperatorsValidator", { cause }),
    });
  });

/**
 * Builds the real retired-operators authenticated validator.
 */
export const buildRealRetiredOperatorsValidator = (
  network: Network,
  contracts: Pick<
    SDK.MidgardValidators,
    "hubOracle" | "fraudProofContracts" | "protocolParams"
  >,
): Effect.Effect<SDK.AuthenticatedValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKDeployment.buildRetiredOperatorsValidator(
          blueprint,
          network,
          contracts,
        ),
      catch: (cause) =>
        new Error("Failed to build RetiredOperatorsValidator", { cause }),
    });
  });

/**
 * Builds the real scheduler authenticated validator.
 */
export const buildRealSchedulerValidator = (
  network: Network,
  contracts: Pick<
    SDK.MidgardValidators,
    "activeOperators" | "hubOracle" | "registeredOperators"
  >,
): Effect.Effect<SDK.AuthenticatedValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKDeployment.buildSchedulerValidator(blueprint, network, contracts),
      catch: (cause) =>
        new Error("Failed to build SchedulerValidator", { cause }),
    });
  });

export type TxOrderContracts = {
  readonly txOrder: SDK.AuthenticatedValidator;
  readonly fieldPreimageCertificate: SDK.SpendingValidator &
    SDK.MintingValidator;
};

/** Derives tx-order and its certificate dependency with the SDK recipe. */
export const buildRealTxOrderContracts = (
  network: Network,
  hubOraclePolicyId: string,
): Effect.Effect<TxOrderContracts, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKUsers.buildTxOrderValidators({
          blueprint,
          network,
          hubOraclePolicyId,
        }),
      catch: (cause) =>
        new Error("Failed to derive tx-order validators", { cause }),
    });
  });

/** Derives the field grammar certificate over the deployed certificate policy. */
export const buildRealFieldGrammarCertificateValidator = (
  network: Network,
  fieldPreimageCertificatePolicyId: string,
): Effect.Effect<SDK.SpendingValidator & SDK.MintingValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKFraudProof.buildFieldGrammarCertificateValidator({
          blueprint,
          network,
          fieldPreimageCertificatePolicyId,
        }),
      catch: (cause) =>
        new Error("Failed to derive the field grammar certificate", { cause }),
    });
  });

export const buildRealReserveValidator = (
  network: Network,
  contracts: Pick<SDK.MidgardValidators, "hubOracle" | "eventHistory">,
): Effect.Effect<SDK.SpendingValidator & SDK.WithdrawalValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKDeployment.buildReserveValidator(blueprint, network, contracts),
      catch: (cause) =>
        new Error("Failed to build ReserveValidator", { cause }),
    });
  });

export const buildRealFeeAccountsMintPolicy = (contracts: {
  readonly hubOracle: { readonly policyId: string };
  readonly stateQueue: { readonly policyId: string };
}): Effect.Effect<SDK.MintingValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () => SDKDeployment.buildFeeAccountsMintPolicy(blueprint, contracts),
      catch: (cause) =>
        new Error("Failed to build FeeAccountsMintPolicy", { cause }),
    });
  });

export const buildRealFeeAccountsValidator = (
  network: Network,
  contracts: Pick<
    SDK.MidgardValidators,
    "hubOracle" | "stateQueue" | "reserve"
  >,
): Effect.Effect<SDK.AuthenticatedValidator, Error> =>
  Effect.gen(function* () {
    const blueprint = yield* loadRealBlueprint();
    return yield* Effect.try({
      try: () =>
        SDKDeployment.buildFeeAccountsValidator(blueprint, network, contracts),
      catch: (cause) =>
        new Error("Failed to build FeeAccountsValidator", { cause }),
    });
  });
