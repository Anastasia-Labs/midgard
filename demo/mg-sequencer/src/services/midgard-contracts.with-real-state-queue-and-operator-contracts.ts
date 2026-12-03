import type * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import * as SDK from "@al-ft/midgard-sdk/users";
import { Network } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  buildRealComputationThreadValidator,
  buildRealDaBondPoolValidator,
  buildRealDaParamsGovernorValidator,
  buildRealDaVerifierValidator,
  buildRealFraudProofCatalogueValidator,
  buildRealFraudProofSharedWithdrawalValidators,
  buildRealFraudProofValidator,
  buildRealHubOracleValidator,
  type HubOracleOneShotOutRef,
  normalizeHubOracleOneShotOutRef,
  type RealContractDeploymentParameters,
} from "./midgard-contracts.build-real-hub-oracle-validator.js";
import {
  buildRealActiveOperatorsValidator,
  buildRealCorrectionLockValidator,
  buildRealFieldGrammarCertificateValidator,
  buildRealPayoutValidator,
  buildRealRegisteredOperatorsValidator,
  buildRealReserveValidator,
  buildRealRetiredOperatorsValidator,
  buildRealSchedulerValidator,
  buildRealSettlementValidator,
  buildRealStateQueueValidator,
  buildRealTxOrderContracts,
} from "./midgard-contracts.build-real-no-reference-input-first-step-validator.js";
import {
  buildRealAvailabilityChallengeValidator,
  buildRealFaultProofContracts,
} from "./midgard-contracts.build-real-validation-trace-dispute-validator.js";
import { loadRealBlueprint } from "./midgard-contracts.load-reference-script-auth-validator.js";

/**
 * Replaces hub-oracle, deposit, operator-list, scheduler, and state-queue
 * contracts with their real blueprint-derived counterparts.
 */
export const withRealStateQueueAndOperatorContracts = (
  network: Network,
  baseContracts: SDKCore.MidgardValidators,
  hubOracleOneShotOutRef: HubOracleOneShotOutRef,
  deploymentParameters: RealContractDeploymentParameters,
): Effect.Effect<SDKCore.MidgardValidators, Error> =>
  Effect.gen(function* () {
    const daScheme = deploymentParameters.daScheme ?? "committee-v1";
    const normalizedOneShotOutRef = yield* normalizeHubOracleOneShotOutRef(
      hubOracleOneShotOutRef,
    );
    const realHubOracle = yield* buildRealHubOracleValidator(
      network,
      normalizedOneShotOutRef,
    );

    const committeeContracts =
      daScheme === "celestia-v1"
        ? undefined
        : yield* Effect.gen(function* () {
            const availabilityParameters =
              deploymentParameters.availabilityChallengeParameters;
            if (availabilityParameters === undefined) {
              return yield* Effect.fail(
                new Error(
                  "committee-v1 contract derivation requires availabilityChallengeParameters",
                ),
              );
            }
            const daParamsGovernorInitOutRef =
              yield* normalizeHubOracleOneShotOutRef(
                deploymentParameters.daParamsGovernorInitOutRef ??
                  normalizedOneShotOutRef,
              );
            const daParamsMaxCommitteeSize =
              deploymentParameters.daParamsMaxCommitteeSize ?? 256;
            const daParamsMaxOwnerCount =
              deploymentParameters.daParamsMaxOwnerCount ?? 16;

            // Build order: DA params governor -> DA bond pool -> availability
            // challenge -> correction lock -> (later) DA attestation. Each of these
            // takes parameters only from contracts built before it: the pool reads the
            // DA params policy, the availability timeout yield reads the pool policy,
            // `correction_lock.spend` reads the availability policy, and the
            // attestation reads the governor, hub and pool policies.
            const daParamsGovernor = yield* buildRealDaParamsGovernorValidator(
              network,
              daParamsGovernorInitOutRef,
              daParamsMaxCommitteeSize,
              daParamsMaxOwnerCount,
            );
            // The pool is a one-shot on the hub nonce, which the atomic protocol init
            // spends while it mints the pool NFT.
            const daBondPool = yield* buildRealDaBondPoolValidator(
              network,
              normalizedOneShotOutRef,
              realHubOracle.policyId,
              daParamsGovernor.policyId,
              availabilityParameters,
            );
            const availabilityChallenge =
              yield* buildRealAvailabilityChallengeValidator(
                network,
                realHubOracle.policyId,
                deploymentParameters.referenceScriptAuth.policyId,
                daBondPool.policyId,
                availabilityParameters,
              );
            return {
              daParamsGovernor,
              daBondPool,
              availabilityChallenge,
              availabilityParameters,
            };
          });

    const disputeBondLovelace =
      deploymentParameters.disputeBondLovelace ??
      deploymentParameters.availabilityChallengeParameters
        ?.challenger_bond_lovelace;
    if (disputeBondLovelace === undefined) {
      return yield* Effect.fail(
        new Error(
          `Real contract derivation (${daScheme}) requires disputeBondLovelace`,
        ),
      );
    }

    const realCorrectionLock = yield* buildRealCorrectionLockValidator(
      network,
      realHubOracle.policyId,
      committeeContracts?.availabilityChallenge.policyId ?? null,
    );
    const {
      daParamsGovernor: _ignoredDaParamsGovernor,
      daBondPool: _ignoredDaBondPool,
      availabilityChallenge: _ignoredAvailabilityChallenge,
      ...baseWithoutCommitteeContracts
    } = baseContracts;
    const withRealHubOracle: SDKCore.MidgardValidators = {
      ...baseWithoutCommitteeContracts,
      daScheme,
      referenceScriptAuth: deploymentParameters.referenceScriptAuth,
      hubOracle: realHubOracle,
      ...(committeeContracts === undefined
        ? {}
        : {
            daParamsGovernor: committeeContracts.daParamsGovernor,
            daBondPool: committeeContracts.daBondPool,
            availabilityChallenge: committeeContracts.availabilityChallenge,
          }),
      correctionLock: realCorrectionLock,
    };

    const realFraudProofCatalogue =
      yield* buildRealFraudProofCatalogueValidator(network, withRealHubOracle);
    const withRealFraudProofCatalogue: SDKCore.MidgardValidators = {
      ...withRealHubOracle,
      fraudProofCatalogue: realFraudProofCatalogue,
    };

    const realComputationThread = yield* buildRealComputationThreadValidator(
      withRealFraudProofCatalogue,
    );
    const realFraudProof = yield* buildRealFraudProofValidator(
      network,
      realComputationThread,
    );
    const realFraudProofSharedWithdrawals =
      yield* buildRealFraudProofSharedWithdrawalValidators();
    const realFaultProofContracts = yield* buildRealFaultProofContracts(
      network,
      withRealFraudProofCatalogue,
      realComputationThread,
      realFraudProof,
      deploymentParameters.eventHistoryBounds,
      deploymentParameters.l1SlotConfig,
      disputeBondLovelace,
      // The case configuration token is minted beside the hub NFT, in the
      // init transaction that spends this nonce.
      normalizedOneShotOutRef,
    );
    // The script-decode validator is not a proof chain: it is carried at the
    // top level, as a deployment manifest restores it.
    const { scriptDecode, ...realFaultProofChains } = realFaultProofContracts;
    const withRealFraudProof: SDKCore.MidgardValidators = {
      ...withRealFraudProofCatalogue,
      computationThread: realComputationThread,
      fraudProof: realFraudProof,
      ...realFraudProofSharedWithdrawals,
      scriptDecode,
      fraudProofContracts: realFaultProofChains,
      fraudProofs:
        SDKFraudProof.fraudProofContractsToFirstSteps(realFaultProofChains),
    };

    const realRetiredOperators = yield* buildRealRetiredOperatorsValidator(
      network,
      withRealFraudProof,
    );
    const withRealRetiredOperators: SDKCore.MidgardValidators = {
      ...withRealFraudProof,
      retiredOperators: realRetiredOperators,
    };

    const realRegisteredOperators =
      yield* buildRealRegisteredOperatorsValidator(
        network,
        withRealRetiredOperators,
      );
    const withRealRegisteredOperators: SDKCore.MidgardValidators = {
      ...withRealRetiredOperators,
      registeredOperators: realRegisteredOperators,
    };

    const realActiveOperators = yield* buildRealActiveOperatorsValidator(
      network,
      withRealRegisteredOperators,
    );
    const withRealOperatorSets: SDKCore.MidgardValidators = {
      ...withRealRegisteredOperators,
      activeOperators: realActiveOperators,
    };

    const historyBlueprint = yield* loadRealBlueprint();
    const eventHistory = yield* Effect.try({
      try: () =>
        SDK.buildEventHistoryDeployments({
          blueprint: historyBlueprint,
          network,
          hubOraclePolicyId: withRealOperatorSets.hubOracle.policyId,
          initializationNonce: hubOracleOneShotOutRef,
          protectionDurationMs:
            deploymentParameters.eventHistoryProtectionDurationMs,
          bounds: deploymentParameters.eventHistoryBounds,
        }),
      catch: (cause) =>
        new Error("Failed to derive authenticated event history", { cause }),
    });
    const withRealHubOracleAndDeposit: SDKCore.MidgardValidators = {
      ...withRealOperatorSets,
      eventHistory,
      deposit: eventHistory.deposit.list,
      withdrawal: eventHistory.withdrawal.list,
    };

    const realTxOrderContracts = yield* buildRealTxOrderContracts(
      network,
      withRealHubOracleAndDeposit.hubOracle.policyId,
    );
    const withRealHubOracleDepositAndTxOrder: SDKCore.MidgardValidators = {
      ...withRealHubOracleAndDeposit,
      txOrder: realTxOrderContracts.txOrder,
      // The real certificate has to be propagated, not left as
      // the always-succeeds stand-in it inherits from the base set: the tx-order
      // mint above is parameterized by THIS policy id, so a set that reported
      // the stand-in would describe a door the deployed script does not consult.
      fieldPreimageCertificate: realTxOrderContracts.fieldPreimageCertificate,
      fieldGrammarCertificate: yield* buildRealFieldGrammarCertificateValidator(
        network,
        realTxOrderContracts.fieldPreimageCertificate.policyId,
      ),
    };

    const withRealUserEvents = withRealHubOracleDepositAndTxOrder;

    const realScheduler = yield* buildRealSchedulerValidator(
      network,
      withRealUserEvents,
    );
    const withRealScheduler: SDKCore.MidgardValidators = {
      ...withRealUserEvents,
      scheduler: realScheduler,
    };

    const realSettlement = yield* buildRealSettlementValidator(
      network,
      withRealScheduler,
    );
    const withRealSettlement: SDKCore.MidgardValidators = {
      ...withRealScheduler,
      settlement: realSettlement,
    };

    const realDaVerifier = yield* buildRealDaVerifierValidator(
      daScheme,
      withRealSettlement,
      committeeContracts?.availabilityParameters,
    );
    const withRealDaVerifier: SDKCore.MidgardValidators = {
      ...withRealSettlement,
      daScheme,
      daVerifier: realDaVerifier,
    };

    const realStateQueue = yield* buildRealStateQueueValidator(
      network,
      withRealDaVerifier,
      deploymentParameters.referenceScriptAuth.policyId,
      deploymentParameters.l1SlotConfig,
      committeeContracts?.availabilityChallenge.policyId ?? null,
    );

    const withRealStateQueue: SDKCore.MidgardValidators = {
      ...withRealDaVerifier,
      stateQueue: realStateQueue,
    };

    const realPayout = yield* buildRealPayoutValidator(
      network,
      withRealStateQueue,
    );
    const withRealPayout: SDKCore.MidgardValidators = {
      ...withRealStateQueue,
      payout: realPayout,
    };

    const realReserve = yield* buildRealReserveValidator(
      network,
      withRealPayout,
    );
    return {
      ...withRealPayout,
      reserve: realReserve,
    };
  });
