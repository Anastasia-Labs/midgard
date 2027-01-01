import type * as SDKCore from "@al-ft/midgard-sdk/core";
import { buildProtocolParamsValidators } from "@al-ft/midgard-sdk/deployment";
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
  buildRealFeeAccountsMintPolicy,
  buildRealFeeAccountsValidator,
  buildRealFieldGrammarCertificateValidator,
  buildRealRegisteredOperatorsValidator,
  buildRealReserveValidator,
  buildRealRetiredOperatorsValidator,
  buildRealSchedulerValidator,
  buildRealStateQueueMintPolicy,
  buildRealStateQueueValidator,
  buildRealTxOrderContracts,
} from "./midgard-contracts.build-real-no-reference-input-first-step-validator.js";
import {
  buildRealAvailabilityChallengeValidator,
  buildRealFaultProofContracts,
} from "./midgard-contracts.build-real-validation-trace-dispute-validator.js";
import { loadRealBlueprint } from "./midgard-contracts.load-reference-script-auth-validator.js";

/**
 * Builds the complete real blueprint-derived validator bundle directly,
 * relying on TypeScript exhaustiveness rather than overlaying a placeholder
 * always-succeeds bundle.
 */
export const withRealStateQueueAndOperatorContracts = (
  network: Network,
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

    const blueprint = yield* loadRealBlueprint();
    const protocol = yield* Effect.try(() =>
      buildProtocolParamsValidators(
        blueprint,
        network,
        normalizedOneShotOutRef,
      ),
    );
    const daContracts =
      deploymentParameters.daScheme === "celestia-v1"
        ? ({
            daScheme: "celestia-v1",
            celestiaAuthorityKeyHash:
              deploymentParameters.celestiaAuthorityKeyHash,
          } as const)
        : {
            daScheme: "committee-v1" as const,
            ...(yield* Effect.gen(function* () {
              const availabilityParameters =
                deploymentParameters.availabilityChallengeParameters;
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
              // challenge -> correction lock -> DA verifier. Each takes
              // parameters only from contracts built before it.
              const daParamsGovernor =
                yield* buildRealDaParamsGovernorValidator(
                  network,
                  daParamsGovernorInitOutRef,
                  daParamsMaxCommitteeSize,
                  daParamsMaxOwnerCount,
                );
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
            })),
          };
    const committeeContracts =
      daContracts.daScheme === "committee-v1" ? daContracts : undefined;

    const disputeBondLovelace =
      deploymentParameters.daScheme === "celestia-v1"
        ? deploymentParameters.disputeBondLovelace
        : deploymentParameters.availabilityChallengeParameters
            .challenger_bond_lovelace;

    const realCorrectionLock = yield* buildRealCorrectionLockValidator(
      network,
      realHubOracle.policyId,
      committeeContracts?.availabilityChallenge.policyId ?? null,
    );
    const realFraudProofCatalogue =
      yield* buildRealFraudProofCatalogueValidator(network, {
        hubOracle: realHubOracle,
      });
    const realComputationThread = yield* buildRealComputationThreadValidator({
      hubOracle: realHubOracle,
      fraudProofCatalogue: realFraudProofCatalogue,
    });
    const realFraudProof = yield* buildRealFraudProofValidator(
      network,
      realComputationThread,
    );
    const realFraudProofSharedWithdrawals =
      yield* buildRealFraudProofSharedWithdrawalValidators();
    const realFaultProofContracts = yield* buildRealFaultProofContracts(
      network,
      {
        hubOracle: realHubOracle,
        fraudProofCatalogue: realFraudProofCatalogue,
        referenceScriptAuth: deploymentParameters.referenceScriptAuth,
        protocolParams: protocol.protocolParams,
      },
      realComputationThread,
      realFraudProof,
      deploymentParameters.eventHistoryBounds,
      disputeBondLovelace,
      // The case configuration token is minted beside the hub NFT, in the
      // init transaction that spends this nonce.
      normalizedOneShotOutRef,
    );
    // The script-decode validator is not a proof chain: it is carried at the
    // top level, as a deployment manifest restores it.
    const { scriptDecode, ...realFaultProofChains } = realFaultProofContracts;

    const realRetiredOperators = yield* buildRealRetiredOperatorsValidator(
      network,
      {
        hubOracle: realHubOracle,
        protocolParams: protocol.protocolParams,
        fraudProofContracts: realFaultProofChains,
      },
    );
    const realRegisteredOperators =
      yield* buildRealRegisteredOperatorsValidator(network, {
        hubOracle: realHubOracle,
        protocolParams: protocol.protocolParams,
        retiredOperators: realRetiredOperators,
      });
    const realActiveOperators = yield* buildRealActiveOperatorsValidator(
      network,
      {
        hubOracle: realHubOracle,
        protocolParams: protocol.protocolParams,
        registeredOperators: realRegisteredOperators,
        retiredOperators: realRetiredOperators,
        fraudProofContracts: realFaultProofChains,
      },
    );

    const eventHistory = yield* Effect.try({
      try: () =>
        SDK.buildEventHistoryDeployments({
          blueprint,
          network,
          hubOraclePolicyId: realHubOracle.policyId,
          initializationNonce: hubOracleOneShotOutRef,
          protectionDurationMs:
            deploymentParameters.eventHistoryProtectionDurationMs,
          bounds: deploymentParameters.eventHistoryBounds,
        }),
      catch: (cause) =>
        new Error("Failed to derive authenticated event history", { cause }),
    });

    const realTxOrderContracts = yield* buildRealTxOrderContracts(
      network,
      realHubOracle.policyId,
    );
    const fieldGrammarCertificate =
      yield* buildRealFieldGrammarCertificateValidator(
        network,
        realTxOrderContracts.fieldPreimageCertificate.policyId,
      );

    const realScheduler = yield* buildRealSchedulerValidator(network, {
      activeOperators: realActiveOperators,
      hubOracle: realHubOracle,
      registeredOperators: realRegisteredOperators,
    });
    const realDaVerifier = yield* buildRealDaVerifierValidator(
      daContracts.daScheme === "celestia-v1"
        ? {
            daScheme: "celestia-v1",
            celestiaAuthorityKeyHash: daContracts.celestiaAuthorityKeyHash,
          }
        : {
            daScheme: "committee-v1",
            contracts: {
              daParamsGovernor: daContracts.daParamsGovernor,
              hubOracle: realHubOracle,
              daBondPool: daContracts.daBondPool,
            },
            availabilityParameters: daContracts.availabilityParameters,
          },
    );
    const realStateQueueMintPolicy = yield* buildRealStateQueueMintPolicy(
      {
        hubOracle: realHubOracle,
        correctionLock: realCorrectionLock,
      },
      deploymentParameters.referenceScriptAuth.policyId,
    );
    const realFeeAccountsMintPolicy = yield* buildRealFeeAccountsMintPolicy({
      hubOracle: realHubOracle,
      stateQueue: realStateQueueMintPolicy,
    });
    const realStateQueue = yield* buildRealStateQueueValidator(
      network,
      {
        hubOracle: realHubOracle,
        correctionLock: realCorrectionLock,
        activeOperators: realActiveOperators,
        retiredOperators: realRetiredOperators,
        scheduler: realScheduler,
        fraudProof: realFraudProof,
        daVerifier: realDaVerifier,
        protocolParams: protocol.protocolParams,
      },
      deploymentParameters.referenceScriptAuth.policyId,
      committeeContracts?.availabilityChallenge.policyId ?? null,
      realFeeAccountsMintPolicy.policyId,
    );
    const realReserve = yield* buildRealReserveValidator(network, {
      hubOracle: realHubOracle,
      eventHistory,
    });
    const realFeeAccounts = yield* buildRealFeeAccountsValidator(network, {
      hubOracle: realHubOracle,
      stateQueue: realStateQueue,
      reserve: realReserve,
    });

    return {
      daScheme,
      ...protocol,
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
      fraudProofCatalogue: realFraudProofCatalogue,
      computationThread: realComputationThread,
      fraudProof: realFraudProof,
      ...realFraudProofSharedWithdrawals,
      scriptDecode,
      fraudProofContracts: realFaultProofChains,
      fraudProofs:
        SDKFraudProof.fraudProofContractsToFirstSteps(realFaultProofChains),
      retiredOperators: realRetiredOperators,
      registeredOperators: realRegisteredOperators,
      activeOperators: realActiveOperators,
      eventHistory,
      deposit: eventHistory.deposit.list,
      withdrawal: eventHistory.withdrawal.list,
      txOrder: realTxOrderContracts.txOrder,
      fieldPreimageCertificate: realTxOrderContracts.fieldPreimageCertificate,
      fieldGrammarCertificate,
      scheduler: realScheduler,
      daVerifier: realDaVerifier,
      stateQueue: realStateQueue,
      reserve: realReserve,
      feeAccounts: realFeeAccounts,
    };
  });
