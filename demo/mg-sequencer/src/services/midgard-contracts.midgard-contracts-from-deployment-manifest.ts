import type { DeploymentManifest } from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  parseDeploymentManifestEventHistoryBounds,
  parseDeploymentManifestEventHistoryRetentionAddresses,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import {
  authenticatedValidatorFromManifest,
  mintingValidatorFromManifest,
  requireManifestString,
  spendingValidatorFromManifest,
  withdrawalValidatorFromManifest,
} from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { userHistoryValidatorsFromManifest } from "@al-ft/midgard-sdk/users";
import { Network } from "@lucid-evolution/lucid";

import {
  faultProofFamilyScriptsFromManifest,
  linearFaultProofChainFromManifest,
} from "./midgard-contracts.linear-fault-proof-chain-from-manifest.js";
import { scriptDecodeFromManifest } from "./midgard-contracts.script-decode-from-manifest.js";
import { validationTraceDisputeFromManifest } from "./midgard-contracts.validation-trace-dispute-from-manifest.js";

export const midgardContractsFromDeploymentManifest = (
  network: Network,
  manifest: DeploymentManifest,
  sourcePath: string,
): SDKCore.MidgardValidators => {
  const auth = (spendKey: string, mintKey: string) =>
    authenticatedValidatorFromManifest(
      network,
      manifest,
      sourcePath,
      spendKey,
      mintKey,
    );
  const withdraw = (key: string) =>
    withdrawalValidatorFromManifest(manifest, sourcePath, key);
  const spend = (key: string) =>
    spendingValidatorFromManifest(network, manifest, sourcePath, key);
  const mint = (key: string) =>
    mintingValidatorFromManifest(manifest, sourcePath, key);
  const chain = <
    Family extends Exclude<
      keyof SDK.FaultProofContractChains,
      "transitionTrace" | "validationTraceDispute"
    >,
  >(
    family: Family,
  ) => linearFaultProofChainFromManifest(network, manifest, sourcePath, family);

  const { hubOracle, eventHistory, deposit, withdrawal } =
    userHistoryValidatorsFromManifest(network, manifest, sourcePath);
  const referenceScriptAuth = mint("referenceScriptAuthMint");
  const referenceScriptAuthPolicyId = requireManifestString(
    manifest.referenceScriptAuthPolicy?.policyId,
    "referenceScriptAuthPolicy.policyId",
    sourcePath,
  ).toLowerCase();
  if (referenceScriptAuth.policyId !== referenceScriptAuthPolicyId) {
    throw new Error(
      `Deployment manifest at "${sourcePath}" reference-script auth policy mismatch: contracts.referenceScriptAuthMint=${referenceScriptAuth.policyId}, referenceScriptAuthPolicy.policyId=${referenceScriptAuthPolicyId}`,
    );
  }
  const txOrder = auth("txOrderSpend", "txOrderMint");
  const fieldPreimageCertificate = {
    ...spend("fieldPreimageCertificateSpend"),
    ...mint("fieldPreimageCertificateMint"),
  };
  const fieldGrammarCertificate = {
    ...spend("fieldGrammarCertificateSpend"),
    ...mint("fieldGrammarCertificateMint"),
  };
  const scriptDecode = scriptDecodeFromManifest(network, manifest, sourcePath);
  const transitionTraceScripts = faultProofFamilyScriptsFromManifest(
    network,
    manifest,
    sourcePath,
    "transitionTrace",
  );
  const transitionHistory = manifest.contracts.fraudProofTransitionTrace;
  const transitionBounds = parseDeploymentManifestEventHistoryBounds(
    transitionHistory.eventHistoryBounds,
  );
  const transitionTrace: SDK.FaultProofContractChains["transitionTrace"] = {
    ...transitionTraceScripts,
    history: {
      inlineLimitBytes: BigInt(transitionBounds.inlineLimitBytes),
      maxPayloadBytes: BigInt(transitionBounds.maxPayloadBytes),
      maxPayloadNodes: BigInt(transitionBounds.maxPayloadNodes),
      retentionAddresses: parseDeploymentManifestEventHistoryRetentionAddresses(
        transitionHistory.eventHistoryRetentionAddresses,
      ),
    },
  };

  const validationTraceDispute = validationTraceDisputeFromManifest(
    network,
    manifest,
    sourcePath,
  );
  const fraudProofContracts: SDK.FaultProofContractChains = {
    doubleSpend: chain("doubleSpend"),
    nonExistentInput: chain("nonExistentInput"),
    nonExistentInputNoIndex: chain("nonExistentInputNoIndex"),
    invalidRange: chain("invalidRange"),
    transitionTrace,
    zeroInput: chain("zeroInput"),
    validationTraceDispute,
    daHashPreimage: chain("daHashPreimage"),
    noReferenceInput: chain("noReferenceInput"),
    referenceInputNoIdx: chain("referenceInputNoIdx"),
    invalidSignature: chain("invalidSignature"),
    fabricatedDeposit: chain("fabricatedDeposit"),
    fabricatedWithdrawal: chain("fabricatedWithdrawal"),
    nativeScriptDecoding: chain("nativeScriptDecoding"),
    missingSignature: chain("missingSignature"),
    withdrawnReferenceInput: chain("withdrawnReferenceInput"),
    canonicalDecodability: chain("canonicalDecodability"),
    committedFieldShape: chain("committedFieldShape"),
    minFee: chain("minFee"),
    withdrawalMistag: chain("withdrawalMistag"),
    doubleWithdraw: chain("doubleWithdraw"),
    l2TxMistag: chain("l2TxMistag"),
    withdrawnInput: chain("withdrawnInput"),
    valueNotPreserved: chain("valueNotPreserved"),
    inputSetUniqueness: chain("inputSetUniqueness"),
    mintAuthorization: chain("mintAuthorization"),
    networkId: chain("networkId"),
    nativeScriptInvalid: chain("nativeScriptInvalid"),
    minAda: chain("minAda"),
    fieldPreimageLengthMismatch: chain("fieldPreimageLengthMismatch"),
    fieldItemWidthIllegal: chain("fieldItemWidthIllegal"),
    witnessScriptDecoding: chain("witnessScriptDecoding"),
    scriptIntegrityHashMissing: chain("scriptIntegrityHashMissing"),
    transactionOutputNonCanonical: chain("transactionOutputNonCanonical"),
    mintItemNonCanonical: chain("mintItemNonCanonical"),
    resolvedOutputNonCanonical: chain("resolvedOutputNonCanonical"),
    mintDeclaredAssetLimit: chain("mintDeclaredAssetLimit"),
    spendInputSignerMissing: chain("spendInputSignerMissing"),
    protectedOutputSignerMissing: chain("protectedOutputSignerMissing"),
    observersForbiddenOnUntaggedNetwork: chain(
      "observersForbiddenOnUntaggedNetwork",
    ),
    outputReferenceScriptDecoding: chain("outputReferenceScriptDecoding"),
    executionSourceScriptDecoding: chain("executionSourceScriptDecoding"),
    observerOrderInvalid: chain("observerOrderInvalid"),
    redeemerCanonicity: chain("redeemerCanonicity"),
    receivePurposeLanguage: chain("receivePurposeLanguage"),
    unusedScriptWitness: chain("unusedScriptWitness"),
    missingScriptSource: chain("missingScriptSource"),
    missingRedeemer: chain("missingRedeemer"),
    unusedRedeemer: chain("unusedRedeemer"),
    executionNativeScriptInvalid: chain("executionNativeScriptInvalid"),
    scriptIntegrityHashMismatch: chain("scriptIntegrityHashMismatch"),
    distinctAssetAccumulationLimit: chain("distinctAssetAccumulationLimit"),
  };
  const fraudProofs = SDK.fraudProofContractsToFirstSteps(fraudProofContracts);

  const committeeContracts =
    manifest.da.scheme === "celestia-v1"
      ? {}
      : {
          daParamsGovernor: auth(
            "daParamsGovernorSpend",
            "daParamsGovernorMint",
          ),
          daBondPool: auth("daBondPoolSpend", "daBondPoolMint"),
          availabilityChallenge: {
            ...auth("availabilityChallengeSpend", "availabilityChallengeMint"),
            yields: {
              open: withdraw("availabilityChallengeOpenWithdraw"),
              settle: withdraw("availabilityChallengeSettleWithdraw"),
              close: withdraw("availabilityChallengeCloseWithdraw"),
              timeout: withdraw("availabilityChallengeTimeoutWithdraw"),
            },
          },
        };

  return {
    referenceScriptAuth,
    hubOracle,
    protocolParams: auth("protocolParamsSpend", "protocolParamsMint"),
    protocolParamsUpdater: withdraw("protocolParamsUpdaterWithdraw"),
    ...committeeContracts,
    daScheme: manifest.da.scheme,
    daVerifier: withdraw("daVerifierWithdraw"),
    correctionLock: spend("correctionLockSpend"),
    stateQueue: {
      ...auth("stateQueueSpend", "stateQueueMint"),
      yields: {
        commit: withdraw("stateQueueCommitWithdraw"),
        unavailableTimeout: withdraw("stateQueueUnavailableTimeoutWithdraw"),
        fraudRemoval: withdraw("stateQueueFraudRemovalWithdraw"),
        merge: withdraw("stateQueueMergeWithdraw"),
      },
    },
    scheduler: auth("schedulerSpend", "schedulerMint"),
    registeredOperators: auth(
      "registeredOperatorsSpend",
      "registeredOperatorsMint",
    ),
    activeOperators: auth("activeOperatorsSpend", "activeOperatorsMint"),
    retiredOperators: auth("retiredOperatorsSpend", "retiredOperatorsMint"),
    fraudProofCatalogue: auth(
      "fraudProofCatalogueSpend",
      "fraudProofCatalogueMint",
    ),
    computationThread: mint("computationThreadMint"),
    fraudProof: auth("fraudProofSpend", "fraudProofMint"),
    chunkedVerify: withdraw("chunkedVerifyWithdraw"),
    pexcludes: withdraw("pexcludesWithdraw"),
    eventHistory,
    deposit,
    withdrawal,
    txOrder,
    fieldPreimageCertificate,
    fieldGrammarCertificate,
    scriptDecode,
    reserve: {
      ...spend("reserveSpend"),
      ...withdraw("reserveWithdraw"),
    },
    feeAccounts: auth("feeAccountsSpend", "feeAccountsMint"),
    fraudProofContracts,
    fraudProofs,
  };
};
