import { requireEventHistoryContracts } from "../user-events/history-deployment.js";
import { mint, phasMembership, spend, withdraw } from "./recipes.types.js";

const requireCommitteeValidator = <T>(
  validator: T | undefined,
  name: string,
): T => {
  if (validator === undefined) {
    throw new Error(
      `Committee-only deployment member "${name}" is absent from this validator bundle`,
    );
  }
  return validator;
};

export const protocolRecipes = {
  referenceScriptAuthMint: mint((c) => c.referenceScriptAuth),
  hubOracleMint: mint((c) => c.hubOracle),
  protocolParamsMint: mint((c) => c.protocolParams),
  protocolParamsSpend: spend((c) => c.protocolParams),
  protocolParamsUpdaterWithdraw: withdraw((c) => c.protocolParamsUpdater),
  daParamsGovernorSpend: spend((c) =>
    requireCommitteeValidator(c.daParamsGovernor, "daParamsGovernor"),
  ),
  daParamsGovernorMint: mint((c) =>
    requireCommitteeValidator(c.daParamsGovernor, "daParamsGovernor"),
  ),
  daBondPoolSpend: spend((c) =>
    requireCommitteeValidator(c.daBondPool, "daBondPool"),
  ),
  daBondPoolMint: mint((c) =>
    requireCommitteeValidator(c.daBondPool, "daBondPool"),
  ),
  daVerifierWithdraw: withdraw((c) => c.daVerifier),
  stateQueueSpend: spend((c) => c.stateQueue),
  stateQueueMint: mint((c) => c.stateQueue),
  stateQueueCommitWithdraw: withdraw((c) => c.stateQueue.yields.commit),
  stateQueueUnavailableTimeoutWithdraw: withdraw(
    (c) => c.stateQueue.yields.unavailableTimeout,
  ),
  stateQueueFraudRemovalWithdraw: withdraw(
    (c) => c.stateQueue.yields.fraudRemoval,
  ),
  stateQueueMergeWithdraw: withdraw((c) => c.stateQueue.yields.merge),
  schedulerSpend: spend((c) => c.scheduler),
  schedulerMint: mint((c) => c.scheduler),
  registeredOperatorsSpend: spend((c) => c.registeredOperators),
  registeredOperatorsMint: mint((c) => c.registeredOperators),
  activeOperatorsSpend: spend((c) => c.activeOperators),
  activeOperatorsMint: mint((c) => c.activeOperators),
  retiredOperatorsSpend: spend((c) => c.retiredOperators),
  retiredOperatorsMint: mint((c) => c.retiredOperators),
  fraudProofCatalogueSpend: spend((c) => c.fraudProofCatalogue),
  fraudProofCatalogueMint: mint((c) => c.fraudProofCatalogue),
  fraudProofSpend: spend((c) => c.fraudProof),
  fraudProofMint: mint((c) => c.fraudProof),
  depositHistoryRetentionSpend: spend(
    (c) => requireEventHistoryContracts(c).deposit.retention,
  ),
  depositHistoryRetirementWithdraw: withdraw(
    (c) => requireEventHistoryContracts(c).deposit.retirement,
  ),
  withdrawalHistoryRetentionSpend: spend(
    (c) => requireEventHistoryContracts(c).withdrawal.retention,
  ),
  withdrawalHistoryRetirementWithdraw: withdraw(
    (c) => requireEventHistoryContracts(c).withdrawal.retirement,
  ),
  depositSpend: spend((c) => requireEventHistoryContracts(c).deposit.list),
  depositMint: mint((c) => requireEventHistoryContracts(c).deposit.list),
  withdrawalSpend: spend(
    (c) => requireEventHistoryContracts(c).withdrawal.list,
  ),
  withdrawalMint: mint((c) => requireEventHistoryContracts(c).withdrawal.list),
  txOrderSpend: spend((c) => c.txOrder),
  txOrderMint: mint((c) => c.txOrder),
  fieldPreimageCertificateSpend: spend((c) => c.fieldPreimageCertificate),
  fieldPreimageCertificateMint: mint((c) => c.fieldPreimageCertificate),
  fieldGrammarCertificateSpend: spend((c) => c.fieldGrammarCertificate),
  fieldGrammarCertificateMint: mint((c) => c.fieldGrammarCertificate),
  scriptDecodeSpend: spend((c) => c.scriptDecode),
  scriptDecodeMint: mint((c) => c.scriptDecode),
  scriptDecodeTermWithdraw: withdraw((c) => c.scriptDecode.stakers.term),
  scriptDecodeValueWithdraw: withdraw((c) => c.scriptDecode.stakers.value),
  scriptDecodeListWithdraw: withdraw((c) => c.scriptDecode.stakers.list),
  scriptDecodeFoldWithdraw: withdraw((c) => c.scriptDecode.stakers.fold),
  scriptDecodeBytesWithdraw: withdraw((c) => c.scriptDecode.stakers.bytes),
  scriptDecodeDataWithdraw: withdraw((c) => c.scriptDecode.stakers.data),
  reserveSpend: spend((c) => c.reserve),
  reserveWithdraw: withdraw((c) => c.reserve),
  feeAccountsSpend: spend((c) => c.feeAccounts),
  feeAccountsMint: mint((c) => c.feeAccounts),
  phasMembershipWithdraw: phasMembership,
  computationThreadMint: mint((c) => c.computationThread),
  chunkedVerifyWithdraw: withdraw((c) => c.chunkedVerify),
  pexcludesWithdraw: withdraw((c) => c.pexcludes),
  correctionLockSpend: spend((c) => c.correctionLock),
  availabilityChallengeSpend: spend((c) =>
    requireCommitteeValidator(c.availabilityChallenge, "availabilityChallenge"),
  ),
  availabilityChallengeMint: mint((c) =>
    requireCommitteeValidator(c.availabilityChallenge, "availabilityChallenge"),
  ),
  availabilityChallengeOpenWithdraw: withdraw(
    (c) =>
      requireCommitteeValidator(
        c.availabilityChallenge,
        "availabilityChallenge",
      ).yields.open,
  ),
  availabilityChallengeSettleWithdraw: withdraw(
    (c) =>
      requireCommitteeValidator(
        c.availabilityChallenge,
        "availabilityChallenge",
      ).yields.settle,
  ),
  availabilityChallengeCloseWithdraw: withdraw(
    (c) =>
      requireCommitteeValidator(
        c.availabilityChallenge,
        "availabilityChallenge",
      ).yields.close,
  ),
  availabilityChallengeTimeoutWithdraw: withdraw(
    (c) =>
      requireCommitteeValidator(
        c.availabilityChallenge,
        "availabilityChallenge",
      ).yields.timeout,
  ),
} as const;
