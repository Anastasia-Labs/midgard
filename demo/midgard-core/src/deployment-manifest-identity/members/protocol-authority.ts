import { defineDeploymentFamily } from "../members.types.js";

export const protocolAuthorityMembers = defineDeploymentFamily("protocol", {
  referenceScriptAuthMint: {
    purpose: "mint",
    reference: {
      role: "reference-script-auth minting",
      token: "ReferenceScriptAuthMint",
    },
    validatorTitle: null,
    familyPaths: [],
  },
  hubOracleMint: {
    purpose: "mint",
    reference: { role: "hub-oracle minting", token: "HubOracleMint" },
    validatorTitle: "hub_oracle.mint.mint",
    familyPaths: [],
  },
  protocolParamsSpend: {
    purpose: "spend",
    reference: {
      role: "protocol-params spending",
      token: "ProtocolParamsSpend",
    },
    validatorTitle: "protocol_params.protocol_params.spend",
    familyPaths: [],
  },
  protocolParamsMint: {
    purpose: "mint",
    reference: { role: "protocol-params minting", token: "ProtocolParamsMint" },
    validatorTitle: "protocol_params.protocol_params.mint",
    familyPaths: [],
  },
  protocolParamsUpdaterWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "protocol-params updater withdrawal",
      token: "ProtocolParamsUpdaterWithdraw",
    },
    validatorTitle: "protocol_params_updater.multisig.withdraw",
    familyPaths: [],
  },
  daParamsGovernorSpend: {
    purpose: "spend",
    reference: {
      role: "da-params-governor spending",
      token: "DaParamsGovernorSpend",
    },
    validatorTitle: "da_params_governor.da_params_governor.spend",
    familyPaths: [],
  },
  daParamsGovernorMint: {
    purpose: "mint",
    reference: {
      role: "da-params-governor minting",
      token: "DaParamsGovernorMint",
    },
    validatorTitle: "da_params_governor.da_params_governor.mint",
    familyPaths: [],
  },
  daBondPoolSpend: {
    purpose: "spend",
    reference: { role: "da-bond-pool spending", token: "DaBondPoolSpend" },
    validatorTitle: "da_bond_pool.da_bond_pool.spend",
    familyPaths: [],
  },
  daBondPoolMint: {
    purpose: "mint",
    reference: { role: "da-bond-pool minting", token: "DaBondPoolMint" },
    validatorTitle: "da_bond_pool.da_bond_pool.mint",
    familyPaths: [],
  },
  daVerifierWithdraw: {
    purpose: "withdraw",
    reference: { role: "da-verifier withdrawal", token: "DaVerifierWithdraw" },
    validatorTitle: "da_verifier.committee.withdraw",
    alternateValidatorTitles: ["da_verifier.celestia.withdraw"],
    familyPaths: [],
  },
  stateQueueSpend: {
    purpose: "spend",
    reference: { role: "state-queue spending", token: "StateQueueSpend" },
    validatorTitle: "state_queue.spend.spend",
    familyPaths: [],
  },
  stateQueueMint: {
    purpose: "mint",
    reference: { role: "state-queue minting", token: "StateQueueMint" },
    validatorTitle: "state_queue.mint.mint",
    familyPaths: [],
  },
  stateQueueCommitWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "state-queue commit withdrawal",
      token: "StateQueueCommitYield",
    },
    validatorTitle: "state_queue_yields.commit.withdraw",
    familyPaths: [],
  },
  stateQueueUnavailableTimeoutWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "state-queue unavailable-timeout withdrawal",
      token: "StateQueueUnavailableYield",
    },
    validatorTitle: "state_queue_yields.remove_unavailable.withdraw",
    familyPaths: [],
  },
  stateQueueFraudRemovalWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "state-queue fraud-removal withdrawal",
      token: "StateQueueFraudRemovalYield",
    },
    validatorTitle: "state_queue_yields.remove_fraudulent.withdraw",
    familyPaths: [],
  },
  stateQueueMergeWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "state-queue merge withdrawal",
      token: "StateQueueMergeYield",
    },
    validatorTitle: "state_queue_yields.merge.withdraw",
    familyPaths: [],
  },
  schedulerSpend: {
    purpose: "spend",
    reference: { role: "scheduler spending", token: "SchedulerSpend" },
    validatorTitle: "scheduler.spend.spend",
    familyPaths: [],
  },
  schedulerMint: {
    purpose: "mint",
    reference: { role: "scheduler minting", token: "SchedulerMint" },
    validatorTitle: "scheduler.mint.mint",
    familyPaths: [],
  },
  registeredOperatorsSpend: {
    purpose: "spend",
    reference: {
      role: "registered-operators spending",
      token: "RegisteredOperatorsSpend",
    },
    validatorTitle: "operator_directory/registered_operators.spend.spend",
    familyPaths: [],
  },
  registeredOperatorsMint: {
    purpose: "mint",
    reference: {
      role: "registered-operators minting",
      token: "RegisteredOperatorsMint",
    },
    validatorTitle: "operator_directory/registered_operators.mint.mint",
    familyPaths: [],
  },
  activeOperatorsSpend: {
    purpose: "spend",
    reference: {
      role: "active-operators spending",
      token: "ActiveOperatorsSpend",
    },
    validatorTitle: "operator_directory/active_operators.spend.spend",
    familyPaths: [],
  },
  activeOperatorsMint: {
    purpose: "mint",
    reference: {
      role: "active-operators minting",
      token: "ActiveOperatorsMint",
    },
    validatorTitle: "operator_directory/active_operators.mint.mint",
    familyPaths: [],
  },
  retiredOperatorsSpend: {
    purpose: "spend",
    reference: {
      role: "retired-operators spending",
      token: "RetiredOperatorsSpend",
    },
    validatorTitle: "operator_directory/retired_operators.spend.spend",
    familyPaths: [],
  },
  retiredOperatorsMint: {
    purpose: "mint",
    reference: {
      role: "retired-operators minting",
      token: "RetiredOperatorsMint",
    },
    validatorTitle: "operator_directory/retired_operators.mint.mint",
    familyPaths: [],
  },
  correctionLockSpend: {
    purpose: "spend",
    reference: {
      role: "correction-lock spending",
      token: "CorrectionLockSpend",
    },
    validatorTitle: "correction_lock.spend.spend",
    familyPaths: [],
  },
  availabilityChallengeSpend: {
    purpose: "spend",
    reference: {
      role: "availability-challenge spending",
      token: "AvailabilityChallengeSpend",
    },
    validatorTitle: "availability_challenge.availability_challenge.spend",
    familyPaths: [],
  },
  availabilityChallengeMint: {
    purpose: "mint",
    reference: {
      role: "availability-challenge minting",
      token: "AvailabilityChallengeMint",
    },
    validatorTitle: "availability_challenge.availability_challenge.mint",
    familyPaths: [],
  },
  availabilityChallengeOpenWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "availability-challenge open withdrawal",
      token: "AvailabilityChallengeOpenYield",
    },
    validatorTitle: "availability_challenge_yields.open.withdraw",
    familyPaths: [],
  },
  availabilityChallengeSettleWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "availability-challenge settle withdrawal",
      token: "AvailabilityChallengeSettleYield",
    },
    validatorTitle: "availability_challenge_yields.settle.withdraw",
    familyPaths: [],
  },
  availabilityChallengeCloseWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "availability-challenge close withdrawal",
      token: "AvailabilityChallengeCloseYield",
    },
    validatorTitle: "availability_challenge_yields.close.withdraw",
    familyPaths: [],
  },
  availabilityChallengeTimeoutWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "availability-challenge timeout withdrawal",
      token: "AvailabilityChallengeExpiryYield",
    },
    validatorTitle: "availability_challenge_yields.timeout.withdraw",
    familyPaths: [],
  },
});
