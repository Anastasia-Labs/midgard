import { defineDeploymentFamily } from "../members.types.js";

export const protocolUserEventsMembers = defineDeploymentFamily("protocol", {
  depositHistoryRetentionSpend: {
    purpose: "spend",
    reference: {
      role: "deposit history retention",
      token: "DepositHistoryRetention",
    },
    validatorTitle: "user_events/history_data.retention.spend",
    familyPaths: [],
  },
  depositHistoryRetirementWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "deposit history retirement",
      token: "DepositHistoryRetirement",
    },
    validatorTitle:
      "user_events/history_retirement.retirement_observer.withdraw",
    familyPaths: [],
  },
  withdrawalHistoryRetentionSpend: {
    purpose: "spend",
    reference: {
      role: "withdrawal history retention",
      token: "WithdrawalHistoryRetention",
    },
    validatorTitle: "user_events/history_data.retention.spend",
    familyPaths: [],
  },
  withdrawalHistoryRetirementWithdraw: {
    purpose: "withdraw",
    reference: {
      role: "withdrawal history retirement",
      token: "WithdrawalHistoryRetirement",
    },
    validatorTitle:
      "user_events/history_retirement.retirement_observer.withdraw",
    familyPaths: [],
  },
  depositSpend: {
    purpose: "spend",
    reference: { role: "deposit spending", token: "DepositSpend" },
    validatorTitle: "user_events/history.history.spend",
    familyPaths: [],
  },
  depositMint: {
    purpose: "mint",
    reference: { role: "deposit minting", token: "DepositMint" },
    validatorTitle: "user_events/history.history.spend",
    familyPaths: [],
  },
  withdrawalSpend: {
    purpose: "spend",
    reference: { role: "withdrawal spending", token: "WithdrawalSpend" },
    validatorTitle: "user_events/history.history.spend",
    familyPaths: [],
  },
  withdrawalMint: {
    purpose: "mint",
    reference: { role: "withdrawal minting", token: "WithdrawalMint" },
    validatorTitle: "user_events/history.history.spend",
    familyPaths: [],
  },
  txOrderSpend: {
    purpose: "spend",
    reference: null,
    validatorTitle: "user_events/tx_order_v1.spend.spend",
    familyPaths: [],
  },
  txOrderMint: {
    purpose: "mint",
    reference: null,
    validatorTitle: "user_events/tx_order_v1.mint.mint",
    familyPaths: [],
  },
  reserveSpend: {
    purpose: "spend",
    reference: { role: "reserve spending", token: "ReserveSpend" },
    validatorTitle: "reserve.spend.spend",
    familyPaths: [],
  },
  reserveWithdraw: {
    purpose: "withdraw",
    reference: { role: "reserve observer", token: "ReserveObserver" },
    validatorTitle: "reserve.withdraw.withdraw",
    familyPaths: [],
  },
  feeAccountsSpend: {
    purpose: "spend",
    reference: { role: "fee-accounts spending", token: "FeeAccountsSpend" },
    validatorTitle: "fee_accounts.spend.spend",
    familyPaths: [],
  },
  feeAccountsMint: {
    purpose: "mint",
    reference: { role: "fee-accounts minting", token: "FeeAccountsMint" },
    validatorTitle: "fee_accounts.mint.mint",
    familyPaths: [],
  },
});
