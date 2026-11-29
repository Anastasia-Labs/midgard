import { DOUBLE_WITHDRAW_CATEGORY_LABEL } from "./contracts.js";

export type DoubleWithdrawCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const doubleWithdrawSubmitError = (message: string): Error =>
  new Error(`${DOUBLE_WITHDRAW_CATEGORY_LABEL}: ${message}`);

export const doubleWithdrawStepLabel = (stepIndex: 0 | 1): string =>
  `${DOUBLE_WITHDRAW_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
