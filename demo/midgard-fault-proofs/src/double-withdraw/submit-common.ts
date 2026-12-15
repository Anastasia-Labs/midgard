import { DOUBLE_WITHDRAW_CATEGORY_LABEL } from "./contracts.js";

export type DoubleWithdrawCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const doubleWithdrawSubmitError = (message: string): Error =>
  new Error(`${DOUBLE_WITHDRAW_CATEGORY_LABEL}: ${message}`);
