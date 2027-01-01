import { MIN_FEE_CATEGORY_LABEL } from "./min-fee-contracts.js";

export type MinFeeCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const minFeeSubmitError = (message: string): Error =>
  new Error(`${MIN_FEE_CATEGORY_LABEL}: ${message}`);

export const minFeeStepLabel = (stepIndex: 0 | 1): string =>
  `${MIN_FEE_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
