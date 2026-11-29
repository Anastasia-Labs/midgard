import { WITHDRAWN_INPUT_CATEGORY_LABEL } from "./contracts.js";

export type WithdrawnInputCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const withdrawnInputSubmitError = (message: string): Error =>
  new Error(`${WITHDRAWN_INPUT_CATEGORY_LABEL}: ${message}`);

export const withdrawnInputStepLabel = (stepIndex: 0 | 1 | 2) =>
  `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
