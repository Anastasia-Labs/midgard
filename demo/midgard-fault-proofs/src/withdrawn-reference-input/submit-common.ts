import { WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL } from "./contracts.js";

export type WithdrawnReferenceInputCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const withdrawnReferenceInputSubmitError = (message: string): Error =>
  new Error(`${WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL}: ${message}`);

export const withdrawnReferenceInputStepLabel = (stepIndex: 0 | 1 | 2) =>
  `${WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
