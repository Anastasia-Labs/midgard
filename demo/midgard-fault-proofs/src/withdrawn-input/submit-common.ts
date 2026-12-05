import { WITHDRAWN_INPUT_CATEGORY_LABEL } from "./contracts.js";

export type WithdrawnInputCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const withdrawnInputSubmitError = (message: string): Error =>
  new Error(`${WITHDRAWN_INPUT_CATEGORY_LABEL}: ${message}`);
