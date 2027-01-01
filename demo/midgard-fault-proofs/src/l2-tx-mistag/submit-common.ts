import { L2_TX_MISTAG_CATEGORY_LABEL } from "./contracts.js";

export type L2TxMistagCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const l2TxMistagSubmitError = (message: string): Error =>
  new Error(`${L2_TX_MISTAG_CATEGORY_LABEL}: ${message}`);

export const l2TxMistagStepLabel = (stepIndex: 0 | 1) =>
  `${L2_TX_MISTAG_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
