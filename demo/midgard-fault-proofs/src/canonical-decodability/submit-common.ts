import { CANONICAL_DECODABILITY_CATEGORY_LABEL } from "./contracts.js";

/** Explicit pre-registration catalogue record. */
export type CanonicalDecodabilityCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const canonicalDecodabilitySubmitError = (message: string): Error =>
  new Error(`${CANONICAL_DECODABILITY_CATEGORY_LABEL}: ${message}`);

export const canonicalDecodabilityStepLabel = (stepIndex: 0 | 1): string =>
  `${CANONICAL_DECODABILITY_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
