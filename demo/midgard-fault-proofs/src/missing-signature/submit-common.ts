import { MISSING_SIGNATURE_CATEGORY_LABEL } from "./contracts.js";

/**
 * The deployed catalogue category the thread mints under. Mirrors
 * `FraudProofCatalogueCategoryDeploymentInfo`, passed explicitly because the
 * family's catalogue entry is parent-owned and lands at registration.
 */
export type MissingSignatureCatalogueCategory = {
  /** 4-byte category id, hex. */
  readonly categoryId: string;
  /** The registered category script hash — must be the step-01 hash. */
  readonly scriptHash: string;
  /** MPF membership proof of `(categoryId, scriptHash)` under the catalogue root. */
  readonly membershipProofCbor: string;
};

export const missingSignatureSubmitError = (message: string): Error =>
  new Error(`${MISSING_SIGNATURE_CATEGORY_LABEL}: ${message}`);

const STEP_NUMBERS = ["01", "02", "04"] as const;

/** Zero-based chain index (`0` = step 01, `1` = step 02, `2` = step 04) → human label. */
export const missingSignatureStepLabel = (stepIndex: 0 | 1 | 2) =>
  `${MISSING_SIGNATURE_CATEGORY_LABEL} step ${STEP_NUMBERS[stepIndex]}`;
