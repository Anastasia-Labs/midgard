import { INPUT_SET_UNIQUENESS_CATEGORY_LABEL } from "./contracts.js";

/**
 * The deployed catalogue category the thread mints under. Mirrors
 * `FraudProofCatalogueCategoryDeploymentInfo`, passed explicitly because the
 * family's catalogue entry is parent-owned and lands at registration.
 */
export type InputSetUniquenessCatalogueCategory = {
  /** 4-byte category id, hex. */
  readonly categoryId: string;
  /** The registered category script hash — must be the step-01 hash. */
  readonly scriptHash: string;
  /** MPF membership proof of `(categoryId, scriptHash)` under the catalogue root. */
  readonly membershipProofCbor: string;
};

export const inputSetUniquenessSubmitError = (message: string): Error =>
  new Error(`${INPUT_SET_UNIQUENESS_CATEGORY_LABEL}: ${message}`);

/** One-based step number → human label used in failure messages. */
export const inputSetUniquenessStepLabel = (stepIndex: 0 | 1 | 2 | 3) =>
  `${INPUT_SET_UNIQUENESS_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
