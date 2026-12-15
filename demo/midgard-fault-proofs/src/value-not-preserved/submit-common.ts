import { VALUE_NOT_PRESERVED_CATEGORY_LABEL } from "./contracts.js";

export const valueNotPreservedSubmitError = (message: string): Error =>
  new Error(`${VALUE_NOT_PRESERVED_CATEGORY_LABEL}: ${message}`);

/** One-based step number → human label used in failure messages. */
export const valueNotPreservedStepLabel = (stepIndex: 0 | 1 | 2 | 3) =>
  `${VALUE_NOT_PRESERVED_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
