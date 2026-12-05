import { WITHDRAWAL_MISTAG_CATEGORY_LABEL } from "./contracts.js";

export const withdrawalMistagError = (message: string): Error =>
  new Error(`${WITHDRAWAL_MISTAG_CATEGORY_LABEL}: ${message}`);

export const withdrawalMistagStepLabel = (
  stepIndex: 0 | 1 | 2 | 3 | 4,
): string => `${WITHDRAWAL_MISTAG_CATEGORY_LABEL} step 0${stepIndex + 1}`;
