import { MINT_AUTHORIZATION_CATEGORY_LABEL } from "./contracts.js";

export type MintAuthorizationStepIndex = 0 | 1 | 2 | 3 | 4 | 5 | 6;

export const mintAuthorizationSubmitError = (message: string): Error =>
  new Error(`${MINT_AUTHORIZATION_CATEGORY_LABEL}: ${message}`);

/** One-based step number → human label used in failure messages. */
export const mintAuthorizationStepLabel = (
  stepIndex: MintAuthorizationStepIndex,
) => `${MINT_AUTHORIZATION_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
