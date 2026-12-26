export type NetworkIdCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const networkIdSubmitError = (message: string): Error =>
  new Error(`network-id: ${message}`);

export const networkIdStepLabel = (stepIndex: 0 | 1): string =>
  `network-id step 0${(stepIndex + 1).toString()}`;
