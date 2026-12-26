import { COMMITTED_FIELD_SHAPE_CATEGORY_LABEL } from "./contracts.js";

export type CommittedFieldShapeCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export const committedFieldShapeSubmitError = (message: string): Error =>
  new Error(`${COMMITTED_FIELD_SHAPE_CATEGORY_LABEL}: ${message}`);

export const committedFieldShapeStepLabel = (stepIndex: 0 | 1): string =>
  `${COMMITTED_FIELD_SHAPE_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;
