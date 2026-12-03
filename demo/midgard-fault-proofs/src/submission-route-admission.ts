/** The `submit-init` fraud categories the CLI admits. */
export const ADMITTED_SUBMIT_INIT_CATEGORIES: readonly string[] = Object.freeze(
  [
    "transitionTrace",
    "validationTraceDispute",
    "daHashPreimage",
    "noReferenceInput",
    "referenceInputNoIdx",
    "invalidSignature",
    "valueNotPreserved",
    "inputSetUniqueness",
    "mintAuthorization",
    "networkId",
    "nativeScriptInvalid",
    "minAda",
    "fieldPreimageLengthMismatch",
    "fieldItemWidthIllegal",
    "witnessScriptDecoding",
    "scriptIntegrityHashMissing",
    "transactionOutputNonCanonical",
    "resolvedOutputNonCanonical",
    "mintDeclaredAssetLimit",
    "spendInputSignerMissing",
    "protectedOutputSignerMissing",
    "observersForbiddenOnUntaggedNetwork",
    "observerOrderInvalid",
    "redeemerCanonicity",
    "outputReferenceScriptDecoding",
    "executionSourceScriptDecoding",
    "receivePurposeLanguage",
    "unusedScriptWitness",
    "missingScriptSource",
    "missingRedeemer",
    "unusedRedeemer",
    "executionNativeScriptInvalid",
    "scriptIntegrityHashMismatch",
    "distinctAssetAccumulationLimit",
    "mintItemNonCanonical",
  ],
);

const ADMITTED_SUBMIT_INIT_CATEGORY_SET = new Set(
  ADMITTED_SUBMIT_INIT_CATEGORIES,
);

const UNADMITTED_SUBMISSION_ROUTE_ERROR_CODE =
  "SUBMISSION_ROUTE_NOT_ADMITTED" as const;

export const UNADMITTED_SUBMISSION_ROUTE_ERROR_PREFIX =
  `${UNADMITTED_SUBMISSION_ROUTE_ERROR_CODE}: the submission route is not admitted` as const;

/** Refuses a `submit-init` whose category is not admitted. */
export const rejectUnadmittedSubmitInitCategory = (
  fraudCategory: string | undefined,
): void => {
  if (
    fraudCategory === undefined ||
    !ADMITTED_SUBMIT_INIT_CATEGORY_SET.has(fraudCategory)
  ) {
    throw new Error(
      `${UNADMITTED_SUBMISSION_ROUTE_ERROR_PREFIX}: submit-init fraudCategory=${fraudCategory}`,
    );
  }
};
