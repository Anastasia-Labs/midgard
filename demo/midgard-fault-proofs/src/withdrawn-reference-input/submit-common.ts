import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  requireReferenceInputIndex,
  WithdrawalSourceMembershipProof,
} from "@al-ft/midgard-sdk/core";
import { Data, type RedeemerContext, type UTxO } from "@lucid-evolution/lucid";

import {
  structuredDataPublicationPlan,
  structuredDataTreeData,
} from "../workflow/structured-data-preimage.js";
import { WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL } from "./contracts.js";

export type WithdrawnReferenceInputCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export type WithdrawnReferenceInputMembershipCarriageMode = "bare" | "inline";

export const withdrawnReferenceInputSubmitError = (message: string): Error =>
  new Error(`${WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL}: ${message}`);

export const withdrawnReferenceInputStepLabel = (stepIndex: 0 | 1 | 2) =>
  `${WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL} step 0${(stepIndex + 1).toString()}`;

export const withdrawnReferenceInputWithdrawalEvidenceCbor = (
  membership: WithdrawalSourceMembershipProof,
): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(membership, WithdrawalSourceMembershipProof),
  );

export const planWithdrawnReferenceInputStructuredEvidence = (
  membership: WithdrawalSourceMembershipProof,
) =>
  structuredDataPublicationPlan(
    withdrawnReferenceInputWithdrawalEvidenceCbor(membership),
  );

export const resolveWithdrawnReferenceInputStructuredEvidence = ({
  membership,
  evidenceReferences,
  membershipCarriageMode,
}: {
  readonly membership: WithdrawalSourceMembershipProof;
  readonly evidenceReferences?: readonly UTxO[];
  readonly membershipCarriageMode?: WithdrawnReferenceInputMembershipCarriageMode;
}) => {
  if (
    evidenceReferences !== undefined &&
    membershipCarriageMode !== undefined
  ) {
    throw withdrawnReferenceInputSubmitError(
      "cannot combine evidenceReferences with membershipCarriageMode.",
    );
  }
  if (evidenceReferences === undefined) return undefined;
  const planned = planWithdrawnReferenceInputStructuredEvidence(membership);
  if (
    evidenceReferences.length !== planned.publicationDatums.length ||
    evidenceReferences.some(
      (ref, index) => ref.datum !== planned.publicationDatums[index],
    )
  ) {
    throw withdrawnReferenceInputSubmitError(
      "published withdrawal evidence references do not match the committed membership proof.",
    );
  }
  return planned;
};

export const buildWithdrawnReferenceInputStructuredEvidenceTree = ({
  planned,
  evidenceReferences,
  ctx,
}: {
  readonly planned: ReturnType<
    typeof planWithdrawnReferenceInputStructuredEvidence
  >;
  readonly evidenceReferences: readonly UTxO[];
  readonly ctx: RedeemerContext;
}): Data =>
  structuredDataTreeData(planned.tree, (index) =>
    requireReferenceInputIndex(
      ctx,
      evidenceReferences[index]!,
      `${WITHDRAWN_REFERENCE_INPUT_CATEGORY_LABEL} step 03 structured evidence`,
    ),
  );
