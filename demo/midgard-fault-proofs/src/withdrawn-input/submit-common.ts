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
import { WITHDRAWN_INPUT_CATEGORY_LABEL } from "./contracts.js";

export type WithdrawnInputCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export type WithdrawnInputMembershipCarriageMode = "bare" | "inline";

export const withdrawnInputSubmitError = (message: string): Error =>
  new Error(`${WITHDRAWN_INPUT_CATEGORY_LABEL}: ${message}`);

export const withdrawnInputWithdrawalEvidenceCbor = (
  membership: WithdrawalSourceMembershipProof,
): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(membership, WithdrawalSourceMembershipProof),
  );

export const planWithdrawnInputStructuredEvidence = (
  membership: WithdrawalSourceMembershipProof,
) =>
  structuredDataPublicationPlan(
    withdrawnInputWithdrawalEvidenceCbor(membership),
  );

export const resolveWithdrawnInputStructuredEvidence = ({
  membership,
  evidenceReferences,
  membershipCarriageMode,
}: {
  readonly membership: WithdrawalSourceMembershipProof;
  readonly evidenceReferences?: readonly UTxO[];
  readonly membershipCarriageMode?: WithdrawnInputMembershipCarriageMode;
}) => {
  if (
    evidenceReferences !== undefined &&
    membershipCarriageMode !== undefined
  ) {
    throw withdrawnInputSubmitError(
      "cannot combine evidenceReferences with membershipCarriageMode.",
    );
  }
  if (evidenceReferences === undefined) return undefined;
  const planned = planWithdrawnInputStructuredEvidence(membership);
  if (
    evidenceReferences.length !== planned.publicationDatums.length ||
    evidenceReferences.some(
      (ref, index) => ref.datum !== planned.publicationDatums[index],
    )
  ) {
    throw withdrawnInputSubmitError(
      "published withdrawal evidence references do not match the committed membership proof.",
    );
  }
  return planned;
};

export const buildWithdrawnInputStructuredEvidenceTree = ({
  planned,
  evidenceReferences,
  ctx,
}: {
  readonly planned: ReturnType<typeof planWithdrawnInputStructuredEvidence>;
  readonly evidenceReferences: readonly UTxO[];
  readonly ctx: RedeemerContext;
}): Data =>
  structuredDataTreeData(planned.tree, (index) =>
    requireReferenceInputIndex(
      ctx,
      evidenceReferences[index]!,
      `${WITHDRAWN_INPUT_CATEGORY_LABEL} step 03 structured evidence`,
    ),
  );
