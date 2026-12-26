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
import { DOUBLE_WITHDRAW_CATEGORY_LABEL } from "./contracts.js";

export type DoubleWithdrawCatalogueCategory = {
  readonly categoryId: string;
  readonly scriptHash: string;
  readonly membershipProofCbor: string;
};

export type DoubleWithdrawMembershipCarriageMode = "bare" | "inline";

export const doubleWithdrawSubmitError = (message: string): Error =>
  new Error(`${DOUBLE_WITHDRAW_CATEGORY_LABEL}: ${message}`);

export const doubleWithdrawEvidenceCbor = (
  membership: WithdrawalSourceMembershipProof,
): string =>
  aikenSerialisedPlutusDataCborPreservingMapOrder(
    Data.to(membership, WithdrawalSourceMembershipProof),
  );

export const planDoubleWithdrawStructuredEvidence = (
  membership: WithdrawalSourceMembershipProof,
) => structuredDataPublicationPlan(doubleWithdrawEvidenceCbor(membership));

export const resolveDoubleWithdrawStructuredEvidence = ({
  membership,
  evidenceReferences,
  membershipCarriageMode,
}: {
  readonly membership: WithdrawalSourceMembershipProof;
  readonly evidenceReferences?: readonly UTxO[];
  readonly membershipCarriageMode?: DoubleWithdrawMembershipCarriageMode;
}) => {
  if (
    evidenceReferences !== undefined &&
    membershipCarriageMode !== undefined
  ) {
    throw doubleWithdrawSubmitError(
      "cannot combine evidenceReferences with membershipCarriageMode.",
    );
  }
  if (evidenceReferences === undefined) return undefined;
  const planned = planDoubleWithdrawStructuredEvidence(membership);
  if (
    evidenceReferences.length !== planned.publicationDatums.length ||
    evidenceReferences.some(
      (ref, index) => ref.datum !== planned.publicationDatums[index],
    )
  ) {
    throw doubleWithdrawSubmitError(
      "published withdrawal evidence references do not match the committed membership proof.",
    );
  }
  return planned;
};

export const buildDoubleWithdrawStructuredEvidenceTree = ({
  planned,
  evidenceReferences,
  ctx,
  stepLabel,
}: {
  readonly planned: ReturnType<typeof planDoubleWithdrawStructuredEvidence>;
  readonly evidenceReferences: readonly UTxO[];
  readonly ctx: RedeemerContext;
  readonly stepLabel: string;
}): Data =>
  structuredDataTreeData(planned.tree, (index) =>
    requireReferenceInputIndex(
      ctx,
      evidenceReferences[index]!,
      `${stepLabel} structured evidence`,
    ),
  );
