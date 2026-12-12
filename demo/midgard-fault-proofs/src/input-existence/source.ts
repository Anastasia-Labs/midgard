/** One source-opening producer for both verdict directions. It consumes
 * authenticated L1/public-DA evidence and emits source material, never resolved
 * L1 redeemer indices or an unchecked onchain VerifiedTxSourceView. */
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import { deriveMidgardNativeTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/native";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import {
  blockTransactionsFromCanonicalEvidence,
  type CanonicalBlockEvidence,
} from "../evidence/canonical-block-evidence.js";
import { commitCountedRoot } from "../transition-trace/phas.js";
import { eventKeyFingerprint } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import {
  buildForcedTransactionLeafMembershipProof,
  buildRawL2TransactionSourceMembershipProof,
} from "../transition-trace/witnesses.build-source-membership-proof.js";
import type { NativeInclusionArtifact } from "../workflow/native-index-artifact.js";

type CommonSource = Readonly<{
  headerHash: string;
  header: SDK.Header;
  eventKey: SDK.EventKey;
  subject: SDKFraudProof.VerdictSubject;
  compactCbor: string;
  witnessSetCompactCbor: string;
  fieldPreimageLengthsCbor: string;
  fullTransactionCbor: string;
  fieldPreimages: readonly Buffer[];
}>;

export type OpenedProofThreadSource = CommonSource &
  (
    | Readonly<{ kind: "accepted"; inclusion: NativeInclusionArtifact }>
    | Readonly<{
        kind: "forced";
        membership: SDK.ForcedTransactionSourceMembershipProof;
      }>
  );

const requireSourceBytes = (
  material: Readonly<{
    transactionId: Buffer;
    proofSource: Readonly<{
      compactCbor: Buffer;
      witnessSetCompactCbor: Buffer;
      fieldPreimageLengthsCbor: Buffer;
    }>;
  }>,
  transactionId: string,
  source: SDK.ForcedInclusionTxV1["submitted_source"],
): void => {
  if (
    material.transactionId.toString("hex") !== transactionId ||
    material.proofSource.compactCbor.toString("hex") !== source.compact_cbor ||
    material.proofSource.witnessSetCompactCbor.toString("hex") !==
      source.witness_set_compact_cbor ||
    material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
      source.field_preimage_lengths_cbor
  )
    throw new Error(
      "input-existence: transaction preimage differs from committed source",
    );
};

type SourceSelection = Readonly<{
  block: CanonicalBlockEvidence;
  eventKey: SDK.EventKey;
}>;

/** Reconstruction has already authenticated the counted tree. A replay
 * scan needs the committed field bytes, while a proof also needs the path. */
export const readInputSource = ({ block, eventKey }: SourceSelection) => {
  blockTransactionsFromCanonicalEvidence(block);
  SDKFraudProof.assertTransactionSourceInclusionRootAuthenticated(
    block.inclusionRootAuthentication,
  );
  const event = block.reconstruction.sourceEventsByFingerprint.get(
    eventKeyFingerprint(eventKey),
  );
  if (
    event === undefined ||
    Data.to(event.eventKey, SDK.EventKey) !== Data.to(eventKey, SDK.EventKey)
  ) {
    throw new Error(
      "input-existence: selected source event is absent or substituted",
    );
  }
  if (event.phase === "L2Transaction") {
    const material = deriveMidgardNativeTxFaultEvidenceMaterial(
      event.entry.fullTransactionCbor,
    );
    if (
      event.entry.validity !== "TxIsValid" ||
      material.canonical.validity !== "TxIsValid"
    ) {
      throw new Error("input-existence: normal source is not an acceptance");
    }
    requireSourceBytes(material, event.entry.txId, event.entry.value.source);
    return {
      kind: "accepted" as const,
      subject: SDKFraudProof.acceptedVerdictSubject(event.entry.txId),
      material,
      fullTransactionCbor: event.entry.fullTransactionCbor,
    };
  }
  if (event.phase !== "ForcedTransaction") {
    throw new Error(
      "input-existence: selected source is not a transaction event",
    );
  }
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(
    event.entry.fullTransactionCbor,
  );
  requireSourceBytes(
    material,
    event.entry.value.tx_id,
    event.entry.value.submitted_source,
  );
  return {
    kind: "forced" as const,
    subject: SDKFraudProof.forcedVerdictSubject({
      transactionId: event.entry.value.tx_id,
      sourceKey: event.entry.key,
      rejectionReason:
        event.entry.value.verdict === "ForcedTxValid"
          ? null
          : event.entry.value.verdict.ForcedTxInvalid.reason,
    }),
    material,
    fullTransactionCbor: event.entry.fullTransactionCbor,
  };
};

export const openProofThreadSubjectFromCanonicalEvidence = async ({
  block,
  eventKey,
}: SourceSelection): Promise<OpenedProofThreadSource> => {
  const { kind, subject, material, fullTransactionCbor } = readInputSource({
    block,
    eventKey,
  });
  const common = {
    headerHash: block.headerHash,
    header: block.header,
    eventKey,
    subject,
    compactCbor: material.proofSource.compactCbor.toString("hex"),
    witnessSetCompactCbor:
      material.proofSource.witnessSetCompactCbor.toString("hex"),
    fieldPreimageLengthsCbor:
      material.proofSource.fieldPreimageLengthsCbor.toString("hex"),
    fullTransactionCbor: fullTransactionCbor.toString("hex"),
    fieldPreimages: material.fieldPreimages,
  };
  if (kind === "accepted") {
    const membership = await buildRawL2TransactionSourceMembershipProof({
      reconstruction: block.reconstruction,
      txId: subject.transaction_id,
    });
    if (
      membership.domain !== SDK.ROOT_DOMAINS.transactionsV1 ||
      membership.root !== block.header.transactionsRoot ||
      membership.count !== block.header.l2TransactionCount ||
      membership.count <= 0n ||
      (await commitCountedRoot({
        domain: membership.domain,
        phasRoot: membership.phas_root,
        count: membership.count,
      })) !== membership.root
    ) {
      throw new Error("input-existence: normal counted source root changed");
    }
    return {
      ...common,
      kind,
      inclusion: {
        nativeTxId: subject.transaction_id,
        nativeTxCompactCbor: common.compactCbor,
        l2TransactionSourceCbor: membership.value,
        transactionsPhasRoot: membership.phas_root,
        txMembershipProofCbor: Data.to(membership.proof, SDK.Proof),
      },
    };
  }
  const membership = await buildForcedTransactionLeafMembershipProof({
    reconstruction: block.reconstruction,
    eventKey,
  });
  if (
    membership.domain !== SDK.ROOT_DOMAINS.forcedTransactionsV1 ||
    membership.root !== block.header.forcedTransactionsRoot ||
    membership.count !== block.header.forcedTransactionCount ||
    membership.count <= 0n ||
    (await commitCountedRoot({
      domain: membership.domain,
      phasRoot: membership.phas_root,
      count: membership.count,
    })) !== membership.root
  ) {
    throw new Error("input-existence: forced counted source root changed");
  }
  return { ...common, kind, membership };
};
