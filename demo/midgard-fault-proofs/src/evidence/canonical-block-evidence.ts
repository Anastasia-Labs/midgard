import { blockSlotFromTime } from "@al-ft/midgard-core/l1-slot-config";
/**
 * Builders consume an authenticated L1 state-queue header and the exact blobs
 * retrieved from public DA. Reconstruction checks the counted roots against
 * that header. The transition-trace classifier can then prove a separate
 * header count wrong even when every root opens.
 */
import { type Header } from "@al-ft/midgard-sdk/core";
import {
  admitAuthenticatedStateQueueHeaderObservation,
  admitEvidenceProvenance,
  assertSecurityGradeEvidence,
  type AuthenticatedStateQueueHeaderObservation,
  CanonicalEvidenceRejection,
  combineEvidenceGrade,
  type EvidenceGrade,
  type EvidenceProvenance,
  type TransactionsInclusionRootAuthentication,
} from "@al-ft/midgard-sdk/fraud-proof";

import type { LedgerScratch } from "../ledger-store/scratch.js";
import type { NodeTransactionPayload } from "../prepare-double-spend.js";
import type { RetainedDaPayloadSource } from "../transition-trace/fetch.admit-retained-da-provenance.js";
import { fetchRetainedDaPayloadByHeaderHash } from "../transition-trace/fetch.retained-block.js";
import { reconstructOwnedDaPayload } from "../transition-trace/reconstruct.reconstruct-da-payload.js";
import type { TransitionTraceReconstruction } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";
import type { TransactionOpening } from "../transition-trace/transaction-opening.js";
import { canonicalTransaction } from "./scan-transaction.js";

export const CANONICAL_BLOCK_EVIDENCE_SCHEMA_VERSION =
  "midgard-canonical-block-evidence-v1" as const;

/**
 * A normal DA entry supplies the full native transaction. Reconstruction
 * derives its source leaf and authenticates the resulting counted tree.
 */
export type CanonicalBlockTransaction = NodeTransactionPayload & {
  /** Canonical Data(L2TransactionSourceV1) bytes committed by the header. */
  readonly l2TransactionSourceCbor: string;
};

export type CanonicalBlockEvidenceProvenance = {
  readonly l1: EvidenceProvenance;
  readonly da: EvidenceProvenance;
};

export type CanonicalBlockEvidence = {
  readonly schemaVersion: typeof CANONICAL_BLOCK_EVIDENCE_SCHEMA_VERSION;
  readonly grade: EvidenceGrade;
  readonly provenance: CanonicalBlockEvidenceProvenance;
  readonly observation: AuthenticatedStateQueueHeaderObservation;
  readonly headerHash: string;
  readonly header: Header;
  /** Both digests name the exact concatenated blobs, including compression. */
  readonly payloadEnvelopeSha256: string;
  readonly payloadSha256: string;
  readonly reconstruction: TransitionTraceReconstruction;
  readonly transactions: readonly CanonicalBlockTransaction[];
  readonly inclusionRootAuthentication: TransactionsInclusionRootAuthentication;
};

/** Re-derives the one normative transaction-source leaf convention. */
export const authenticateTransactionsInclusionRoots = async ({
  header,
  reconstruction,
}: {
  readonly header: Header;
  readonly reconstruction: TransitionTraceReconstruction;
  readonly transactions: readonly CanonicalBlockTransaction[];
}): Promise<TransactionsInclusionRootAuthentication> => {
  const source = reconstruction.rootData.transactions;
  return {
    headerTransactionsRoot: header.transactionsRoot,
    l2TransactionCount: header.l2TransactionCount,
    sourceValuePhasRoot: source.phasRoot,
    sourceValueCountedRoot: source.root,
    sourceValueCount: source.count,
    sourceInclusionAuthenticated:
      source.root === header.transactionsRoot &&
      source.count === header.l2TransactionCount,
  };
};

type EvidenceOptions = {
  readonly observation: AuthenticatedStateQueueHeaderObservation;
  readonly payloadEnvelopeCbor: Uint8Array;
  readonly scratch?: LedgerScratch | undefined;
  readonly daProvenance: EvidenceProvenance;
  readonly minimumConfirmationDepth?: number;
};

/** Own the caller's bytes before the first asynchronous admission check.
 * A retained fetch already took this copy before verifying its response. */
export const canonicalBlockEvidenceFromVerifiedPayload = (
  input: EvidenceOptions,
) =>
  canonicalBlockEvidenceFromOwnedPayload({
    ...input,
    payloadEnvelopeCbor: Buffer.from(input.payloadEnvelopeCbor),
  });

export const canonicalBlockEvidenceFromOwnedPayload = async (
  {
    scratch,
    observation,
    payloadEnvelopeCbor,
    daProvenance,
    minimumConfirmationDepth,
  }: EvidenceOptions & { readonly payloadEnvelopeCbor: Buffer },
  opening?: TransactionOpening,
): Promise<CanonicalBlockEvidence> => {
  const admittedObservation =
    await admitAuthenticatedStateQueueHeaderObservation({
      observation,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
    });
  const admittedDa = assertSecurityGradeEvidence(daProvenance);
  if (admittedDa.trustClass !== "public_or_permissionless_da") {
    throw new CanonicalEvidenceRejection(
      "da_evidence_wrong_trust_class",
      `expected=public_or_permissionless_da actual=${admittedDa.trustClass}`,
    );
  }

  // The cross-check: every counted root and count of the public payload must
  // equal the L1-committed header, which must hash to the observed header
  // hash.
  const reconstruction = await reconstructOwnedDaPayload(
    {
      scratch,
      payloadEnvelopeCbor,
      expectedHeaderHash: admittedObservation.headerHash,
      committedHeader: admittedObservation.header,
    },
    opening,
  );

  const transactions: readonly CanonicalBlockTransaction[] =
    reconstruction.transactions.map(canonicalTransaction);
  const inclusionRootAuthentication =
    await authenticateTransactionsInclusionRoots({
      header: admittedObservation.header,
      reconstruction,
      transactions,
    });

  return {
    schemaVersion: CANONICAL_BLOCK_EVIDENCE_SCHEMA_VERSION,
    grade: combineEvidenceGrade([admittedObservation.provenance, admittedDa]),
    provenance: { l1: admittedObservation.provenance, da: admittedDa },
    observation: admittedObservation,
    headerHash: admittedObservation.headerHash,
    header: admittedObservation.header,
    payloadEnvelopeSha256: reconstruction.payloadSha256,
    payloadSha256: reconstruction.payloadSha256,
    reconstruction,
    transactions,
    inclusionRootAuthentication,
  };
};

export type FetchCanonicalBlockEvidenceOptions = {
  readonly observation: AuthenticatedStateQueueHeaderObservation;
  /** Public retained-DA sources, e.g. `DaBlobRetainedDaSource`. */
  readonly sources: readonly RetainedDaPayloadSource[];
  readonly retries?: number;
  readonly minimumConfirmationDepth?: number;
};

/**
 * The canonical evidence-source entry point: authenticated L1 header
 * observation + public retained-DA payload -> verified block evidence.
 */
export const fetchCanonicalBlockEvidence = async ({
  observation,
  sources,
  retries,
  minimumConfirmationDepth,
}: FetchCanonicalBlockEvidenceOptions): Promise<CanonicalBlockEvidence> => {
  if (sources.length === 0) {
    throw new CanonicalEvidenceRejection(
      "da_evidence_wrong_trust_class",
      "no public DA source was configured",
    );
  }
  const admittedObservation =
    await admitAuthenticatedStateQueueHeaderObservation({
      observation,
      ...(minimumConfirmationDepth === undefined
        ? {}
        : { minimumConfirmationDepth }),
    });
  const fetched = await fetchRetainedDaPayloadByHeaderHash({
    headerHash: admittedObservation.headerHash,
    sources,
    ...(retries === undefined ? {} : { retries }),
  });
  const daProvenance = assertSecurityGradeEvidence(
    admitEvidenceProvenance({ provenance: fetched.provenance }),
  );
  return await canonicalBlockEvidenceFromOwnedPayload({
    observation: admittedObservation,
    payloadEnvelopeCbor: fetched.payloadEnvelopeCbor,
    daProvenance,
    ...(minimumConfirmationDepth === undefined
      ? {}
      : { minimumConfirmationDepth }),
  });
};

/**
 * Authenticated per-transaction material for detection and classification.
 * Safe to use before the inclusion-root gate, because it carries no membership
 * proof: every byte is already bound to the L1-committed `transactions_root`
 * through the payload reconstruction.
 */
export const blockTransactionsFromCanonicalEvidence = (
  evidence: CanonicalBlockEvidence,
): readonly CanonicalBlockTransaction[] => {
  assertSecurityGradeEvidence(evidence.provenance.da);
  assertSecurityGradeEvidence(evidence.provenance.l1);
  return evidence.transactions;
};

export const replayFees = ({ observation }: CanonicalBlockEvidence) => {
  if (observation.protocolFees === undefined)
    throw new Error("Replay requires the live protocol parameters");
  return observation.protocolFees;
};

export const replayBlockSlot = (evidence: CanonicalBlockEvidence) => {
  const { blockTime } = evidence.observation;
  if (blockTime === undefined)
    throw new Error("Replay requires authenticated state-queue block time");
  return blockSlotFromTime(replayFees(evidence).l1SlotConfig, blockTime);
};
