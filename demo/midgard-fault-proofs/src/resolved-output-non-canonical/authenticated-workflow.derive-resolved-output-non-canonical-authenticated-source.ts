import { deriveMidgardNativeTxFaultEvidenceMaterial } from "@al-ft/midgard-core";
import { deriveMidgardForcedTxFaultEvidenceMaterial } from "@al-ft/midgard-core/codec/forced";
import {
  type FraudProofCatalogueCategoryName,
  RejectionReasonSchema,
} from "@al-ft/midgard-sdk/core";
import {
  encodeProofThreadForcedSourceKey,
  PROOF_THREAD_SOURCE_KIND_ACCEPTED,
  PROOF_THREAD_SOURCE_KIND_FORCED,
} from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import { type CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { requireLinearFaultThreadUtxo } from "../linear-fault-family.js";
import {
  buildTrieView,
  decodeTransactionMaterial,
  requireProof,
  transactionSourceTrieItem,
} from "../prepare-double-spend.resolve-double-spend-pair.js";
import { parseSubmitStep01TxInclusion } from "../step-support.js";
import {
  buildEventToStepMembershipProof,
  buildForcedTransactionLeafMembershipProof,
  buildIndexedTraceProof,
} from "../transition-trace/witnesses.build-source-membership-proof.js";
import { type FraudProofFamilyL1ObservationPort } from "../workflow/family-l1-observation.js";
import {
  type LoadManifestBoundResolvedOutputNonCanonicalConfig,
  type ManifestBoundResolvedOutputNonCanonicalConfig,
  type ResolvedOutputNonCanonicalAuthenticatedSource,
  type ResolvedOutputNonCanonicalStage,
  type ResolvedOutputPreStateMaterial,
} from "./authenticated-workflow.resolved-output-non-canonical-config-from-binding.js";
import {
  resolvedOutputEventStep,
  resolvedOutputSubjectEventKey,
  type ResolvedOutputWorkflowEvidence,
} from "./resolved-output-non-canonical.js";
import { type ResolvedOutputStage } from "./workflow.js";

/** Openings of the subject's event and the transition step that applies it,
 * which bind the thread's input to the ledger before that event. */
const deriveResolvedOutputPreState = async (
  block: CanonicalBlockEvidence,
  evidence: ResolvedOutputWorkflowEvidence,
): Promise<ResolvedOutputPreStateMaterial> => {
  const eventKey = resolvedOutputSubjectEventKey(block, evidence.subject);
  const step = resolvedOutputEventStep(block, eventKey);
  return {
    header: block.header,
    eventMembership: await buildEventToStepMembershipProof({
      reconstruction: block.reconstruction,
      eventKey,
    }),
    stepMembership: await buildIndexedTraceProof({
      reconstruction: block.reconstruction,
      stepIndex: step.step_index,
    }),
  };
};

/** Rebuilds all accepted/forced submitter material from the authenticated block. */
export const deriveResolvedOutputNonCanonicalAuthenticatedSource = async ({
  block,
  evidence,
}: {
  readonly block: CanonicalBlockEvidence;
  readonly evidence: ResolvedOutputWorkflowEvidence;
}): Promise<ResolvedOutputNonCanonicalAuthenticatedSource> => {
  if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_ACCEPTED) {
    const decoded = await Promise.all(
      block.transactions.map(decodeTransactionMaterial),
    );
    const selected = decoded.find(
      ({ nodeTxId }) => nodeTxId === evidence.subject.transaction_id,
    );
    if (selected === undefined) {
      throw new Error(
        "resolvedOutputNonCanonical accepted subject disappeared from retained DA",
      );
    }
    const preState = await deriveResolvedOutputPreState(block, evidence);
    const trie = await buildTrieView(decoded.map(transactionSourceTrieItem));
    if (
      trie.root !== block.reconstruction.rootData.transactions.phasRoot ||
      trie.root !== block.inclusionRootAuthentication.sourceValuePhasRoot
    ) {
      throw new Error(
        "resolvedOutputNonCanonical accepted source trie differs from authenticated reconstruction",
      );
    }
    const material = deriveMidgardNativeTxFaultEvidenceMaterial(
      Buffer.from(selected.txCbor, "hex"),
    );
    return Object.freeze({
      nativeTxCompactCbor: material.proofSource.compactCbor.toString("hex"),
      witnessSetCompactCbor:
        material.proofSource.witnessSetCompactCbor.toString("hex"),
      acceptedInclusion: parseSubmitStep01TxInclusion({
        nativeTxId: selected.nodeTxId,
        nativeTx: selected.nativeTxCompact,
        nativeTxCompactCbor: selected.nativeCompactCbor,
        l2TransactionSourceCbor: selected.l2TransactionSourceCbor,
        transactionsPhasRoot: trie.root,
        txMembershipProofCbor: await requireProof(
          trie,
          Buffer.from(selected.nodeTxId, "hex"),
          "resolvedOutputNonCanonical accepted transaction",
        ),
      }),
      preState,
    });
  }
  const forced = block.reconstruction.forcedTransactions.find(
    ({ key, value }) =>
      value.tx_id === evidence.subject.transaction_id &&
      encodeProofThreadForcedSourceKey(key).toString("hex") ===
        evidence.subject.source_key,
  );
  if (forced === undefined || forced.value.verdict === "ForcedTxValid") {
    throw new Error(
      "resolvedOutputNonCanonical forced subject disappeared from retained DA",
    );
  }
  const reason = forced.value.verdict.ForcedTxInvalid.reason;
  if (
    evidence.subject.rejection_reason === null ||
    Data.to(reason as never, RejectionReasonSchema as never) !==
      Data.to(
        evidence.subject.rejection_reason as never,
        RejectionReasonSchema as never,
      )
  ) {
    throw new Error(
      "resolvedOutputNonCanonical forced reason differs from authenticated source",
    );
  }
  const material = deriveMidgardForcedTxFaultEvidenceMaterial(
    forced.fullTransactionCbor,
  );
  if (
    material.proofSource.compactCbor.toString("hex") !==
      forced.value.submitted_source.compact_cbor ||
    material.proofSource.witnessSetCompactCbor.toString("hex") !==
      forced.value.submitted_source.witness_set_compact_cbor ||
    material.proofSource.fieldPreimageLengthsCbor.toString("hex") !==
      forced.value.submitted_source.field_preimage_lengths_cbor
  ) {
    throw new Error(
      "resolvedOutputNonCanonical forced source material differs from authenticated leaf",
    );
  }
  const preState = await deriveResolvedOutputPreState(block, evidence);
  const eventKey = {
    ForcedTransactionEventKey: { tx_order_id: forced.key },
  } as const;
  return Object.freeze({
    nativeTxCompactCbor: material.proofSource.compactCbor.toString("hex"),
    witnessSetCompactCbor:
      material.proofSource.witnessSetCompactCbor.toString("hex"),
    forcedHeader: block.header,
    forcedMembership: await buildForcedTransactionLeafMembershipProof({
      reconstruction: block.reconstruction,
      eventKey,
    }),
    forcedDirection: 1n,
    preState,
  });
};

/** Complete replay member: scans every accepted field-2 output and exact forced reason. */
export type ResolvedOutputNonCanonicalRuntimeLoader = Readonly<{
  config: LoadManifestBoundResolvedOutputNonCanonicalConfig;
  observe: (identity: string) => Promise<ResolvedOutputStage>;
  resolveStage: (input: {
    readonly action:
      | "submitInit"
      | "submitStep01"
      | "submitStep01PreState"
      | "submitStep02"
      | "submitStep03"
      | "submitReconstruction"
      | "submitStep04Datum"
      | "submitStep05"
      | "removeDescendants"
      | "cancel";
    readonly evidence: ResolvedOutputWorkflowEvidence;
  }) => Promise<ResolvedOutputNonCanonicalStage>;
}>;

export const createResolvedOutputNonCanonicalRawL1StageResolver =
  ({
    config,
    l1,
    source,
  }: {
    readonly config: ManifestBoundResolvedOutputNonCanonicalConfig;
    readonly l1: FraudProofFamilyL1ObservationPort<FraudProofCatalogueCategoryName>;
    readonly source: ResolvedOutputNonCanonicalAuthenticatedSource;
  }): ResolvedOutputNonCanonicalRuntimeLoader["resolveStage"] =>
  async ({ action, evidence }) => {
    const observed = await l1.observe({
      headerHash: config.binding.definition.headerHash,
    });
    const stage = observed.stage;
    if (action === "submitInit") {
      if (stage.kind !== "not_started") {
        throw new Error(
          "resolvedOutputNonCanonical init requires raw-L1 not_started",
        );
      }
      return { fraudulentBlockOutRef: stage.stateQueueBlockOutRef };
    }
    if (action === "removeDescendants") {
      if (stage.kind !== "proof_token") {
        throw new Error(
          "resolvedOutputNonCanonical removal requires raw-L1 proof token",
        );
      }
      return { fraudulentBlockOutRef: stage.stateQueueBlockOutRef };
    }
    const expectedStep = {
      submitStep01: 1,
      submitStep01PreState: 2,
      submitStep02: 3,
      submitStep03: 4,
      submitReconstruction: 5,
      submitStep04Datum: 6,
      submitStep05: 7,
      cancel: 7,
    }[action];
    if (stage.kind !== "step" || stage.step !== expectedStep) {
      throw new Error(
        `resolvedOutputNonCanonical ${action} differs from authenticated raw-L1 stage`,
      );
    }
    const common = {
      fraudulentBlockOutRef: stage.stateQueueBlockOutRef,
      threadOutRef: stage.threadOutRef,
      nativeTxCompactCbor: source.nativeTxCompactCbor,
      witnessSetCompactCbor: source.witnessSetCompactCbor,
    };
    if (action === "submitStep01PreState")
      return {
        ...common,
        preState: required(source.preState, "event pre-state material"),
      };
    if (action !== "submitStep01") return common;
    if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_FORCED) {
      return {
        ...common,
        forcedHeader: required(
          source.forcedHeader,
          "authenticated forced header",
        ),
        forcedMembership: required(
          source.forcedMembership,
          "authenticated forced membership",
        ),
        forcedDirection: required(
          source.forcedDirection,
          "authenticated forced direction",
        ),
      };
    }
    const thread = await requireLinearFaultThreadUtxo({
      lucid: config.lucid,
      contracts: config.contracts,
      categoryId: config.binding.resolvedContracts.category.categoryId,
      family: "resolved-output-non-canonical",
      stepIndex: 0,
      threadOutRef: stage.threadOutRef,
    });
    return {
      ...common,
      threadUtxo: thread.threadUtxo,
      threadToken: thread.threadToken,
      stateQueueBlockOutRef: stage.stateQueueBlockOutRef,
      acceptedInclusion: required(
        source.acceptedInclusion,
        "authenticated accepted inclusion",
      ),
    };
  };

export const required = <T>(value: T | undefined, label: string): T => {
  if (value === undefined)
    throw new Error(`resolvedOutputNonCanonical missing ${label}`);
  return value;
};
