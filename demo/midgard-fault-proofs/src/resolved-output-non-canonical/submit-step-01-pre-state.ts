import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { requireReferenceOnlyScriptWitnesses } from "../workflow/transaction-boundary.js";
import type { ResolvedOutputPreStateMaterial } from "./authenticated-workflow.resolved-output-non-canonical-config-from-binding.js";
import type { ResolvedOutputNonCanonicalContracts } from "./contracts.js";
import type { ResolvedOutputWorkflowEvidence } from "./resolved-output-non-canonical.js";
import {
  ResolvedOutputStep01PreStateEitherDatumSchema,
  ResolvedOutputStep01PreStateRedeemerSchema,
  ResolvedOutputStep02DatumSchema,
} from "./schemas.js";
import {
  buildResolvedOutputNonCanonicalStep01PreStateFinishStep,
  buildResolvedOutputNonCanonicalStep01PreStateStageEvent,
  RESOLVED_OUTPUT_PRE_STATE_MAX_INLINE_PROOF_BYTES,
  shouldUseStagedResolvedOutputPreState,
} from "./submit-step-01-pre-state.staged.js";

export {
  buildResolvedOutputNonCanonicalStep01PreStateFinishStep,
  buildResolvedOutputNonCanonicalStep01PreStateStageEvent,
  RESOLVED_OUTPUT_PRE_STATE_MAX_INLINE_PROOF_BYTES,
  shouldUseStagedResolvedOutputPreState,
};

const FAMILY = "resolved-output-non-canonical";

const fail = (message: string): never => {
  throw new Error(`${FAMILY}: ${message}`);
};

type PreStateEitherState =
  | {
      readonly PendingInput: {
        readonly subject: unknown;
        readonly source_kind: bigint;
        readonly input_index: bigint;
      };
    }
  | {
      readonly StagedEvent: {
        readonly subject: unknown;
        readonly source_kind: bigint;
        readonly input_index: bigint;
        readonly step_index: bigint;
      };
    };

/**
 * Binds the thread's pending input to the ledger before its own event.
 *
 * Uses Arm 0 (`BindInline`) for small inline proofs; automatically dispatches
 * Arms 1–2 (`StageEvent` -> `StagedEventV1` -> `FinishStep`, supporting
 * `mpf_chunked_verify`) when the thread is already staged, proof chunks are
 * supplied, `forceStaged` is set, or combined inline proof bytes exceed the
 * single-tx budget.
 */
export const buildResolvedOutputNonCanonicalStep01PreState = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  preState,
  publishedEventProofChunks,
  publishedStepProofChunks,
  forceStaged = false,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint?: unknown;
  readonly network?: Network;
  readonly contracts: ResolvedOutputNonCanonicalContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: ResolvedOutputWorkflowEvidence;
  readonly preState: ResolvedOutputPreStateMaterial;
  readonly publishedEventProofChunks?: readonly PublishedProofChunk[];
  readonly publishedStepProofChunks?: readonly PublishedProofChunk[];
  readonly forceStaged?: boolean;
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  const stepIndex = 1;
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: FAMILY,
    stepIndex,
    threadOutRef,
  });
  const eitherState = requireLinearFaultStepState<PreStateEitherState>({
    threadUtxo,
    signer,
    schema: ResolvedOutputStep01PreStateEitherDatumSchema as never,
    family: FAMILY,
    stepIndex,
  });
  if ("StagedEvent" in eitherState) {
    if (blueprint === undefined || network === undefined) {
      return fail("StagedEvent FinishStep requires blueprint and network");
    }
    return await buildResolvedOutputNonCanonicalStep01PreStateFinishStep({
      lucid,
      blueprint,
      network,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      preState,
      publishedStepProofChunks,
      referenceScriptUtxo,
      witnessReferenceScripts,
    });
  }
  const wantsStaged =
    forceStaged ||
    (publishedEventProofChunks !== undefined &&
      publishedEventProofChunks.length > 0) ||
    (publishedStepProofChunks !== undefined &&
      publishedStepProofChunks.length > 0) ||
    shouldUseStagedResolvedOutputPreState(preState);
  if (wantsStaged) {
    if (blueprint === undefined || network === undefined) {
      return fail("staged pre-state binding requires blueprint and network");
    }
    return await buildResolvedOutputNonCanonicalStep01PreStateStageEvent({
      lucid,
      blueprint,
      network,
      contracts,
      categoryId,
      signer,
      threadOutRef,
      evidence,
      preState,
      publishedEventProofChunks,
      referenceScriptUtxo,
      witnessReferenceScripts,
    });
  }
  const state = eitherState.PendingInput;
  if (
    state.source_kind !== BigInt(evidence.coordinate.sourceKind) ||
    state.input_index !== BigInt(evidence.coordinate.inputIndex)
  )
    fail("pending coordinate differs from thread");
  if (
    preState.stepMembership.value.pre_utxos_root !== evidence.resolved.priorRoot
  )
    fail("event pre-state root differs from the evidence");
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  const nextDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        subject: evidence.subject,
        source_kind: BigInt(evidence.coordinate.sourceKind),
        input_index: BigInt(evidence.coordinate.inputIndex),
        prior_root: preState.stepMembership.value.pre_utxos_root,
      },
    } as never,
    ResolvedOutputStep02DatumSchema as never,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[2].spendingScriptAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} pre-state`);
    const inputIndex = requireInputIndex(ctx, threadUtxo, FAMILY);
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${FAMILY} pre-state output`,
    );
    return Data.to(
      {
        Continue: [
          {
            input_index: inputIndex,
            output_index: outputIndex,
            header: preState.header,
            event_membership: preState.eventMembership,
            step_membership: preState.stepMembership,
          },
        ],
      } as never,
      ResolvedOutputStep01PreStateRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[1].spendingScript,
    stepRole: `${FAMILY} step-01 pre-state`,
    nextAddress: contracts.steps[2].spendingScriptAddress,
    nextDatum,
    redeemer,
  });
  requireReferenceOnlyScriptWitnesses({
    transaction,
    label: `${FAMILY} step-01 pre-state`,
  });
  if (outputIndex === undefined) fail("pre-state layout unresolved");
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex!.toString()}`,
    staged: false as const,
  };
};
