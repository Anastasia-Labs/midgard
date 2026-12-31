import {
  EventKey,
  EventToStepValue,
  Proof,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
  TransitionStep,
} from "@al-ft/midgard-sdk/core";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import { prepareCountedMembershipCarriage } from "../input-existence/count-carriage.js";
import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { requireReferenceOnlyScriptWitnesses } from "../workflow/transaction-boundary.js";
import type { ResolvedOutputPreStateMaterial } from "./authenticated-workflow.resolved-output-non-canonical-config-from-binding.js";
import type { ResolvedOutputNonCanonicalContracts } from "./contracts.js";
import type { ResolvedOutputWorkflowEvidence } from "./resolved-output-non-canonical.js";
import {
  ResolvedOutputStep01PreStateEitherDatumSchema,
  ResolvedOutputStep01PreStateStagedRedeemerSchema,
  ResolvedOutputStep02DatumSchema,
} from "./schemas.js";

export const FAMILY = "resolved-output-non-canonical";

/** Combined inline MPF proof threshold above which `step_01_pre_state` splits into Arms 1–2. */
export const RESOLVED_OUTPUT_PRE_STATE_MAX_INLINE_PROOF_BYTES = 6_000;

export const fail = (message: string): never => {
  throw new Error(`${FAMILY}: ${message}`);
};

export const shouldUseStagedResolvedOutputPreState = (
  preState: ResolvedOutputPreStateMaterial,
): boolean => {
  const eventBytes = Data.to(preState.eventMembership.proof, Proof).length / 2;
  const stepBytes = Data.to(preState.stepMembership.proof, Proof).length / 2;
  return (
    eventBytes + stepBytes > RESOLVED_OUTPUT_PRE_STATE_MAX_INLINE_PROOF_BYTES
  );
};

export type PreStateEitherState =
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
 * Arm 1 (`StageEvent`): verifies `event_to_step` via direct `phas` or
 * `mpf_chunked_verify` and self-loops `step_01_pre_state` into
 * `StagedEventV1 = Constr 1 [subject, source_kind, input_index, step_index]`.
 */
export const buildResolvedOutputNonCanonicalStep01PreStateStageEvent = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  preState,
  publishedEventProofChunks = [],
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly contracts: ResolvedOutputNonCanonicalContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: ResolvedOutputWorkflowEvidence;
  readonly preState: ResolvedOutputPreStateMaterial;
  readonly publishedEventProofChunks?: readonly PublishedProofChunk[];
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
  const state = requireLinearFaultStepState<PreStateEitherState>({
    threadUtxo,
    signer,
    schema: ResolvedOutputStep01PreStateEitherDatumSchema as never,
    family: FAMILY,
    stepIndex,
  });
  if (!("PendingInput" in state)) {
    return fail("StageEvent requires PendingInput state");
  }
  if (
    state.PendingInput.source_kind !== BigInt(evidence.coordinate.sourceKind) ||
    state.PendingInput.input_index !== BigInt(evidence.coordinate.inputIndex)
  ) {
    fail("pending coordinate differs from thread");
  }
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  const eventCarriage = prepareCountedMembershipCarriage({
    witness: preState.eventMembership,
    keyBytes: Data.to(preState.eventMembership.key, EventKey),
    valueBytes: Data.to(preState.eventMembership.value, EventToStepValue),
    blueprint,
    network,
    baseReferenceInputs: [stepReference],
    publishedProofChunks: publishedEventProofChunks,
    witnessReferenceScripts,
    label: `${FAMILY} step-01 pre-state event`,
  });
  const nextDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        StagedEvent: {
          subject: evidence.subject,
          source_kind: BigInt(evidence.coordinate.sourceKind),
          input_index: BigInt(evidence.coordinate.inputIndex),
          step_index: preState.eventMembership.value.step_index,
        },
      },
    } as never,
    ResolvedOutputStep01PreStateEitherDatumSchema as never,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} pre-state StageEvent`);
    const inputIndex = requireInputIndex(ctx, threadUtxo, FAMILY);
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${FAMILY} pre-state StageEvent output`,
    );
    return Data.to(
      {
        Continue: [
          {
            StageEvent: {
              input_index: inputIndex,
              output_index: outputIndex,
              header: preState.header,
              event_membership: eventCarriage.redeemer(ctx),
            },
          },
        ],
      } as never,
      ResolvedOutputStep01PreStateStagedRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const funding = await fundStep(lucid, {
    signer,
    excluding: publishedEventProofChunks.map(({ utxo }) => utxo),
  });
  const signed = await completeStep(
    eventCarriage.attachWithdrawal(
      funding.tx
        .collectFrom([threadUtxo], redeemer)
        .readFrom(eventCarriage.referenceInputs)
        .pay.ToContract(
          contracts.steps[1].spendingScriptAddress,
          { kind: "inline", value: nextDatum },
          {
            lovelace: threadUtxo.assets.lovelace ?? 0n,
            [threadToken.unit]: 1n,
          },
        ),
    ),
    funding,
  );
  if (outputIndex === undefined) {
    return fail("pre-state StageEvent layout unresolved");
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: `${FAMILY} step-01 pre-state`,
        utxo: stepReference,
        expectedScript: contracts.steps[1].spendingScript,
      },
      ...eventCarriage.referenceScriptCandidates,
    ],
  });
  requireReferenceOnlyScriptWitnesses({
    transaction,
    label: `${FAMILY} step-01 pre-state StageEvent`,
  });
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    staged: true as const,
  };
};

/**
 * Arm 2 (`FinishStep`): spends `StagedEventV1`, verifies `transition_trace`
 * via direct `phas` or `mpf_chunked_verify`, and writes `BoundInputV1` to
 * `step_02`.
 */
export const buildResolvedOutputNonCanonicalStep01PreStateFinishStep = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  preState,
  publishedStepProofChunks = [],
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly contracts: ResolvedOutputNonCanonicalContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: ResolvedOutputWorkflowEvidence;
  readonly preState: ResolvedOutputPreStateMaterial;
  readonly publishedStepProofChunks?: readonly PublishedProofChunk[];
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
  const state = requireLinearFaultStepState<PreStateEitherState>({
    threadUtxo,
    signer,
    schema: ResolvedOutputStep01PreStateEitherDatumSchema as never,
    family: FAMILY,
    stepIndex,
  });
  if (!("StagedEvent" in state)) {
    return fail("FinishStep requires StagedEvent state");
  }
  if (
    state.StagedEvent.source_kind !== BigInt(evidence.coordinate.sourceKind) ||
    state.StagedEvent.input_index !== BigInt(evidence.coordinate.inputIndex)
  ) {
    fail("staged coordinate differs from thread");
  }
  if (
    state.StagedEvent.step_index !== preState.stepMembership.value.step_index
  ) {
    fail("staged step_index differs from transition membership");
  }
  if (
    preState.stepMembership.value.pre_utxos_root !== evidence.resolved.priorRoot
  ) {
    fail("event pre-state root differs from the evidence");
  }
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  const stepCarriage = prepareCountedMembershipCarriage({
    witness: preState.stepMembership,
    keyBytes: Data.to(preState.stepMembership.key),
    valueBytes: Data.to(preState.stepMembership.value, TransitionStep),
    blueprint,
    network,
    baseReferenceInputs: [stepReference],
    publishedProofChunks: publishedStepProofChunks,
    witnessReferenceScripts,
    label: `${FAMILY} step-01 pre-state transition`,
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
    requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} pre-state FinishStep`);
    const inputIndex = requireInputIndex(ctx, threadUtxo, FAMILY);
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${FAMILY} pre-state FinishStep output`,
    );
    return Data.to(
      {
        Continue: [
          {
            FinishStep: {
              input_index: inputIndex,
              output_index: outputIndex,
              header: preState.header,
              step_membership: stepCarriage.redeemer(ctx),
            },
          },
        ],
      } as never,
      ResolvedOutputStep01PreStateStagedRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const funding = await fundStep(lucid, {
    signer,
    excluding: publishedStepProofChunks.map(({ utxo }) => utxo),
  });
  const signed = await completeStep(
    stepCarriage.attachWithdrawal(
      funding.tx
        .collectFrom([threadUtxo], redeemer)
        .readFrom(stepCarriage.referenceInputs)
        .pay.ToContract(
          contracts.steps[2].spendingScriptAddress,
          { kind: "inline", value: nextDatum },
          {
            lovelace: threadUtxo.assets.lovelace ?? 0n,
            [threadToken.unit]: 1n,
          },
        ),
    ),
    funding,
  );
  if (outputIndex === undefined) {
    return fail("pre-state FinishStep layout unresolved");
  }
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: `${FAMILY} step-01 pre-state`,
        utxo: stepReference,
        expectedScript: contracts.steps[1].spendingScript,
      },
      ...stepCarriage.referenceScriptCandidates,
    ],
  });
  requireReferenceOnlyScriptWitnesses({
    transaction,
    label: `${FAMILY} step-01 pre-state FinishStep`,
  });
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    staged: false as const,
  };
};
