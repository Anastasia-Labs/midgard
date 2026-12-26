import {
  EventKey,
  EventToStepValue,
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
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { completeStep, finishStep, fundStep } from "../step-completion.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { requireReferenceOnlyScriptWitnesses } from "../workflow/transaction-boundary.js";
import type { SpendInputSignerMissingContracts } from "./contracts.js";
import {
  SpendInputSignerStep01PreStateStagedDatumSchema,
  SpendInputSignerStep01PreStateStagedRedeemerSchema,
  SpendInputSignerStep02DatumSchema,
} from "./schemas.js";
import type { SpendInputSignerMissingEvidence } from "./spend-input-signer-missing.js";
import type { SpendInputSignerPreStateSource } from "./submit-step-01-pre-state.js";

const FAMILY = "spend-input-signer-missing";

const fail = (message: string): never => {
  throw new Error(`${FAMILY}: ${message}`);
};

export type SpendInputSignerPreStateStagedState =
  | {
      readonly Pending: Readonly<{
        subject: unknown;
        input_index: bigint;
        witness_set_hash: string;
      }>;
    }
  | {
      readonly StagedEvent: Readonly<{
        subject: unknown;
        input_index: bigint;
        witness_set_hash: string;
        step_index: bigint;
      }>;
    };

/**
 * Arms 1–2 of `spend_input_signer_missing/step_01_pre_state`:
 * - Arm 1 (`StageEvent`): verifies `event_membership` via carried counted
 *   membership (`phas` or `mpf_chunked_verify`) and self-loops on step 01
 *   pre-state with `StagedEventV1`.
 * - Arm 2 (`FinishStep`): verifies `step_membership` via carried counted
 *   membership and advances to `step_02`.
 */
export const buildSpendInputSignerMissingStep01PreStateStaged = async ({
  lucid,
  blueprint,
  network,
  contracts,
  signer,
  threadUtxo,
  threadToken,
  stepReference,
  state,
  evidence,
  preState,
  publishedProofChunks = [],
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly contracts: SpendInputSignerMissingContracts;
  readonly signer: ResolvedProverSigner;
  readonly threadUtxo: UTxO;
  readonly threadToken: Readonly<{ unit: string }>;
  readonly stepReference: UTxO;
  readonly state: SpendInputSignerPreStateStagedState;
  readonly evidence: SpendInputSignerMissingEvidence;
  readonly preState: SpendInputSignerPreStateSource;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  const isStageEvent = "Pending" in state;
  if (!isStageEvent) {
    if (
      state.StagedEvent.step_index !== preState.stepMembership.value.step_index
    )
      fail("staged step index differs from transition step membership");
  }
  const carriage = isStageEvent
    ? prepareCountedMembershipCarriage({
        witness: preState.eventMembership,
        keyBytes: Data.to(preState.eventMembership.key, EventKey),
        valueBytes: Data.to(preState.eventMembership.value, EventToStepValue),
        blueprint,
        network,
        baseReferenceInputs: [stepReference],
        publishedProofChunks,
        witnessReferenceScripts,
        label: `${FAMILY} pre-state event`,
      })
    : prepareCountedMembershipCarriage({
        witness: preState.stepMembership,
        keyBytes: Data.to(preState.stepMembership.key),
        valueBytes: Data.to(preState.stepMembership.value, TransitionStep),
        blueprint,
        network,
        baseReferenceInputs: [stepReference],
        publishedProofChunks,
        witnessReferenceScripts,
        label: `${FAMILY} pre-state step`,
      });
  const nextAddress = isStageEvent
    ? contracts.steps[1].spendingScriptAddress
    : contracts.steps[2].spendingScriptAddress;
  const nextDatum = isStageEvent
    ? Data.to(
        {
          fraud_prover: signer.paymentKeyHash,
          data: {
            StagedEvent: {
              subject: evidence.subject,
              input_index: evidence.inputIndex,
              witness_set_hash: evidence.witnessSetHashHex,
              step_index: preState.eventMembership.value.step_index,
            },
          },
        } as never,
        SpendInputSignerStep01PreStateStagedDatumSchema as never,
      )
    : Data.to(
        {
          fraud_prover: signer.paymentKeyHash,
          data: {
            subject: evidence.subject,
            input_index: evidence.inputIndex,
            prior_root: preState.stepMembership.value.pre_utxos_root,
            witness_set_hash: evidence.witnessSetHashHex,
          },
        } as never,
        SpendInputSignerStep02DatumSchema as never,
      );
  const outputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, `${FAMILY} pre-state staged`);
    const inputIndex = requireInputIndex(ctx, threadUtxo, FAMILY);
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      `${FAMILY} pre-state staged output`,
    );
    const arm = isStageEvent
      ? {
          StageEvent: {
            input_index: inputIndex,
            output_index: outputIndex,
            header: preState.header,
            event_membership: carriage.redeemer(ctx),
          },
        }
      : {
          FinishStep: {
            input_index: inputIndex,
            output_index: outputIndex,
            header: preState.header,
            step_membership: carriage.redeemer(ctx),
          },
        };
    return Data.to(
      { Continue: [arm] } as never,
      SpendInputSignerStep01PreStateStagedRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const funding = await fundStep(lucid, {
    signer,
    excluding: publishedProofChunks.map(({ utxo }) => utxo),
  });
  const base = funding.tx
    .collectFrom([threadUtxo], redeemer)
    .readFrom(carriage.referenceInputs)
    .pay.ToContract(
      nextAddress,
      { kind: "inline", value: nextDatum },
      {
        lovelace: threadUtxo.assets.lovelace ?? 0n,
        [threadToken.unit]: 1n,
      },
    );
  const signed = await completeStep(carriage.attachWithdrawal(base), funding);
  if (outputIndex === undefined)
    return fail("staged pre-state layout unresolved");
  const transaction = finishStep(signed, {
    referenceScriptCandidates: [
      {
        role: `${FAMILY} step-01 pre-state`,
        utxo: stepReference,
        expectedScript: contracts.steps[1].spendingScript,
      },
      ...carriage.referenceScriptCandidates,
    ],
  });
  const hasVerifierRef =
    publishedProofChunks.length > 0
      ? witnessReferenceScripts?.chunkedVerifyWithdraw !== undefined
      : witnessReferenceScripts?.phasMembershipWithdraw !== undefined;
  if (hasVerifierRef) {
    requireReferenceOnlyScriptWitnesses({
      transaction,
      label: `${FAMILY} step-01 pre-state`,
    });
  }
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    stage: isStageEvent ? ("step01PreState" as const) : ("step02" as const),
  };
};
