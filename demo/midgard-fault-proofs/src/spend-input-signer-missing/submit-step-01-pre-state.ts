import {
  type EventToStepMembershipProof,
  type Header,
  type IndexedTraceProof,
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
import type { SpendInputSignerMissingContracts } from "./contracts.js";
import {
  SpendInputSignerStep01PreStateRedeemerSchema,
  SpendInputSignerStep01PreStateStagedDatumSchema,
  SpendInputSignerStep02DatumSchema,
} from "./schemas.js";
import type { SpendInputSignerMissingEvidence } from "./spend-input-signer-missing.js";
import {
  buildSpendInputSignerMissingStep01PreStateStaged,
  type SpendInputSignerPreStateStagedState,
} from "./submit-step-01-pre-state.staged.js";

export type { SpendInputSignerPreStateStagedState } from "./submit-step-01-pre-state.staged.js";

const FAMILY = "spend-input-signer-missing";

const fail = (message: string): never => {
  throw new Error(`${FAMILY}: ${message}`);
};

/** The subject event's openings under the challenged header: its
 * event-to-step entry and the transition step that applies it. */
export type SpendInputSignerPreStateSource = Readonly<{
  header: Header;
  eventMembership: EventToStepMembershipProof;
  stepMembership: IndexedTraceProof;
}>;

/** Binds the thread's pending spend input to the ledger before its own
 * event. Supports Arm 0 (1-hop inline fast path) and Arms 1–2 (`StageEvent` ->
 * `FinishStep` self-loop with carried counted membership). */
export const buildSpendInputSignerMissingStep01PreState = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  preState,
  referenceScriptUtxo,
  publishedProofChunks = [],
  staged = false,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint?: unknown;
  readonly network?: Network;
  readonly contracts: SpendInputSignerMissingContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: SpendInputSignerMissingEvidence;
  readonly preState: SpendInputSignerPreStateSource;
  readonly referenceScriptUtxo: UTxO;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  /** Force Arm 1 (`StageEvent`) from `Pending` even without published chunks. */
  readonly staged?: boolean;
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
  const state =
    requireLinearFaultStepState<SpendInputSignerPreStateStagedState>({
      threadUtxo,
      signer,
      schema: SpendInputSignerStep01PreStateStagedDatumSchema as never,
      family: FAMILY,
      stepIndex,
    });
  const inner = "Pending" in state ? state.Pending : state.StagedEvent;
  if (
    inner.input_index !== evidence.inputIndex ||
    inner.witness_set_hash !== evidence.witnessSetHashHex
  )
    fail("pending spend coordinate differs from thread");
  if (preState.stepMembership.value.pre_utxos_root !== evidence.priorRoot)
    fail("event pre-state root differs from the evidence");
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[1].spendingScriptHash,
    family: FAMILY,
    stepIndex,
  });
  if ("StagedEvent" in state || staged || publishedProofChunks.length > 0) {
    if (blueprint === undefined || network === undefined)
      return fail("staged step-01 pre-state requires blueprint and network");
    return await buildSpendInputSignerMissingStep01PreStateStaged({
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
      publishedProofChunks,
      witnessReferenceScripts,
    });
  }
  signer.selectWallet(lucid);
  const nextDatum = Data.to(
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
      SpendInputSignerStep01PreStateRedeemerSchema as never,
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
  if (outputIndex === undefined) return fail("pre-state layout unresolved");
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    stage: "step02" as const,
  };
};
