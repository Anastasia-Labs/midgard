import {
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import { requireReferenceOnlyScriptWitnesses } from "../workflow/transaction-boundary.js";
import type { ResolvedOutputPreStateMaterial } from "./authenticated-workflow.resolved-output-non-canonical-config-from-binding.js";
import type { ResolvedOutputNonCanonicalContracts } from "./contracts.js";
import type { ResolvedOutputWorkflowEvidence } from "./resolved-output-non-canonical.js";
import {
  ResolvedOutputStep01PreStateDatumSchema,
  ResolvedOutputStep01PreStateRedeemerSchema,
  ResolvedOutputStep02DatumSchema,
} from "./schemas.js";

const FAMILY = "resolved-output-non-canonical";

const fail = (message: string): never => {
  throw new Error(`${FAMILY}: ${message}`);
};

/** Binds the thread's pending input to the ledger before its own event. */
export const buildResolvedOutputNonCanonicalStep01PreState = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  preState,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: ResolvedOutputNonCanonicalContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly evidence: ResolvedOutputWorkflowEvidence;
  readonly preState: ResolvedOutputPreStateMaterial;
  readonly referenceScriptUtxo: UTxO;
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
  const state = requireLinearFaultStepState<{
    subject: unknown;
    source_kind: bigint;
    input_index: bigint;
  }>({
    threadUtxo,
    signer,
    schema: ResolvedOutputStep01PreStateDatumSchema as never,
    family: FAMILY,
    stepIndex,
  });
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
  };
};
