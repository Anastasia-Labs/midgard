import {
  type ForcedInclusionTxV1,
  forcedLeafMembershipV1,
  type Header,
  type OutputReference,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
  type RootMembershipProof,
} from "@al-ft/midgard-sdk/core";
import {
  forcedVerdictSubject,
  InputSetUniquenessForcedStep02Datum,
  type InputSetUniquenessForcedStep02State,
  InputSetUniquenessStep01SpendRedeemerSchema,
  InputSetUniquenessStep03DatumSchema,
  PROOF_THREAD_SOURCE_KIND_FORCED,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import type { ResolvedProverSigner } from "../runtime.js";
import { requireInitialStepDatum } from "../step-support.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import {
  INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
  type InputSetUniquenessContracts,
} from "./contracts.js";
import {
  bindForcedDuplicateInput,
  type BoundDuplicateInput,
} from "./wrongful-rejection.js";

export const buildInputSetUniquenessForcedStep01 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  header,
  membership,
  referenceScriptUtxo,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: InputSetUniquenessContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly header: Header;
  readonly membership: RootMembershipProof<
    OutputReference,
    ForcedInclusionTxV1
  >;
  readonly referenceScriptUtxo: UTxO;
}) => {
  const verdict = membership.value.verdict;
  let bound: BoundDuplicateInput | undefined;
  let stepState: InputSetUniquenessForcedStep02State | undefined;
  let nextStepIndex: 1 | 2;
  let nextDatum: string;
  if (verdict === "ForcedTxValid") {
    // Direction A on a forced transaction: route to step-02 with 2-field
    // `[bad_tx_id, source_kind = 1]` matching `InputSetUniqueness.hs`.
    stepState = {
      bad_tx_id: membership.value.tx_id,
      source_kind: PROOF_THREAD_SOURCE_KIND_FORCED,
    };
    nextStepIndex = 1;
    nextDatum = Data.to(
      { fraud_prover: signer.paymentKeyHash, data: stepState },
      InputSetUniquenessForcedStep02Datum,
    );
  } else {
    const subject = forcedVerdictSubject({
      transactionId: membership.value.tx_id,
      sourceKey: membership.key,
      rejectionReason: verdict.ForcedTxInvalid.reason,
    });
    bound = bindForcedDuplicateInput(subject);
    nextStepIndex = 2;
    nextDatum = Data.to(
      { fraud_prover: signer.paymentKeyHash, data: { bound } } as never,
      InputSetUniquenessStep03DatumSchema as never,
    );
  }
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    family: INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
    lucid,
    contracts,
    categoryId,
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  const nextAddress = contracts.steps[nextStepIndex].spendingScriptAddress;
  const outputMatches = computationThreadOutputPredicate({
    address: nextAddress,
    datum: nextDatum,
    unit: threadToken.unit,
  });
  const stepReference = requireLinearFaultReferenceScript({
    family: INPUT_SET_UNIQUENESS_CATEGORY_LABEL,
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    stepIndex: 0,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(
      ctx,
      threadUtxo,
      "input-set-uniqueness forced step-01",
    );
    const inputIndex = requireInputIndex(
      ctx,
      threadUtxo,
      "input-set-uniqueness forced step-01",
    );
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      "input-set-uniqueness forced step-01",
    );
    return Data.to(
      {
        Continue: [
          {
            source: {
              ForcedSource: {
                input_index: inputIndex,
                output_index: outputIndex,
                header,
                membership: forcedLeafMembershipV1(membership),
              },
            },
          },
        ],
      } as never,
      InputSetUniquenessStep01SpendRedeemerSchema as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: "input-set-uniqueness forced step-01",
    nextAddress,
    nextDatum,
    redeemer,
  });
  if (outputIndex === undefined)
    throw new Error("input-set-uniqueness: unresolved layout");
  return Object.freeze({
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
    nextStepIndex,
    bound,
    stepState,
  });
};
