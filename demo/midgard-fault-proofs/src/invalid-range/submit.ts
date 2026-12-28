import {
  forcedLeafMembershipV1,
  type ForcedTransactionSourceMembershipProof,
  HUB_ORACLE_ASSET_NAME,
  readProtocolSlotConfig,
  requireInputIndex,
  requireOwnSpendPurpose,
  requireReferenceInputIndex,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  InvalidRangeStep01SpendRedeemer,
  InvalidRangeStep02Datum,
  InvalidRangeStep02SpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type LucidEvolution,
  toUnit,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultReferenceScript,
  requireLinearFaultStepState,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import { buildLinearFaultFinalize } from "../linear-fault-finalize.js";
import { buildLinearFaultContinue } from "../linear-fault-submit.js";
import {
  fetchUtxoByOutRef,
  parseOutRef,
  type ResolvedProverSigner,
} from "../runtime.js";
import { requireInitialStepDatum } from "../step-support.js";
import { computationThreadOutputPredicate } from "../tx-layout.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { InvalidRangeContracts } from "./contracts.js";
import {
  type InvalidRangeEvidence,
  invalidRangeEvidenceCloses,
} from "./family.js";

export const buildInvalidRangeStep01Forced = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  stateQueueBlockOutRef,
  forcedSource,
  referenceScriptUtxo,
}: {
  lucid: LucidEvolution;
  contracts: InvalidRangeContracts;
  categoryId: string;
  signer: ResolvedProverSigner;
  threadOutRef: string;
  evidence: InvalidRangeEvidence;
  stateQueueBlockOutRef: string;
  forcedSource: Readonly<Record<string, unknown>>;
  referenceScriptUtxo: UTxO;
}) => {
  if (evidence.subject.direction !== 1n)
    throw new Error("invalidRange: forced direction changed");
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: "invalid-range",
    stepIndex: 0,
    threadOutRef,
  });
  requireInitialStepDatum({ threadUtxo, signer });
  signer.selectWallet(lucid);
  const stepReference = requireLinearFaultReferenceScript({
    utxo: referenceScriptUtxo,
    expectedScriptHash: contracts.steps[0].spendingScriptHash,
    family: "invalid-range",
    stepIndex: 0,
  });
  const [hub, node, params] = await Promise.all([
    lucid.utxoByUnit(
      toUnit(contracts.hubOraclePolicyId, HUB_ORACLE_ASSET_NAME),
    ),
    fetchUtxoByOutRef({
      lucid,
      outRef: parseOutRef(stateQueueBlockOutRef, "--state-queue-block-out-ref"),
      label: "state-queue block UTxO",
    }),
    readProtocolSlotConfig(lucid, contracts.protocolParamsPolicyId),
  ]);
  const datum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        subject: evidence.subject,
        block_slot: evidence.blockSlot,
        bad_tx_normalized_validity_range: evidence.normalizedRange,
      },
    } as never,
    InvalidRangeStep02Datum as never,
  );
  const outputMatches = computationThreadOutputPredicate({
    address: contracts.steps[1].spendingScriptAddress,
    datum,
    unit: threadToken.unit,
  });
  let outputIndex: bigint | undefined;
  const redeemer = ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "invalid-range forced step-01");
    outputIndex = requireUniqueOutputIndex(
      ctx.outputs,
      outputMatches,
      "invalid-range forced output",
    );
    return Data.to(
      {
        Continue: [
          {
            source: {
              ForcedSource: {
                hub_ref_input_index: requireReferenceInputIndex(
                  ctx,
                  hub,
                  "invalid range hub",
                ),
                state_queue_node_ref_input_index: requireReferenceInputIndex(
                  ctx,
                  node,
                  "invalid range block",
                ),
                membership: forcedLeafMembershipV1(
                  forcedSource.membership as ForcedTransactionSourceMembershipProof,
                ),
                input_index: requireInputIndex(
                  ctx,
                  threadUtxo,
                  "invalid-range",
                ),
                output_index: outputIndex,
              },
            },
          },
        ],
      } as never,
      InvalidRangeStep01SpendRedeemer as never,
    );
  }) satisfies BuildTxWithRedeemer;
  const transaction = await buildLinearFaultContinue({
    lucid,
    signer,
    threadUtxo,
    threadUnit: threadToken.unit,
    stepReference,
    stepScript: contracts.steps[0].spendingScript,
    stepRole: "invalid-range step-01 forced",
    extraReferenceInputs: [hub, node, params.utxo],
    nextAddress: contracts.steps[1].spendingScriptAddress,
    nextDatum: datum,
    redeemer,
  });
  if (outputIndex === undefined)
    throw new Error("invalidRange: layout unresolved");
  return {
    transaction,
    nextThreadOutRef: `${transaction.txHash}#${outputIndex.toString()}`,
  };
};

export const buildInvalidRangeStep02V1 = async ({
  lucid,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  evidence,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  lucid: LucidEvolution;
  contracts: InvalidRangeContracts;
  categoryId: string;
  signer: ResolvedProverSigner;
  threadOutRef: string;
  evidence: InvalidRangeEvidence;
  referenceScriptUtxo: UTxO;
  witnessReferenceScripts: FaultProofWitnessReferenceScripts;
}) => {
  if (!invalidRangeEvidenceCloses(evidence))
    throw new Error("invalidRange: terminal evidence is honest");
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: "invalid-range",
    stepIndex: 1,
    threadOutRef,
  });
  const state = requireLinearFaultStepState<{
    subject: { transaction_id: string };
  }>({
    threadUtxo,
    signer,
    schema: InvalidRangeStep02Datum as never,
    family: "invalid-range",
    stepIndex: 1,
  });
  if (state.subject.transaction_id !== evidence.subject.transaction_id)
    throw new Error("invalidRange: bound transaction changed");
  return await buildLinearFaultFinalize({
    lucid,
    family: "invalid-range",
    stepIndex: 1,
    step: contracts.steps[1],
    computationThread: contracts.computationThread,
    fraudProof: contracts.fraudProof,
    signer,
    threadUtxo,
    threadToken,
    spendRedeemerSchema: InvalidRangeStep02SpendRedeemer as never,
    buildFamilyArgs: ({
      inputIndex,
      outputIndex,
      fraudProofMintRedeemerIndex,
    }) => ({
      input_index: inputIndex,
      output_index: outputIndex,
      fraud_proof_mint_redeemer_index: fraudProofMintRedeemerIndex,
    }),
    referenceScriptUtxo,
    carriageUtxos: [],
    witnessReferenceScripts,
  });
};
