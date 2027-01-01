import {
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import { buildNativeTxBinding } from "../native-tx-binding.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import type { SpendInputSignerMissingContracts } from "./contracts.js";
import {
  SpendInputSignerStep01PreStateDatumSchema,
  SpendInputSignerStep01RedeemerSchema,
} from "./schemas.js";
import {
  classifySpendInputSignerMissingFinding,
  type SpendInputSignerMissingEvidence,
} from "./spend-input-signer-missing.js";

export const buildSpendInputSignerMissingStep01Accepted = async ({
  lucid,
  blueprint,
  network,
  contracts,
  signer,
  evidence,
  threadUtxo,
  threadToken,
  stateQueueBlockOutRef,
  txInclusion,
  publishedProofChunks = [],
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly contracts: SpendInputSignerMissingContracts;
  readonly signer: ResolvedProverSigner;
  readonly evidence: SpendInputSignerMissingEvidence;
  readonly threadUtxo: UTxO;
  readonly threadToken: {
    readonly unit: string;
    readonly fraudulentHeaderHash: string;
  };
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitStep01TxInclusion;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  classifySpendInputSignerMissingFinding(evidence);
  const nextDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        subject: evidence.subject,
        input_index: evidence.inputIndex,
        witness_set_hash: evidence.witnessSetHashHex,
      },
    } as never,
    SpendInputSignerStep01PreStateDatumSchema as never,
  );
  return await buildNativeTxBinding({
    lucid,
    blueprint,
    network,
    contracts,
    signer,
    stepIndex: 0,
    threadUtxo,
    threadToken,
    stateQueueBlockOutRef,
    txInclusion,
    nextDatum,
    spendRedeemerSchema: SpendInputSignerStep01RedeemerSchema,
    wrapInclusionCarriage: (inclusion) => ({
      source: {
        AcceptedSource: { inclusion },
      },
      input_index: evidence.inputIndex,
    }),
    publishedProofChunks,
    referenceScriptUtxo,
    witnessReferenceScripts,
  });
};
