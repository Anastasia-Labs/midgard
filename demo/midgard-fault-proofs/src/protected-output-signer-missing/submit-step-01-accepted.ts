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
import type { ProtectedOutputSignerMissingContracts } from "./contracts.js";
import {
  classifyProtectedOutputSignerMissingFinding,
  type ProtectedOutputSignerMissingEvidence,
} from "./protected-output-signer-missing.js";
import {
  ProtectedOutputSignerStep01RedeemerSchema,
  ProtectedOutputSignerStep02DatumSchema,
} from "./schemas.js";

export const buildProtectedOutputSignerMissingStep01Accepted = async ({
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
  readonly contracts: ProtectedOutputSignerMissingContracts;
  readonly signer: ResolvedProverSigner;
  readonly evidence: ProtectedOutputSignerMissingEvidence;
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
  classifyProtectedOutputSignerMissingFinding(evidence);
  const nextDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        bound: {
          subject: evidence.subject,
          output_index: evidence.outputIndex,
        },
        witness_set_hash: evidence.witnessSetHashHex,
      },
    } as never,
    ProtectedOutputSignerStep02DatumSchema as never,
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
    spendRedeemerSchema: ProtectedOutputSignerStep01RedeemerSchema,
    wrapInclusionCarriage: (inclusion) => ({
      source: {
        AcceptedSource: { inclusion },
      },
      output_index: evidence.outputIndex,
    }),
    publishedProofChunks,
    referenceScriptUtxo,
    witnessReferenceScripts,
  });
};
