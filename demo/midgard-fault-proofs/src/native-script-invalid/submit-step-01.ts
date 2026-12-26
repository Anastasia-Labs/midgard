import { asDataType } from "@al-ft/midgard-core/lucid-data";
import {
  acceptedVerdictSubject,
  NativeScriptInvalidStep01SpendRedeemerSchema,
  NativeScriptInvalidStep02DatumSchema,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  type LucidEvolution,
  type Network,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  requireLinearFaultInitialDatum,
  requireLinearFaultThreadUtxo,
} from "../linear-fault-family.js";
import {
  buildNativeTxBinding,
  type NativeTxBindingContracts,
} from "../native-tx-binding.js";
import type { PublishedProofChunk } from "../proof-chunk-carriage.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { SubmitStep01TxInclusion } from "../step-support.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import {
  NATIVE_SCRIPT_INVALID_CATEGORY_LABEL,
  type NativeScriptInvalidContracts,
} from "./contracts.js";

type Step02Datum = Data.Static<typeof NativeScriptInvalidStep02DatumSchema>;
const Step02Datum = asDataType<Step02Datum>(
  NativeScriptInvalidStep02DatumSchema,
);

export const buildNativeScriptInvalidStep01 = async ({
  lucid,
  blueprint,
  network,
  contracts,
  categoryId,
  signer,
  threadOutRef,
  stateQueueBlockOutRef,
  txInclusion,
  publishedProofChunks,
  referenceScriptUtxo,
  witnessReferenceScripts,
}: {
  readonly lucid: LucidEvolution;
  readonly blueprint: unknown;
  readonly network: Network;
  readonly contracts: NativeScriptInvalidContracts;
  readonly categoryId: string;
  readonly signer: ResolvedProverSigner;
  readonly threadOutRef: string;
  readonly stateQueueBlockOutRef: string;
  readonly txInclusion: SubmitStep01TxInclusion;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly referenceScriptUtxo: UTxO;
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
}) => {
  const { threadUtxo, threadToken } = await requireLinearFaultThreadUtxo({
    lucid,
    contracts,
    categoryId,
    family: NATIVE_SCRIPT_INVALID_CATEGORY_LABEL,
    stepIndex: 0,
    threadOutRef,
  });
  requireLinearFaultInitialDatum({
    threadUtxo,
    signer,
    family: NATIVE_SCRIPT_INVALID_CATEGORY_LABEL,
  });
  const nextDatum = Data.to(
    {
      fraud_prover: signer.paymentKeyHash,
      data: {
        grammar_checkpoint_hash: "",
        grammar_complete: false,
        script_checkpoint_hash: "",
        subject: acceptedVerdictSubject(txInclusion.nativeTxId),
        bad_tx_id: txInclusion.nativeTxId,
        bad_tx_witness_set_hash: txInclusion.nativeTx.witness_set_hash,
        validity_interval_start:
          txInclusion.nativeTx.body.validity_interval_start,
        validity_interval_end: txInclusion.nativeTx.body.validity_interval_end,
      },
    },
    Step02Datum,
  );
  return await buildNativeTxBinding({
    lucid,
    blueprint,
    network,
    contracts: contracts as unknown as NativeTxBindingContracts,
    signer,
    stepIndex: 0,
    threadUtxo,
    threadToken,
    stateQueueBlockOutRef,
    txInclusion,
    ...(publishedProofChunks === undefined ? {} : { publishedProofChunks }),
    nextDatum,
    spendRedeemerSchema: NativeScriptInvalidStep01SpendRedeemerSchema,
    wrapInclusionCarriage: (inclusion) => ({
      source: {
        AcceptedSource: { inclusion },
      },
    }),
    referenceScriptUtxo,
    witnessReferenceScripts,
  });
};
