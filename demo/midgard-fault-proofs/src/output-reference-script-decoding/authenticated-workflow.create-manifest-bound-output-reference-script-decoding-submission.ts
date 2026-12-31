import {
  PROOF_THREAD_SOURCE_KIND_ACCEPTED,
  PROOF_THREAD_SOURCE_KIND_FORCED,
} from "@al-ft/midgard-sdk/fraud-proof";

import { buildCommittedFieldShapeInit } from "../committed-field-shape/submit-committed-field-shape-init.js";
import { isPrerequisiteTurn } from "../fault-proof-turn.js";
import { requireScriptDecodeRecordForItem } from "../script-decode/record.js";
import type { ProofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  type ManifestBoundOutputReferenceScriptDecodingConfig,
  type OutputReferenceScriptDecodingRuntimeLoader,
  required,
} from "./authenticated-workflow.create-output-reference-script-decoding-bound-config.js";
import { OUTPUT_REFERENCE_SCRIPT_DECODING_CATEGORY_LABEL } from "./contracts.js";
import { type OutputReferenceScriptDecodingEvidence } from "./output-reference-script-decoding.js";
import { buildOutputReferenceScriptDecodingStep01Accepted } from "./submit-step-01-accepted.js";
import { buildOutputReferenceScriptDecodingStep01Forced } from "./submit-step-01-forced.js";
import { buildOutputReferenceScriptDecodingStep02 } from "./submit-step-02.js";
import { buildOutputReferenceScriptDecodingStep03 } from "./submit-step-03.js";
import { buildOutputReferenceScriptDecodingStep04 } from "./submit-step-04.js";
import { buildOutputReferenceScriptDecodingStep05 } from "./submit-step-05.js";
import { buildOutputReferenceScriptDecodingStep06 } from "./submit-step-06.js";

export const createManifestBoundOutputReferenceScriptDecodingSubmission = ({
  config,
  resolveStage,
  materials,
}: {
  readonly config: ManifestBoundOutputReferenceScriptDecodingConfig;
  readonly resolveStage: OutputReferenceScriptDecodingRuntimeLoader["resolveStage"];
  /** The workflow's view of its proof-materials address, on a workflow. */
  readonly materials?: ProofMaterialsAccess;
}) => ({
  submit: async (
    action:
      | "submitInit"
      | "submitStep01"
      | "submitStep02"
      | "submitOutputScan"
      | "submitReferenceBind"
      | "submitStructuralScan"
      | "submitStep06",
    evidence: OutputReferenceScriptDecodingEvidence,
  ) => {
    if (evidence.subject.transaction_id.length !== 64)
      throw new Error(
        "outputReferenceScriptDecoding evidence transaction id is not canonical",
      );
    const stage = await resolveStage({ action, evidence });
    if (action === "submitInit") {
      const result = await buildCommittedFieldShapeInit({
        lucid: config.lucid,
        blueprint: config.binding.blueprint,
        network: config.binding.network,
        contracts: config.contracts as never,
        category: config.binding.resolvedContracts.category,
        catalogue: config.binding.catalogue,
        signer: config.signer,
        fraudulentBlockOutRef: stage.fraudulentBlockOutRef,
        fraudulentHeaderHash: config.binding.definition.headerHash,
        witnessReferenceScripts: config.referenceScripts.witnesses,
      });
      return {
        transaction: result.transaction,
        stage: "step01" as const,
        txHash: result.transaction.txHash,
        outputReference: `${result.transaction.txHash}#${result.firstStepOutputIndex.toString()}`,
      };
    }
    if (action === "submitStep01") {
      if (evidence.subject.source_kind === PROOF_THREAD_SOURCE_KIND_ACCEPTED) {
        const result = await buildOutputReferenceScriptDecodingStep01Accepted({
          lucid: config.lucid,
          blueprint: config.binding.blueprint,
          network: config.binding.network,
          contracts: config.contracts,
          signer: config.signer,
          finding: evidence,
          threadUtxo: required(stage.threadUtxo, "step01 thread UTxO"),
          threadToken: required(stage.threadToken, "step01 thread token"),
          stateQueueBlockOutRef: required(
            stage.stateQueueBlockOutRef,
            "state-queue block out-ref",
          ),
          txInclusion: required(stage.acceptedInclusion, "accepted inclusion"),
          referenceScriptUtxo: config.referenceScripts.step01,
          witnessReferenceScripts: config.referenceScripts.witnesses,
        });
        return {
          transaction: result.transaction,
          stage: "step02" as const,
          txHash: result.transaction.txHash,
          outputReference: result.nextThreadOutRef,
        };
      }
      if (evidence.subject.source_kind !== PROOF_THREAD_SOURCE_KIND_FORCED)
        throw new Error(
          "outputReferenceScriptDecoding evidence source kind is invalid",
        );
      const result = await buildOutputReferenceScriptDecodingStep01Forced({
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId: config.binding.resolvedContracts.category.categoryId,
        signer: config.signer,
        threadOutRef: required(stage.threadOutRef, "step01 thread out-ref"),
        evidence,
        forcedSource: {
          header: required(stage.forcedHeader, "forced header"),
          membership: required(stage.forcedMembership, "forced membership"),
        },
        referenceScriptUtxo: config.referenceScripts.step01,
      });
      return {
        transaction: result.transaction,
        stage: "step02" as const,
        txHash: result.transaction.txHash,
        outputReference: result.nextThreadOutRef,
      };
    }
    if (action === "submitStep02") {
      const result = await buildOutputReferenceScriptDecodingStep02({
        materials,
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId: config.binding.resolvedContracts.category.categoryId,
        signer: config.signer,
        threadOutRef: required(stage.threadOutRef, "step02 thread out-ref"),
        evidence,
        nativeTxCompactCbor: required(
          stage.nativeTxCompactCbor,
          "native transaction compact CBOR",
        ),
        witnessSetCompactCbor: required(
          stage.witnessSetCompactCbor,
          "witness-set compact CBOR",
        ),
        publishCarriage: true,
        certificateReferenceScriptUtxo:
          config.referenceScripts.fieldPreimageCertificateMint,
        fieldGrammar: config.fieldGrammar,
        referenceScriptUtxo: config.referenceScripts.step02,
      });
      if (isPrerequisiteTurn(result)) return result;
      return {
        transaction: result.transaction,
        stage: result.nextStage,
        txHash: result.transaction.txHash,
        outputReference: result.nextThreadOutRef,
      };
    }
    if (action === "submitOutputScan") {
      const result = await buildOutputReferenceScriptDecodingStep03({
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId: config.binding.resolvedContracts.category.categoryId,
        signer: config.signer,
        threadOutRef: required(stage.threadOutRef, "step03 thread out-ref"),
        evidence,
        referenceScriptUtxo: config.referenceScripts.step03,
      });
      return {
        transaction: result.transaction,
        stage: result.terminal
          ? ("referenceBind" as const)
          : ("outputScan" as const),
        txHash: result.transaction.txHash,
        outputReference: result.nextThreadOutRef,
      };
    }
    if (action === "submitReferenceBind") {
      const scriptDecodeRecordUtxo =
        evidence.outputNonCanonical === true
          ? undefined
          : await requireScriptDecodeRecordForItem({
              lucid: config.lucid,
              deployment: config.scriptDecode,
              item: Buffer.from(evidence.referenceScriptItemHex, "hex"),
              label: OUTPUT_REFERENCE_SCRIPT_DECODING_CATEGORY_LABEL,
            });
      const result = await buildOutputReferenceScriptDecodingStep04({
        materials,
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId: config.binding.resolvedContracts.category.categoryId,
        signer: config.signer,
        threadOutRef: required(
          stage.threadOutRef,
          "reconstruction thread out-ref",
        ),
        evidence,
        ...(scriptDecodeRecordUtxo === undefined
          ? {}
          : { scriptDecodeRecordUtxo }),
        nativeTxCompactCbor: required(
          stage.nativeTxCompactCbor,
          "native transaction compact CBOR",
        ),
        witnessSetCompactCbor: required(
          stage.witnessSetCompactCbor,
          "witness-set compact CBOR",
        ),
        certificateReferenceScriptUtxo:
          config.referenceScripts.fieldPreimageCertificateMint,
        publishCarriage: true,
        fieldGrammar: config.fieldGrammar,
        referenceScriptUtxo: config.referenceScripts.step04,
      });
      if (isPrerequisiteTurn(result)) return result;
      return {
        transaction: result.transaction,
        stage: "scan" as const,
        txHash: result.transaction.txHash,
        outputReference: result.nextThreadOutRef,
      };
    }
    if (action === "submitStructuralScan") {
      const result = await buildOutputReferenceScriptDecodingStep05({
        lucid: config.lucid,
        contracts: config.contracts,
        categoryId: config.binding.resolvedContracts.category.categoryId,
        signer: config.signer,
        threadOutRef: required(stage.threadOutRef, "step05 thread out-ref"),
        evidence,
        referenceScriptUtxo: config.referenceScripts.step05,
      });
      return {
        transaction: result.transaction,
        stage: result.closed ? ("step06" as const) : ("scan" as const),
        txHash: result.transaction.txHash,
        outputReference: result.nextThreadOutRef,
      };
    }
    const result = await buildOutputReferenceScriptDecodingStep06({
      lucid: config.lucid,
      contracts: config.contracts,
      categoryId: config.binding.resolvedContracts.category.categoryId,
      signer: config.signer,
      threadOutRef: required(stage.threadOutRef, "step06 thread out-ref"),
      evidence,
      referenceScriptUtxo: config.referenceScripts.step06,
      witnessReferenceScripts: config.referenceScripts.witnesses,
    });
    return {
      transaction: result.transaction,
      stage: "proven" as const,
      txHash: result.transaction.txHash,
      outputReference: null,
    };
  },
});
