import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";

import { planFaultProofFieldOpening } from "../field-opening.plan-fault-proof-field-opening.js";
import { fetchUtxoByOutRef, parseOutRef } from "../runtime.js";
import { buildInit } from "../submit-init.submit-init.js";
import type { FaultProofWitnessReferenceScripts } from "../witness-reference-scripts.js";
import { type CursorFamilyTransactionPort } from "../workflow/cursor-family-adapter.admit-reference-scripts.js";
import {
  captureCursorRemoval,
  cursorFamilyActionInput,
  cursorStringField,
} from "../workflow/cursor-family-runtime.js";
import { type FieldCarriageRequirement } from "../workflow/field-carriage-prerequisite.js";
import type { WorkflowJsonObject } from "../workflow/identity.js";
import { type FraudProofWorkflowAction } from "../workflow/orchestrator.js";
import { findCarriage } from "../workflow/own-outputs.js";
import { proofMaterialsAccess } from "../workflow/proof-materials-view.js";
import {
  createChunkedRawDatumPreimageRequirement,
  createStructuredDataPreimageRequirement,
} from "../workflow/raw-datum-preimage.js";
import { workflowStepTransaction } from "../workflow/step-transaction.js";
import { transitionTracePhaseField } from "./phases.js";
import {
  transitionTraceProofChunks,
  transitionTraceRouteProofNeedsCarriage,
} from "./proof-carriage.js";
import {
  readTransitionProof,
  transitionL2Replay,
  transitionProofCbor,
  transitionReplayedTransaction,
} from "./proof-material.js";
import {
  computeYieldStructuredCommitment,
  isStructuredTransitionThreadDatum,
  transitionTraceProofNeedsStructuredCarriage,
} from "./structured-carriage.js";
import { transitionTraceFinalIndex } from "./submit.make-transition-trace-final-spend-redeemer.js";
import { TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES } from "./submit.make-transition-trace-route-spend-redeemer.js";
import { buildTransitionTraceFinal } from "./submit.submit-transition-trace-final.js";
import { buildTransitionTraceRoute } from "./submit.submit-transition-trace-route.js";
import {
  type Prepared,
  type TransitionContext,
} from "./workflow.manifest-bound-transition-trace-workflow-config.js";
import { requireTransitionTraceWorkflowArtifact } from "./workflow-artifact.js";
import { transitionDepositCheckpointRequiresQueueLease } from "./workflow-checkpoint.js";
import { transitionTraceYieldData } from "./yield-data.js";

export const boundRuns = new WeakMap<
  TransitionContext,
  ReturnType<typeof bindRun>
>();

const bindRun = (context: TransitionContext) => {
  const { binding } = context;
  const { config, cell } = context.runtime;
  const references = Object.freeze({
    ...context.auxiliaryReferences,
    ...context.references.witnesses,
    ...Object.fromEntries(
      [
        "fraudProofTransitionTrace",
        ...TRANSITION_TRACE_FINAL_REFERENCE_SCRIPT_ENTRIES,
      ].map((name, index) => [name, context.references.steps[index]!]),
    ),
  });
  const witnesses: FaultProofWitnessReferenceScripts =
    context.references.witnesses;
  const admit = (artifact: WorkflowJsonObject): Prepared => {
    if (typeof artifact.detectionId !== "string")
      throw new Error("Transition artifact has no detection identity");
    const fresh = cell.prepared?.get(artifact.detectionId);
    if (fresh === undefined)
      throw new Error(
        "Transition artifact has not been freshly derived from retained history",
      );
    requireTransitionTraceWorkflowArtifact(artifact, fresh.artifact);
    return fresh;
  };
  const refineAction = async ({
    action,
    artifact,
  }: {
    action: FraudProofWorkflowAction;
    artifact: WorkflowJsonObject;
  }): Promise<WorkflowJsonObject> => {
    if (action.input.stage === "step_08") {
      const prepared = admit(artifact);
      if (transitionTraceFinalIndex(prepared.proof) !== 6)
        throw new Error(
          "Timed transition mutation action selected another proof route",
        );
      return { requiresMutationLease: true };
    }
    if (action.input.stage !== "step_07") return {};
    const prepared = admit(artifact);
    const input = cursorFamilyActionInput({
      category: "transitionTrace",
      action,
    });
    const thread = await fetchUtxoByOutRef({
      label: "transition deposit mutation checkpoint",
      lucid: config.lucid,
      outRef: parseOutRef(
        cursorStringField(input, "threadOutRef"),
        "transition deposit checkpoint",
      ),
    });
    const isStructuredDeposit =
      thread.datum != null &&
      isStructuredTransitionThreadDatum(thread.datum, 5);
    const requiresMutationLease = transitionDepositCheckpointRequiresQueueLease(
      {
        thread,
        address: binding.definition.computationThread.steps[6]!.address,
        unit:
          binding.definition.computationThread.policyId +
          binding.definition.categoryId +
          binding.definition.headerHash,
        prover: config.signer.paymentKeyHash,
        proofHash: isStructuredDeposit
          ? computeYieldStructuredCommitment(prepared.proof)
          : transitionTraceProofChunks(prepared.proof).hash,
      },
    );
    return { requiresMutationLease };
  };
  const requirementForAction = async ({
    action,
    artifact,
  }: {
    action: FraudProofWorkflowAction;
    artifact: WorkflowJsonObject;
  }) => {
    const prepared = admit(artifact);
    const input = cursorFamilyActionInput({
      category: "transitionTrace",
      action,
    });
    const finalIndex = transitionTraceFinalIndex(prepared.proof);
    const structuredRequirement = () =>
      createStructuredDataPreimageRequirement({
        preimageHex: aikenSerialisedPlutusDataCborPreservingMapOrder(
          transitionProofCbor(prepared.proof),
        ),
      });
    const legacyChunkedRequirement = () =>
      createChunkedRawDatumPreimageRequirement({
        preimage: Buffer.from(
          transitionTraceProofChunks(prepared.proof).chunks.join(""),
          "hex",
        ),
      });
    if (input.stage === "step_01") {
      const useStructured =
        config.useStructuredCarriage ??
        transitionTraceProofNeedsStructuredCarriage(prepared.proof);
      if (useStructured) return structuredRequirement();
      if (
        finalIndex === 4 ||
        finalIndex === 5 ||
        transitionTraceRouteProofNeedsCarriage(prepared.proof)
      )
        return legacyChunkedRequirement();
      return null;
    }
    if (!/^step_0[2-9]$/u.test(input.stage)) return null;
    const thread = await fetchUtxoByOutRef({
      label: "transition workflow checkpoint",
      lucid: config.lucid,
      outRef: parseOutRef(
        cursorStringField(input, "threadOutRef"),
        "transition workflow checkpoint",
      ),
    });
    if (input.stage !== "step_06" && input.stage !== "step_07") {
      return thread.datum != null &&
        isStructuredTransitionThreadDatum(thread.datum, finalIndex)
        ? structuredRequirement()
        : null;
    }
    if (thread.datum == null)
      throw new Error("Transition checkpoint omitted its datum");
    const datum = Data.from(
      thread.datum,
      SDK.TransitionTraceStructuredProofCommitmentDatum,
    );
    const state = datum.data;
    const isStructured =
      state !== null &&
      SDK.isStructuredTransitionTraceProofCommitment(state.proof_commitment);
    const expectedCommitmentHash = isStructured
      ? computeYieldStructuredCommitment(prepared.proof)
      : transitionTraceProofChunks(prepared.proof).hash;
    if (
      state === null ||
      datum.fraud_prover !== config.signer.paymentKeyHash ||
      SDK.transitionTraceProofCommitmentHash(state.proof_commitment) !==
        expectedCommitmentHash
    )
      throw new Error(
        "Transition prerequisite checkpoint differs from admitted proof",
      );
    const proofReq = isStructured
      ? structuredRequirement()
      : legacyChunkedRequirement();
    const proofFound = await findCarriage({
      lucid: config.lucid,
      address: config.signer.proofMaterialsAddress,
      datums: proofReq.publicationDatums,
    });
    if (proofFound.some((utxo) => utxo === undefined)) return proofReq;
    const outputs = transitionTraceYieldData({
      proof: prepared.proof,
      network: binding.network,
      depositPolicyId: prepared.depositPolicyId,
      depositOpening: prepared.depositOpening,
    }).find((item) => item.outputCbors !== undefined)?.outputCbors;
    const output = outputs?.[Number(state.output_index)];
    if (
      output !== undefined &&
      state.output_hash !== "" &&
      [2n, 3n, 7n, 8n, 10n].includes(state.phase)
    )
      return createChunkedRawDatumPreimageRequirement({
        preimage: Buffer.from(output, "hex"),
      });
    return proofReq;
  };
  const fieldRequirementForAction = async ({
    action,
    artifact,
  }: {
    action: FraudProofWorkflowAction;
    artifact: WorkflowJsonObject;
  }): Promise<FieldCarriageRequirement | null> => {
    const input = cursorFamilyActionInput({
      category: "transitionTrace",
      action,
    });
    if (input.stage !== "step_06") return null;
    const prepared = admit(artifact);
    const proof = readTransitionProof(prepared.proof);
    const replay = transitionL2Replay(prepared.proof);
    const replayed =
      "InvalidOneStepTransition" in proof.fault
        ? transitionReplayedTransaction(
            proof.fault.InvalidOneStepTransition.witness,
          )
        : null;
    if (replayed === null || replay === undefined) return null;
    const thread = await fetchUtxoByOutRef({
      label: "transition workflow field checkpoint",
      lucid: config.lucid,
      outRef: parseOutRef(
        cursorStringField(input, "threadOutRef"),
        "transition workflow field checkpoint",
      ),
    });
    if (thread.datum == null) return null;
    const datum = Data.from(
      thread.datum,
      SDK.TransitionTraceStructuredProofCommitmentDatum,
    );
    const state = datum.data;
    if (state === null) return null;
    const field = transitionTracePhaseField(state);
    if (field === null) return null;
    const planned = planFaultProofFieldOpening({
      anchorSourceKind: replayed.sourceKind,
      fieldIndex: field,
      anchorTxId: replayed.txId,
      nativeTxCompactCbor: replayed.compactCbor,
      itemCbors: (field === 0
        ? replay.spendInputCbors
        : replay.outputCbors
      ).map((item) => Buffer.from(item, "hex")),
      owner: config.signer.paymentKeyHash,
      publish: true,
      label: `transition-trace field ${field.toString()}`,
    });
    return {
      planned,
      compactCbor: replayed.compactCbor,
      witnessSetCompactCbor: replayed.witnessSetCompactCbor,
      certificate: {
        policyId: context.certificate.policyId,
        mintingScript: context.certificate.mintingScript,
        referenceScriptUtxo: context.references.fieldPreimageCertificateMint,
      },
    };
  };
  const transactions: CursorFamilyTransactionPort<"transitionTrace"> = {
    category: "transitionTrace",
    prepare: async ({ evidence, classification }) => {
      const prepared = cell.prepared?.get(classification.selected.detectionId);
      if (
        cell.evidence !== evidence ||
        prepared === undefined ||
        classification.headerHash !== evidence.headerHash
      )
        throw new Error(
          "Transition classification differs from the freshly admitted replay",
        );
      return prepared.artifact;
    },
    capture: async ({ action, artifact, holder }) => {
      const prepared = admit(artifact);
      const input = cursorFamilyActionInput({
        category: "transitionTrace",
        action,
      });
      if (input.stage === "remove")
        return captureCursorRemoval({
          category: "transitionTrace",
          lucid: config.lucid,
          blueprint: binding.blueprint,
          deploymentInfo: binding.deploymentInfo,
          network: binding.network,
          signer: config.signer,
          headerHash: binding.definition.headerHash,
          input,
          stateQueueMutationLeaseCoordinator:
            config.stateQueueMutationLeaseCoordinator,
          fraudProverRewardLovelace: BigInt(
            binding.releaseEconomics.policy.fraudProverRewardLovelace,
          ),
        });
      for (const prerequisite of context.fieldCarriagePrerequisites) {
        await prerequisite.resolveAuthenticated({
          headerHash: binding.definition.headerHash,
          holder,
          action,
          artifact,
        });
      }
      const fields = await refineAction({ action, artifact });
      if (fields.requiresMutationLease !== input.requiresMutationLease)
        throw new Error(
          "Transition checkpoint queue mutation changed before capture",
        );
      const mutationLease =
        fields.requiresMutationLease === true
          ? await config.stateQueueMutationLeaseCoordinator.acquire()
          : undefined;
      try {
        await mutationLease?.renew();
        const common = {
          lucid: config.lucid,
          blueprint: binding.blueprint,
          deploymentInfo: binding.deploymentInfo,
          network: binding.network,
          signer: config.signer,
          witnessReferenceScripts: witnesses,
        };
        const built = await (async () => {
          if (input.stage === "init")
            return await buildInit({
              ...common,
              fraudCategory: "transitionTrace",
              fraudulentBlockOutRef: cursorStringField(
                input,
                "stateQueueBlockOutRef",
              ),
              fraudulentHeaderHash: binding.definition.headerHash,
            });
          const threadOutRef = cursorStringField(input, "threadOutRef");
          if (input.stage === "step_01")
            return await buildTransitionTraceRoute({
              ...common,
              materials: proofMaterialsAccess({
                signer: config.signer,
                lucid: config.lucid,
                holder,
              }),
              threadOutRef,
              proof: prepared.proof,
              ...(config.useStructuredCarriage === undefined
                ? {}
                : { useStructuredCarriage: config.useStructuredCarriage }),
            });
          const expected = `step_${String(transitionTraceFinalIndex(prepared.proof) + 2).padStart(2, "0")}`;
          if (input.stage !== expected)
            throw new Error(
              "Transition workflow cursor selected a different final",
            );
          return await buildTransitionTraceFinal({
            ...common,
            materials: proofMaterialsAccess({
              signer: config.signer,
              lucid: config.lucid,
              holder,
            }),
            threadOutRef,
            proof: prepared.proof,
            additionalReferenceInputs: prepared.references,
            depositOpening: prepared.depositOpening,
            fieldCertificateReferenceScript:
              context.references.fieldPreimageCertificateMint,
          });
        })();
        const { transaction } = await workflowStepTransaction(
          built,
          `transition-trace ${input.stage}`,
        );
        await mutationLease?.renew();
        return {
          transaction,
          ...(mutationLease === undefined ? {} : { mutationLease }),
        };
      } catch (error) {
        await mutationLease?.fail(
          `Terminal transition proof capture failed: ${String(error)}`,
        );
        throw error;
      }
    },
  };

  return {
    transactions,
    requirementForAction,
    fieldRequirementForAction,
    references,
    witnesses,
    refineAction,
  };
};

export const runFor = (context: TransitionContext) => {
  const existing = boundRuns.get(context);
  if (existing !== undefined) return existing;
  const run = bindRun(context);
  boundRuns.set(context, run);
  return run;
};
