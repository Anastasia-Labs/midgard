import { outRefLabel } from "@al-ft/midgard-core";
import { type UTxO } from "@lucid-evolution/lucid";

import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import { isPrerequisiteTurn } from "../fault-proof-turn.js";
import {
  certifyFaultProofFieldCarriage,
  resolveFaultProofFieldPreimageCertificate,
} from "../field-opening.certify-fault-proof-field-carriage.js";
import {
  publishFaultProofFieldCarriage,
  resolveFaultProofFieldCarriagePublications,
} from "../field-opening.publish-fault-proof-field-carriage.js";
import { buildRemoveFraudulentBlock } from "../remove-fraudulent-block.build-remove-fraudulent-block.js";
import type { StateQueueMutationLease } from "../remove-fraudulent-block.js";
import { NETWORK_ID_FORCED_SCAN_DEPLOYMENT_ENTRY } from "../runtime.js";
import { WorkflowActionChangedError } from "../workflow/action-changed.js";
import { firstMissingFieldPublication } from "../workflow/bespoke-adapter-field-carriage.js";
import type { CanonicalBlockClassification } from "../workflow/classification.js";
import type { WorkflowJsonObject } from "../workflow/identity.js";
import {
  type FraudProofFamilyWorkflowAdapter,
  type FraudProofWorkflowPreflight,
} from "../workflow/orchestrator.fraud-proof-family-workflow-adapter.js";
import { admitRemovalTransaction } from "../workflow/removal-admission.js";
import { workflowStepTransaction } from "../workflow/step-transaction.js";
import {
  bindWorkflowPreflightTransaction,
  LOCAL_UPLC_EVALUATOR,
  type LocallyEvaluatedTransaction,
  requireReferenceOnlyScriptWitnesses,
  submitCapturedTransaction,
  workflowTransactionInputOutRefs,
  workflowTransactionReferenceInputOutRefs,
} from "../workflow/transaction-boundary.js";
import { networkIdForcedScanStepOrdinal } from "./forced-scan-plan.plan-network-id-forced-scan.js";
import { witnessSetCompactCborOfNetworkIdPrepared } from "./prepare.js";
import { buildNetworkIdAcceptedForcedBind } from "./submit-network-id-accepted-forced-bind.js";
import { buildNetworkIdForcedBind } from "./submit-network-id-forced-bind.js";
import { buildNetworkIdForcedScanAction } from "./submit-network-id-forced-scan.submit-network-id-forced-scan-action.js";
import { buildNetworkIdForcedStep01 } from "./submit-network-id-forced-step-01.js";
import { buildNetworkIdInit } from "./submit-network-id-init.js";
import { buildNetworkIdStep01 } from "./submit-network-id-step-01.js";
import { buildNetworkIdStep02 } from "./submit-network-id-step-02.submit-network-id-step02.js";
import { admitNetworkIdWorkflowArtifact } from "./workflow-adapter.admit-network-id-forced-artifact.js";
import type { NetworkIdWorkflowAdapterConfig } from "./workflow-adapter.create-network-id-raw-l1-observation-port.js";
import { createNetworkIdFieldInputs } from "./workflow-adapter.field-inputs.js";
import { createNetworkIdForcedStepContract } from "./workflow-adapter.forced-step-contract.js";
import { createNetworkIdObservation } from "./workflow-adapter.observe.js";
import { createNetworkIdOwnThreadReads } from "./workflow-adapter.own-thread-reads.js";
import { prepareNetworkIdWorkflowArtifact } from "./workflow-adapter.prepare-artifact.js";
import {
  actionKind,
  CATEGORY,
  forcedScanKindFor,
  isForcedScanKind,
  requireString,
} from "./workflow-adapter.prepared-from-artifact.js";

/**
 * Concrete last-header adapter. It captures the actual signed transaction at
 * the post-local-evaluation/pre-network boundary, then submits exactly the
 * captured body.
 */
export const createNetworkIdWorkflowAdapter = (
  config: NetworkIdWorkflowAdapterConfig,
): FraudProofFamilyWorkflowAdapter => {
  const captured = new Map<
    string,
    {
      readonly transaction: LocallyEvaluatedTransaction;
      readonly mutationLease?: StateQueueMutationLease;
    }
  >();
  const category = CATEGORY;

  const { requireForcedStep, requireForcedStepReferenceScript } =
    createNetworkIdForcedStepContract(config);

  const { requireForcedScan, forcedScanThread } =
    createNetworkIdOwnThreadReads(config);
  const {
    outputsOpeningPlanFor,
    finalStepOutputsOpeningPlanFor,
    materialsFor,
    forcedScanPlanFor,
    forcedScanNextStep,
    authenticateFieldInputs,
  } = createNetworkIdFieldInputs(config);

  const requireForcedScanReferenceScript = (): UTxO => {
    const referenceScript = config.forcedScanReferenceScript;
    if (referenceScript === undefined) {
      throw new Error(
        `network-id forced direction requires the published ${NETWORK_ID_FORCED_SCAN_DEPLOYMENT_ENTRY} reference script`,
      );
    }
    return referenceScript;
  };

  return {
    category,
    prepare: async ({
      evidence,
      classification,
    }: {
      readonly evidence: CanonicalBlockEvidence;
      readonly classification?: Extract<
        CanonicalBlockClassification,
        { readonly decision: "fault_detected" }
      >;
    }): Promise<WorkflowJsonObject> => {
      return await prepareNetworkIdWorkflowArtifact({
        evidence,
        classification,
        expectedNetworkId: config.contracts.expectedNetworkId,
      });
    },
    observe: createNetworkIdObservation(config),
    preflight: async (context): Promise<FraudProofWorkflowPreflight> => {
      const admitted = admitNetworkIdWorkflowArtifact(context.artifact);
      const prepared = admitted.prepared;
      const kind = actionKind(context.action);
      let mutationLease: StateQueueMutationLease | undefined;
      const buildAction = async (): Promise<LocallyEvaluatedTransaction> => {
        if (kind === "init") {
          return (
            await workflowStepTransaction(
              await buildNetworkIdInit({
                lucid: config.lucid,
                blueprint: config.blueprint,
                network: config.network,
                contracts: config.contracts,
                category: config.category,
                catalogue: config.catalogue,
                signer: config.signer,
                fraudulentBlockOutRef: requireString(
                  context.action.input.fraudulentBlockOutRef,
                  "init block out-ref",
                ),
                witnessReferenceScripts: config.witnessReferenceScripts,
              }),
              "network-id init",
            )
          ).transaction;
        }
        if (kind === "step01") {
          if (admitted.direction !== "accepted") {
            throw new Error(
              "network-id forced artifact cannot enter the accepted step-01",
            );
          }
          return (
            await workflowStepTransaction(
              await buildNetworkIdStep01({
                lucid: config.lucid,
                blueprint: config.blueprint,
                contracts: config.contracts,
                categoryId: config.category.categoryId,
                network: config.network,
                signer: config.signer,
                threadOutRef: requireString(
                  context.action.input.threadOutRef,
                  "step-01 thread out-ref",
                ),
                stateQueueBlockOutRef: requireString(
                  context.action.input.stateQueueBlockOutRef,
                  "step-01 state-queue out-ref",
                ),
                prepared: admitted.prepared,
                referenceScriptUtxo: config.stepReferenceScripts[0],
                witnessReferenceScripts: config.witnessReferenceScripts,
              }),
              "network-id step01",
            )
          ).transaction;
        }
        if (kind === "forced_step01") {
          if (admitted.direction === "accepted") {
            throw new Error(
              "network-id accepted artifact cannot enter the forced step-01 handover",
            );
          }
          requireForcedStep();
          return (
            await workflowStepTransaction(
              await buildNetworkIdForcedStep01({
                lucid: config.lucid,
                contracts: config.contracts,
                categoryId: config.category.categoryId,
                signer: config.signer,
                threadOutRef: requireString(
                  context.action.input.threadOutRef,
                  "forced step-01 thread out-ref",
                ),
                prepared: admitted.prepared,
                referenceScriptUtxo: config.stepReferenceScripts[0],
              }),
              "network-id forced_step01",
            )
          ).transaction;
        }
        if (kind === "forced_bind") {
          if (admitted.direction === "accepted") {
            throw new Error(
              "network-id accepted artifact cannot enter the forced door",
            );
          }
          const args = {
            lucid: config.lucid,
            contracts: config.contracts,
            categoryId: config.category.categoryId,
            signer: config.signer,
            threadOutRef: requireString(
              context.action.input.threadOutRef,
              "forced-step thread out-ref",
            ),
            referenceScriptUtxo: requireForcedStepReferenceScript(),
          };
          return (
            await workflowStepTransaction(
              admitted.direction === "accepted_forced"
                ? await buildNetworkIdAcceptedForcedBind({
                    ...args,
                    prepared: admitted.prepared,
                  })
                : await buildNetworkIdForcedBind({
                    ...args,
                    prepared: admitted.prepared,
                  }),
              "network-id forced_bind",
            )
          ).transaction;
        }
        if (isForcedScanKind(kind)) {
          if (admitted.direction !== "forced") {
            throw new Error(
              "network-id accepted artifact cannot enter the forced outputs scan",
            );
          }
          requireForcedScan();
          const threadOutRef = requireString(
            context.action.input.threadOutRef,
            "forced-scan thread out-ref",
          );
          const { opening, plan } = forcedScanPlanFor(admitted);
          const materials = materialsFor(context);
          const scanUtxo = await forcedScanThread(prepared.headerHash);
          if (
            scanUtxo === undefined ||
            outRefLabel(scanUtxo) !== threadOutRef
          ) {
            throw new WorkflowActionChangedError(
              "network-id forced scan thread moved away from the expected batch out-ref",
            );
          }
          const step = forcedScanNextStep({ utxo: scanUtxo, plan });
          if (
            forcedScanKindFor(step) !== kind ||
            context.action.input.scanAction !== step.kind ||
            context.action.input.scanOrdinal !==
              networkIdForcedScanStepOrdinal(step).toString()
          ) {
            throw new WorkflowActionChangedError(
              "network-id forced scan action is no longer the batch the live thread state is waiting for",
            );
          }
          const publications = await resolveFaultProofFieldCarriagePublications(
            {
              materials,
              lucid: config.lucid,
              publisherAddress: config.signer.proofMaterialsAddress,
              planned: opening,
            },
          );
          if (publications === undefined) {
            throw new WorkflowActionChangedError(
              "network-id forced scan carriage is no longer observable on L1",
            );
          }
          const certificate =
            opening.plan.tier === "Certified"
              ? await resolveFaultProofFieldPreimageCertificate({
                  lucid: config.lucid,
                  network: config.network,
                  planned: opening,
                  certificatePolicyId:
                    config.contracts.fieldPreimageCertificatePolicyId,
                })
              : undefined;
          if (
            opening.plan.tier === "Certified" &&
            (certificate === undefined ||
              context.action.input.certificateOutRef !==
                outRefLabel(certificate))
          ) {
            throw new WorkflowActionChangedError(
              "network-id forced scan does not bind the observed field certificate",
            );
          }
          await authenticateFieldInputs({
            prepared,
            publications,
            ...(certificate === undefined ? {} : { certificate }),
          });
          return (
            await workflowStepTransaction(
              await buildNetworkIdForcedScanAction({
                materials,
                lucid: config.lucid,
                contracts: config.contracts,
                categoryId: config.category.categoryId,
                network: config.network,
                signer: config.signer,
                threadOutRef,
                prepared: admitted.prepared,
                outputsOpeningPlan: opening,
                scan: plan,
                step,
                referenceScriptUtxo: requireForcedScanReferenceScript(),
                carriageUtxos: publications,
                certificateUtxos:
                  certificate === undefined ? [] : [certificate],
              }),
              "network-id forced scan",
            )
          ).transaction;
        }
        if (kind === "publish_field" || kind === "certify_field") {
          const opening = outputsOpeningPlanFor(admitted);
          if (opening === undefined) {
            throw new Error(
              "transaction-network faults have no field-carriage action",
            );
          }
          if (context.action.input.fieldCommitment !== opening.commitment) {
            throw new Error(
              "network-id field action does not match the prepared opening",
            );
          }
          const materials = materialsFor(context);
          if (kind === "publish_field") {
            const missing = await firstMissingFieldPublication({
              lucid: config.lucid,
              publisherAddress: config.signer.proofMaterialsAddress,
              planned: opening,
              materials,
            });
            if (
              missing === undefined ||
              context.action.input.publicationDatumCbor !== missing.datumCbor
            ) {
              throw new WorkflowActionChangedError(
                "network-id publication action is not the next missing plan chunk",
              );
            }
            const publication = await publishFaultProofFieldCarriage({
              materials,
              lucid: config.lucid,
              signer: config.signer,
              planned: opening,
              publisherAddress: config.signer.proofMaterialsAddress,
              label: "network-id step-02 outputs",
            });
            if (!isPrerequisiteTurn(publication)) {
              throw new Error(
                "network-id publication action built no publication transaction",
              );
            }
            return publication.transaction;
          }
          if (opening.plan.tier !== "Certified") {
            throw new Error(
              "network-id certification action requires tier-3 carriage",
            );
          }
          const publications = await resolveFaultProofFieldCarriagePublications(
            {
              materials,
              lucid: config.lucid,
              publisherAddress: config.signer.proofMaterialsAddress,
              planned: opening,
            },
          );
          if (publications === undefined) {
            throw new WorkflowActionChangedError(
              "network-id tier-3 publications are no longer observable on L1",
            );
          }
          await authenticateFieldInputs({ prepared, publications });
          if (
            context.action.input.chunkOutRefs !==
            publications.map((utxo) => outRefLabel(utxo)).join(",")
          ) {
            throw new WorkflowActionChangedError(
              "network-id certification action changed the observed chunks",
            );
          }
          const c = config.contracts;
          return (
            await certifyFaultProofFieldCarriage({
              lucid: config.lucid,
              network: config.network,
              signer: config.signer,
              planned: opening,
              certificatePolicyId: c.fieldPreimageCertificatePolicyId,
              certificateMintingScript: c.fieldPreimageCertificateMintingScript,
              certificateReferenceScriptUtxo:
                config.fieldPreimageCertificateReferenceScript,
              chunkUtxos: publications,
              compactCbor: prepared.nativeTxCompactCbor,
              witnessSetCompactCbor:
                witnessSetCompactCborOfNetworkIdPrepared(prepared),
            })
          ).transaction;
        }
        if (kind === "step02") {
          const opening = finalStepOutputsOpeningPlanFor(admitted);
          const materials = materialsFor(context);
          const publications =
            opening === undefined
              ? []
              : await resolveFaultProofFieldCarriagePublications({
                  materials,
                  lucid: config.lucid,
                  publisherAddress: config.signer.proofMaterialsAddress,
                  planned: opening,
                });
          if (publications === undefined) {
            throw new WorkflowActionChangedError(
              "network-id field publications are no longer observable on L1",
            );
          }
          const certificate =
            opening?.plan.tier === "Certified"
              ? await resolveFaultProofFieldPreimageCertificate({
                  lucid: config.lucid,
                  network: config.network,
                  planned: opening,
                  certificatePolicyId:
                    config.contracts.fieldPreimageCertificatePolicyId,
                })
              : undefined;
          if (
            opening?.plan.tier === "Certified" &&
            (certificate === undefined ||
              context.action.input.certificateOutRef !==
                outRefLabel(certificate))
          ) {
            throw new WorkflowActionChangedError(
              "network-id final step does not bind the observed field certificate",
            );
          }
          await authenticateFieldInputs({
            prepared,
            publications,
            ...(certificate === undefined ? {} : { certificate }),
          });
          return (
            await workflowStepTransaction(
              await buildNetworkIdStep02({
                materials,
                lucid: config.lucid,
                contracts: config.contracts,
                categoryId: config.category.categoryId,
                signer: config.signer,
                threadOutRef: requireString(
                  context.action.input.threadOutRef,
                  "step-02 thread out-ref",
                ),
                prepared,
                ...(opening === undefined
                  ? {}
                  : { outputsOpeningPlan: opening }),
                ...(certificate === undefined
                  ? {}
                  : { certificateUtxos: [certificate] }),
                referenceScriptUtxo: config.stepReferenceScripts[1],
                witnessReferenceScripts: config.witnessReferenceScripts,
                witnessSetCompactCbor:
                  witnessSetCompactCborOfNetworkIdPrepared(prepared),
                // Missing grammar certificates are certified inline.
                ...(config.fieldGrammar === undefined
                  ? {}
                  : { fieldGrammar: config.fieldGrammar }),
              }),
              "network-id step02",
            )
          ).transaction;
        }
        if (
          config.rawL1 !== undefined &&
          config.removal.stateQueueMutationLeaseCoordinator === undefined
        ) {
          throw new Error(
            "production network-id removal requires a state-queue mutation-lease coordinator",
          );
        }
        const built = await buildRemoveFraudulentBlock({
          lucid: config.lucid,
          blueprint: config.blueprint,
          deploymentInfo: config.removal.deploymentInfo,
          network: config.network,
          signer: config.signer,
          fraudCategory: config.removal.category,
          fraudulentHeaderHash: prepared.headerHash,
          fraudProofOutRef: requireString(
            context.action.input.fraudProofOutRef,
            "permanent proof-token out-ref",
          ),
          requireReferenceScripts:
            config.removal.requireReferenceScripts ?? true,
          ...(config.removal.stateQueueMutationLeaseCoordinator === undefined
            ? {}
            : {
                stateQueueMutationLeaseCoordinator:
                  config.removal.stateQueueMutationLeaseCoordinator,
              }),
          ...(config.removal.validFrom === undefined
            ? {}
            : { validFrom: config.removal.validFrom }),
          ...(config.removal.validTo === undefined
            ? {}
            : { validTo: config.removal.validTo }),
        });
        const removal = await admitRemovalTransaction(built, (transaction) => {
          if (
            !workflowTransactionInputOutRefs(transaction.signed).includes(
              requireString(
                context.action.input.nextRemovalOutRef,
                "next removal out-ref",
              ),
            )
          ) {
            throw new Error(
              "network-id removal does not consume the authenticated next state-queue outRef",
            );
          }
          if (
            !workflowTransactionReferenceInputOutRefs(
              transaction.signed,
            ).includes(
              requireString(
                context.action.input.fraudProofOutRef,
                "permanent proof-token out-ref",
              ),
            )
          ) {
            throw new Error(
              "network-id removal does not reference the authenticated permanent proof token",
            );
          }
        });
        mutationLease = removal.mutationLease;
        return removal.transaction;
      };
      const transaction = await buildAction();
      requireReferenceOnlyScriptWitnesses({
        transaction,
        label: "network-id production transaction",
      });
      const requiresMutationLease =
        context.action.input.requiresMutationLease === "true";
      if (
        kind === "remove" &&
        requiresMutationLease !== (mutationLease !== undefined)
      ) {
        await mutationLease?.fail(
          "authenticated network-id removal topology disagreed with lease requirement",
        );
        throw new Error(
          "authenticated network-id removal topology disagreed with mutation-lease acquisition",
        );
      }
      captured.set(`${context.workflowId}:${context.action.actionId}`, {
        transaction,
        ...(mutationLease === undefined ? {} : { mutationLease }),
      });
      const hasRefs = transaction.referenceScripts.length > 0;
      return bindWorkflowPreflightTransaction(
        {
          actionId: context.action.actionId,
          txHash: transaction.txHash,
          scriptExecution: hasRefs ? "reference_scripts" : "none",
          localUplcEvaluation: {
            status: "passed",
            evaluator: LOCAL_UPLC_EVALUATOR,
          },
          referenceScripts: transaction.referenceScripts,
        },
        transaction.signed,
      );
    },
    submit: async (context) => {
      const key = `${context.workflowId}:${context.action.actionId}`;
      const prepared = captured.get(key);
      if (
        prepared === undefined ||
        prepared.transaction.txHash !== context.preflight.txHash
      ) {
        return {
          kind: "ambiguous",
          detail:
            "captured locally evaluated transaction is unavailable or differs from the preflight hash",
        };
      }
      try {
        const txHash = await submitCapturedTransaction(prepared.transaction);
        captured.delete(key);
        return { kind: "submitted", txHash };
      } catch (cause) {
        return {
          kind: "ambiguous",
          txHash: prepared.transaction.txHash,
          detail: cause instanceof Error ? cause.message : String(cause),
        };
      } finally {
        // The lease ends with submission; the runner tracks inclusion on chain.
        await prepared.mutationLease?.release();
      }
    },
  };
};
