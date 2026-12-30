import { outRefLabel } from "@al-ft/midgard-core";

import { resolveFaultProofFieldPreimageCertificate } from "../field-opening.certify-fault-proof-field-carriage.js";
import { resolveFaultProofFieldCarriagePublications } from "../field-opening.publish-fault-proof-field-carriage.js";
import { firstMissingFieldPublication } from "../workflow/bespoke-adapter-field-carriage.js";
import { type FraudProofWorkflowObservation } from "../workflow/orchestrator.fraud-proof-family-workflow-adapter.js";
import { networkIdForcedScanStepOrdinal } from "./forced-scan-plan.plan-network-id-forced-scan.js";
import { admitNetworkIdWorkflowArtifact } from "./workflow-adapter.admit-network-id-forced-artifact.js";
import type { NetworkIdWorkflowAdapterConfig } from "./workflow-adapter.create-network-id-raw-l1-observation-port.js";
import { createNetworkIdFieldInputs } from "./workflow-adapter.field-inputs.js";
import { createNetworkIdOwnThreadReads } from "./workflow-adapter.own-thread-reads.js";
import {
  action,
  forcedScanKindFor,
  type WorkflowContext,
} from "./workflow-adapter.prepared-from-artifact.js";

/** Reads the chain and names the next action of a network-id workflow. */
export const createNetworkIdObservation = (
  config: NetworkIdWorkflowAdapterConfig,
) => {
  const { forcedScanThread, forcedThreadOutRef, live } =
    createNetworkIdOwnThreadReads(config);
  const {
    finalStepOutputsOpeningPlanFor,
    materialsFor,
    forcedScanPlanFor,
    forcedScanNextStep,
  } = createNetworkIdFieldInputs(config);

  const observe = async (
    context: WorkflowContext,
  ): Promise<FraudProofWorkflowObservation> => {
    const admitted = admitNetworkIdWorkflowArtifact(context.artifact);
    const prepared = admitted.prepared;
    const rawStage = await config.rawL1?.observe({
      headerHash: prepared.headerHash,
    });
    if (rawStage?.kind === "removed") {
      return { kind: "completed", terminal: rawStage.terminal };
    }
    if (rawStage?.kind === "pending")
      return { kind: "pending", reason: rawStage.reason };
    const state =
      rawStage === undefined ? await live(prepared.headerHash) : undefined;
    const stateQueueOutRef =
      rawStage === undefined
        ? state?.stateQueue === undefined
          ? undefined
          : outRefLabel(state.stateQueue)
        : rawStage.stateQueueBlockOutRef;
    const step01OutRef =
      rawStage?.kind === "step" && rawStage.step === 1
        ? rawStage.threadOutRef
        : state?.step01 === undefined
          ? undefined
          : outRefLabel(state.step01);
    const step02OutRef =
      rawStage?.kind === "step" && rawStage.step === 2
        ? rawStage.threadOutRef
        : state?.step02 === undefined
          ? undefined
          : outRefLabel(state.step02);
    const proofOutRef =
      rawStage?.kind === "proof_token"
        ? rawStage.fraudProofOutRef
        : state?.proof === undefined
          ? undefined
          : outRefLabel(state.proof);
    if (stateQueueOutRef === undefined) {
      if (proofOutRef === undefined) {
        return {
          kind: "conflict",
          reason:
            "fraudulent header disappeared without the permanent network-id proof token",
        };
      }
      // Only the raw-L1 route derives a removal from the chain.
      return {
        kind: "conflict",
        reason:
          "fraudulent header disappeared and the provider route cannot derive its removal",
      };
    }
    if (proofOutRef !== undefined) {
      if (
        rawStage === undefined &&
        (config.removal.isCurrentHead === undefined ||
          !(await config.removal.isCurrentHead(prepared.headerHash)))
      ) {
        return {
          kind: "conflict",
          reason:
            "network-id adapter requires one journal action per descendant removal; target is not the current head",
        };
      }
      return {
        kind: "action_required",
        // The removal action names the outputs it spends: the next removal
        // and the fraud proof (`nextRemovalOutRef`, `fraudProofOutRef`).
        action: action("remove", {
          nextRemovalOutRef:
            rawStage?.kind === "proof_token"
              ? rawStage.nextRemovalOutRef
              : stateQueueOutRef,
          targetStateQueueBlockOutRef: stateQueueOutRef,
          fraudProofOutRef: proofOutRef,
          requiresMutationLease:
            rawStage?.kind === "proof_token" &&
            rawStage.nextRemovalOutRef !== rawStage.stateQueueBlockOutRef
              ? "true"
              : "false",
        }),
      };
    }
    if (step02OutRef !== undefined) {
      const opening = finalStepOutputsOpeningPlanFor(admitted);
      if (opening !== undefined) {
        const materials = materialsFor(context);
        const missing = await firstMissingFieldPublication({
          lucid: config.lucid,
          publisherAddress: config.signer.proofMaterialsAddress,
          planned: opening,
          materials,
        });
        if (missing !== undefined) {
          const base = `network-id:publish-field:${opening.commitment}:${missing.digest}`;
          return {
            kind: "action_required",
            action: action(
              "publish_field",
              {
                threadOutRef: step02OutRef,
                fieldCommitment: opening.commitment,
                publicationDatumCbor: missing.datumCbor,
              },
              base,
            ),
          };
        }
        if (opening.plan.tier === "Certified") {
          const certificate = await resolveFaultProofFieldPreimageCertificate({
            lucid: config.lucid,
            network: config.network,
            planned: opening,
            certificatePolicyId:
              config.contracts.fieldPreimageCertificatePolicyId,
          });
          if (certificate === undefined) {
            const publications =
              await resolveFaultProofFieldCarriagePublications({
                materials,
                lucid: config.lucid,
                publisherAddress: config.signer.proofMaterialsAddress,
                planned: opening,
              });
            if (publications === undefined) {
              throw new Error(
                "network-id tier-3 publications disappeared before certification",
              );
            }
            const base = `network-id:certify-field:${opening.commitment}`;
            return {
              kind: "action_required",
              action: action(
                "certify_field",
                {
                  threadOutRef: step02OutRef,
                  fieldCommitment: opening.commitment,
                  chunkOutRefs: publications
                    .map((utxo) => outRefLabel(utxo))
                    .join(","),
                },
                base,
              ),
            };
          }
          return {
            kind: "action_required",
            action: action("step02", {
              threadOutRef: step02OutRef,
              certificateOutRef: outRefLabel(certificate),
            }),
          };
        }
      }
      return {
        kind: "action_required",
        action: action("step02", { threadOutRef: step02OutRef }),
      };
    }
    if (
      admitted.direction === "forced" &&
      config.contracts.forcedScan !== undefined
    ) {
      const scanUtxo = await forcedScanThread(prepared.headerHash);
      if (scanUtxo !== undefined) {
        const scanOutRef = outRefLabel(scanUtxo);
        const { opening, plan } = forcedScanPlanFor(admitted);
        const materials = materialsFor(context);
        const missing = await firstMissingFieldPublication({
          lucid: config.lucid,
          publisherAddress: config.signer.proofMaterialsAddress,
          planned: opening,
          materials,
        });
        if (missing !== undefined) {
          const base = `network-id:publish-field:${opening.commitment}:${missing.digest}`;
          return {
            kind: "action_required",
            action: action(
              "publish_field",
              {
                threadOutRef: scanOutRef,
                fieldCommitment: opening.commitment,
                publicationDatumCbor: missing.datumCbor,
              },
              base,
            ),
          };
        }
        let certificateOutRef: string | undefined;
        if (opening.plan.tier === "Certified") {
          const certificate = await resolveFaultProofFieldPreimageCertificate({
            lucid: config.lucid,
            network: config.network,
            planned: opening,
            certificatePolicyId:
              config.contracts.fieldPreimageCertificatePolicyId,
          });
          if (certificate === undefined) {
            const publications =
              await resolveFaultProofFieldCarriagePublications({
                materials,
                lucid: config.lucid,
                publisherAddress: config.signer.proofMaterialsAddress,
                planned: opening,
              });
            if (publications === undefined) {
              throw new Error(
                "network-id tier-3 publications disappeared before certification",
              );
            }
            const base = `network-id:certify-field:${opening.commitment}`;
            return {
              kind: "action_required",
              action: action(
                "certify_field",
                {
                  threadOutRef: scanOutRef,
                  fieldCommitment: opening.commitment,
                  chunkOutRefs: publications
                    .map((utxo) => outRefLabel(utxo))
                    .join(","),
                },
                base,
              ),
            };
          }
          certificateOutRef = outRefLabel(certificate);
        }
        const step = forcedScanNextStep({ utxo: scanUtxo, plan });
        return {
          kind: "action_required",
          action: action(forcedScanKindFor(step), {
            threadOutRef: scanOutRef,
            scanAction: step.kind,
            scanOrdinal: networkIdForcedScanStepOrdinal(step).toString(),
            ...(certificateOutRef === undefined ? {} : { certificateOutRef }),
          }),
        };
      }
    }
    if (step01OutRef !== undefined) {
      return {
        kind: "action_required",
        action:
          admitted.direction !== "accepted"
            ? action("forced_step01", { threadOutRef: step01OutRef })
            : action("step01", {
                threadOutRef: step01OutRef,
                stateQueueBlockOutRef: stateQueueOutRef,
              }),
      };
    }
    if (admitted.direction !== "accepted") {
      const forcedOutRef = await forcedThreadOutRef(prepared.headerHash);
      if (forcedOutRef !== undefined) {
        return {
          kind: "action_required",
          action: action("forced_bind", { threadOutRef: forcedOutRef }),
        };
      }
    }
    return {
      kind: "action_required",
      action: action("init", {
        fraudulentBlockOutRef: stateQueueOutRef,
      }),
    };
  };

  return observe;
};
