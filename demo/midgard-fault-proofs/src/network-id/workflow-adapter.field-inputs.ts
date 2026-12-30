import { outRefLabel } from "@al-ft/midgard-core";
import { FIELD_PREIMAGE_CERTIFICATE_ASSET_NAME_HEX } from "@al-ft/midgard-sdk/core";
import { NetworkIdForcedScanDatum } from "@al-ft/midgard-sdk/fraud-proof";
import { Data, type UTxO } from "@lucid-evolution/lucid";

import { fieldPreimageCertificateAddress } from "../field-opening.certify-fault-proof-field-carriage.js";
import type { FaultProofFieldOpeningPlan } from "../field-opening.plan-fault-proof-field-opening.js";
import type { FraudProofWorkflowIdentity } from "../workflow/identity.js";
import { workflowProofMaterialsHolder } from "../workflow/proof-materials-view.holder.js";
import { proofMaterialsAccess } from "../workflow/proof-materials-view.js";
import type { PreparedNetworkIdAcceptedForced } from "./accepted-forced.js";
import type { NetworkIdForcedScanStep } from "./forced-scan-plan.advance-grammar-by.js";
import {
  networkIdForcedScanStepForState,
  planNetworkIdForcedScan,
} from "./forced-scan-plan.plan-network-id-forced-scan.js";
import {
  planNetworkIdOutputsOpening,
  type PreparedNetworkIdProof,
} from "./prepare.js";
import { type AdmittedNetworkIdArtifact } from "./workflow-adapter.admit-network-id-forced-artifact.js";
import type { NetworkIdWorkflowAdapterConfig } from "./workflow-adapter.create-network-id-raw-l1-observation-port.js";
import type { PreparedNetworkIdWrongfulRejection } from "./wrongful-rejection.js";

/**
 * The field-2 opening of a network-id proof: what is published, certified and
 * scanned, and the authentication of those inputs before a step spends them.
 */
export const createNetworkIdFieldInputs = (
  config: NetworkIdWorkflowAdapterConfig,
) => {
  /**
   * The §2.5 field-2 opening this direction's final step needs, or `undefined`
   * when the claim opens no field at all. The forced contradiction always opens
   * the complete output field, and publishes it: the door reads every output's
   * network id, so the bytes never ride the step redeemer.
   */
  const outputsOpeningPlanFor = (
    admitted: AdmittedNetworkIdArtifact,
  ): FaultProofFieldOpeningPlan | undefined =>
    admitted.direction === "forced"
      ? planNetworkIdOutputsOpening({
          prepared: admitted.prepared,
          owner: config.signer.paymentKeyHash,
          publish: true,
        })
      : admitted.prepared.faultClaim.kind === "output-network"
        ? planNetworkIdOutputsOpening({
            prepared: admitted.prepared,
            owner: config.signer.paymentKeyHash,
          })
        : undefined;

  /**
   * What the final step opens. Forced finalization opens nothing: forced_scan
   * certifies field 2 in batches, and re-opening it here would bring back the
   * single-transaction budget the scan avoids.
   */
  const finalStepOutputsOpeningPlanFor = (
    admitted: AdmittedNetworkIdArtifact,
  ): FaultProofFieldOpeningPlan | undefined =>
    admitted.direction === "forced"
      ? undefined
      : outputsOpeningPlanFor(admitted);

  /** The workflow's view of its proof-materials address for `context`. */
  const materialsFor = (
    context: Readonly<{
      workflowId: string;
      identity: FraudProofWorkflowIdentity;
    }>,
  ) =>
    proofMaterialsAccess({
      signer: config.signer,
      lucid: config.lucid,
      holder: workflowProofMaterialsHolder(context),
    });

  /** The planned §10 batch schedule for an admitted forced artifact. */
  const forcedScanPlanFor = (admitted: AdmittedNetworkIdArtifact) => {
    const opening = outputsOpeningPlanFor(admitted);
    if (opening === undefined) {
      throw new Error(
        "network-id forced scan requires the authenticated field-2 opening",
      );
    }
    return {
      opening,
      plan: planNetworkIdForcedScan({
        outputsCarriagePlan: opening,
        outputCount: opening.itemCount,
      }),
    };
  };

  /** The batch the live scan thread is waiting for, read from its datum. */
  const forcedScanNextStep = ({
    utxo,
    plan,
  }: {
    readonly utxo: UTxO;
    readonly plan: ReturnType<typeof forcedScanPlanFor>["plan"];
  }): NetworkIdForcedScanStep => {
    if (utxo.datum == null) {
      throw new Error(
        `network-id forced scan thread ${outRefLabel(utxo)} has no inline datum`,
      );
    }
    const datum = Data.from(utxo.datum, NetworkIdForcedScanDatum);
    if (datum.data === null) {
      throw new Error(
        "network-id forced scan thread carries an empty scan state",
      );
    }
    return networkIdForcedScanStepForState(plan, datum.data);
  };

  const authenticateFieldInputs = async ({
    prepared,
    publications,
    certificate,
  }: {
    readonly prepared:
      | PreparedNetworkIdProof
      | PreparedNetworkIdWrongfulRejection
      | PreparedNetworkIdAcceptedForced;
    readonly publications: readonly UTxO[];
    readonly certificate?: UTxO;
  }): Promise<void> => {
    if (config.rawL1 === undefined) return;
    const observer = config.rawL1.publications;
    if (observer === undefined) {
      throw new Error(
        "production network-id field inputs require authenticated publication observation",
      );
    }
    for (const publication of publications) {
      if (publication.datum == null) {
        throw new Error(
          "network-id field publication omitted its inline datum",
        );
      }
      const observed = await observer.observeExact({
        headerHash: prepared.headerHash,
        kind: "field_publication",
        address: config.signer.proofMaterialsAddress,
        expectedOutRef: outRefLabel(publication),
        expectedDatumCbor: publication.datum,
      });
      if (observed.kind !== "confirmed") {
        throw new Error(
          `network-id field publication ${outRefLabel(publication)} is not release-final`,
        );
      }
    }
    if (certificate !== undefined) {
      if (certificate.datum == null) {
        throw new Error(
          "network-id field certificate omitted its inline datum",
        );
      }
      const observed = await observer.observeExact({
        headerHash: prepared.headerHash,
        kind: "field_certificate",
        address: fieldPreimageCertificateAddress({
          network: config.network,
          certificatePolicyId:
            config.contracts.fieldPreimageCertificatePolicyId,
        }),
        expectedOutRef: outRefLabel(certificate),
        expectedDatumCbor: certificate.datum,
        expectedUnit: `${config.contracts.fieldPreimageCertificatePolicyId}${FIELD_PREIMAGE_CERTIFICATE_ASSET_NAME_HEX}`,
      });
      if (observed.kind !== "confirmed") {
        throw new Error(
          `network-id field certificate ${outRefLabel(certificate)} is not release-final`,
        );
      }
    }
  };

  return {
    outputsOpeningPlanFor,
    finalStepOutputsOpeningPlanFor,
    materialsFor,
    forcedScanPlanFor,
    forcedScanNextStep,
    authenticateFieldInputs,
  };
};
