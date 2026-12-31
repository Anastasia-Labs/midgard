import { resolveFaultProofFieldPreimageCertificate } from "../field-opening.certify-fault-proof-field-carriage.js";
import type { FaultProofFieldOpeningPlan } from "../field-opening.plan-fault-proof-field-opening.js";
import { resolveFaultProofFieldCarriagePublications } from "../field-opening.publish-fault-proof-field-carriage.js";
import type { buildRemoveFraudulentBlock } from "../remove-fraudulent-block.build-remove-fraudulent-block.js";
import { type StateQueueMutationLeaseCoordinator } from "../remove-fraudulent-block.js";
import type { ResolvedProverSigner } from "../runtime.js";
import type { FieldPreimageCertificateBinding } from "./family-definition.family-adapter-arm.js";
import type { ProofMaterialsAccess } from "./proof-materials-view.js";
import { captureFamilyRemoval } from "./removal-admission.js";

type RemovalBuild = Parameters<typeof buildRemoveFraudulentBlock>[0];

type FieldFamilyConfig = Readonly<{
  lucid: RemovalBuild["lucid"];
  blueprint: unknown;
  deploymentInfo: unknown;
  network: RemovalBuild["network"];
  signer: ResolvedProverSigner;
  headerHash: string;
  certificate: FieldPreimageCertificateBinding;
  stateQueueMutationLeaseCoordinator: StateQueueMutationLeaseCoordinator;
  fraudProverRewardLovelace: bigint;
}>;

/**
 * A field-carrying family's reading of its action fields and published field
 * preimages, and its block removal.
 */
export const fieldFamilyPort = ({
  category,
  name,
}: {
  readonly category:
    | "referenceInputNoIdx"
    | "withdrawnInput"
    | "withdrawnReferenceInput";
  readonly name: string;
}) => {
  const stringField = (
    input: Readonly<Record<string, unknown>>,
    field: string,
  ): string => {
    const value = input[field];
    if (typeof value !== "string") {
      throw new Error(`${name} action omitted ${field}`);
    }
    return value;
  };

  const resolveField = async (
    config: FieldFamilyConfig,
    planned: FaultProofFieldOpeningPlan,
    materials: ProofMaterialsAccess,
  ) => {
    const publications = await resolveFaultProofFieldCarriagePublications({
      materials,
      lucid: config.lucid,
      publisherAddress: config.signer.proofMaterialsAddress,
      planned,
    });
    if (publications === undefined) {
      throw new Error(`${name} field publications disappeared`);
    }
    const certificate = await resolveFaultProofFieldPreimageCertificate({
      lucid: config.lucid,
      network: config.network,
      planned,
      certificatePolicyId: config.certificate.policyId,
    });
    if (planned.plan.tier === "Certified" && certificate === undefined) {
      throw new Error(`${name} field certificate disappeared`);
    }
    return Object.freeze({ publications, certificate });
  };

  const captureRemoval = async (
    config: FieldFamilyConfig,
    input: Readonly<Record<string, unknown>>,
  ) => {
    const nextRemovalOutRef = stringField(input, "nextRemovalOutRef");
    const fraudProofOutRef = stringField(input, "fraudProofOutRef");
    return await captureFamilyRemoval({
      name,
      build: {
        lucid: config.lucid,
        blueprint: config.blueprint,
        deploymentInfo: config.deploymentInfo,
        network: config.network,
        signer: config.signer,
        fraudCategory: category,
        fraudulentHeaderHash: config.headerHash,
        stateQueueMutationLeaseCoordinator:
          config.stateQueueMutationLeaseCoordinator,
        fraudProverRewardLovelace: config.fraudProverRewardLovelace,
      },
      nextRemovalOutRef,
      fraudProofOutRef,
    });
  };
  return { stringField, resolveField, captureRemoval };
};
