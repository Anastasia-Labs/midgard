import { defineDeploymentFamily } from "../members.types.js";

export const missingSignatureMembers = defineDeploymentFamily(
  "missingSignature",
  {
    fraudProofMissingSignature: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature step-01",
        token: "V1FpMissingSignatureS01",
      },
      validatorTitle: "fraud_proofs/missing_signature/step_01.main.spend",
      familyPaths: [["firstStep"], ["steps", "0"]],
    },
    fraudProofMissingSignatureStep02: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature step-02",
        token: "V1FpMissingSignatureS02",
      },
      validatorTitle: "fraud_proofs/missing_signature/step_02.main.spend",
      familyPaths: [["steps", "1"]],
    },
    fraudProofMissingSignatureStep03: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature step-03",
        token: "V1FpMissingSignatureS03",
      },
      validatorTitle: "fraud_proofs/missing_signature/step_03.main.spend",
      familyPaths: [["steps", "2"]],
    },
    fraudProofMissingSignatureStep04: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature step-04",
        token: "V1FpMissingSignatureS04",
      },
      validatorTitle: "fraud_proofs/missing_signature/step_04.main.spend",
      familyPaths: [["steps", "3"]],
    },
    fraudProofMissingSignatureForcedStep: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature forced step",
        token: "V1FpMissingSigForcedStep",
      },
      validatorTitle: "fraud_proofs/missing_signature/forced_step.main.spend",
      familyPaths: [["forcedStep"]],
    },
    fraudProofMissingSignatureForcedSigner: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature forced signer",
        token: "V1FpMissingSigForcedSigner",
      },
      validatorTitle: "fraud_proofs/missing_signature/forced_signer.main.spend",
      familyPaths: [["forcedSigner"]],
    },
    fraudProofMissingSignatureForcedWitness: {
      purpose: "spend",
      reference: {
        role: "V1 fraud-proof missing-signature forced witness",
        token: "V1FpMissingSigForcedWitness",
      },
      validatorTitle:
        "fraud_proofs/missing_signature/forced_witness.main.spend",
      familyPaths: [["forcedWitness"]],
    },
  },
);
