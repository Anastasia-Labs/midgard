import { deploymentValidatorTitle as deployedTitle } from "@al-ft/midgard-core/deployment-manifest-identity";
import { Effect } from "effect";

import {
  AuthenticatedValidator,
  MintingValidator,
  SpendingValidator,
} from "../../../common.js";
import type { CertifiedFaultProofChainInputs } from "../shared.js";
import {
  buildFaultProofSpendingStep,
  buildSharedFaultProofContracts,
} from "../shared.js";
import {
  type BuildFaultProofContractsParams,
  type FraudProofChain,
} from "../types.js";

export const INVALID_SIGNATURE_FAULT_PROOF_TITLES = {
  step01: deployedTitle("fraudProofInvalidSignature"),
  step02: deployedTitle("fraudProofInvalidSignatureStep02"),
} as const;

export type InvalidSignatureFaultProofContracts = {
  readonly computationThread: MintingValidator;
  readonly fraudProof: AuthenticatedValidator;
  readonly fieldPreimageCertificate: MintingValidator;
  readonly invalidSignature: FraudProofChain & {
    readonly steps: readonly [SpendingValidator, SpendingValidator];
  };
};

export type BuildInvalidSignatureFaultProofContractsParams =
  BuildFaultProofContractsParams;

export const buildInvalidSignatureChain = ({
  blueprint,
  network,
  hubOraclePolicyId,
  computationThread,
  fraudProof,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
}: CertifiedFaultProofChainInputs): Effect.Effect<
  InvalidSignatureFaultProofContracts["invalidSignature"],
  Error
> =>
  Effect.gen(function* () {
    const invalidSignatureStep02 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      INVALID_SIGNATURE_FAULT_PROOF_TITLES.step02,
      [
        computationThread.policyId,
        fraudProof.policyId,
        fraudProofTokenAddressData,
        fieldPreimageCertificatePolicyId,
      ],
      "Failed to build invalid-signature step 02",
    );

    const invalidSignatureStep01 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      INVALID_SIGNATURE_FAULT_PROOF_TITLES.step01,
      [
        invalidSignatureStep02.spendingScriptHash,
        computationThread.policyId,
        hubOraclePolicyId,
      ],
      "Failed to build invalid-signature step 01",
    );

    return {
      firstStep: invalidSignatureStep01,
      steps: [invalidSignatureStep01, invalidSignatureStep02],
    };
  });

export const buildInvalidSignatureFaultProofContracts = (
  params: BuildInvalidSignatureFaultProofContractsParams,
): Effect.Effect<InvalidSignatureFaultProofContracts, Error> =>
  Effect.gen(function* () {
    const shared = yield* buildSharedFaultProofContracts(params);
    const invalidSignature = yield* buildInvalidSignatureChain({
      ...params,
      ...shared,
    });
    return {
      computationThread: shared.computationThread,
      fraudProof: shared.fraudProof,
      fieldPreimageCertificate: shared.fieldPreimageCertificate,
      invalidSignature,
    };
  });
