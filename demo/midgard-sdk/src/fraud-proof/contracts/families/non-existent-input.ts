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

export const NON_EXISTENT_INPUT_FAULT_PROOF_TITLES = {
  step01: deployedTitle("fraudProofNonExistentInput"),
  step02: deployedTitle("fraudProofNonExistentInputStep02"),
  step03: deployedTitle("fraudProofNonExistentInputStep03"),
  step04: deployedTitle("fraudProofNonExistentInputStep04"),
} as const;

export type NonExistentInputFaultProofContracts = {
  readonly computationThread: MintingValidator;
  readonly fraudProof: AuthenticatedValidator;
  readonly fieldPreimageCertificate: MintingValidator;
  readonly nonExistentInput: FraudProofChain & {
    readonly steps: readonly [
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
    ];
  };
};

export type BuildNonExistentInputFaultProofContractsParams =
  BuildFaultProofContractsParams;

export const buildNonExistentInputChain = ({
  blueprint,
  network,
  hubOraclePolicyId,
  computationThread,
  fraudProof,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
}: CertifiedFaultProofChainInputs): Effect.Effect<
  NonExistentInputFaultProofContracts["nonExistentInput"],
  Error
> =>
  Effect.gen(function* () {
    const step04 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NON_EXISTENT_INPUT_FAULT_PROOF_TITLES.step04,
      [
        fraudProof.policyId,
        fraudProofTokenAddressData,
        computationThread.policyId,
      ],
      "Failed to build non-existent-input step 04",
    );

    const step03 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NON_EXISTENT_INPUT_FAULT_PROOF_TITLES.step03,
      [step04.spendingScriptHash, computationThread.policyId],
      "Failed to build non-existent-input step 03",
    );

    const step02 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NON_EXISTENT_INPUT_FAULT_PROOF_TITLES.step02,
      [
        step03.spendingScriptHash,
        computationThread.policyId,
        fieldPreimageCertificatePolicyId,
      ],
      "Failed to build non-existent-input step 02",
    );

    const step01 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NON_EXISTENT_INPUT_FAULT_PROOF_TITLES.step01,
      [
        step02.spendingScriptHash,
        computationThread.policyId,
        hubOraclePolicyId,
      ],
      "Failed to build non-existent-input step 01",
    );

    return {
      firstStep: step01,
      steps: [step01, step02, step03, step04],
    };
  });

export const buildNonExistentInputFaultProofContracts = (
  params: BuildNonExistentInputFaultProofContractsParams,
): Effect.Effect<NonExistentInputFaultProofContracts, Error> =>
  Effect.gen(function* () {
    const shared = yield* buildSharedFaultProofContracts(params);
    const nonExistentInput = yield* buildNonExistentInputChain({
      ...params,
      ...shared,
    });
    return {
      computationThread: shared.computationThread,
      fraudProof: shared.fraudProof,
      fieldPreimageCertificate: shared.fieldPreimageCertificate,
      nonExistentInput,
    };
  });
