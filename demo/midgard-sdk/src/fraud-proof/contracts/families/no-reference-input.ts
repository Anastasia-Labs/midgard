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

export const NO_REFERENCE_INPUT_FAULT_PROOF_TITLES = {
  step01: deployedTitle("fraudProofNoReferenceInput"),
  step02: deployedTitle("fraudProofNoReferenceInputStep02"),
  step03: deployedTitle("fraudProofNoReferenceInputStep03"),
  step04: deployedTitle("fraudProofNoReferenceInputStep04"),
} as const;

/**
 * `no-reference-input`: a committed transaction references an input that
 * never existed in the block's prev ledger and was not produced in-block. The
 * chain mirrors `no_input`'s applied-parameter order step for step; only the
 * field lifted out of the bad transaction differs (reference inputs, not spend
 * inputs).
 */
export type NoReferenceInputFaultProofContracts = {
  readonly computationThread: MintingValidator;
  readonly fraudProof: AuthenticatedValidator;
  readonly fieldPreimageCertificate: MintingValidator;
  readonly noReferenceInput: FraudProofChain & {
    readonly steps: readonly [
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
    ];
  };
};

export type BuildNoReferenceInputFaultProofContractsParams =
  BuildFaultProofContractsParams;

export const buildNoReferenceInputChain = ({
  blueprint,
  network,
  hubOraclePolicyId,
  computationThread,
  fraudProof,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
}: CertifiedFaultProofChainInputs): Effect.Effect<
  NoReferenceInputFaultProofContracts["noReferenceInput"],
  Error
> =>
  Effect.gen(function* () {
    const step04 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NO_REFERENCE_INPUT_FAULT_PROOF_TITLES.step04,
      [
        fraudProof.policyId,
        fraudProofTokenAddressData,
        computationThread.policyId,
      ],
      "Failed to build no-reference-input step 04",
    );

    const step03 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NO_REFERENCE_INPUT_FAULT_PROOF_TITLES.step03,
      [step04.spendingScriptHash, computationThread.policyId],
      "Failed to build no-reference-input step 03",
    );

    const step02 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NO_REFERENCE_INPUT_FAULT_PROOF_TITLES.step02,
      [
        step03.spendingScriptHash,
        computationThread.policyId,
        fieldPreimageCertificatePolicyId,
      ],
      "Failed to build no-reference-input step 02",
    );

    const step01 = yield* buildFaultProofSpendingStep(
      { blueprint, network },
      NO_REFERENCE_INPUT_FAULT_PROOF_TITLES.step01,
      [
        step02.spendingScriptHash,
        computationThread.policyId,
        hubOraclePolicyId,
      ],
      "Failed to build no-reference-input step 01",
    );

    return {
      firstStep: step01,
      steps: [step01, step02, step03, step04],
    };
  });

export const buildNoReferenceInputFaultProofContracts = (
  params: BuildNoReferenceInputFaultProofContractsParams,
): Effect.Effect<NoReferenceInputFaultProofContracts, Error> =>
  Effect.gen(function* () {
    const shared = yield* buildSharedFaultProofContracts(params);
    const noReferenceInput = yield* buildNoReferenceInputChain({
      ...params,
      ...shared,
    });
    return {
      computationThread: shared.computationThread,
      fraudProof: shared.fraudProof,
      fieldPreimageCertificate: shared.fieldPreimageCertificate,
      noReferenceInput,
    };
  });
