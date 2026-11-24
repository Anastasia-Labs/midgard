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

export const RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES = {
  step01: deployedTitle("fraudProofResolvedOutputNonCanonical"),
  step01PreState: deployedTitle(
    "fraudProofResolvedOutputNonCanonicalStep01PreState",
  ),
  step02: deployedTitle("fraudProofResolvedOutputNonCanonicalStep02"),
  step03: deployedTitle("fraudProofResolvedOutputNonCanonicalStep03"),
  step04: deployedTitle("fraudProofResolvedOutputNonCanonicalStep04"),
  step04Datum: deployedTitle("fraudProofResolvedOutputNonCanonicalStep04Datum"),
  step05: deployedTitle("fraudProofResolvedOutputNonCanonicalStep05"),
} as const;

export type ResolvedOutputNonCanonicalFaultProofContracts = {
  readonly computationThread: MintingValidator;
  readonly fraudProof: AuthenticatedValidator;
  readonly fieldPreimageCertificate: MintingValidator;
  readonly resolvedOutputNonCanonical: FraudProofChain & {
    readonly steps: readonly [
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
      SpendingValidator,
    ];
  };
};

export type BuildResolvedOutputNonCanonicalFaultProofContractsParams =
  BuildFaultProofContractsParams;

export const buildResolvedOutputNonCanonicalChain = ({
  blueprint,
  network,
  hubOraclePolicyId,
  computationThread,
  fraudProof,
  fraudProofTokenAddressData,
  fieldPreimageCertificatePolicyId,
}: CertifiedFaultProofChainInputs): Effect.Effect<
  ResolvedOutputNonCanonicalFaultProofContracts["resolvedOutputNonCanonical"],
  Error
> =>
  Effect.gen(function* () {
    const context = { blueprint, network };
    const step05 = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step05,
      [
        fraudProof.policyId,
        fraudProofTokenAddressData,
        computationThread.policyId,
      ],
      "Failed to build resolved-output-non-canonical step 05",
    );
    const step04Datum = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step04Datum,
      [step05.spendingScriptHash, computationThread.policyId],
      "Failed to build resolved-output-non-canonical step 04 datum",
    );
    const step04 = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step04,
      [
        step04Datum.spendingScriptHash,
        step05.spendingScriptHash,
        computationThread.policyId,
      ],
      "Failed to build resolved-output-non-canonical step 04",
    );
    const step03 = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step03,
      [step04.spendingScriptHash, computationThread.policyId],
      "Failed to build resolved-output-non-canonical step 03",
    );
    const step02 = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step02,
      [
        step03.spendingScriptHash,
        step05.spendingScriptHash,
        computationThread.policyId,
        fieldPreimageCertificatePolicyId,
      ],
      "Failed to build resolved-output-non-canonical step 02",
    );
    const step01PreState = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step01PreState,
      [step02.spendingScriptHash, computationThread.policyId],
      "Failed to build resolved-output-non-canonical step 01 pre-state",
    );
    const step01 = yield* buildFaultProofSpendingStep(
      context,
      RESOLVED_OUTPUT_NON_CANONICAL_FAULT_PROOF_TITLES.step01,
      [
        step01PreState.spendingScriptHash,
        computationThread.policyId,
        hubOraclePolicyId,
      ],
      "Failed to build resolved-output-non-canonical step 01",
    );
    return {
      firstStep: step01,
      steps: [
        step01,
        step01PreState,
        step02,
        step03,
        step04,
        step04Datum,
        step05,
      ],
    };
  });

export const buildResolvedOutputNonCanonicalFaultProofContracts = (
  params: BuildResolvedOutputNonCanonicalFaultProofContractsParams,
): Effect.Effect<ResolvedOutputNonCanonicalFaultProofContracts, Error> =>
  Effect.gen(function* () {
    const shared = yield* buildSharedFaultProofContracts(params);
    const resolvedOutputNonCanonical =
      yield* buildResolvedOutputNonCanonicalChain({ ...params, ...shared });
    return { ...shared, resolvedOutputNonCanonical };
  });
