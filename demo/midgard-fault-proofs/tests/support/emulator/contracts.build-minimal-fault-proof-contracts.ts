import {
  type L1SlotConfig,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import {
  AddressData,
  addressDataFromBech32,
  type AuthenticatedValidator,
  buildCorrectionLockValidator,
  buildStateQueueValidator,
  FAULT_PROOF_SHARED_TITLES,
  type MidgardValidators,
  type MintingValidator as SdkMintingValidator,
  parseFaultProofBlueprint,
} from "@al-ft/midgard-sdk/core";
import {
  buildCanonicalDecodabilityFaultProofContracts,
  buildCommittedFieldShapeFaultProofContracts,
  buildDaHashPreimageFaultProofContracts,
  buildDistinctAssetAccumulationLimitFaultProofContracts,
  buildDoubleSpendFaultProofContracts,
  buildDoubleWithdrawFaultProofContracts,
  buildExecutionNativeScriptInvalidFaultProofContracts,
  buildExecutionSourceScriptDecodingFaultProofContracts,
  buildFabricatedDepositFaultProofContracts,
  buildFabricatedWithdrawalFaultProofContracts,
  buildFieldItemWidthIllegalFaultProofContracts,
  buildFieldPreimageLengthMismatchFaultProofContracts,
  buildInputNoIdxFaultProofContracts,
  buildInputSetUniquenessFaultProofContracts,
  buildInvalidRangeFaultProofContracts,
  buildInvalidSignatureFaultProofContracts,
  buildL2TxMistagFaultProofContracts,
  buildMinAdaFaultProofContracts,
  buildMinFeeFaultProofContracts,
  buildMintAuthorizationFaultProofContracts,
  buildMintDeclaredAssetLimitFaultProofContracts,
  buildMintItemNonCanonicalFaultProofContracts,
  buildMissingRedeemerFaultProofContracts,
  buildMissingScriptSourceFaultProofContracts,
  buildMissingSignatureFaultProofContracts,
  buildNativeScriptDecodingFaultProofContracts,
  buildNonExistentInputFaultProofContracts,
  buildNoReferenceInputFaultProofContracts,
  buildObserverOrderInvalidFaultProofContracts,
  buildObserversForbiddenOnUntaggedNetworkFaultProofContracts,
  buildOutputReferenceScriptDecodingFaultProofContracts,
  buildProtectedOutputSignerMissingFaultProofContracts,
  buildReceivePurposeLanguageFaultProofContracts,
  buildRedeemerCanonicityFaultProofContracts,
  buildReferenceInputNoIdxFaultProofContracts,
  buildResolvedOutputNonCanonicalFaultProofContracts,
  buildScriptIntegrityHashMismatchFaultProofContracts,
  buildScriptIntegrityHashMissingFaultProofContracts,
  buildSpendInputSignerMissingFaultProofContracts,
  buildTransactionOutputNonCanonicalFaultProofContracts,
  buildTransitionTraceFaultProofContracts,
  buildUnusedRedeemerFaultProofContracts,
  buildUnusedScriptWitnessFaultProofContracts,
  buildValidationCaseContracts,
  buildValidationTraceDisputeFaultProofContracts,
  buildValueNotPreservedFaultProofContracts,
  buildWithdrawalMistagFaultProofContracts,
  buildWithdrawnInputFaultProofContracts,
  buildWithdrawnReferenceInputFaultProofContracts,
  buildWitnessScriptDecodingFaultProofContracts,
  buildZeroInputFaultProofContracts,
  FABRICATED_DEPOSIT_FRAUD_CATEGORY_ID,
  FABRICATED_WITHDRAWAL_FRAUD_CATEGORY_ID,
  type FaultProofContractChains,
  fraudProofContractsToFirstSteps,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  buildHubOracleMintingValidator,
  buildTxOrderValidators,
} from "@al-ft/midgard-sdk/users";
import {
  credentialToAddress,
  Data,
  scriptHashToCredential,
  type SpendingValidator,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { expect } from "vitest";

import { type CanonicalDecodabilityContracts } from "../../../src/canonical-decodability/contracts.js";
import { type CommittedFieldShapeContracts } from "../../../src/committed-field-shape/contracts.js";
import { type DirectPurposeContracts } from "../../../src/direct-purpose-family/family.js";
import { type DoubleWithdrawContracts } from "../../../src/double-withdraw/contracts.js";
import { type InputSetUniquenessContracts } from "../../../src/input-set-uniqueness/contracts.js";
import { type L2TxMistagContracts } from "../../../src/l2-tx-mistag/contracts.js";
import { type MinAdaContracts } from "../../../src/min-ada/contracts.js";
import { type MinFeeContracts } from "../../../src/min-fee-contracts.js";
import { type MintAuthorizationContracts } from "../../../src/mint-authorization/contracts.js";
import { type MissingSignatureContracts } from "../../../src/missing-signature/contracts.js";
import { type NativeScriptDecodingContracts } from "../../../src/native-script-decoding/contracts.js";
import { type FabricatedDepositContracts } from "../../../src/submit-fabricated-deposit-step-01.js";
import { type FabricatedWithdrawalContracts } from "../../../src/submit-fabricated-withdrawal-step-01.js";
import { type ValueNotPreservedContracts } from "../../../src/value-not-preserved/contracts.js";
import { type WithdrawalMistagContracts } from "../../../src/withdrawal-mistag/contracts.js";
import { type WithdrawnInputContracts } from "../../../src/withdrawn-input/contracts.js";
import { type WithdrawnReferenceInputContracts } from "../../../src/withdrawn-reference-input/contracts.js";
import {
  applyCompiledScript,
  type Blueprint,
  getCompiledScript,
  network,
} from "./blueprints.js";
import { buildOperatorDirectoryValidators } from "./contracts.operator-directory.js";
import {
  makeAlwaysSucceedsContracts,
  makeAuthenticatedValidator,
  makeIsolatedAlwaysSucceedsAuthenticatedValidator,
  makeMintingValidator,
  makeSpendingValidator,
  makeWithdrawalValidator,
} from "./validators.js";
import { dummyAvailabilityChallengePolicyId } from "./validators.make-isolated-always-succeeds-authenticated-validator.js";

export const buildMinimalFaultProofContracts = async (
  realBlueprint: Blueprint,
  alwaysBlueprint: Blueprint,
  nonceUtxo: UTxO,
  {
    realNonExistentInput = false,
    realInvalidRange = false,
    realTransitionTrace = false,
    eventHistoryBounds = {
      inlineLimitBytes: 512n,
      maxPayloadBytes: 5000n,
      maxPayloadNodes: 512n,
    },
    realZeroInput = false,
    realDaHashPreimage = false,
    realFabricatedDeposit = false,
    realFabricatedWithdrawal = false,
    realInputNoIdx = false,
    realNoReferenceInput = false,
    realReferenceInputNoIdx = false,
    realInvalidSignature = false,
    realValidationTraceDispute = false,
    realNativeScriptDecoding = false,
    realMissingRedeemer = false,
    realMissingScriptSource = false,
    realUnusedRedeemer = false,
    realReceivePurposeLanguage = false,
    realMissingSignature = false,
    realMinAda = false,
    realCanonicalDecodability = false,
    realCommittedFieldShape = false,
    realFieldItemWidthIllegal = false,
    realRedeemerCanonicity = false,
    realFieldPreimageLengthMismatch = false,
    realWitnessScriptDecoding = false,
    realScriptIntegrityHashMissing = false,
    realScriptIntegrityHashMismatch = false,
    realDistinctAssetAccumulationLimit = false,
    realUnusedScriptWitness = false,
    realWithdrawnReferenceInput = false,
    realMinFee = false,
    realDoubleWithdraw = false,
    realSettlement = false,
    realTxOrder = false,
    realL2TxMistag = false,
    realWithdrawnInput = false,
    realWithdrawalMistag = false,
    realInputSetUniqueness = false,
    realValueNotPreserved = false,
    realMintAuthorization = false,
    realMintDeclaredAssetLimit = false,
    realTransactionOutputNonCanonical = false,
    realMintItemNonCanonical = false,
    realResolvedOutputNonCanonical = false,
    realSpendInputSignerMissing = false,
    realProtectedOutputSignerMissing = false,
    realObserversForbiddenOnUntaggedNetwork = false,
    realObserverOrderInvalid = false,
    realOutputReferenceScriptDecoding = false,
    realExecutionSourceScriptDecoding = false,
    realExecutionNativeScriptInvalid = false,
    alwaysFraudProofCatalogue = false,
    alwaysStateQueue = false,
    referenceScriptAuthPolicyId,
    l1SlotConfig = NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
  }: {
    readonly realNonExistentInput?: boolean;
    readonly realInvalidRange?: boolean;
    readonly realTransitionTrace?: boolean;
    readonly eventHistoryBounds?: {
      inlineLimitBytes: bigint;
      maxPayloadBytes: bigint;
      maxPayloadNodes: bigint;
    };
    readonly realZeroInput?: boolean;
    readonly realDaHashPreimage?: boolean;
    readonly realFabricatedDeposit?: boolean;
    readonly realFabricatedWithdrawal?: boolean;
    readonly realInputNoIdx?: boolean;
    readonly realNoReferenceInput?: boolean;
    readonly realReferenceInputNoIdx?: boolean;
    readonly realInvalidSignature?: boolean;
    readonly realValidationTraceDispute?: boolean;
    readonly realNativeScriptDecoding?: boolean;
    readonly realMissingRedeemer?: boolean;
    readonly realMissingScriptSource?: boolean;
    readonly realUnusedRedeemer?: boolean;
    readonly realReceivePurposeLanguage?: boolean;
    readonly realMissingSignature?: boolean;
    readonly realMinAda?: boolean;
    readonly realCanonicalDecodability?: boolean;
    readonly realCommittedFieldShape?: boolean;
    readonly realFieldItemWidthIllegal?: boolean;
    readonly realRedeemerCanonicity?: boolean;
    readonly realFieldPreimageLengthMismatch?: boolean;
    readonly realWitnessScriptDecoding?: boolean;
    readonly realScriptIntegrityHashMissing?: boolean;
    readonly realScriptIntegrityHashMismatch?: boolean;
    readonly realDistinctAssetAccumulationLimit?: boolean;
    readonly realUnusedScriptWitness?: boolean;
    readonly realWithdrawnReferenceInput?: boolean;
    readonly realMinFee?: boolean;
    readonly realDoubleWithdraw?: boolean;
    readonly realSettlement?: boolean;
    readonly realTxOrder?: boolean;
    readonly realL2TxMistag?: boolean;
    readonly realWithdrawnInput?: boolean;
    readonly realWithdrawalMistag?: boolean;
    readonly realInputSetUniqueness?: boolean;
    readonly realValueNotPreserved?: boolean;
    readonly realMintAuthorization?: boolean;
    readonly realMintDeclaredAssetLimit?: boolean;
    readonly realTransactionOutputNonCanonical?: boolean;
    readonly realMintItemNonCanonical?: boolean;
    readonly realResolvedOutputNonCanonical?: boolean;
    readonly realSpendInputSignerMissing?: boolean;
    readonly realProtectedOutputSignerMissing?: boolean;
    readonly realObserversForbiddenOnUntaggedNetwork?: boolean;
    readonly realObserverOrderInvalid?: boolean;
    readonly realOutputReferenceScriptDecoding?: boolean;
    readonly realExecutionSourceScriptDecoding?: boolean;
    readonly realExecutionNativeScriptInvalid?: boolean;
    readonly alwaysFraudProofCatalogue?: boolean;
    /**
     * Test-only admission bypass for faults whose malformed header is rejected
     * by the production state queue before the fault-proof family can observe
     * it. The family under test, computation-thread policies, fraud-proof
     * policy, and removal path remain their production implementations.
     */
    readonly alwaysStateQueue?: boolean;
    readonly referenceScriptAuthPolicyId?: string;
    /**
     * The state-queue commit yield's slot mapping. Every emulator deployment
     * keeps the Preprod default and starts its emulator on a whole second, so
     * the emulator's slot boundaries fall on this mapping's and a committed
     * header's `block_slot` names its commit slot.
     */
    readonly l1SlotConfig?: L1SlotConfig;
  } = {},
): Promise<
  MidgardValidators & {
    /** The slot mapping the state-queue commit yield was built with. */
    readonly l1SlotConfig: L1SlotConfig;
    readonly computationThread: SdkMintingValidator;
    readonly fabricatedDeposit?: FabricatedDepositContracts;
    readonly fabricatedWithdrawal?: FabricatedWithdrawalContracts;
    readonly nativeScriptDecoding?: NativeScriptDecodingContracts;
    readonly missingRedeemer?: DirectPurposeContracts;
    readonly missingScriptSource?: DirectPurposeContracts;
    readonly unusedRedeemer?: DirectPurposeContracts;
    readonly receivePurposeLanguage?: DirectPurposeContracts;
    readonly scriptIntegrityHashMismatch?: DirectPurposeContracts;
    readonly distinctAssetAccumulationLimit?: DirectPurposeContracts;
    readonly unusedScriptWitness?: DirectPurposeContracts;
    readonly missingSignature?: MissingSignatureContracts;
    readonly minAda?: MinAdaContracts;
    readonly canonicalDecodability?: CanonicalDecodabilityContracts;
    readonly committedFieldShape?: CommittedFieldShapeContracts;
    readonly withdrawnReferenceInput?: WithdrawnReferenceInputContracts;
    readonly minFee?: MinFeeContracts;
    readonly doubleWithdraw?: DoubleWithdrawContracts;
    readonly l2TxMistag?: L2TxMistagContracts;
    readonly withdrawnInput?: WithdrawnInputContracts;
    readonly withdrawalMistag?: WithdrawalMistagContracts;
    readonly inputSetUniqueness?: InputSetUniquenessContracts;
    readonly valueNotPreserved?: ValueNotPreservedContracts;
    readonly mintAuthorization?: MintAuthorizationContracts;
    readonly executionSourceScriptDecoding?: DirectPurposeContracts;
    readonly executionNativeScriptInvalid?: DirectPurposeContracts;
  }
> => {
  // Wires the real hub-oracle, catalogue, operator-directory, scheduler and
  // state-queue validators around the selected real fault-proof families.
  const parsedBlueprint = parseFaultProofBlueprint(realBlueprint);
  const base = makeAlwaysSucceedsContracts(alwaysBlueprint);
  const hubOracle = buildHubOracleMintingValidator({
    blueprint: parsedBlueprint,
    oneShotOutRef: nonceUtxo,
  });
  const hubOracleAuth: AuthenticatedValidator = {
    ...hubOracle,
    spendingScriptCBOR: hubOracle.mintingScriptCBOR,
    spendingScript: hubOracle.mintingScript as SpendingValidator,
    spendingScriptHash: hubOracle.policyId,
    spendingScriptAddress: credentialToAddress(
      network,
      scriptHashToCredential(hubOracle.policyId),
    ),
  };
  const settlementMinting = makeMintingValidator(
    applyCompiledScript(parsedBlueprint, "settlement.mint.mint", [
      hubOracle.policyId,
    ]),
  );
  const withHubOracle = {
    ...base,
    hubOracle: hubOracleAuth,
    ...(realTxOrder
      ? buildTxOrderValidators({
          blueprint: parsedBlueprint,
          network,
          hubOraclePolicyId: hubOracle.policyId,
        })
      : {}),
    ...(realSettlement
      ? {
          settlement: {
            ...settlementMinting,
            ...makeSpendingValidator(
              applyCompiledScript(parsedBlueprint, "settlement.spend.spend", [
                hubOracle.policyId,
                settlementMinting.policyId,
              ]),
            ),
          },
        }
      : {}),
  };

  const fraudProofCatalogue = alwaysFraudProofCatalogue
    ? withHubOracle.fraudProofCatalogue
    : makeAuthenticatedValidator(
        applyCompiledScript(
          parsedBlueprint,
          "fraud_proof_catalogue.mint.mint",
          [hubOracle.policyId],
        ),
        getCompiledScript(parsedBlueprint, "fraud_proof_catalogue.spend.else"),
      );
  const withCatalogue = {
    ...withHubOracle,
    fraudProofCatalogue,
  };

  const doubleSpendContracts = await Effect.runPromise(
    buildDoubleSpendFaultProofContracts({
      blueprint: parsedBlueprint,
      network,
      hubOraclePolicyId: hubOracle.policyId,
      fraudProofCataloguePolicyId: fraudProofCatalogue.policyId,
    }),
  );
  // The operator directories slash for a lost validation-case defense on the
  // award's receipt policy, which the case contracts fix from the deployment
  // nonce and the shared computation-thread policy alone.
  const disputeBondLovelace = 10_000_000_000n;
  const caseContracts = buildValidationCaseContracts({
    blueprint: parsedBlueprint,
    network,
    hubOraclePolicyId: hubOracle.policyId,
    computationThreadPolicyId: doubleSpendContracts.computationThread.policyId,
    disputeBondLovelace,
    caseConfigInitializationNonce: nonceUtxo,
  });
  const lostDefenseReceiptPolicyId = caseContracts.award.policyId;

  const withActiveOperators = {
    ...withCatalogue,
    ...buildOperatorDirectoryValidators({
      realBlueprint,
      hubOraclePolicyId: hubOracle.policyId,
      lostDefenseReceiptPolicyId,
    }),
  };

  // Every real family must share the double-spend family's fraud-proof policy:
  // the catalogue, the computation-thread mints, and removal all key on that
  // one policy, so a family compiling to a different policy id is a
  // parameterization bug.
  const buildFamilyContracts = async <
    T extends { readonly fraudProof: { readonly policyId: string } },
    E,
  >(
    enabled: boolean,
    build: (args: {
      readonly blueprint: ReturnType<typeof parseFaultProofBlueprint>;
      readonly network: typeof network;
      readonly hubOraclePolicyId: string;
      readonly fraudProofCataloguePolicyId: string;
      readonly referenceScriptAuthPolicyId: string;
      readonly eventHistoryBounds: {
        inlineLimitBytes: bigint;
        maxPayloadBytes: bigint;
        maxPayloadNodes: bigint;
      };
      readonly l1SlotConfig: typeof NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod;
      readonly disputeBondLovelace: bigint;
      readonly caseConfigInitializationNonce: UTxO;
    }) => Effect.Effect<T, E>,
  ): Promise<T | undefined> => {
    if (!enabled) {
      return undefined;
    }
    const familyContracts = await Effect.runPromise(
      build({
        eventHistoryBounds,
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        disputeBondLovelace,
        caseConfigInitializationNonce: nonceUtxo,
        blueprint: parsedBlueprint,
        network,
        hubOraclePolicyId: hubOracle.policyId,
        fraudProofCataloguePolicyId: fraudProofCatalogue.policyId,
        referenceScriptAuthPolicyId:
          referenceScriptAuthPolicyId ?? base.referenceScriptAuth.policyId,
      }),
    );
    expect(familyContracts.fraudProof.policyId).toBe(
      doubleSpendContracts.fraudProof.policyId,
    );
    return familyContracts;
  };
  const nonExistentInputContracts = await buildFamilyContracts(
    realNonExistentInput,
    buildNonExistentInputFaultProofContracts,
  );
  const invalidRangeContracts = await buildFamilyContracts(
    realInvalidRange,
    buildInvalidRangeFaultProofContracts,
  );
  const transitionTraceContracts = await buildFamilyContracts(
    realTransitionTrace,
    buildTransitionTraceFaultProofContracts,
  );
  const validationTraceDisputeContracts = await buildFamilyContracts(
    realValidationTraceDispute,
    buildValidationTraceDisputeFaultProofContracts,
  );
  if (validationTraceDisputeContracts !== undefined) {
    expect(
      validationTraceDisputeContracts.validationTraceDispute.award.policyId,
    ).toBe(lostDefenseReceiptPolicyId);
  }
  const zeroInputContracts = await buildFamilyContracts(
    realZeroInput,
    buildZeroInputFaultProofContracts,
  );
  const daHashPreimageContracts = await buildFamilyContracts(
    realDaHashPreimage,
    buildDaHashPreimageFaultProofContracts,
  );
  const fabricatedDepositContracts = await buildFamilyContracts(
    realFabricatedDeposit,
    buildFabricatedDepositFaultProofContracts,
  );
  const fabricatedWithdrawalContracts = await buildFamilyContracts(
    realFabricatedWithdrawal,
    buildFabricatedWithdrawalFaultProofContracts,
  );
  const inputNoIdxContracts = await buildFamilyContracts(
    realInputNoIdx,
    buildInputNoIdxFaultProofContracts,
  );
  const noReferenceInputContracts = await buildFamilyContracts(
    realNoReferenceInput,
    buildNoReferenceInputFaultProofContracts,
  );
  const referenceInputNoIdxContracts = await buildFamilyContracts(
    realReferenceInputNoIdx,
    buildReferenceInputNoIdxFaultProofContracts,
  );
  const invalidSignatureContracts = await buildFamilyContracts(
    realInvalidSignature,
    buildInvalidSignatureFaultProofContracts,
  );
  const minFeeContracts = await buildFamilyContracts(
    realMinFee,
    buildMinFeeFaultProofContracts,
  );
  const nativeScriptDecodingContracts = await buildFamilyContracts(
    realNativeScriptDecoding,
    buildNativeScriptDecodingFaultProofContracts,
  );
  const missingRedeemerContracts = await buildFamilyContracts(
    realMissingRedeemer,
    buildMissingRedeemerFaultProofContracts,
  );
  const missingScriptSourceContracts = await buildFamilyContracts(
    realMissingScriptSource,
    buildMissingScriptSourceFaultProofContracts,
  );
  const unusedRedeemerContracts = await buildFamilyContracts(
    realUnusedRedeemer,
    buildUnusedRedeemerFaultProofContracts,
  );
  const receivePurposeLanguageContracts = await buildFamilyContracts(
    realReceivePurposeLanguage,
    buildReceivePurposeLanguageFaultProofContracts,
  );
  const scriptIntegrityHashMismatchContracts = await buildFamilyContracts(
    realScriptIntegrityHashMismatch,
    buildScriptIntegrityHashMismatchFaultProofContracts,
  );
  const distinctAssetAccumulationLimitContracts = await buildFamilyContracts(
    realDistinctAssetAccumulationLimit,
    buildDistinctAssetAccumulationLimitFaultProofContracts,
  );
  const unusedScriptWitnessContracts = await buildFamilyContracts(
    realUnusedScriptWitness,
    buildUnusedScriptWitnessFaultProofContracts,
  );
  const missingSignatureContracts = await buildFamilyContracts(
    realMissingSignature,
    buildMissingSignatureFaultProofContracts,
  );
  const minAdaContracts = await buildFamilyContracts(
    realMinAda,
    buildMinAdaFaultProofContracts,
  );
  const withdrawnReferenceInputContracts = await buildFamilyContracts(
    realWithdrawnReferenceInput,
    buildWithdrawnReferenceInputFaultProofContracts,
  );
  const canonicalDecodabilityContracts = await buildFamilyContracts(
    realCanonicalDecodability,
    buildCanonicalDecodabilityFaultProofContracts,
  );
  const committedFieldShapeContracts = await buildFamilyContracts(
    realCommittedFieldShape,
    buildCommittedFieldShapeFaultProofContracts,
  );
  const fieldItemWidthIllegalContracts = await buildFamilyContracts(
    realFieldItemWidthIllegal,
    buildFieldItemWidthIllegalFaultProofContracts,
  );
  const redeemerCanonicityContracts = await buildFamilyContracts(
    realRedeemerCanonicity,
    buildRedeemerCanonicityFaultProofContracts,
  );
  const fieldPreimageLengthMismatchContracts = await buildFamilyContracts(
    realFieldPreimageLengthMismatch,
    buildFieldPreimageLengthMismatchFaultProofContracts,
  );
  const witnessScriptDecodingContracts = await buildFamilyContracts(
    realWitnessScriptDecoding,
    buildWitnessScriptDecodingFaultProofContracts,
  );
  const scriptIntegrityHashMissingContracts = await buildFamilyContracts(
    realScriptIntegrityHashMissing,
    buildScriptIntegrityHashMissingFaultProofContracts,
  );
  const withdrawnInputContracts = await buildFamilyContracts(
    realWithdrawnInput,
    buildWithdrawnInputFaultProofContracts,
  );
  const withdrawalMistagContracts = await buildFamilyContracts(
    realWithdrawalMistag,
    buildWithdrawalMistagFaultProofContracts,
  );
  const doubleWithdrawContracts = await buildFamilyContracts(
    realDoubleWithdraw,
    buildDoubleWithdrawFaultProofContracts,
  );
  const l2TxMistagContracts = await buildFamilyContracts(
    realL2TxMistag,
    buildL2TxMistagFaultProofContracts,
  );
  const valueNotPreservedContracts = await buildFamilyContracts(
    realValueNotPreserved,
    buildValueNotPreservedFaultProofContracts,
  );
  const inputSetUniquenessContracts = await buildFamilyContracts(
    realInputSetUniqueness,
    buildInputSetUniquenessFaultProofContracts,
  );
  const mintAuthorizationContracts = await buildFamilyContracts(
    realMintAuthorization,
    buildMintAuthorizationFaultProofContracts,
  );
  // Centrally registered proof-thread families: their lifecycle suites drive
  // the very chain the catalogue root folds, so the real chain is opt-in here
  // exactly like every other real family above.
  const mintDeclaredAssetLimitContracts = await buildFamilyContracts(
    realMintDeclaredAssetLimit,
    buildMintDeclaredAssetLimitFaultProofContracts,
  );
  const transactionOutputNonCanonicalContracts = await buildFamilyContracts(
    realTransactionOutputNonCanonical,
    buildTransactionOutputNonCanonicalFaultProofContracts,
  );
  const mintItemNonCanonicalContracts = await buildFamilyContracts(
    realMintItemNonCanonical,
    buildMintItemNonCanonicalFaultProofContracts,
  );
  const resolvedOutputNonCanonicalContracts = await buildFamilyContracts(
    realResolvedOutputNonCanonical,
    buildResolvedOutputNonCanonicalFaultProofContracts,
  );
  const spendInputSignerMissingContracts = await buildFamilyContracts(
    realSpendInputSignerMissing,
    buildSpendInputSignerMissingFaultProofContracts,
  );
  const protectedOutputSignerMissingContracts = await buildFamilyContracts(
    realProtectedOutputSignerMissing,
    buildProtectedOutputSignerMissingFaultProofContracts,
  );
  const observersForbiddenOnUntaggedNetworkContracts =
    await buildFamilyContracts(
      realObserversForbiddenOnUntaggedNetwork,
      buildObserversForbiddenOnUntaggedNetworkFaultProofContracts,
    );
  const observerOrderInvalidContracts = await buildFamilyContracts(
    realObserverOrderInvalid,
    buildObserverOrderInvalidFaultProofContracts,
  );
  const outputReferenceScriptDecodingContracts = await buildFamilyContracts(
    realOutputReferenceScriptDecoding,
    buildOutputReferenceScriptDecodingFaultProofContracts,
  );
  const executionSourceScriptDecodingContracts = await buildFamilyContracts(
    realExecutionSourceScriptDecoding,
    buildExecutionSourceScriptDecodingFaultProofContracts,
  );
  const executionNativeScriptInvalidContracts = await buildFamilyContracts(
    realExecutionNativeScriptInvalid,
    buildExecutionNativeScriptInvalidFaultProofContracts,
  );
  const activeOperatorsAddressData = await Effect.runPromise(
    addressDataFromBech32(
      withActiveOperators.activeOperators.spendingScriptAddress,
    ).pipe(
      Effect.map((addressData) => Data.from(Data.to(addressData, AddressData))),
    ),
  );
  const schedulerMinting = makeMintingValidator(
    applyCompiledScript(parsedBlueprint, "scheduler.mint.mint", [
      hubOracle.policyId,
    ]),
  );
  const scheduler: AuthenticatedValidator = {
    ...schedulerMinting,
    ...makeSpendingValidator(
      applyCompiledScript(parsedBlueprint, "scheduler.spend.spend", [
        withActiveOperators.registeredOperators.policyId,
        activeOperatorsAddressData,
        withActiveOperators.activeOperators.policyId,
        schedulerMinting.policyId,
        hubOracle.policyId,
      ]),
    ),
  };
  const withScheduler = {
    ...withActiveOperators,
    scheduler,
  };
  const availabilityChallengePolicyId =
    dummyAvailabilityChallengePolicyId(alwaysBlueprint);
  const correctionLock = await Effect.runPromise(
    buildCorrectionLockValidator({
      blueprint: parsedBlueprint,
      network,
      hubOraclePolicyId: hubOracle.policyId,
      availabilityChallengePolicyId,
    }),
  );
  const productionStateQueue = await Effect.runPromise(
    buildStateQueueValidator({
      blueprint: parsedBlueprint,
      network,
      hubOraclePolicyId: hubOracle.policyId,
      correctionLockScriptHash: correctionLock.spendingScriptHash,
      activeOperatorsPolicyId: withScheduler.activeOperators.policyId,
      activeOperatorsAddress:
        withScheduler.activeOperators.spendingScriptAddress,
      retiredOperatorsPolicyId: withScheduler.retiredOperators.policyId,
      schedulerPolicyId: withScheduler.scheduler.policyId,
      fraudProofPolicyId: doubleSpendContracts.fraudProof.policyId,
      settlementPolicyId: withScheduler.settlement.policyId,
      daAttestationPolicyId: withScheduler.daAttestation.policyId,
      availabilityChallengePolicyId,
      referenceScriptAuthPolicyId:
        referenceScriptAuthPolicyId ?? base.referenceScriptAuth.policyId,
      l1SlotConfig,
    }),
  );
  const stateQueue = alwaysStateQueue
    ? (() => {
        const isolated = makeIsolatedAlwaysSucceedsAuthenticatedValidator();
        const yieldValidator = makeWithdrawalValidator(
          isolated.mintingScriptCBOR,
        );
        return {
          ...isolated,
          yields: {
            commit: yieldValidator,
            unattestedTimeout: yieldValidator,
            unavailableTimeout: yieldValidator,
            fraudRemoval: yieldValidator,
            merge: yieldValidator,
          },
        };
      })()
    : productionStateQueue;

  // The fabricated-family submitters take an explicit focused contracts record. Assemble
  // it from the same parameterized chains whose step-01 hashes occupy their
  // canonical production catalogue categories.
  const fabricatedDeposit: FabricatedDepositContracts | undefined =
    fabricatedDepositContracts === undefined
      ? undefined
      : {
          history: fabricatedDepositContracts.fabricatedDeposit.history,
          steps: fabricatedDepositContracts.fabricatedDeposit.steps,
          computationThread: fabricatedDepositContracts.computationThread,
          fraudProof: fabricatedDepositContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: stateQueue.policyId,
          categoryId: FABRICATED_DEPOSIT_FRAUD_CATEGORY_ID,
        };
  const fieldPreimageCertificateMinting = makeMintingValidator(
    getCompiledScript(
      parsedBlueprint,
      FAULT_PROOF_SHARED_TITLES.fieldPreimageCertificateMint,
    ),
  );
  const fieldPreimageCertificatePolicyId =
    fieldPreimageCertificateMinting.policyId;

  // Family records reuse the SDK-built chains, so catalogue and removal hashes match production.
  const directRecord = <
    S extends Pick<DirectPurposeContracts, "computationThread" | "fraudProof">,
  >(
    built: { readonly steps: readonly unknown[] } | undefined,
    shared: S | undefined,
    stateQueuePolicyId: string,
  ) =>
    built === undefined || shared === undefined
      ? undefined
      : {
          steps: built.steps as never,
          computationThread: shared.computationThread as S["computationThread"],
          fraudProof: shared.fraudProof as S["fraudProof"],
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId,
          fieldPreimageCertificatePolicyId,
        };
  const nativeScriptDecoding: NativeScriptDecodingContracts | undefined =
    directRecord(
      nativeScriptDecodingContracts?.nativeScriptDecoding,
      nativeScriptDecodingContracts,
      stateQueue.policyId,
    );
  const missingRedeemer = directRecord(
    missingRedeemerContracts?.missingRedeemer,
    missingRedeemerContracts,
    stateQueue.policyId,
  );
  const missingScriptSource = directRecord(
    missingScriptSourceContracts?.missingScriptSource,
    missingScriptSourceContracts,
    stateQueue.policyId,
  );
  const unusedRedeemer = directRecord(
    unusedRedeemerContracts?.unusedRedeemer,
    unusedRedeemerContracts,
    stateQueue.policyId,
  );
  const receivePurposeLanguage = directRecord(
    receivePurposeLanguageContracts?.receivePurposeLanguage,
    receivePurposeLanguageContracts,
    stateQueue.policyId,
  );
  const scriptIntegrityHashMismatch = directRecord(
    scriptIntegrityHashMismatchContracts?.scriptIntegrityHashMismatch,
    scriptIntegrityHashMismatchContracts,
    stateQueue.policyId,
  );
  const distinctAssetAccumulationLimit = directRecord(
    distinctAssetAccumulationLimitContracts?.distinctAssetAccumulationLimit,
    distinctAssetAccumulationLimitContracts,
    stateQueue.policyId,
  );
  const unusedScriptWitness = directRecord(
    unusedScriptWitnessContracts?.unusedScriptWitness,
    unusedScriptWitnessContracts,
    stateQueue.policyId,
  );
  const missingSignature: MissingSignatureContracts | undefined =
    missingSignatureContracts === undefined
      ? undefined
      : {
          ...missingSignatureContracts.missingSignature,
          computationThread: missingSignatureContracts.computationThread,
          fraudProof: missingSignatureContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: productionStateQueue.policyId,
          fieldPreimageCertificatePolicyId,
        };
  const minAda: MinAdaContracts | undefined =
    minAdaContracts === undefined
      ? undefined
      : {
          steps: minAdaContracts.minAda.steps,
          yields: minAdaContracts.minAda.yields,
          computationThread: minAdaContracts.computationThread,
          fraudProof: minAdaContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: productionStateQueue.policyId,
          fieldPreimageCertificatePolicyId,
          referenceScriptAuthPolicyId:
            referenceScriptAuthPolicyId ?? base.referenceScriptAuth.policyId,
        };
  const canonicalDecodability: CanonicalDecodabilityContracts | undefined =
    directRecord(
      canonicalDecodabilityContracts?.canonicalDecodability,
      canonicalDecodabilityContracts,
      productionStateQueue.policyId,
    );
  const committedFieldShape: CommittedFieldShapeContracts | undefined =
    directRecord(
      committedFieldShapeContracts?.committedFieldShape,
      committedFieldShapeContracts,
      productionStateQueue.policyId,
    );
  const withdrawnReferenceInput: WithdrawnReferenceInputContracts | undefined =
    directRecord(
      withdrawnReferenceInputContracts?.withdrawnReferenceInput,
      withdrawnReferenceInputContracts,
      productionStateQueue.policyId,
    );
  const minFee: MinFeeContracts | undefined = directRecord(
    minFeeContracts?.minFee,
    minFeeContracts,
    productionStateQueue.policyId,
  );
  const doubleWithdraw: DoubleWithdrawContracts | undefined =
    doubleWithdrawContracts === undefined
      ? undefined
      : {
          steps: doubleWithdrawContracts.doubleWithdraw.steps,
          computationThread: doubleWithdrawContracts.computationThread,
          fraudProof: doubleWithdrawContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: productionStateQueue.policyId,
        };
  const l2TxMistag: L2TxMistagContracts | undefined =
    l2TxMistagContracts === undefined
      ? undefined
      : {
          steps: l2TxMistagContracts.l2TxMistag.steps,
          computationThread: l2TxMistagContracts.computationThread,
          fraudProof: l2TxMistagContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: productionStateQueue.policyId,
        };
  const withdrawnInput: WithdrawnInputContracts | undefined = directRecord(
    withdrawnInputContracts?.withdrawnInput,
    withdrawnInputContracts,
    productionStateQueue.policyId,
  );
  const withdrawalMistag: WithdrawalMistagContracts | undefined =
    withdrawalMistagContracts === undefined
      ? undefined
      : {
          steps: withdrawalMistagContracts.withdrawalMistag.steps,
          computationThread: withdrawalMistagContracts.computationThread,
          fraudProof: withdrawalMistagContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: productionStateQueue.policyId,
        };
  const valueNotPreserved: ValueNotPreservedContracts | undefined =
    valueNotPreservedContracts === undefined
      ? undefined
      : {
          ...valueNotPreservedContracts.valueNotPreserved,
          computationThread: valueNotPreservedContracts.computationThread,
          fraudProof: valueNotPreservedContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: productionStateQueue.policyId,
          fieldPreimageCertificatePolicyId,
        };
  const inputSetUniqueness: InputSetUniquenessContracts | undefined =
    directRecord(
      inputSetUniquenessContracts?.inputSetUniqueness,
      inputSetUniquenessContracts,
      productionStateQueue.policyId,
    );
  const mintAuthorization: MintAuthorizationContracts | undefined =
    directRecord(
      mintAuthorizationContracts?.mintAuthorization,
      mintAuthorizationContracts,
      productionStateQueue.policyId,
    );
  const executionSourceScriptDecoding = directRecord(
    executionSourceScriptDecodingContracts?.executionSourceScriptDecoding,
    executionSourceScriptDecodingContracts,
    stateQueue.policyId,
  );
  const executionNativeScriptInvalid = directRecord(
    executionNativeScriptInvalidContracts?.executionNativeScriptInvalid,
    executionNativeScriptInvalidContracts,
    stateQueue.policyId,
  );
  const fabricatedWithdrawal: FabricatedWithdrawalContracts | undefined =
    fabricatedWithdrawalContracts === undefined
      ? undefined
      : {
          history: fabricatedWithdrawalContracts.fabricatedWithdrawal.history,
          steps: fabricatedWithdrawalContracts.fabricatedWithdrawal.steps,
          computationThread: fabricatedWithdrawalContracts.computationThread,
          fraudProof: fabricatedWithdrawalContracts.fraudProof,
          hubOraclePolicyId: hubOracle.policyId,
          stateQueuePolicyId: stateQueue.policyId,
          categoryId: FABRICATED_WITHDRAWAL_FRAUD_CATEGORY_ID,
        };
  const fraudProofContracts: FaultProofContractChains = {
    ...withActiveOperators.fraudProofContracts,
    doubleSpend: doubleSpendContracts.doubleSpend,
    nonExistentInput:
      nonExistentInputContracts?.nonExistentInput ??
      withActiveOperators.fraudProofContracts.nonExistentInput,
    nonExistentInputNoIndex:
      inputNoIdxContracts?.nonExistentInputNoIndex ??
      withActiveOperators.fraudProofContracts.nonExistentInputNoIndex,
    invalidRange:
      invalidRangeContracts?.invalidRange ??
      withActiveOperators.fraudProofContracts.invalidRange,
    transitionTrace:
      transitionTraceContracts?.transitionTrace ??
      withActiveOperators.fraudProofContracts.transitionTrace,
    zeroInput:
      zeroInputContracts?.zeroInput ??
      withActiveOperators.fraudProofContracts.zeroInput,
    validationTraceDispute:
      validationTraceDisputeContracts?.validationTraceDispute ??
      withActiveOperators.fraudProofContracts.validationTraceDispute,
    daHashPreimage:
      daHashPreimageContracts?.daHashPreimage ??
      withActiveOperators.fraudProofContracts.daHashPreimage,
    noReferenceInput:
      noReferenceInputContracts?.noReferenceInput ??
      withActiveOperators.fraudProofContracts.noReferenceInput,
    referenceInputNoIdx:
      referenceInputNoIdxContracts?.referenceInputNoIdx ??
      withActiveOperators.fraudProofContracts.referenceInputNoIdx,
    invalidSignature:
      invalidSignatureContracts?.invalidSignature ??
      withActiveOperators.fraudProofContracts.invalidSignature,
    fabricatedDeposit:
      fabricatedDepositContracts?.fabricatedDeposit ??
      withActiveOperators.fraudProofContracts.fabricatedDeposit,
    fabricatedWithdrawal:
      fabricatedWithdrawalContracts?.fabricatedWithdrawal ??
      withActiveOperators.fraudProofContracts.fabricatedWithdrawal,
    nativeScriptDecoding:
      nativeScriptDecodingContracts?.nativeScriptDecoding ??
      withActiveOperators.fraudProofContracts.nativeScriptDecoding,
    missingRedeemer:
      missingRedeemerContracts?.missingRedeemer ??
      withActiveOperators.fraudProofContracts.missingRedeemer,
    missingScriptSource:
      missingScriptSourceContracts?.missingScriptSource ??
      withActiveOperators.fraudProofContracts.missingScriptSource,
    unusedRedeemer:
      unusedRedeemerContracts?.unusedRedeemer ??
      withActiveOperators.fraudProofContracts.unusedRedeemer,
    receivePurposeLanguage:
      receivePurposeLanguageContracts?.receivePurposeLanguage ??
      withActiveOperators.fraudProofContracts.receivePurposeLanguage,
    missingSignature:
      missingSignatureContracts?.missingSignature ??
      withActiveOperators.fraudProofContracts.missingSignature,
    minAda:
      minAdaContracts?.minAda ?? withActiveOperators.fraudProofContracts.minAda,
    withdrawnReferenceInput:
      withdrawnReferenceInputContracts?.withdrawnReferenceInput ??
      withActiveOperators.fraudProofContracts.withdrawnReferenceInput,
    canonicalDecodability:
      canonicalDecodabilityContracts?.canonicalDecodability ??
      withActiveOperators.fraudProofContracts.canonicalDecodability,
    committedFieldShape:
      committedFieldShapeContracts?.committedFieldShape ??
      withActiveOperators.fraudProofContracts.committedFieldShape,
    minFee:
      minFeeContracts?.minFee ?? withActiveOperators.fraudProofContracts.minFee,
    withdrawalMistag:
      withdrawalMistagContracts?.withdrawalMistag ??
      withActiveOperators.fraudProofContracts.withdrawalMistag,
    doubleWithdraw:
      doubleWithdrawContracts?.doubleWithdraw ??
      withActiveOperators.fraudProofContracts.doubleWithdraw,
    l2TxMistag:
      l2TxMistagContracts?.l2TxMistag ??
      withActiveOperators.fraudProofContracts.l2TxMistag,
    withdrawnInput:
      withdrawnInputContracts?.withdrawnInput ??
      withActiveOperators.fraudProofContracts.withdrawnInput,
    valueNotPreserved:
      valueNotPreservedContracts?.valueNotPreserved ??
      withActiveOperators.fraudProofContracts.valueNotPreserved,
    inputSetUniqueness:
      inputSetUniquenessContracts?.inputSetUniqueness ??
      withActiveOperators.fraudProofContracts.inputSetUniqueness,
    mintAuthorization:
      mintAuthorizationContracts?.mintAuthorization ??
      withActiveOperators.fraudProofContracts.mintAuthorization,
    distinctAssetAccumulationLimit:
      distinctAssetAccumulationLimitContracts?.distinctAssetAccumulationLimit ??
      withActiveOperators.fraudProofContracts.distinctAssetAccumulationLimit,
    fieldItemWidthIllegal:
      fieldItemWidthIllegalContracts?.fieldItemWidthIllegal ??
      withActiveOperators.fraudProofContracts.fieldItemWidthIllegal,
    fieldPreimageLengthMismatch:
      fieldPreimageLengthMismatchContracts?.fieldPreimageLengthMismatch ??
      withActiveOperators.fraudProofContracts.fieldPreimageLengthMismatch,
    witnessScriptDecoding:
      witnessScriptDecodingContracts?.witnessScriptDecoding ??
      withActiveOperators.fraudProofContracts.witnessScriptDecoding,
    scriptIntegrityHashMissing:
      scriptIntegrityHashMissingContracts?.scriptIntegrityHashMissing ??
      withActiveOperators.fraudProofContracts.scriptIntegrityHashMissing,
    redeemerCanonicity:
      redeemerCanonicityContracts?.redeemerCanonicity ??
      withActiveOperators.fraudProofContracts.redeemerCanonicity,
    mintDeclaredAssetLimit:
      mintDeclaredAssetLimitContracts?.mintDeclaredAssetLimit ??
      withActiveOperators.fraudProofContracts.mintDeclaredAssetLimit,
    transactionOutputNonCanonical:
      transactionOutputNonCanonicalContracts?.transactionOutputNonCanonical ??
      withActiveOperators.fraudProofContracts.transactionOutputNonCanonical,
    mintItemNonCanonical:
      mintItemNonCanonicalContracts?.mintItemNonCanonical ??
      withActiveOperators.fraudProofContracts.mintItemNonCanonical,
    resolvedOutputNonCanonical:
      resolvedOutputNonCanonicalContracts?.resolvedOutputNonCanonical ??
      withActiveOperators.fraudProofContracts.resolvedOutputNonCanonical,
    spendInputSignerMissing:
      spendInputSignerMissingContracts?.spendInputSignerMissing ??
      withActiveOperators.fraudProofContracts.spendInputSignerMissing,
    protectedOutputSignerMissing:
      protectedOutputSignerMissingContracts?.protectedOutputSignerMissing ??
      withActiveOperators.fraudProofContracts.protectedOutputSignerMissing,
    observersForbiddenOnUntaggedNetwork:
      observersForbiddenOnUntaggedNetworkContracts?.observersForbiddenOnUntaggedNetwork ??
      withActiveOperators.fraudProofContracts
        .observersForbiddenOnUntaggedNetwork,
    observerOrderInvalid:
      observerOrderInvalidContracts?.observerOrderInvalid ??
      withActiveOperators.fraudProofContracts.observerOrderInvalid,
    outputReferenceScriptDecoding:
      outputReferenceScriptDecodingContracts?.outputReferenceScriptDecoding ??
      withActiveOperators.fraudProofContracts.outputReferenceScriptDecoding,
    executionSourceScriptDecoding:
      executionSourceScriptDecodingContracts?.executionSourceScriptDecoding ??
      withActiveOperators.fraudProofContracts.executionSourceScriptDecoding,
    executionNativeScriptInvalid:
      executionNativeScriptInvalidContracts?.executionNativeScriptInvalid ??
      withActiveOperators.fraudProofContracts.executionNativeScriptInvalid,
    scriptIntegrityHashMismatch:
      scriptIntegrityHashMismatchContracts?.scriptIntegrityHashMismatch ??
      withActiveOperators.fraudProofContracts.scriptIntegrityHashMismatch,
    unusedScriptWitness:
      unusedScriptWitnessContracts?.unusedScriptWitness ??
      withActiveOperators.fraudProofContracts.unusedScriptWitness,
  };

  return {
    ...withScheduler,
    l1SlotConfig,
    ...(fabricatedDeposit === undefined ? {} : { fabricatedDeposit }),
    ...(fabricatedWithdrawal === undefined ? {} : { fabricatedWithdrawal }),
    ...(nativeScriptDecoding === undefined ? {} : { nativeScriptDecoding }),
    ...(missingRedeemer === undefined ? {} : { missingRedeemer }),
    ...(missingScriptSource === undefined ? {} : { missingScriptSource }),
    ...(unusedRedeemer === undefined ? {} : { unusedRedeemer }),
    ...(receivePurposeLanguage === undefined ? {} : { receivePurposeLanguage }),
    ...(scriptIntegrityHashMismatch === undefined
      ? {}
      : { scriptIntegrityHashMismatch }),
    ...(distinctAssetAccumulationLimit === undefined
      ? {}
      : { distinctAssetAccumulationLimit }),
    ...(unusedScriptWitness === undefined ? {} : { unusedScriptWitness }),
    ...(missingSignature === undefined ? {} : { missingSignature }),
    ...(minAda === undefined ? {} : { minAda }),
    ...(canonicalDecodability === undefined ? {} : { canonicalDecodability }),
    ...(committedFieldShape === undefined ? {} : { committedFieldShape }),
    ...(withdrawnReferenceInput === undefined
      ? {}
      : { withdrawnReferenceInput }),
    ...(minFee === undefined ? {} : { minFee }),
    ...(doubleWithdraw === undefined ? {} : { doubleWithdraw }),
    ...(l2TxMistag === undefined ? {} : { l2TxMistag }),
    ...(withdrawnInput === undefined ? {} : { withdrawnInput }),
    ...(withdrawalMistag === undefined ? {} : { withdrawalMistag }),
    ...(inputSetUniqueness === undefined ? {} : { inputSetUniqueness }),
    ...(valueNotPreserved === undefined ? {} : { valueNotPreserved }),
    ...(mintAuthorization === undefined ? {} : { mintAuthorization }),
    ...(executionSourceScriptDecoding === undefined
      ? {}
      : { executionSourceScriptDecoding }),
    ...(executionNativeScriptInvalid === undefined
      ? {}
      : { executionNativeScriptInvalid }),
    ...(validationTraceDisputeContracts === undefined
      ? {}
      : {
          validationTraceDispute:
            validationTraceDisputeContracts.validationTraceDispute,
        }),
    // Certification must mint and park the output under the same canonical
    // dual-purpose script every SDK family step is parameterized with.
    fieldPreimageCertificate: {
      ...fieldPreimageCertificateMinting,
      ...makeSpendingValidator(
        fieldPreimageCertificateMinting.mintingScriptCBOR,
      ),
    },
    correctionLock,
    stateQueue,
    // Canonical computation-thread minting validator shared by every family
    // (each family chain is parameterized with the same dual-purpose script).
    computationThread: doubleSpendContracts.computationThread,
    fraudProof: doubleSpendContracts.fraudProof,
    fraudProofContracts,
    fraudProofs: fraudProofContractsToFirstSteps(fraudProofContracts),
  };
};
