-- | The Midgard Plutarch validators, keyed by their CIP-57 blueprint title.
module Midgard.Scripts (
  scripts,
  script,
  compiled,
  scriptHashBytes,
  scriptHashOfBytes,
) where

import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Env (Env (..), compiled, scriptHashBytes, scriptHashOfBytes)
import Midgard.FaultProof.DaHashPreimage (daHashPreimageStep01)
import Midgard.FaultProof.FieldOpening (referenceInputsFieldIndex, spendInputsFieldIndex)
import Midgard.FaultProof.DoubleWithdraw (doubleWithdrawStep01, doubleWithdrawStep02)
import Midgard.FaultProof.DoubleSpend (doubleSpendStep01, doubleSpendStep02, doubleSpendStep03, doubleSpendStep04)
import Midgard.FaultProof.InputIndex (forwardDisputedTx, forwardProducingTx, outputIndexAbsent, selectInput)
import Midgard.FaultProof.WithdrawnInput (withdrawnFinalize, withdrawnInputStep01, withdrawnReferenceInputStep01, withdrawnSelectInput)
import Midgard.FaultProof.ExecutionSourceScriptDecoding (executionSourceScriptDecodingTerminal)
import Midgard.FaultProof.InvalidRange (invalidRangeStep01, invalidRangeStep02)
import Midgard.FaultProof.InvalidSignature (invalidSignatureStep01, invalidSignatureStep02)
import Midgard.FaultProof.MinFee (minFeeStep01, minFeeStep02)
import Midgard.FaultProof.ObserversForbidden (observersForbiddenStep01, observersForbiddenStep02)
import Midgard.FaultProof.ProtectedOutputSignerMissing (protectedOutputSignerMissingStep01, protectedOutputSignerMissingStep02)
import Midgard.FaultProof.SignerWitnessScan (signerWitnessScan, signerWitnessScanTerminal)
import Midgard.FaultProof.MpfChunkedProof (mpfChunkedProofChallenge)
import Midgard.FaultProof.SpendInputSignerMissing (spendInputSignerMissingStep01, spendInputSignerMissingStep01PreState, spendInputSignerMissingStep02)
import Midgard.FaultProof.TransactionOutputNonCanonical (transactionOutputNonCanonicalStep01, transactionOutputNonCanonicalStep02, transactionOutputNonCanonicalStep03, transactionOutputNonCanonicalStep03Datum, transactionOutputNonCanonicalStep04)
import Midgard.FaultProof.FabricatedEvents (
  fabricatedDepositStep01,
  fabricatedDepositStep02,
  fabricatedDepositStep03,
  fabricatedDepositStep04,
  fabricatedWithdrawalStep01,
  fabricatedWithdrawalStep02,
  fabricatedWithdrawalStep03,
  fabricatedWithdrawalStep04,
 )
import Midgard.FaultProof.FieldItemWidthIllegal (fieldItemWidthIllegalStep01, fieldItemWidthIllegalStep02, fieldItemWidthIllegalStep03)
import Midgard.FaultProof.FieldPreimageLengthMismatch (fieldPreimageLengthMismatchStep01, fieldPreimageLengthMismatchStep02Accepted, fieldPreimageLengthMismatchStep02Forced, fieldPreimageLengthMismatchStep03)
import Midgard.FaultProof.ObserverOrderInvalid (mintDeclaredAssetLimitStep04, observerOrderInvalidStep01, observerOrderInvalidStep02, observerOrderInvalidStep03, observerOrderInvalidStep04)
import Midgard.FaultProof.DirectScriptDerivation.Core (directScriptDerivationStep01)
import Midgard.FaultProof.MinAda (minAdaStep01, minAdaStep02, minAdaStep02YieldTx, minAdaStep03)
import Midgard.FaultProof.MissingSignature (
  missingSignatureForcedSigner,
  missingSignatureForcedStep,
  missingSignatureForcedWitness,
  missingSignatureStep01,
  missingSignatureStep02,
  missingSignatureStep04,
 )
import Midgard.FaultProof.DistinctAssetAccumulationLimit (
  daalFamilyEntry,
  daalInputRank,
  daalInputs,
  daalInputsResolve,
  daalMint,
  daalMintGrammar,
  daalOutputs,
  daalOutputsGrammar,
  daalTerminal,
 )
import Midgard.FaultProof.ResolvedOutputNonCanonical (
  resolvedOutputNonCanonicalStep01,
  resolvedOutputNonCanonicalStep01PreState,
  resolvedOutputNonCanonicalStep02,
  resolvedOutputNonCanonicalStep03,
  resolvedOutputNonCanonicalStep04,
  resolvedOutputNonCanonicalStep04Datum,
  resolvedOutputNonCanonicalStep05,
 )
import Midgard.FaultProof.ScriptIntegrityHashMissing (
  scriptIntegrityHashMissingRedeemerGrammar,
  scriptIntegrityHashMissingScriptGrammar,
  scriptIntegrityHashMissingScriptScan,
  scriptIntegrityHashMissingStep01,
  scriptIntegrityHashMissingStep02,
  scriptIntegrityHashMissingStep03,
  scriptIntegrityHashMissingStep04,
 )
import Midgard.FaultProof.MissingRedeemer (
  missingRedeemerFamilyEntry,
  missingRedeemerStep02,
  missingRedeemerStep03,
  missingRedeemerStep04,
 )
import Midgard.FaultProof.DirectScriptDerivation.MainValidators (
  dsdBindEvent,
  dsdBindPreState,
  dsdMintGrammar,
  dsdMintScan,
  dsdPurposeSelect,
  dsdReceiveDeclaration,
  dsdReceiveFinish,
  dsdReceiveGrammar,
  dsdReceiveOutputs,
  dsdReceiveStart,
  dsdSpendScan,
  dsdSpendSelect,
 )
import Midgard.FaultProof.DirectScriptDerivation.ClaimValidators (
  claimAdjudicateMain,
  claimMintGrammarMain,
  claimMintScanMain,
  claimReceiveDeclarationMain,
  claimReceiveFinishMain,
  claimReceiveGrammarMain,
  claimReceiveOutputsMain,
  claimSpendScanMain,
  claimSpendStartMain,
  claimStartMain,
  claimedRedeemerGrammarMain,
  claimedRedeemerScanMain,
 )
import Midgard.FaultProof.DirectScriptDerivation.AllPurposesValidators (
  dsdAllPurposesMint,
  dsdAllPurposesMintGrammar,
  dsdAllPurposesObserve,
  dsdAllPurposesObserveOpen,
  dsdAllPurposesReceive,
  dsdAllPurposesReceiveGrammar,
  dsdAllPurposesSpend,
  dsdAllPurposesSpendResolve,
 )
import Midgard.FaultProof.ValidationTrace.Case (disputeBondValidator)
import Midgard.FaultProof.ValidationTrace.CanonicalDecodeValidators (
  vtCanonicalDecodeEmptySemanticV1,
  vtCanonicalDecodeItemObserveV1,
  vtCanonicalDecodeItemProofV1,
  vtCanonicalDecodeItemSemanticV1,
  vtCanonicalDecodeItemSettlementV1,
  vtCanonicalDecodeItemSourceV1,
  vtCanonicalDecodeV1,
 )
import Midgard.FaultProof.ValidationTrace.CekCoreArm (
  vtCekCoreArmCaseConstant,
  vtCekCoreArmCompute,
  vtCekCoreArmMachine,
  vtCekCoreArmMapConversion,
 )
import Midgard.FaultProof.ValidationTrace.CekCoreSemantic (
  vtCekCoreSemanticChoose,
  vtCekCoreSemanticDataConstruct,
  vtCekCoreSemanticDataMisc,
  vtCekCoreSemanticDataScalar,
  vtCekCoreSemanticFailureMaterial,
  vtCekCoreSemanticFailureRoots,
  vtCekCoreSemanticListConstruct,
  vtCekCoreSemanticListSelect,
  vtCekCoreSemanticPair,
  vtCekCoreSemanticResult,
  vtCekCoreSemanticSerialiseLoop,
 )
import Midgard.FaultProof.ValidationTrace.CekCoreStaged (
  vtCekCoreStagedBytes,
  vtCekCoreStagedConversion,
  vtCekCoreStagedFailure,
  vtCekCoreStagedInteger,
  vtCekCoreStagedProduct,
  vtCekCoreStagedWriteBitsLoop,
 )
import Midgard.FaultProof.ValidationTrace.CekCoreBlsMap (
  vtCekCoreBlsBudget,
  vtCekCoreBlsFinal,
  vtCekCoreBlsRoots,
  vtCekCoreMapStartBudget,
  vtCekCoreMapStartNodes,
  vtCekCoreMapStartRoots,
  vtCekCoreStagedBlsFinalLoop,
  vtCekCoreTypeFailureKinds,
  vtCekCoreTypeFailureRoots,
 )
import Midgard.FaultProof.ValidationTrace.CekCoreBuiltin (
  vtCekCoreBuiltinBudget,
  vtCekCoreBuiltinRoots,
  vtCekCoreDirectScalar,
  vtCekCoreDirectStructured,
  vtCekCoreFailureBlsUncompress,
  vtCekCoreFailureBudget,
  vtCekCoreFailureKnown,
  vtCekCorePv11Budget,
  vtCekCorePv11Semantics,
 )
import Midgard.FaultProof.ValidationTrace.CekCorePv11MsmExpMod (
  vtCekCoreStagedExpModGcd,
  vtCekCoreStagedMsmLoop,
 )
import Midgard.FaultProof.ValidationTrace.CekCorePv11SeqMem (
  vtCekCoreSemanticMemoryLoop,
  vtCekCoreStagedPv11SeqLoop,
 )
import Midgard.FaultProof.ValidationTrace.CekCorePv11Value (
  vtCekCoreStagedPv11ValueCoinLoop,
  vtCekCoreStagedPv11ValueMapLoop,
 )
import Midgard.FaultProof.ValidationTrace.PhaseACore (
  vtInputSetsEmptySemanticV1,
  vtInputSetsItemSemanticV1,
  vtInputSetsV1,
  vtPhaseAScriptPreconditionsItemSemanticV1,
  vtPhaseAScriptPreconditionsSemanticV1,
  vtPhaseAScriptPreconditionsV1,
  vtSignaturesAddressItemSemanticV1,
  vtSignaturesAdvanceSemanticV1,
  vtSignaturesHandoffSemanticV1,
  vtSignaturesRequiredItemSemanticV1,
  vtSignaturesV1,
 )
import Midgard.FaultProof.ValidationTrace.ValueAndMintValidators (
  vtValueAndMintAssetFoldYield,
  vtValueAndMintBeginSemanticV1,
  vtValueAndMintFinalizeSemanticV1,
  vtValueAndMintMintAssetSemanticV1,
  vtValueAndMintMintFinishSemanticV1,
  vtValueAndMintOutputAssetSemanticV1,
  vtValueAndMintOutputDescriptorSemanticV1,
  vtValueAndMintOutputFinishSemanticV1,
  vtValueAndMintReplayAssetSemanticV1,
  vtValueAndMintReplayBeginSemanticV1,
  vtValueAndMintReplayFinishSemanticV1,
  vtValueAndMintReplayInputSemanticV1,
  vtValueAndMintV1,
 )
import Midgard.FaultProof.ValidationTrace.NativeScriptsValidators (
  vtNativeScriptsEffectfulSemanticV1,
  vtNativeScriptsNativeSemanticV1,
  vtNativeScriptsTerminalSemanticV1,
  vtNativeScriptsV1,
 )
import Midgard.FaultProof.ValidationTrace.PhaseANativeValidators (
  vtPhaseANativeScriptsAdvanceSemanticV1,
  vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1,
  vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1,
  vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1,
  vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1,
  vtPhaseANativeScriptsFrameSemanticV1,
  vtPhaseANativeScriptsItemSemanticV1,
  vtPhaseANativeScriptsItemYieldsForeignV1,
  vtPhaseANativeScriptsItemYieldsNativeV1,
  vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1,
  vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1,
  vtPhaseANativeScriptsTimelockPayloadSemanticV1,
  vtPhaseANativeScriptsTokenHeadSemanticV1,
  vtPhaseANativeScriptsV1,
 )
import Midgard.FaultProof.ValidationTrace.ScriptSourcesStageOneExecutors (
  vtSsS1RedeemerAdvanceBytesExecutor,
  vtSsS1RedeemerAdvanceIntegerExecutor,
  vtSsS1RedeemerAdvanceLargeConstructorExecutor,
  vtSsS1RedeemerAdvanceLargeFieldsExecutor,
  vtSsS1RedeemerAttachBytesExecutor,
  vtSsS1RedeemerAttachIntegerExecutor,
  vtSsS1RedeemerCloseExecutor,
  vtSsS1RedeemerFinalizeFrameExecutorV1,
  vtSsS1RedeemerFinishDataExecutor,
  vtSsS1RedeemerFoldListExecutor,
  vtSsS1RedeemerFoldMapExecutorV1,
  vtSsS1RedeemerHeadLargeConstructorExecutor,
  vtSsS1RedeemerHeadMapExecutor,
  vtSsS1RedeemerHeadScalarExecutor,
  vtSsS1RedeemerHeadSequenceExecutor,
  vtSsS1RedeemerInvalidDataExecutor,
  vtSsS1RedeemerInvalidHeaderExecutor,
  vtSsS1RedeemerInvalidScalarDataExecutor,
  vtSsS1RedeemerInvalidTailExecutor,
  vtSsS1RedeemerOpenHeaderExecutor,
  vtSsS1RedeemerOpenTailExecutor,
 )
import Midgard.FaultProof.ValidationTrace.ScriptSourcesStageOneRest (
  vtSsS1RedeemerCekEnvelope,
  vtSsS1RedeemerCekSettlement,
  vtSsS1RedeemerEnvelopeV1,
  vtSsS1RedeemerExecutionSettlementV1,
  vtSsS1RedeemerOuterNormalizerV1,
  vtSsS1RedeemerSourceAuthenticator,
  vtSsS1RedeemerTraversalNormalizerV1,
 )
import Midgard.FaultProof.ValidationTrace.ScriptSourcesEarlyValidators (
  vtSsStageOneFinishSemanticV1,
  vtSsStageOneRedeemerSemanticV1,
  vtSsStageZeroBeginSemanticV1,
  vtSsStageZeroFinishSemanticV1,
  vtSsStageZeroHashAdvanceSemanticV1,
  vtSsStageZeroHashBlockSemanticV1,
  vtSsStageZeroHashTerminalSemanticV1,
 )
import Midgard.FaultProof.ValidationTrace.ScriptSourcesMiddleValidators (
  vtScriptSourcesV1,
  vtSsMidStageFourBegin,
  vtSsMidStageFourFinish,
  vtSsMidStageSixBeginPolicy,
  vtSsMidStageSixFinish,
  vtSsMidStageSixFoldAsset,
  vtSsMidStageThreeFinish,
  vtSsMidStageThreeReplay,
  vtSsMidStageTwoAdvance,
  vtSsNonOutputSemanticV1,
  vtSsOutputProofBeginSemanticV1,
  vtSsOutputProofFinalizeSemanticV1,
  vtSsOutputProofFinishSemanticV1,
  vtSsOutputProofStepSemanticV1,
 )
import Midgard.FaultProof.ValidationTrace.ScriptSourcesLateValidators (
  vtSsRedeemerItemStepYieldV1,
  vtSsStageEightFinishSemanticV1,
  vtSsStageEightPurposeSemanticV1,
  vtSsStageElevenFinishSemanticV1,
  vtSsStageElevenSourceSemanticV1,
  vtSsStageNineEffectfulMatchSemanticV1,
  vtSsStageNineMismatchSemanticV1,
  vtSsStageNineMissingSemanticV1,
  vtSsStageNineNativeMatchSemanticV1,
  vtSsStageSevenFinishSemanticV1,
  vtSsStageSevenObserverBoundYieldV1,
  vtSsStageSevenObserverItemYieldV1,
  vtSsStageSevenObserverSemanticV1,
  vtSsStageSevenReceiveSemanticV1,
  vtSsStageTenMatchSemanticV1,
  vtSsStageTenMismatchSemanticV1,
  vtSsStageTenMissingSemanticV1,
  vtSsStageTwelveFinishSemanticV1,
  vtSsStageTwelveRedeemerSemanticV1,
 )
import Midgard.FaultProof.ValidationTrace.ResolveInputsValidators (
  vtResolveInputsFinishSemanticV1,
  vtResolveInputsInitialSemanticV1,
  vtResolveInputsMembershipBeginSemanticV1,
  vtResolveInputsMembershipFinalizeSemanticV1,
  vtResolveInputsMembershipStepSemanticV1,
  vtResolveInputsNonMembershipSemanticV1,
  vtResolveInputsV1,
 )
import Midgard.FaultProof.ValidationTrace.LedgerOutputProofDatumYields (
  vtLopDatumAdvanceBytesYield,
  vtLopDatumAdvanceIntegerYield,
  vtLopDatumAttachBytesYield,
  vtLopDatumAttachIntegerYield,
  vtLopDatumCloseYield,
  vtLopDatumFinalizeFrameYield,
  vtLopDatumFinishYield,
  vtLopDatumFoldListYield,
  vtLopDatumFoldMapYield,
  vtLopDatumHeadLargeConstructorYield,
  vtLopDatumHeadMapYield,
  vtLopDatumHeadScalarYield,
  vtLopDatumHeadSequenceYield,
  vtLopDatumLargeConstructorYield,
  vtLopDatumLargeFieldsYield,
  vtLopScalarBytesYield,
  vtLopScalarIntegerYield,
  vtLopSpanYield,
 )
import Midgard.FaultProof.ValidationTrace.LedgerOutputProofRestYields (
  vtLoDescDatumSummaryYield,
  vtLoDescReferenceScriptYield,
  vtLoDescScanFactsYield,
  vtLoDescValueSummaryYield,
  vtLopNativeScriptYield,
  vtLopReferenceScriptYield,
  vtLopScriptHashYield,
  vtLopStructureAssetsYield,
  vtLopStructureFinishYield,
  vtLopStructureOptionalYield,
  vtLopStructureYield,
  vtLopValueYield,
 )
import Midgard.FaultProof.ValidationTrace.CekContextFinalize (
  vtCekContextFinalizeAuthenticate,
  vtCekContextFinalizeMidgard,
  vtCekContextFinalizeMint,
  vtCekContextFinalizeObserve,
  vtCekContextFinalizeSpend,
  vtCekContextFinalizeWithdraw,
 )
import Midgard.FaultProof.ValidationTrace.CekContextRedeemer (
  vtCekContextRedeemerBegin,
  vtCekContextRedeemerSelectAuthenticate,
  vtCekContextRedeemerSelectFinish,
  vtCekContextRedeemerSelectHash,
  vtCekContextRedeemerSelectInitialize,
 )
import Midgard.FaultProof.ValidationTrace.CekContextItem (
  vtCekContextItemBind,
  vtCekContextItemDataContinue,
  vtCekContextItemDataFinishDescriptor,
  vtCekContextItemDataFinishValue,
  vtCekContextItemFinalize,
  vtCekContextItemHash,
  vtCekContextItemReturn,
  vtCekContextItemSelectionContinue,
  vtCekContextItemSelectionFinish,
 )
import Midgard.FaultProof.ValidationTrace.CekContextRest (
  vtCekContextAssemble,
  vtCekContextControl,
  vtCekContextMintInit,
  vtCekContextMintItem,
  vtCekContextObserverAuthenticate,
  vtCekContextObserverFold,
  vtCekContextOutput,
  vtCekContextReference,
  vtCekContextSeed,
  vtCekContextSettle,
  vtCekContextSigner,
  vtCekContextSpend,
  vtCekContextStepSemanticV1,
  vtCekContextTxInfo,
 )
import Midgard.FaultProof.ValidationTrace.CekRestValidators (
  vtCekCoreSettleV1,
  vtCekCoreStepSemanticV1,
  vtCekExecutionSelectionAuthYieldV1,
  vtCekExecutionSelectionSemanticV1,
  vtCekExecutionSelectionSuccYieldV1,
  vtCekFinishSemanticV1,
  vtCekV1,
 )
import Midgard.FaultProof.ValidationTrace.ScriptIntegrityValidators (
  vtScriptIntegrityAuthenticationSemanticV1,
  vtScriptIntegrityCompactSemanticV1,
  vtScriptIntegrityFinalizeSemanticV1,
  vtScriptIntegrityV1,
  vtScriptIntegrityWitnessSetSemanticV1,
 )
import Midgard.FaultProof.ValidationTrace.CaseValidators (
  vtAwardV1,
  vtCaseConfigV1,
  vtCaseV1,
 )
import Midgard.FaultProof.ValidationTrace.Expiry (threadExpiryValidator)
import Midgard.FaultProof.ValidationTrace.GameValidators (
  vtBoundaryV1,
  vtDisputeV1,
  vtGameV1,
  vtSourceV1,
  vtTimeoutV1,
 )
import Midgard.FaultProof.ValidationMachine.Entry (
  compactBindingSemanticValidator,
  compactBindingValidator,
  staticLedgerRulesSemanticValidator,
  staticLedgerRulesValidator,
 )
import Midgard.FaultProof.DirectScriptDerivation.SourceValidators (
  dsdSourceAuthenticate,
  dsdSourceFinish,
  dsdSourceGrammar,
  dsdSourceInputFinish,
  dsdSourceLookup,
  dsdSourceMap,
  dsdSourceResolved,
  dsdSourceStart,
  dsdSourceWitnesses,
 )
import Midgard.FaultProof.RedeemerCanonicity (
  redeemerCanonicityStep01,
  redeemerCanonicityStep02,
  redeemerCanonicityStep02Data,
  redeemerCanonicityStep03,
 )
import Midgard.FaultProof.UnusedScriptWitness (
  unusedScriptWitnessFamilyEntry,
  unusedScriptWitnessTerminal,
  unusedScriptWitnessWitnessEntry,
  unusedScriptWitnessWitnessGrammar,
  unusedScriptWitnessWitnessScan,
 )
import Midgard.FaultProof.UnusedRedeemer (
  unusedRedeemerFamilyEntry,
  unusedRedeemerGrammar,
  unusedRedeemerScan,
 )
import Midgard.FaultProof.MintDeclaredAssetLimit (mintDeclaredAssetLimitStep01, mintDeclaredAssetLimitStep02, mintDeclaredAssetLimitStep03)
import Midgard.FaultProof.InputExistence (inputExistenceStep01, inputExistenceStep02, inputExistenceStep03, inputExistenceStep04)
import Midgard.FaultProof.InputSetUniqueness (inputSetUniquenessStep01, inputSetUniquenessStep02, inputSetUniquenessStep03, inputSetUniquenessStep04)
import Midgard.FaultProof.MintItemNonCanonical (mintItemNonCanonicalStep01, mintItemNonCanonicalStep02, mintItemNonCanonicalStep03, mintItemNonCanonicalStep04)
import Midgard.FaultProof.NetworkId (networkIdForcedScan, networkIdForcedStep, networkIdStep01, networkIdStep02)
import Midgard.FaultProof.ReceivePurposeLanguage (receivePurposeLanguageFamilyEntry, receivePurposeLanguageLookup, receivePurposeLanguageTerminal)
import Midgard.FaultProof.ScriptIntegrityHashMismatch (scriptIntegrityHashMismatchFamilyEntry, scriptIntegrityHashMismatchTerminal)
import Midgard.FaultProof.WithdrawalMistag (withdrawalMistagStep01, withdrawalMistagStep02, withdrawalMistagStep03, withdrawalMistagStep04, withdrawalMistagStep05)
import Midgard.FaultProof.ZeroInput (zeroInputStep01, zeroInputStep02)
import Midgard.FaultProof.WitnessScriptDecoding (
  witnessScriptDecodingStep01,
  witnessScriptDecodingStep02,
  witnessScriptDecodingStep03,
  witnessScriptDecodingStep04,
 )
import Midgard.FaultProof.OutputReferenceScriptDecoding (
  outputReferenceScriptDecodingStep01,
  outputReferenceScriptDecodingStep02,
  outputReferenceScriptDecodingStep03,
  outputReferenceScriptDecodingStep04,
  outputReferenceScriptDecodingStep05,
  outputReferenceScriptDecodingStep06,
 )
import Midgard.FaultProof.NativeScriptDecoding (
  nativeScriptDecodingStep01,
  nativeScriptDecodingStep02,
  nativeScriptDecodingStep03AdvanceOrClose,
  nativeScriptDecodingStep03BindDescriptor,
  nativeScriptDecodingStep03OpenSubject,
  nativeScriptDecodingStep04,
 )
import Midgard.FaultProof.NativeScriptInvalid (
  nativeScriptInvalidStep01,
  nativeScriptInvalidStep02,
  nativeScriptInvalidStep03,
  nativeScriptInvalidStep04,
  nativeScriptInvalidStep05,
 )
import Midgard.FaultProof.MintAuthorization (
  mintAuthorizationEvaluate,
  mintAuthorizationStep01,
  mintAuthorizationStep02,
  mintAuthorizationStep03,
  mintAuthorizationStep04,
  mintAuthorizationWitnessScan,
 )
import Midgard.FaultProof.ExecutionNativeScriptInvalid (
  executionNativeScriptInvalidEvaluate,
  executionNativeScriptInvalidFamilyEntry,
  executionNativeScriptInvalidLookup,
  executionNativeScriptInvalidSigners,
  executionNativeScriptInvalidSpendKey,
  executionNativeScriptInvalidSpendRank,
  executionNativeScriptInvalidTerminal,
 )
import Midgard.FaultProof.ValueNotPreserved (
  valueNotPreservedStep01,
  valueNotPreservedStep02,
  valueNotPreservedStep03,
 )
import Midgard.FaultProof.ValueNotPreserved.Union (
  valueNotPreservedUnionAcceptedSource,
  valueNotPreservedUnionAssets,
  valueNotPreservedUnionEvent,
  valueNotPreservedUnionFieldGrammar,
  valueNotPreservedUnionForcedSource,
  valueNotPreservedUnionInputValue,
  valueNotPreservedUnionInputs,
  valueNotPreservedUnionMint,
  valueNotPreservedUnionOutputScan,
  valueNotPreservedUnionOutputs,
  valueNotPreservedUnionPreState,
  valueNotPreservedUnionTerminal,
  valueNotPreservedUnionUpdate,
 )
import Midgard.FaultProof.TransitionTrace.Direct (
  transitionTraceAcceptedTransactionV1,
  transitionTraceControlV1,
  transitionTraceDepositV1,
  transitionTraceDuplicateV1,
  transitionTraceForcedV1,
  transitionTraceL1EventV1,
  transitionTraceL1EventYieldForcedTiming,
  transitionTraceL1EventYieldTiming,
  transitionTraceRouteV1,
  transitionTraceSourceV1,
  transitionTraceWithdrawalV1,
 )
import Midgard.FaultProof.TransitionTrace.Yields (
  transitionTraceDepositSummaries,
  transitionTraceDepositValue,
  transitionTraceDepositYieldsProjection,
  transitionTraceL2Delete,
  transitionTraceL2Open,
  transitionTraceL2OutputStep,
  transitionTraceL2Outputs,
  transitionTraceL2Replay,
  transitionTraceOutputAssembly,
  transitionTraceOutputScan,
  transitionTraceOutputStepDescriptor,
  transitionTraceOutputStepSummary,
  transitionTraceOutputSummaries,
  transitionTraceOutputValue,
 )
import Midgard.Validators.AlwaysFails (alwaysFails)
import Midgard.Validators.AvailabilityChallenge (availabilityChallenge)
import Midgard.Validators.AvailabilityChallengeYields.Close (availabilityYieldClose)
import Midgard.Validators.AvailabilityChallengeYields.Open (availabilityYieldOpen)
import Midgard.Validators.AvailabilityChallengeYields.Settle (availabilityYieldSettle)
import Midgard.Validators.AvailabilityChallengeYields.Timeout (availabilityYieldTimeout)
import Midgard.Validators.ComputationThread (computationThreadMint)
import Midgard.Validators.CorrectionLock (correctionLockSpend)
import Midgard.Validators.DaBondPool (daBondPool)
import Midgard.Validators.DaParamsGovernor (daParamsGovernor)
import Midgard.Validators.DaVerifier (daVerifierCelestia, daVerifierCommittee)
import Midgard.Validators.FaultProofs.CanonicalDecodability (canonicalDecodabilityStep01)
import Midgard.Validators.FaultProofs.CommittedFieldShape (committedFieldShapeStep01)
import Midgard.Validators.FaultProofs.DirectScriptDerivation.ClaimTerminal (claimTerminal)
import Midgard.Validators.FaultProofs.Finalizers (Finalizer (Finalizer), finalizers)
import Midgard.Validators.FaultProofs.L2TxMistag (l2TxMistagStep01)
import Midgard.Validators.FaultProofs.MissingScriptSource (missingScriptSourceFamilyEntry, missingScriptSourceObservedDecision)
import Midgard.Validators.FeeAccounts (feeAccountsMint, feeAccountsSpend)
import Midgard.Validators.FieldGrammarCertificate (fieldGrammarCertificate)
import Midgard.Validators.FieldPreimageCertificate (fieldPreimageCertificate)
import Midgard.Validators.FraudProof (fraudProofMint)
import Midgard.Validators.FraudProofCatalogue (fraudProofCatalogueMint)
import Midgard.Validators.HubOracle (hubOracleMint)
import Midgard.Validators.Mpf.ChunkedVerify (mpfChunkedVerify)
import Midgard.Validators.Mpf.Pexcludes (pexcludesExclusion)
import Midgard.Validators.Mpf.Phas (phasMembership)
import Midgard.Validators.OperatorDirectory.ActiveOperators (activeOperatorsMint, activeOperatorsSpend)
import Midgard.Validators.OperatorDirectory.RegisteredOperators (operatorDirectorySpend, registeredOperatorsMint)
import Midgard.Validators.OperatorDirectory.RetiredOperators (retiredOperatorsMint)
import Midgard.Validators.ProtocolParams (protocolParams)
import Midgard.Validators.ProtocolParamsUpdater (protocolParamsMultisigUpdater)
import Midgard.Validators.Reserve (reserveObserver, reserveSpend)
import Midgard.Validators.Scheduler (schedulerMint)
import Midgard.Validators.SchedulerSpend (schedulerSpend)
import Midgard.Validators.ScriptDecode (
  scriptDecode,
  scriptDecodeBytes,
  scriptDecodeData,
  scriptDecodeFold,
  scriptDecodeList,
  scriptDecodeTerm,
  scriptDecodeValue,
 )
import Midgard.Validators.StateQueue (stateQueueMint, stateQueueSpend)
import Midgard.Validators.StateQueueYields.Commit (stateQueueYieldsCommit)
import Midgard.Validators.StateQueueYields.Merge (stateQueueYieldsMerge)
import Midgard.Validators.StateQueueYields.Remove (stateQueueYieldsRemoveFraudulent, stateQueueYieldsRemoveUnavailable)
import Midgard.Validators.UserEvents.History (history)
import Midgard.Validators.UserEvents.HistoryData (historyDataRetention)
import Midgard.Validators.UserEvents.HistoryRetirement (historyRetirementObserver)
import Midgard.Validators.UserEvents.TxOrder (txOrderMint, txOrderSpend)
import Midgard.Validators.UserEvents.Witness (witnessPublish)
import Plutarch.Prelude (Term)
import Plutarch.Script (Script)

{- | Every Midgard validator of a build profile, compiled without traces, under
its CIP-57 blueprint title. A script takes its parameters as @Data@ in
blueprint order, then the script context. A validator with several handlers is
one script under each handler's title.
-}
scripts :: Env -> [(Text, Script)]
scripts env =
  concat
    [ mintSpend "availability_challenge.availability_challenge" (availabilityChallenge env)
    , withdraw "availability_challenge_yields.close" availabilityYieldClose
    , withdraw "availability_challenge_yields.open" (availabilityYieldOpen env)
    , withdraw "availability_challenge_yields.settle" availabilityYieldSettle
    , withdraw "availability_challenge_yields.timeout" availabilityYieldTimeout
    , mint "computation_thread.mint" (computationThreadMint env)
    , spend "correction_lock.spend" correctionLockSpend
    , mintSpend "da_bond_pool.da_bond_pool" (daBondPool env)
    , mintSpend "da_params_governor.da_params_governor" daParamsGovernor
    , withdraw "da_verifier.celestia" daVerifierCelestia
    , withdraw "da_verifier.committee" daVerifierCommittee
    , mint "fee_accounts.mint" feeAccountsMint
    , spend "fee_accounts.spend" feeAccountsSpend
    , mintSpend "field_grammar_certificate.field_grammar_certificate" fieldGrammarCertificate
    , mintSpend "field_preimage_certificate.field_preimage_certificate" fieldPreimageCertificate
    , mint "fraud_proof.mint" fraudProofMint
    , elseShared "fraud_proof.spend" alwaysFailsScript
    , mint "fraud_proof_catalogue.mint" fraudProofCatalogueMint
    , elseShared "fraud_proof_catalogue.spend" alwaysFailsScript
    , spend "fraud_proofs/canonical_decodability/step_01.main" (canonicalDecodabilityStep01 env)
    , spend "fraud_proofs/committed_field_shape/step_01.main" (committedFieldShapeStep01 env)
    , spend "fraud_proofs/da_hash_preimage/step_01.main" (daHashPreimageStep01 env)
    , spend "fraud_proofs/direct_script_derivation/bind_event.main" (dsdBindEvent env)
    , spend "fraud_proofs/direct_script_derivation/bind_pre_state.main" (dsdBindPreState env)
    , spend "fraud_proofs/direct_script_derivation/purpose_select.main" dsdPurposeSelect
    , spend "fraud_proofs/direct_script_derivation/spend_select.main" (dsdSpendSelect env)
    , spend "fraud_proofs/direct_script_derivation/spend_scan.main" dsdSpendScan
    , spend "fraud_proofs/direct_script_derivation/mint_grammar.main" dsdMintGrammar
    , spend "fraud_proofs/direct_script_derivation/mint_scan.main" dsdMintScan
    , spend "fraud_proofs/direct_script_derivation/receive_start.main" dsdReceiveStart
    , spend "fraud_proofs/direct_script_derivation/receive_grammar.main" dsdReceiveGrammar
    , spend "fraud_proofs/direct_script_derivation/receive_outputs.main" dsdReceiveOutputs
    , spend "fraud_proofs/direct_script_derivation/receive_finish.main" dsdReceiveFinish
    , spend "fraud_proofs/direct_script_derivation/receive_declaration.main" dsdReceiveDeclaration
    , spend "fraud_proofs/direct_script_derivation/claim_terminal.main" claimTerminal
    , spend "fraud_proofs/double_spend/step_01.main" (doubleSpendStep01 env)
    , spend "fraud_proofs/double_spend/step_02.main" (doubleSpendStep02 env)
    , spend "fraud_proofs/double_spend/step_03.main" doubleSpendStep03
    , spend "fraud_proofs/double_spend/step_04.main" doubleSpendStep04
    , spend "fraud_proofs/double_withdraw/step_01.main" doubleWithdrawStep01
    , spend "fraud_proofs/double_withdraw/step_02.main" doubleWithdrawStep02
    , spendShared "fraud_proofs/input_no_idx/step_01.main" inputNoIdxStep01Script
    , spend "fraud_proofs/input_no_idx/step_02.main" (selectInput spendInputsFieldIndex)
    , spendShared "fraud_proofs/input_no_idx/step_03.main" inputNoIdxStep03Script
    , spendShared "fraud_proofs/input_no_idx/step_04.main" inputNoIdxStep04Script
    , spend "fraud_proofs/l2_tx_mistag/step_01.main" (l2TxMistagStep01 env)
    , spend "fraud_proofs/missing_signature/step_01.main" (missingSignatureStep01 env)
    , spend "fraud_proofs/missing_signature/step_02.main" missingSignatureStep02
    , spend "fraud_proofs/missing_signature/step_04.main" missingSignatureStep04
    , spend "fraud_proofs/missing_signature/forced_step.main" missingSignatureForcedStep
    , spend "fraud_proofs/missing_signature/forced_signer.main" missingSignatureForcedSigner
    , spend "fraud_proofs/missing_signature/forced_witness.main" missingSignatureForcedWitness
    , spend "fraud_proofs/script_integrity_hash_missing/step_01.main" (scriptIntegrityHashMissingStep01 env)
    , spend "fraud_proofs/script_integrity_hash_missing/step_02.main" scriptIntegrityHashMissingStep02
    , spend "fraud_proofs/script_integrity_hash_missing/step_03.main" scriptIntegrityHashMissingStep03
    , spend "fraud_proofs/script_integrity_hash_missing/script_grammar.main" scriptIntegrityHashMissingScriptGrammar
    , spend "fraud_proofs/script_integrity_hash_missing/script_scan.main" scriptIntegrityHashMissingScriptScan
    , spend "fraud_proofs/script_integrity_hash_missing/redeemer_grammar.main" scriptIntegrityHashMissingRedeemerGrammar
    , spend "fraud_proofs/script_integrity_hash_missing/step_04.main" scriptIntegrityHashMissingStep04
    , spend "fraud_proofs/missing_script_source/family_entry.main" missingScriptSourceFamilyEntry
    , spend "fraud_proofs/missing_script_source/observed_decision.main" missingScriptSourceObservedDecision
    , spendShared "fraud_proofs/reference_input_no_idx/step_01.main" inputNoIdxStep01Script
    , spend "fraud_proofs/reference_input_no_idx/step_02.main" (selectInput referenceInputsFieldIndex)
    , spendShared "fraud_proofs/reference_input_no_idx/step_03.main" inputNoIdxStep03Script
    , spendShared "fraud_proofs/reference_input_no_idx/step_04.main" inputNoIdxStep04Script
    , spend "fraud_proofs/withdrawn_input/step_01.main" (withdrawnInputStep01 env)
    , spend "fraud_proofs/withdrawn_input/step_02.main" (withdrawnSelectInput spendInputsFieldIndex)
    , spend "fraud_proofs/execution_source_script_decoding/terminal.main" executionSourceScriptDecodingTerminal
    , spend "fraud_proofs/invalid_range/step_01.main" (invalidRangeStep01 env)
    , spend "fraud_proofs/invalid_range/step_02.main" invalidRangeStep02
    , spend "fraud_proofs/invalid_signature/step_01.main" (invalidSignatureStep01 env)
    , spend "fraud_proofs/invalid_signature/step_02.main" invalidSignatureStep02
    , spend "fraud_proofs/min_fee/step_01.main" (minFeeStep01 env)
    , spend "fraud_proofs/min_fee/step_02.main" minFeeStep02
    , spend "fraud_proofs/observers_forbidden_on_untagged_network/step_01.main" (observersForbiddenStep01 env)
    , spend "fraud_proofs/observers_forbidden_on_untagged_network/step_02.main" observersForbiddenStep02
    , spend "fraud_proofs/protected_output_signer_missing/step_01.main" (protectedOutputSignerMissingStep01 env)
    , spend "fraud_proofs/protected_output_signer_missing/step_02.main" protectedOutputSignerMissingStep02
    , spend "fraud_proofs/signer_witness_scan/scan.main" signerWitnessScan
    , spend "fraud_proofs/signer_witness_scan/terminal.main" signerWitnessScanTerminal
    , spend "fraud_proofs/zero_input/step_01.main" (zeroInputStep01 env)
    , spend "fraud_proofs/zero_input/step_02.main" zeroInputStep02
    , mintSpend "fraud_proofs/mpf_chunked_proof/challenge.main" mpfChunkedProofChallenge
    , spend "fraud_proofs/spend_input_signer_missing/step_01.main" (spendInputSignerMissingStep01 env)
    , spend "fraud_proofs/spend_input_signer_missing/step_01_pre_state.main" spendInputSignerMissingStep01PreState
    , spend "fraud_proofs/spend_input_signer_missing/step_02.main" (spendInputSignerMissingStep02 env)
    , spend "fraud_proofs/transaction_output_non_canonical/step_01.main" (transactionOutputNonCanonicalStep01 env)
    , spend "fraud_proofs/transaction_output_non_canonical/step_02.main" transactionOutputNonCanonicalStep02
    , spend "fraud_proofs/transaction_output_non_canonical/step_03.main" transactionOutputNonCanonicalStep03
    , spend "fraud_proofs/transaction_output_non_canonical/step_03_datum.main" transactionOutputNonCanonicalStep03Datum
    , spend "fraud_proofs/transaction_output_non_canonical/step_04.main" transactionOutputNonCanonicalStep04
    , spend "fraud_proofs/fabricated_deposit/step_01.main" (fabricatedDepositStep01 env)
    , spend "fraud_proofs/fabricated_deposit/step_02.main" (fabricatedDepositStep02 env)
    , spend "fraud_proofs/fabricated_deposit/step_03.main" (fabricatedDepositStep03 env)
    , spend "fraud_proofs/fabricated_deposit/step_04.main" (fabricatedDepositStep04 env)
    , spend "fraud_proofs/fabricated_withdrawal/step_01.main" (fabricatedWithdrawalStep01 env)
    , spend "fraud_proofs/fabricated_withdrawal/step_02.main" (fabricatedWithdrawalStep02 env)
    , spend "fraud_proofs/fabricated_withdrawal/step_03.main" (fabricatedWithdrawalStep03 env)
    , spend "fraud_proofs/fabricated_withdrawal/step_04.main" (fabricatedWithdrawalStep04 env)
    , spend "fraud_proofs/field_item_width_illegal/step_01.main" (fieldItemWidthIllegalStep01 env)
    , spend "fraud_proofs/field_item_width_illegal/step_02.main" fieldItemWidthIllegalStep02
    , spend "fraud_proofs/field_item_width_illegal/step_03.main" fieldItemWidthIllegalStep03
    , spend "fraud_proofs/field_preimage_length_mismatch/step_01.main" (fieldPreimageLengthMismatchStep01 env)
    , spend "fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main" fieldPreimageLengthMismatchStep02Accepted
    , spend "fraud_proofs/field_preimage_length_mismatch/step_02_forced.main" fieldPreimageLengthMismatchStep02Forced
    , spend "fraud_proofs/field_preimage_length_mismatch/step_03.main" fieldPreimageLengthMismatchStep03
    , spend "fraud_proofs/distinct_asset_accumulation_limit/family_entry.main" daalFamilyEntry
    , spend "fraud_proofs/distinct_asset_accumulation_limit/input_rank.main" daalInputRank
    , spend "fraud_proofs/distinct_asset_accumulation_limit/inputs.main" daalInputs
    , spend "fraud_proofs/distinct_asset_accumulation_limit/inputs_resolve.main" daalInputsResolve
    , spend "fraud_proofs/distinct_asset_accumulation_limit/mint.main" daalMint
    , spend "fraud_proofs/distinct_asset_accumulation_limit/mint_grammar.main" daalMintGrammar
    , spend "fraud_proofs/distinct_asset_accumulation_limit/outputs.main" daalOutputs
    , spend "fraud_proofs/distinct_asset_accumulation_limit/outputs_grammar.main" daalOutputsGrammar
    , spend "fraud_proofs/distinct_asset_accumulation_limit/terminal.main" daalTerminal
    , spend "fraud_proofs/resolved_output_non_canonical/step_01.main" (resolvedOutputNonCanonicalStep01 env)
    , spend "fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main" resolvedOutputNonCanonicalStep01PreState
    , spend "fraud_proofs/resolved_output_non_canonical/step_02.main" resolvedOutputNonCanonicalStep02
    , spend "fraud_proofs/resolved_output_non_canonical/step_03.main" (resolvedOutputNonCanonicalStep03 env)
    , spend "fraud_proofs/resolved_output_non_canonical/step_04.main" resolvedOutputNonCanonicalStep04
    , spend "fraud_proofs/resolved_output_non_canonical/step_04_datum.main" resolvedOutputNonCanonicalStep04Datum
    , spend "fraud_proofs/resolved_output_non_canonical/step_05.main" resolvedOutputNonCanonicalStep05
    , spend "fraud_proofs/missing_redeemer/family_entry.main" missingRedeemerFamilyEntry
    , spend "fraud_proofs/missing_redeemer/step_02.main" missingRedeemerStep02
    , spend "fraud_proofs/missing_redeemer/step_03.main" missingRedeemerStep03
    , spend "fraud_proofs/missing_redeemer/step_04.main" missingRedeemerStep04
    , spend "fraud_proofs/direct_script_derivation/all_purposes_mint.main" dsdAllPurposesMint
    , spend "fraud_proofs/direct_script_derivation/all_purposes_mint_grammar.main" dsdAllPurposesMintGrammar
    , spend "fraud_proofs/direct_script_derivation/all_purposes_observe.main" dsdAllPurposesObserve
    , spend "fraud_proofs/direct_script_derivation/all_purposes_observe_open.main" dsdAllPurposesObserveOpen
    , spend "fraud_proofs/direct_script_derivation/all_purposes_receive.main" dsdAllPurposesReceive
    , spend "fraud_proofs/direct_script_derivation/all_purposes_receive_grammar.main" dsdAllPurposesReceiveGrammar
    , spend "fraud_proofs/direct_script_derivation/all_purposes_spend.main" dsdAllPurposesSpend
    , spend "fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main" dsdAllPurposesSpendResolve
    , mintSpend "fraud_proofs/validation_trace/award_v1.main" vtAwardV1
    , spend "fraud_proofs/validation_trace/boundary_v1.main" (vtBoundaryV1 env)
    , mint "fraud_proofs/validation_trace/case_config_v1.main" vtCaseConfigV1
    , mintSpend "fraud_proofs/validation_trace/case_v1.main" (vtCaseV1 env)
    , spend "fraud_proofs/validation_trace/dispute_bond_v1.main" disputeBondValidator
    , spend "fraud_proofs/validation_trace/dispute_v1.main" (vtDisputeV1 env)
    , spend "fraud_proofs/validation_trace/game_v1.main" (vtGameV1 env)
    , elseShared "fraud_proofs/validation_trace/proof_item_v1.main" alwaysFailsScript
    , spend "fraud_proofs/validation_trace/source_v1.main" (vtSourceV1 env)
    , withdraw "fraud_proofs/validation_trace/thread_expiry_v1.main" (threadExpiryValidator env)
    , spend "fraud_proofs/validation_trace/timeout_v1.main" vtTimeoutV1
    , spend "fraud_proofs/validation_trace/canonical_decode_v1.main" (vtCanonicalDecodeV1 env)
    , spend "fraud_proofs/validation_trace/canonical_decode_empty_semantic_v1.main" (vtCanonicalDecodeEmptySemanticV1 env)
    , spend "fraud_proofs/validation_trace/canonical_decode_item_semantic_v1.main" (vtCanonicalDecodeItemSemanticV1 env)
    , spend "fraud_proofs/validation_trace/canonical_decode_item_source_v1.main" (vtCanonicalDecodeItemSourceV1 env)
    , spend "fraud_proofs/validation_trace/canonical_decode_item_observe_v1.main" (vtCanonicalDecodeItemObserveV1 env)
    , spend "fraud_proofs/validation_trace/canonical_decode_item_proof_v1.main" (vtCanonicalDecodeItemProofV1 env)
    , spend "fraud_proofs/validation_trace/canonical_decode_item_settlement_v1.main" (vtCanonicalDecodeItemSettlementV1 env)
    , spend "fraud_proofs/validation_trace/cek_core_arm_case_constant.main" (vtCekCoreArmCaseConstant env)
    , spend "fraud_proofs/validation_trace/cek_core_arm_compute.main" (vtCekCoreArmCompute env)
    , spend "fraud_proofs/validation_trace/cek_core_arm_machine.main" (vtCekCoreArmMachine env)
    , spend "fraud_proofs/validation_trace/cek_core_arm_map_conversion.main" (vtCekCoreArmMapConversion env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_failure_material.main" (vtCekCoreSemanticFailureMaterial env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_choose.main" (vtCekCoreSemanticChoose env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_data_construct.main" (vtCekCoreSemanticDataConstruct env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_data_misc.main" (vtCekCoreSemanticDataMisc env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main" (vtCekCoreSemanticDataScalar env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_list_construct.main" (vtCekCoreSemanticListConstruct env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_list_select.main" (vtCekCoreSemanticListSelect env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_pair.main" (vtCekCoreSemanticPair env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_result.main" (vtCekCoreSemanticResult env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main" (vtCekCoreSemanticFailureRoots env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main" (vtCekCoreSemanticSerialiseLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_bytes.main" (vtCekCoreStagedBytes env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_conversion.main" (vtCekCoreStagedConversion env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_failure.main" (vtCekCoreStagedFailure env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_integer.main" (vtCekCoreStagedInteger env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_product.main" (vtCekCoreStagedProduct env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main" (vtCekCoreStagedWriteBitsLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_msm_loop.main" (vtCekCoreStagedMsmLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main" (vtCekCoreStagedPv11SeqLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main" (vtCekCoreStagedPv11ValueCoinLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main" (vtCekCoreStagedPv11ValueMapLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main" (vtCekCoreStagedExpModGcd env)
    , spend "fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main" (vtCekCoreSemanticMemoryLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_bls_budget.main" (vtCekCoreBlsBudget env)
    , spend "fraud_proofs/validation_trace/cek_core_bls_roots.main" (vtCekCoreBlsRoots env)
    , spend "fraud_proofs/validation_trace/cek_core_bls_final.main" (vtCekCoreBlsFinal env)
    , spend "fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main" (vtCekCoreStagedBlsFinalLoop env)
    , spend "fraud_proofs/validation_trace/cek_core_map_start_roots.main" (vtCekCoreMapStartRoots env)
    , spend "fraud_proofs/validation_trace/cek_core_map_start_budget.main" (vtCekCoreMapStartBudget env)
    , spend "fraud_proofs/validation_trace/cek_core_map_start_nodes.main" (vtCekCoreMapStartNodes env)
    , spend "fraud_proofs/validation_trace/cek_core_type_failure_roots.main" (vtCekCoreTypeFailureRoots env)
    , spend "fraud_proofs/validation_trace/cek_core_type_failure_kinds.main" (vtCekCoreTypeFailureKinds env)
    , spend "fraud_proofs/validation_trace/cek_core_direct_scalar.main" (vtCekCoreDirectScalar env)
    , spend "fraud_proofs/validation_trace/cek_core_direct_structured.main" (vtCekCoreDirectStructured env)
    , spend "fraud_proofs/validation_trace/cek_core_failure_known.main" (vtCekCoreFailureKnown env)
    , spend "fraud_proofs/validation_trace/cek_core_failure_bls_uncompress.main" (vtCekCoreFailureBlsUncompress env)
    , spend "fraud_proofs/validation_trace/cek_core_failure_budget.main" (vtCekCoreFailureBudget env)
    , spend "fraud_proofs/validation_trace/cek_core_pv11_budget.main" (vtCekCorePv11Budget env)
    , spend "fraud_proofs/validation_trace/cek_core_pv11_semantics.main" (vtCekCorePv11Semantics env)
    , spend "fraud_proofs/validation_trace/cek_core_builtin_roots.main" (vtCekCoreBuiltinRoots env)
    , spend "fraud_proofs/validation_trace/cek_core_builtin_budget.main" (vtCekCoreBuiltinBudget env)
    , spend "fraud_proofs/validation_trace/input_sets_v1.main" (vtInputSetsV1 env)
    , spend "fraud_proofs/validation_trace/input_sets_empty_semantic_v1.main" (vtInputSetsEmptySemanticV1 env)
    , spend "fraud_proofs/validation_trace/input_sets_item_semantic_v1.main" (vtInputSetsItemSemanticV1 env)
    , spend "fraud_proofs/validation_trace/signatures_v1.main" (vtSignaturesV1 env)
    , spend "fraud_proofs/validation_trace/signatures_address_item_semantic_v1.main" (vtSignaturesAddressItemSemanticV1 env)
    , spend "fraud_proofs/validation_trace/signatures_advance_semantic_v1.main" (vtSignaturesAdvanceSemanticV1 env)
    , spend "fraud_proofs/validation_trace/signatures_handoff_semantic_v1.main" (vtSignaturesHandoffSemanticV1 env)
    , spend "fraud_proofs/validation_trace/signatures_required_item_semantic_v1.main" (vtSignaturesRequiredItemSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_script_preconditions_v1.main" (vtPhaseAScriptPreconditionsV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_script_preconditions_item_semantic_v1.main" (vtPhaseAScriptPreconditionsItemSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1.main" (vtPhaseAScriptPreconditionsSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/value_and_mint_asset_fold_yield.main" vtValueAndMintAssetFoldYield
    , spend "fraud_proofs/validation_trace/value_and_mint_begin_semantic_v1.main" (vtValueAndMintBeginSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_finalize_semantic_v1.main" (vtValueAndMintFinalizeSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_mint_asset_semantic_v1.main" (vtValueAndMintMintAssetSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_mint_finish_semantic_v1.main" (vtValueAndMintMintFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_output_asset_semantic_v1.main" (vtValueAndMintOutputAssetSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_output_descriptor_semantic_v1.main" (vtValueAndMintOutputDescriptorSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_output_finish_semantic_v1.main" (vtValueAndMintOutputFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_replay_asset_semantic_v1.main" (vtValueAndMintReplayAssetSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_replay_begin_semantic_v1.main" (vtValueAndMintReplayBeginSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_replay_finish_semantic_v1.main" (vtValueAndMintReplayFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_replay_input_semantic_v1.main" (vtValueAndMintReplayInputSemanticV1 env)
    , spend "fraud_proofs/validation_trace/value_and_mint_v1.main" (vtValueAndMintV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_map_executor_v1.main" (vtSsS1RedeemerFoldMapExecutorV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finalize_frame_executor_v1.main" (vtSsS1RedeemerFinalizeFrameExecutorV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_header_executor.main" (vtSsS1RedeemerOpenHeaderExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_tail_executor.main" (vtSsS1RedeemerOpenTailExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_scalar_executor.main" (vtSsS1RedeemerHeadScalarExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_sequence_executor.main" (vtSsS1RedeemerHeadSequenceExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_map_executor.main" (vtSsS1RedeemerHeadMapExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_large_constructor_executor.main" (vtSsS1RedeemerHeadLargeConstructorExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_integer_executor.main" (vtSsS1RedeemerAttachIntegerExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_bytes_executor.main" (vtSsS1RedeemerAttachBytesExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_list_executor.main" (vtSsS1RedeemerFoldListExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_integer_executor.main" (vtSsS1RedeemerAdvanceIntegerExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_bytes_executor.main" (vtSsS1RedeemerAdvanceBytesExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_constructor_executor.main" (vtSsS1RedeemerAdvanceLargeConstructorExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_fields_executor.main" (vtSsS1RedeemerAdvanceLargeFieldsExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_close_executor.main" (vtSsS1RedeemerCloseExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finish_data_executor.main" (vtSsS1RedeemerFinishDataExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_header_executor.main" (vtSsS1RedeemerInvalidHeaderExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_tail_executor.main" (vtSsS1RedeemerInvalidTailExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_data_executor.main" (vtSsS1RedeemerInvalidDataExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_scalar_data_executor.main" (vtSsS1RedeemerInvalidScalarDataExecutor env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_envelope.main" (vtSsS1RedeemerCekEnvelope env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_settlement.main" (vtSsS1RedeemerCekSettlement env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_envelope_v1.main" (vtSsS1RedeemerEnvelopeV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_execution_settlement_v1.main" (vtSsS1RedeemerExecutionSettlementV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_outer_normalizer_v1.main" (vtSsS1RedeemerOuterNormalizerV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_source_authenticator.main" (vtSsS1RedeemerSourceAuthenticator env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_traversal_normalizer_v1.main" (vtSsS1RedeemerTraversalNormalizerV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_zero_begin_semantic_v1.main" (vtSsStageZeroBeginSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_zero_finish_semantic_v1.main" (vtSsStageZeroFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_zero_hash_advance_semantic_v1.main" (vtSsStageZeroHashAdvanceSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_zero_hash_block_semantic_v1.main" (vtSsStageZeroHashBlockSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_zero_hash_terminal_semantic_v1.main" (vtSsStageZeroHashTerminalSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_finish_semantic_v1.main" (vtSsStageOneFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_semantic_v1.main" (vtSsStageOneRedeemerSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_two_advance" vtSsMidStageTwoAdvance
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_replay" vtSsMidStageThreeReplay
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_finish" vtSsMidStageThreeFinish
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_begin" vtSsMidStageFourBegin
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_finish" vtSsMidStageFourFinish
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_begin_policy" vtSsMidStageSixBeginPolicy
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_fold_asset" vtSsMidStageSixFoldAsset
    , withdraw "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_finish" vtSsMidStageSixFinish
    , spend "fraud_proofs/validation_trace/script_sources_v1.main" (vtScriptSourcesV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_non_output_semantic_v1.main" (vtSsNonOutputSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_output_proof_begin_semantic_v1.main" (vtSsOutputProofBeginSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_output_proof_step_semantic_v1.main" (vtSsOutputProofStepSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1.main" (vtSsOutputProofFinalizeSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_output_proof_finish_semantic_v1.main" (vtSsOutputProofFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_seven_finish_semantic_v1.main" (vtSsStageSevenFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_seven_receive_semantic_v1.main" (vtSsStageSevenReceiveSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_seven_observer_semantic_v1.main" (vtSsStageSevenObserverSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/script_sources_stage_seven_observer_bound_yield_v1.main" vtSsStageSevenObserverBoundYieldV1
    , withdraw "fraud_proofs/validation_trace/script_sources_stage_seven_observer_item_yield_v1.main" vtSsStageSevenObserverItemYieldV1
    , spend "fraud_proofs/validation_trace/script_sources_stage_eight_finish_semantic_v1.main" (vtSsStageEightFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_eight_purpose_semantic_v1.main" (vtSsStageEightPurposeSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_nine_native_match_semantic_v1.main" (vtSsStageNineNativeMatchSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_nine_effectful_match_semantic_v1.main" (vtSsStageNineEffectfulMatchSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_nine_mismatch_semantic_v1.main" (vtSsStageNineMismatchSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_nine_missing_semantic_v1.main" (vtSsStageNineMissingSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1.main" (vtSsStageTenMatchSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_ten_mismatch_semantic_v1.main" (vtSsStageTenMismatchSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_ten_missing_semantic_v1.main" (vtSsStageTenMissingSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_eleven_finish_semantic_v1.main" (vtSsStageElevenFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_eleven_source_semantic_v1.main" (vtSsStageElevenSourceSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_twelve_finish_semantic_v1.main" (vtSsStageTwelveFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1.main" (vtSsStageTwelveRedeemerSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/script_sources_redeemer_item_step_yield_v1.main" vtSsRedeemerItemStepYieldV1
    , spend "fraud_proofs/validation_trace/resolve_inputs_v1.main" (vtResolveInputsV1 env)
    , spend "fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1.main" (vtResolveInputsInitialSemanticV1 env)
    , spend "fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1.main" (vtResolveInputsMembershipBeginSemanticV1 env)
    , spend "fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1.main" (vtResolveInputsMembershipStepSemanticV1 env)
    , spend "fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1.main" (vtResolveInputsMembershipFinalizeSemanticV1 env)
    , spend "fraud_proofs/validation_trace/resolve_inputs_non_membership_semantic_v1.main" (vtResolveInputsNonMembershipSemanticV1 env)
    , spend "fraud_proofs/validation_trace/resolve_inputs_finish_semantic_v1.main" (vtResolveInputsFinishSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_fold_map_yield.main" vtLopDatumFoldMapYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_finalize_frame_yield.main" vtLopDatumFinalizeFrameYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_head_scalar_yield.main" vtLopDatumHeadScalarYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_fold_list_yield.main" vtLopDatumFoldListYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_head_sequence_yield.main" vtLopDatumHeadSequenceYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_head_map_yield.main" vtLopDatumHeadMapYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_finish_yield.main" vtLopDatumFinishYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_close_yield.main" vtLopDatumCloseYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_attach_integer_yield.main" vtLopDatumAttachIntegerYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_advance_integer_yield.main" vtLopDatumAdvanceIntegerYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_head_large_constructor_yield.main" vtLopDatumHeadLargeConstructorYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_attach_bytes_yield.main" vtLopDatumAttachBytesYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_advance_bytes_yield.main" vtLopDatumAdvanceBytesYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_large_constructor_yield.main" vtLopDatumLargeConstructorYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_datum_large_fields_yield.main" vtLopDatumLargeFieldsYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_descriptor_datum_summary_yield.main" vtLoDescDatumSummaryYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_descriptor_reference_script_yield.main" vtLoDescReferenceScriptYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_descriptor_scan_facts_yield.main" vtLoDescScanFactsYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_descriptor_value_summary_yield.main" vtLoDescValueSummaryYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_structure_yield.main" vtLopStructureYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_value_yield.main" vtLopValueYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_reference_script_yield.main" vtLopReferenceScriptYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_script_hash_yield.main" vtLopScriptHashYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_native_script_yield.main" vtLopNativeScriptYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_structure_assets_yield.main" vtLopStructureAssetsYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_structure_optional_yield.main" vtLopStructureOptionalYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_structure_finish_yield.main" vtLopStructureFinishYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_scalar_integer_yield.main" vtLopScalarIntegerYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_scalar_bytes_yield.main" vtLopScalarBytesYield
    , withdraw "fraud_proofs/validation_trace/ledger_output_proof_span_yield.main" vtLopSpanYield
    , spend "fraud_proofs/validation_trace/cek_context_finalize_authenticate.main" (vtCekContextFinalizeAuthenticate env)
    , spend "fraud_proofs/validation_trace/cek_context_finalize_midgard.main" (vtCekContextFinalizeMidgard env)
    , spend "fraud_proofs/validation_trace/cek_context_finalize_mint.main" (vtCekContextFinalizeMint env)
    , spend "fraud_proofs/validation_trace/cek_context_finalize_observe.main" vtCekContextFinalizeObserve
    , spend "fraud_proofs/validation_trace/cek_context_finalize_spend.main" (vtCekContextFinalizeSpend env)
    , spend "fraud_proofs/validation_trace/cek_context_finalize_withdraw.main" (vtCekContextFinalizeWithdraw env)
    , spend "fraud_proofs/validation_trace/cek_context_redeemer_begin.main" (vtCekContextRedeemerBegin env)
    , spend "fraud_proofs/validation_trace/cek_context_redeemer_select_authenticate.main" (vtCekContextRedeemerSelectAuthenticate env)
    , spend "fraud_proofs/validation_trace/cek_context_redeemer_select_initialize.main" (vtCekContextRedeemerSelectInitialize env)
    , spend "fraud_proofs/validation_trace/cek_context_redeemer_select_hash.main" (vtCekContextRedeemerSelectHash env)
    , spend "fraud_proofs/validation_trace/cek_context_redeemer_select_finish.main" (vtCekContextRedeemerSelectFinish env)
    , spend "fraud_proofs/validation_trace/cek_context_item_bind.main" (vtCekContextItemBind env)
    , spend "fraud_proofs/validation_trace/cek_context_item_data_continue.main" (vtCekContextItemDataContinue env)
    , spend "fraud_proofs/validation_trace/cek_context_item_data_finish_descriptor.main" (vtCekContextItemDataFinishDescriptor env)
    , spend "fraud_proofs/validation_trace/cek_context_item_data_finish_value.main" (vtCekContextItemDataFinishValue env)
    , spend "fraud_proofs/validation_trace/cek_context_item_finalize.main" (vtCekContextItemFinalize env)
    , spend "fraud_proofs/validation_trace/cek_context_item_hash.main" (vtCekContextItemHash env)
    , spend "fraud_proofs/validation_trace/cek_context_item_return.main" (vtCekContextItemReturn env)
    , spend "fraud_proofs/validation_trace/cek_context_item_selection_continue.main" (vtCekContextItemSelectionContinue env)
    , spend "fraud_proofs/validation_trace/cek_context_item_selection_finish.main" (vtCekContextItemSelectionFinish env)
    , spend "fraud_proofs/validation_trace/cek_context_assemble.main" (vtCekContextAssemble env)
    , spend "fraud_proofs/validation_trace/cek_context_mint_init.main" (vtCekContextMintInit env)
    , spend "fraud_proofs/validation_trace/cek_context_mint_item.main" (vtCekContextMintItem env)
    , spend "fraud_proofs/validation_trace/cek_context_observer_fold.main" (vtCekContextObserverFold env)
    , spend "fraud_proofs/validation_trace/cek_context_output.main" (vtCekContextOutput env)
    , spend "fraud_proofs/validation_trace/cek_context_reference.main" (vtCekContextReference env)
    , spend "fraud_proofs/validation_trace/cek_context_signer.main" (vtCekContextSigner env)
    , spend "fraud_proofs/validation_trace/cek_context_spend.main" (vtCekContextSpend env)
    , spend "fraud_proofs/validation_trace/cek_context_control.main" (vtCekContextControl env)
    , spend "fraud_proofs/validation_trace/cek_context_observer_authenticate.main" (vtCekContextObserverAuthenticate env)
    , spend "fraud_proofs/validation_trace/cek_context_seed.main" (vtCekContextSeed env)
    , spend "fraud_proofs/validation_trace/cek_context_settle.main" (vtCekContextSettle env)
    , spend "fraud_proofs/validation_trace/cek_context_step_semantic_v1.main" (vtCekContextStepSemanticV1 env)
    , spend "fraud_proofs/validation_trace/cek_context_tx_info.main" (vtCekContextTxInfo env)
    , spend "fraud_proofs/validation_trace/cek_v1.main" (vtCekV1 env)
    , spend "fraud_proofs/validation_trace/cek_finish_semantic_v1.main" (vtCekFinishSemanticV1 env)
    , spend "fraud_proofs/validation_trace/cek_execution_selection_semantic_v1.main" (vtCekExecutionSelectionSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/cek_execution_selection_yields.authenticate" vtCekExecutionSelectionAuthYieldV1
    , withdraw "fraud_proofs/validation_trace/cek_execution_selection_yields.successor" vtCekExecutionSelectionSuccYieldV1
    , spend "fraud_proofs/validation_trace/cek_core_settle.main" (vtCekCoreSettleV1 env)
    , spend "fraud_proofs/validation_trace/cek_core_step_semantic_v1.main" (vtCekCoreStepSemanticV1 env)
    , spend "fraud_proofs/validation_trace/native_scripts_v1.main" (vtNativeScriptsV1 env)
    , spend "fraud_proofs/validation_trace/native_scripts_terminal_semantic_v1.main" (vtNativeScriptsTerminalSemanticV1 env)
    , spend "fraud_proofs/validation_trace/native_scripts_native_semantic_v1.main" (vtNativeScriptsNativeSemanticV1 env)
    , spend "fraud_proofs/validation_trace/native_scripts_effectful_semantic_v1.main" (vtNativeScriptsEffectfulSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_v1.main" (vtPhaseANativeScriptsV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_advance_semantic_v1.main" (vtPhaseANativeScriptsAdvanceSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_frame_semantic_v1.main" (vtPhaseANativeScriptsFrameSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_item_semantic_v1.main" (vtPhaseANativeScriptsItemSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_token_head_semantic_v1.main" (vtPhaseANativeScriptsTokenHeadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_container_frame_payload_semantic_v1.main" (vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_empty_container_payload_semantic_v1.main" (vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_at_least_container_frame_payload_semantic_v1.main" (vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_at_least_empty_container_payload_semantic_v1.main" (vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_timelock_payload_semantic_v1.main" (vtPhaseANativeScriptsTimelockPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_signature_empty_payload_semantic_v1.main" (vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_signature_below_first_payload_semantic_v1.main" (vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_signature_above_last_payload_semantic_v1.main" (vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_signature_between_payload_semantic_v1.main" (vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1 env)
    , spend "fraud_proofs/validation_trace/phase_a_native_scripts_signature_membership_payload_semantic_v1.main" (vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1 env)
    , withdraw "fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.native" vtPhaseANativeScriptsItemYieldsNativeV1
    , withdraw "fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.foreign" vtPhaseANativeScriptsItemYieldsForeignV1
    , spend "fraud_proofs/validation_trace/compact_binding_v1.main" (compactBindingValidator env)
    , spend "fraud_proofs/validation_trace/compact_binding_semantic_v1.main" (compactBindingSemanticValidator env)
    , spend "fraud_proofs/validation_trace/static_ledger_rules_v1.main" (staticLedgerRulesValidator env)
    , spend "fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main" (staticLedgerRulesSemanticValidator env)
    , spend "fraud_proofs/validation_trace/script_integrity_v1.main" (vtScriptIntegrityV1 env)
    , spend "fraud_proofs/validation_trace/script_integrity_authentication_semantic_v1.main" (vtScriptIntegrityAuthenticationSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_integrity_compact_semantic_v1.main" (vtScriptIntegrityCompactSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_integrity_witness_set_semantic_v1.main" (vtScriptIntegrityWitnessSetSemanticV1 env)
    , spend "fraud_proofs/validation_trace/script_integrity_finalize_semantic_v1.main" (vtScriptIntegrityFinalizeSemanticV1 env)
    , spend "fraud_proofs/direct_script_derivation/source_authenticate.main" dsdSourceAuthenticate
    , spend "fraud_proofs/direct_script_derivation/source_finish.main" dsdSourceFinish
    , spend "fraud_proofs/direct_script_derivation/source_grammar.main" dsdSourceGrammar
    , spend "fraud_proofs/direct_script_derivation/source_input_finish.main" dsdSourceInputFinish
    , spend "fraud_proofs/direct_script_derivation/source_lookup.main" dsdSourceLookup
    , spend "fraud_proofs/direct_script_derivation/source_map.main" dsdSourceMap
    , spend "fraud_proofs/direct_script_derivation/source_resolved.main" dsdSourceResolved
    , spend "fraud_proofs/direct_script_derivation/source_start.main" dsdSourceStart
    , spend "fraud_proofs/direct_script_derivation/source_witnesses.main" dsdSourceWitnesses
    , spend "fraud_proofs/direct_script_derivation/claim_start.main" claimStartMain
    , spend "fraud_proofs/direct_script_derivation/claim_spend_start.main" (claimSpendStartMain env)
    , spend "fraud_proofs/direct_script_derivation/claim_spend_scan.main" claimSpendScanMain
    , spend "fraud_proofs/direct_script_derivation/claim_mint_grammar.main" claimMintGrammarMain
    , spend "fraud_proofs/direct_script_derivation/claim_mint_scan.main" claimMintScanMain
    , spend "fraud_proofs/direct_script_derivation/claim_receive_grammar.main" claimReceiveGrammarMain
    , spend "fraud_proofs/direct_script_derivation/claim_receive_outputs.main" claimReceiveOutputsMain
    , spend "fraud_proofs/direct_script_derivation/claim_receive_finish.main" claimReceiveFinishMain
    , spend "fraud_proofs/direct_script_derivation/claim_receive_declaration.main" claimReceiveDeclarationMain
    , spend "fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main" claimedRedeemerGrammarMain
    , spend "fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main" claimedRedeemerScanMain
    , spend "fraud_proofs/direct_script_derivation/claim_adjudicate.main" claimAdjudicateMain
    , spend "fraud_proofs/redeemer_canonicity/step_01.main" (redeemerCanonicityStep01 env)
    , spend "fraud_proofs/redeemer_canonicity/step_02.main" redeemerCanonicityStep02
    , spend "fraud_proofs/redeemer_canonicity/step_02_data.main" redeemerCanonicityStep02Data
    , spend "fraud_proofs/redeemer_canonicity/step_03.main" redeemerCanonicityStep03
    , spend "fraud_proofs/unused_script_witness/family_entry.main" unusedScriptWitnessFamilyEntry
    , spend "fraud_proofs/unused_script_witness/terminal.main" unusedScriptWitnessTerminal
    , spend "fraud_proofs/unused_script_witness/witness_entry.main" unusedScriptWitnessWitnessEntry
    , spend "fraud_proofs/unused_script_witness/witness_grammar.main" unusedScriptWitnessWitnessGrammar
    , spend "fraud_proofs/unused_script_witness/witness_scan.main" unusedScriptWitnessWitnessScan
    , spend "fraud_proofs/unused_redeemer/family_entry.main" unusedRedeemerFamilyEntry
    , spend "fraud_proofs/unused_redeemer/redeemer_grammar.main" unusedRedeemerGrammar
    , spend "fraud_proofs/unused_redeemer/redeemer_scan.main" unusedRedeemerScan
    , spend "fraud_proofs/mint_declared_asset_limit/step_01.main" (mintDeclaredAssetLimitStep01 env)
    , spend "fraud_proofs/mint_declared_asset_limit/step_02.main" mintDeclaredAssetLimitStep02
    , spend "fraud_proofs/mint_declared_asset_limit/step_03.main" mintDeclaredAssetLimitStep03
    , spend "fraud_proofs/mint_declared_asset_limit/step_04.main" mintDeclaredAssetLimitStep04
    , spend "fraud_proofs/mint_item_non_canonical/step_01.main" (mintItemNonCanonicalStep01 env)
    , spend "fraud_proofs/mint_item_non_canonical/step_02.main" mintItemNonCanonicalStep02
    , spend "fraud_proofs/mint_item_non_canonical/step_03.main" mintItemNonCanonicalStep03
    , spend "fraud_proofs/mint_item_non_canonical/step_04.main" mintItemNonCanonicalStep04
    , spend "fraud_proofs/input_set_uniqueness/step_01.main" (inputSetUniquenessStep01 env)
    , spend "fraud_proofs/input_set_uniqueness/step_02.main" inputSetUniquenessStep02
    , spend "fraud_proofs/input_set_uniqueness/step_03.main" inputSetUniquenessStep03
    , spend "fraud_proofs/input_set_uniqueness/step_04.main" inputSetUniquenessStep04
    , spend "fraud_proofs/network_id/step_01.main" (networkIdStep01 env)
    , spend "fraud_proofs/network_id/forced_step.main" (networkIdForcedStep env)
    , spend "fraud_proofs/network_id/forced_scan.main" (networkIdForcedScan env)
    , spend "fraud_proofs/network_id/step_02.main" (networkIdStep02 env)
    , spendShared "fraud_proofs/no_input/step_01.main" inputExistenceStep01Script
    , spend "fraud_proofs/no_input/step_02.main" (inputExistenceStep02 env spendInputsFieldIndex)
    , spendShared "fraud_proofs/no_input/step_03.main" inputExistenceStep03Script
    , spendShared "fraud_proofs/no_input/step_04.main" inputExistenceStep04Script
    , spendShared "fraud_proofs/no_reference_input/step_01.main" inputExistenceStep01Script
    , spend "fraud_proofs/no_reference_input/step_02.main" (inputExistenceStep02 env referenceInputsFieldIndex)
    , spendShared "fraud_proofs/no_reference_input/step_03.main" inputExistenceStep03Script
    , spendShared "fraud_proofs/no_reference_input/step_04.main" inputExistenceStep04Script
    , spend "fraud_proofs/observer_order_invalid/step_01.main" (observerOrderInvalidStep01 env)
    , spend "fraud_proofs/observer_order_invalid/step_02.main" observerOrderInvalidStep02
    , spend "fraud_proofs/observer_order_invalid/step_03.main" observerOrderInvalidStep03
    , spend "fraud_proofs/observer_order_invalid/step_04.main" observerOrderInvalidStep04
    , spendShared "fraud_proofs/direct_script_derivation/step_01.main" directScriptDerivationStep01Script
    , spend "fraud_proofs/min_ada/step_01.main" (minAdaStep01 env)
    , spend "fraud_proofs/min_ada/step_02.main" minAdaStep02
    , withdraw "fraud_proofs/min_ada/step_02_yields.tx" minAdaStep02YieldTx
    , spend "fraud_proofs/min_ada/step_03.main" (minAdaStep03 env)
    , spend "fraud_proofs/receive_purpose_language/family_entry.main" receivePurposeLanguageFamilyEntry
    , spend "fraud_proofs/receive_purpose_language/lookup.main" receivePurposeLanguageLookup
    , spend "fraud_proofs/receive_purpose_language/terminal.main" receivePurposeLanguageTerminal
    , spendShared "fraud_proofs/script_integrity_hash_mismatch/step_01.main" directScriptDerivationStep01Script
    , spend "fraud_proofs/script_integrity_hash_mismatch/family_entry.main" scriptIntegrityHashMismatchFamilyEntry
    , spend "fraud_proofs/script_integrity_hash_mismatch/terminal.main" scriptIntegrityHashMismatchTerminal
    , spend "fraud_proofs/withdrawal_mistag/step_01.main" withdrawalMistagStep01
    , spend "fraud_proofs/withdrawal_mistag/step_02.main" withdrawalMistagStep02
    , spend "fraud_proofs/withdrawal_mistag/step_03.main" withdrawalMistagStep03
    , spend "fraud_proofs/withdrawal_mistag/step_04.main" (withdrawalMistagStep04 env)
    , spend "fraud_proofs/withdrawal_mistag/step_05.main" withdrawalMistagStep05
    , spendShared "fraud_proofs/withdrawn_input/step_03.main" withdrawnFinalizeScript
    , spend "fraud_proofs/withdrawn_reference_input/step_01.main" (withdrawnReferenceInputStep01 env)
    , spend "fraud_proofs/withdrawn_reference_input/step_02.main" (withdrawnSelectInput referenceInputsFieldIndex)
    , spendShared "fraud_proofs/withdrawn_reference_input/step_03.main" withdrawnFinalizeScript
    , spend "fraud_proofs/witness_script_decoding/step_01.main" (witnessScriptDecodingStep01 env)
    , spend "fraud_proofs/witness_script_decoding/step_02.main" witnessScriptDecodingStep02
    , spend "fraud_proofs/witness_script_decoding/step_03.main" witnessScriptDecodingStep03
    , spend "fraud_proofs/witness_script_decoding/step_04.main" witnessScriptDecodingStep04
    , spend "fraud_proofs/output_reference_script_decoding/step_01.main" (outputReferenceScriptDecodingStep01 env)
    , spend "fraud_proofs/output_reference_script_decoding/step_02.main" outputReferenceScriptDecodingStep02
    , spend "fraud_proofs/output_reference_script_decoding/step_03.main" outputReferenceScriptDecodingStep03
    , spend "fraud_proofs/output_reference_script_decoding/step_04.main" outputReferenceScriptDecodingStep04
    , spend "fraud_proofs/output_reference_script_decoding/step_05.main" outputReferenceScriptDecodingStep05
    , spend "fraud_proofs/output_reference_script_decoding/step_06.main" outputReferenceScriptDecodingStep06
    , spend "fraud_proofs/native_script_decoding/step_01.main" (nativeScriptDecodingStep01 env)
    , spend "fraud_proofs/native_script_decoding/step_02.main" (nativeScriptDecodingStep02 env)
    , spend "fraud_proofs/native_script_decoding/step_03_open_subject.main" nativeScriptDecodingStep03OpenSubject
    , spend "fraud_proofs/native_script_decoding/step_03_bind_descriptor.main" nativeScriptDecodingStep03BindDescriptor
    , spend "fraud_proofs/native_script_decoding/step_03_advance_or_close.main" nativeScriptDecodingStep03AdvanceOrClose
    , spend "fraud_proofs/native_script_decoding/step_04.main" nativeScriptDecodingStep04
    , spend "fraud_proofs/native_script_invalid/step_01.main" (nativeScriptInvalidStep01 env)
    , spend "fraud_proofs/native_script_invalid/step_02.main" nativeScriptInvalidStep02
    , spend "fraud_proofs/native_script_invalid/step_03.main" nativeScriptInvalidStep03
    , spend "fraud_proofs/native_script_invalid/step_04.main" nativeScriptInvalidStep04
    , spend "fraud_proofs/native_script_invalid/step_05.main" nativeScriptInvalidStep05
    , spend "fraud_proofs/mint_authorization/step_01.main" (mintAuthorizationStep01 env)
    , spend "fraud_proofs/mint_authorization/step_02.main" mintAuthorizationStep02
    , spend "fraud_proofs/mint_authorization/step_03.main" mintAuthorizationStep03
    , spend "fraud_proofs/mint_authorization/step_04.main" mintAuthorizationStep04
    , spend "fraud_proofs/mint_authorization/evaluate.main" mintAuthorizationEvaluate
    , spend "fraud_proofs/mint_authorization/witness_scan.main" mintAuthorizationWitnessScan
    , spend "fraud_proofs/execution_native_script_invalid/family_entry.main" executionNativeScriptInvalidFamilyEntry
    , spend "fraud_proofs/execution_native_script_invalid/lookup.main" executionNativeScriptInvalidLookup
    , spend "fraud_proofs/execution_native_script_invalid/signers.main" executionNativeScriptInvalidSigners
    , spend "fraud_proofs/execution_native_script_invalid/evaluate.main" executionNativeScriptInvalidEvaluate
    , spend "fraud_proofs/execution_native_script_invalid/spend_key.main" (executionNativeScriptInvalidSpendKey env)
    , spend "fraud_proofs/execution_native_script_invalid/spend_rank.main" executionNativeScriptInvalidSpendRank
    , spend "fraud_proofs/execution_native_script_invalid/terminal.main" executionNativeScriptInvalidTerminal
    , spend "fraud_proofs/value_not_preserved/step_01.main" (valueNotPreservedStep01 env)
    , spend "fraud_proofs/value_not_preserved/step_02.main" valueNotPreservedStep02
    , spend "fraud_proofs/value_not_preserved/step_03.main" valueNotPreservedStep03
    , spend "fraud_proofs/value_not_preserved/union_accepted_source.main" (valueNotPreservedUnionAcceptedSource env)
    , spend "fraud_proofs/value_not_preserved/union_forced_source.main" valueNotPreservedUnionForcedSource
    , spend "fraud_proofs/value_not_preserved/union_event.main" valueNotPreservedUnionEvent
    , spend "fraud_proofs/value_not_preserved/union_pre_state.main" valueNotPreservedUnionPreState
    , spend "fraud_proofs/value_not_preserved/union_inputs.main" valueNotPreservedUnionInputs
    , spend "fraud_proofs/value_not_preserved/union_input_value.main" valueNotPreservedUnionInputValue
    , spend "fraud_proofs/value_not_preserved/union_assets.main" valueNotPreservedUnionAssets
    , spend "fraud_proofs/value_not_preserved/union_field_grammar.main" valueNotPreservedUnionFieldGrammar
    , spend "fraud_proofs/value_not_preserved/union_outputs.main" valueNotPreservedUnionOutputs
    , spend "fraud_proofs/value_not_preserved/union_output_scan.main" valueNotPreservedUnionOutputScan
    , spend "fraud_proofs/value_not_preserved/union_mint.main" valueNotPreservedUnionMint
    , spend "fraud_proofs/value_not_preserved/union_update.main" valueNotPreservedUnionUpdate
    , spend "fraud_proofs/value_not_preserved/union_terminal.main" valueNotPreservedUnionTerminal
    , spend "fraud_proofs/transition_trace/control_v1.main" transitionTraceControlV1
    , spend "fraud_proofs/transition_trace/duplicate_v1.main" transitionTraceDuplicateV1
    , spend "fraud_proofs/transition_trace/source_v1.main" transitionTraceSourceV1
    , spend "fraud_proofs/transition_trace/withdrawal_v1.main" transitionTraceWithdrawalV1
    , spend "fraud_proofs/transition_trace/forced_v1.main" transitionTraceForcedV1
    , spend "fraud_proofs/transition_trace/route_v1.main" transitionTraceRouteV1
    , spend "fraud_proofs/transition_trace/accepted_transaction_v1.main" transitionTraceAcceptedTransactionV1
    , spend "fraud_proofs/transition_trace/deposit_v1.main" (transitionTraceDepositV1 env)
    , spend "fraud_proofs/transition_trace/l1_event_v1.main" (transitionTraceL1EventV1 env)
    , withdraw "fraud_proofs/transition_trace/l1_event_yield.timing" (transitionTraceL1EventYieldTiming env)
    , withdraw "fraud_proofs/transition_trace/l1_event_yield.forced_timing" transitionTraceL1EventYieldForcedTiming
    , withdraw "fraud_proofs/transition_trace/output_step.descriptor" transitionTraceOutputStepDescriptor
    , withdraw "fraud_proofs/transition_trace/output_step.summary" transitionTraceOutputStepSummary
    , withdraw "fraud_proofs/transition_trace/output_scan.scan_output" transitionTraceOutputScan
    , withdraw "fraud_proofs/transition_trace/output_value.value_output" transitionTraceOutputValue
    , withdraw "fraud_proofs/transition_trace/output_summaries.summaries" transitionTraceOutputSummaries
    , withdraw "fraud_proofs/transition_trace/output_assembly.assembly" transitionTraceOutputAssembly
    , withdraw "fraud_proofs/transition_trace/deposit_summaries.summaries" transitionTraceDepositSummaries
    , withdraw "fraud_proofs/transition_trace/deposit_value.value_output" transitionTraceDepositValue
    , withdraw "fraud_proofs/transition_trace/deposit_yields.projection" (transitionTraceDepositYieldsProjection env)
    , withdraw "fraud_proofs/transition_trace/accepted_transaction_yields.l2_open" transitionTraceL2Open
    , withdraw "fraud_proofs/transition_trace/accepted_transaction_yields.l2_delete" transitionTraceL2Delete
    , withdraw "fraud_proofs/transition_trace/accepted_transaction_yields.l2_outputs" transitionTraceL2Outputs
    , withdraw "fraud_proofs/transition_trace/accepted_transaction_yields.l2_output_step" transitionTraceL2OutputStep
    , withdraw "fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay" transitionTraceL2Replay
    , mint "hub_oracle.mint" hubOracleMint
    , withdraw "mpf_chunked_verify.verify" mpfChunkedVerify
    , mint "operator_directory/active_operators.mint" (activeOperatorsMint env)
    , spend "operator_directory/active_operators.spend" (activeOperatorsSpend env)
    , mint "operator_directory/registered_operators.mint" (registeredOperatorsMint env)
    , spendShared "operator_directory/registered_operators.spend" operatorDirectorySpendScript
    , mint "operator_directory/retired_operators.mint" (retiredOperatorsMint env)
    , spendShared "operator_directory/retired_operators.spend" operatorDirectorySpendScript
    , withdraw "pexcludes.exclusion" pexcludesExclusion
    , withdraw "phas.membership" phasMembership
    , mintSpend "protocol_params.protocol_params" protocolParams
    , withdraw "protocol_params_updater.multisig" protocolParamsMultisigUpdater
    , spend "reserve.spend" reserveSpend
    , entry ["else", "publish", "withdraw"] "reserve.withdraw" reserveObserver
    , mint "scheduler.mint" schedulerMint
    , spend "scheduler.spend" (schedulerSpend env)
    , withdraw "script_decode_v1.script_decode_bytes_v1" scriptDecodeBytes
    , withdraw "script_decode_v1.script_decode_data_v1" scriptDecodeData
    , withdraw "script_decode_v1.script_decode_fold_v1" scriptDecodeFold
    , withdraw "script_decode_v1.script_decode_list_v1" scriptDecodeList
    , withdraw "script_decode_v1.script_decode_term_v1" scriptDecodeTerm
    , withdraw "script_decode_v1.script_decode_value_v1" scriptDecodeValue
    , mintSpend "script_decode_v1.script_decode_v1" scriptDecode
    , mint "state_queue.mint" (stateQueueMint env)
    , spend "state_queue.spend" (stateQueueSpend env)
    , withdraw "state_queue_yields.commit" (stateQueueYieldsCommit env)
    , withdraw "state_queue_yields.merge" (stateQueueYieldsMerge env)
    , withdraw "state_queue_yields.remove_fraudulent" (stateQueueYieldsRemoveFraudulent env)
    , withdraw "state_queue_yields.remove_unavailable" stateQueueYieldsRemoveUnavailable
    , entry ["else", "mint", "publish", "spend", "withdraw"] "user_events/history.history" (history env)
    , spend "user_events/history_data.retention" historyDataRetention
    , withdraw "user_events/history_retirement.retirement_observer" (historyRetirementObserver env)
    , mint "user_events/tx_order_v1.mint" (txOrderMint env)
    , spend "user_events/tx_order_v1.spend" txOrderSpend
    , entry ["else", "publish"] "user_events/witness.main" witnessPublish
    ]
    <> concat
      [ withHandlers ["spend", "else"] title (compiled term)
      | Finalizer title term <- finalizers
      ]
  where
    alwaysFailsScript = compiled alwaysFails
    directScriptDerivationStep01Script = compiled (directScriptDerivationStep01 env)
    inputExistenceStep01Script = compiled (inputExistenceStep01 env)
    inputExistenceStep03Script = compiled (inputExistenceStep03 env)
    inputExistenceStep04Script = compiled (inputExistenceStep04 env)
    inputNoIdxStep01Script = compiled (forwardDisputedTx env)
    inputNoIdxStep03Script = compiled (forwardProducingTx env)
    inputNoIdxStep04Script = compiled outputIndexAbsent
    withdrawnFinalizeScript = compiled withdrawnFinalize
    operatorDirectorySpendScript = compiled operatorDirectorySpend

withHandlers :: [Text] -> Text -> Script -> [(Text, Script)]
withHandlers hs base s = [(base <> "." <> h, s) | h <- hs]

entry :: [Text] -> Text -> (forall s. Term s a) -> [(Text, Script)]
entry hs base term = withHandlers hs base (compiled term)

spend, withdraw, mint, mintSpend :: Text -> (forall s. Term s a) -> [(Text, Script)]
spend base term = entry ["else", "spend"] base term
withdraw base term = entry ["else", "withdraw"] base term
mint base term = entry ["else", "mint"] base term
mintSpend base term = entry ["else", "mint", "spend"] base term

spendShared, elseShared :: Text -> Script -> [(Text, Script)]
spendShared = withHandlers ["else", "spend"]
elseShared = withHandlers ["else"]

script :: Env -> Text -> Script
script env title =
  case lookup title (scripts env) of
    Just s -> s
    Nothing -> error $ "no script is titled " <> Text.unpack title
