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
import Plutarch.Script (Script)

{- | Every Midgard validator of a build profile, compiled without traces, under
its CIP-57 blueprint title. A script takes its parameters as @Data@ in
blueprint order, then the script context. A validator with several handlers is
one script under each handler's title.
-}
scripts :: Env -> [(Text, Script)]
scripts env =
  [ ("availability_challenge.availability_challenge.else", availabilityChallengeScript)
  , ("availability_challenge.availability_challenge.mint", availabilityChallengeScript)
  , ("availability_challenge.availability_challenge.spend", availabilityChallengeScript)
  , ("availability_challenge_yields.close.else", availabilityYieldCloseScript)
  , ("availability_challenge_yields.close.withdraw", availabilityYieldCloseScript)
  , ("availability_challenge_yields.open.else", availabilityYieldOpenScript)
  , ("availability_challenge_yields.open.withdraw", availabilityYieldOpenScript)
  , ("availability_challenge_yields.settle.else", availabilityYieldSettleScript)
  , ("availability_challenge_yields.settle.withdraw", availabilityYieldSettleScript)
  , ("availability_challenge_yields.timeout.else", availabilityYieldTimeoutScript)
  , ("availability_challenge_yields.timeout.withdraw", availabilityYieldTimeoutScript)
  , ("computation_thread.mint.else", computationThreadMintScript)
  , ("computation_thread.mint.mint", computationThreadMintScript)
  , ("correction_lock.spend.else", correctionLockScript)
  , ("correction_lock.spend.spend", correctionLockScript)
  , ("da_bond_pool.da_bond_pool.else", daBondPoolScript)
  , ("da_bond_pool.da_bond_pool.mint", daBondPoolScript)
  , ("da_bond_pool.da_bond_pool.spend", daBondPoolScript)
  , ("da_params_governor.da_params_governor.else", daParamsGovernorScript)
  , ("da_params_governor.da_params_governor.mint", daParamsGovernorScript)
  , ("da_params_governor.da_params_governor.spend", daParamsGovernorScript)
  , ("da_verifier.celestia.else", daVerifierCelestiaScript)
  , ("da_verifier.celestia.withdraw", daVerifierCelestiaScript)
  , ("da_verifier.committee.else", daVerifierCommitteeScript)
  , ("da_verifier.committee.withdraw", daVerifierCommitteeScript)
  , ("fee_accounts.mint.else", feeAccountsMintScript)
  , ("fee_accounts.mint.mint", feeAccountsMintScript)
  , ("fee_accounts.spend.else", feeAccountsSpendScript)
  , ("fee_accounts.spend.spend", feeAccountsSpendScript)
  , ("field_grammar_certificate.field_grammar_certificate.else", fieldGrammarCertificateScript)
  , ("field_grammar_certificate.field_grammar_certificate.mint", fieldGrammarCertificateScript)
  , ("field_grammar_certificate.field_grammar_certificate.spend", fieldGrammarCertificateScript)
  , ("field_preimage_certificate.field_preimage_certificate.else", fieldPreimageCertificateScript)
  , ("field_preimage_certificate.field_preimage_certificate.mint", fieldPreimageCertificateScript)
  , ("field_preimage_certificate.field_preimage_certificate.spend", fieldPreimageCertificateScript)
  , ("fraud_proof.mint.else", fraudProofMintScript)
  , ("fraud_proof.mint.mint", fraudProofMintScript)
  , ("fraud_proof.spend.else", alwaysFailsScript)
  , ("fraud_proof_catalogue.mint.else", fraudProofCatalogueMintScript)
  , ("fraud_proof_catalogue.mint.mint", fraudProofCatalogueMintScript)
  , ("fraud_proof_catalogue.spend.else", alwaysFailsScript)
  , ("fraud_proofs/canonical_decodability/step_01.main.else", canonicalDecodabilityStep01Script)
  , ("fraud_proofs/canonical_decodability/step_01.main.spend", canonicalDecodabilityStep01Script)
  , ("fraud_proofs/committed_field_shape/step_01.main.else", committedFieldShapeStep01Script)
  , ("fraud_proofs/committed_field_shape/step_01.main.spend", committedFieldShapeStep01Script)
  , ("fraud_proofs/da_hash_preimage/step_01.main.else", daHashPreimageStep01Script)
  , ("fraud_proofs/da_hash_preimage/step_01.main.spend", daHashPreimageStep01Script)
  , ("fraud_proofs/direct_script_derivation/bind_event.main.else", dsdBindEventScript)
  , ("fraud_proofs/direct_script_derivation/bind_event.main.spend", dsdBindEventScript)
  , ("fraud_proofs/direct_script_derivation/bind_pre_state.main.else", dsdBindPreStateScript)
  , ("fraud_proofs/direct_script_derivation/bind_pre_state.main.spend", dsdBindPreStateScript)
  , ("fraud_proofs/direct_script_derivation/purpose_select.main.else", dsdPurposeSelectScript)
  , ("fraud_proofs/direct_script_derivation/purpose_select.main.spend", dsdPurposeSelectScript)
  , ("fraud_proofs/direct_script_derivation/spend_select.main.else", dsdSpendSelectScript)
  , ("fraud_proofs/direct_script_derivation/spend_select.main.spend", dsdSpendSelectScript)
  , ("fraud_proofs/direct_script_derivation/spend_scan.main.else", dsdSpendScanScript)
  , ("fraud_proofs/direct_script_derivation/spend_scan.main.spend", dsdSpendScanScript)
  , ("fraud_proofs/direct_script_derivation/mint_grammar.main.else", dsdMintGrammarScript)
  , ("fraud_proofs/direct_script_derivation/mint_grammar.main.spend", dsdMintGrammarScript)
  , ("fraud_proofs/direct_script_derivation/mint_scan.main.else", dsdMintScanScript)
  , ("fraud_proofs/direct_script_derivation/mint_scan.main.spend", dsdMintScanScript)
  , ("fraud_proofs/direct_script_derivation/receive_start.main.else", dsdReceiveStartScript)
  , ("fraud_proofs/direct_script_derivation/receive_start.main.spend", dsdReceiveStartScript)
  , ("fraud_proofs/direct_script_derivation/receive_grammar.main.else", dsdReceiveGrammarScript)
  , ("fraud_proofs/direct_script_derivation/receive_grammar.main.spend", dsdReceiveGrammarScript)
  , ("fraud_proofs/direct_script_derivation/receive_outputs.main.else", dsdReceiveOutputsScript)
  , ("fraud_proofs/direct_script_derivation/receive_outputs.main.spend", dsdReceiveOutputsScript)
  , ("fraud_proofs/direct_script_derivation/receive_finish.main.else", dsdReceiveFinishScript)
  , ("fraud_proofs/direct_script_derivation/receive_finish.main.spend", dsdReceiveFinishScript)
  , ("fraud_proofs/direct_script_derivation/receive_declaration.main.else", dsdReceiveDeclarationScript)
  , ("fraud_proofs/direct_script_derivation/receive_declaration.main.spend", dsdReceiveDeclarationScript)
  , ("fraud_proofs/direct_script_derivation/claim_terminal.main.else", claimTerminalScript)
  , ("fraud_proofs/direct_script_derivation/claim_terminal.main.spend", claimTerminalScript)
  , ("fraud_proofs/double_spend/step_01.main.else", doubleSpendStep01Script)
  , ("fraud_proofs/double_spend/step_01.main.spend", doubleSpendStep01Script)
  , ("fraud_proofs/double_spend/step_02.main.else", doubleSpendStep02Script)
  , ("fraud_proofs/double_spend/step_02.main.spend", doubleSpendStep02Script)
  , ("fraud_proofs/double_spend/step_03.main.else", doubleSpendStep03Script)
  , ("fraud_proofs/double_spend/step_03.main.spend", doubleSpendStep03Script)
  , ("fraud_proofs/double_spend/step_04.main.else", doubleSpendStep04Script)
  , ("fraud_proofs/double_spend/step_04.main.spend", doubleSpendStep04Script)
  , ("fraud_proofs/double_withdraw/step_01.main.else", doubleWithdrawStep01Script)
  , ("fraud_proofs/double_withdraw/step_01.main.spend", doubleWithdrawStep01Script)
  , ("fraud_proofs/double_withdraw/step_02.main.else", doubleWithdrawStep02Script)
  , ("fraud_proofs/double_withdraw/step_02.main.spend", doubleWithdrawStep02Script)
  , ("fraud_proofs/input_no_idx/step_01.main.else", inputNoIdxStep01Script)
  , ("fraud_proofs/input_no_idx/step_01.main.spend", inputNoIdxStep01Script)
  , ("fraud_proofs/input_no_idx/step_02.main.else", inputNoIdxStep02Script)
  , ("fraud_proofs/input_no_idx/step_02.main.spend", inputNoIdxStep02Script)
  , ("fraud_proofs/input_no_idx/step_03.main.else", inputNoIdxStep03Script)
  , ("fraud_proofs/input_no_idx/step_03.main.spend", inputNoIdxStep03Script)
  , ("fraud_proofs/input_no_idx/step_04.main.else", inputNoIdxStep04Script)
  , ("fraud_proofs/input_no_idx/step_04.main.spend", inputNoIdxStep04Script)
  , ("fraud_proofs/l2_tx_mistag/step_01.main.else", l2TxMistagStep01Script)
  , ("fraud_proofs/l2_tx_mistag/step_01.main.spend", l2TxMistagStep01Script)
  , ("fraud_proofs/missing_signature/step_01.main.else", missingSignatureStep01Script)
  , ("fraud_proofs/missing_signature/step_01.main.spend", missingSignatureStep01Script)
  , ("fraud_proofs/missing_signature/step_02.main.else", missingSignatureStep02Script)
  , ("fraud_proofs/missing_signature/step_02.main.spend", missingSignatureStep02Script)
  , ("fraud_proofs/missing_signature/step_04.main.else", missingSignatureStep04Script)
  , ("fraud_proofs/missing_signature/step_04.main.spend", missingSignatureStep04Script)
  , ("fraud_proofs/missing_signature/forced_step.main.else", missingSignatureForcedStepScript)
  , ("fraud_proofs/missing_signature/forced_step.main.spend", missingSignatureForcedStepScript)
  , ("fraud_proofs/missing_signature/forced_signer.main.else", missingSignatureForcedSignerScript)
  , ("fraud_proofs/missing_signature/forced_signer.main.spend", missingSignatureForcedSignerScript)
  , ("fraud_proofs/missing_signature/forced_witness.main.else", missingSignatureForcedWitnessScript)
  , ("fraud_proofs/missing_signature/forced_witness.main.spend", missingSignatureForcedWitnessScript)
  , ("fraud_proofs/script_integrity_hash_missing/step_01.main.else", scriptIntegrityHashMissingStep01Script)
  , ("fraud_proofs/script_integrity_hash_missing/step_01.main.spend", scriptIntegrityHashMissingStep01Script)
  , ("fraud_proofs/script_integrity_hash_missing/step_02.main.else", scriptIntegrityHashMissingStep02Script)
  , ("fraud_proofs/script_integrity_hash_missing/step_02.main.spend", scriptIntegrityHashMissingStep02Script)
  , ("fraud_proofs/script_integrity_hash_missing/step_03.main.else", scriptIntegrityHashMissingStep03Script)
  , ("fraud_proofs/script_integrity_hash_missing/step_03.main.spend", scriptIntegrityHashMissingStep03Script)
  , ("fraud_proofs/script_integrity_hash_missing/script_grammar.main.else", scriptIntegrityHashMissingScriptGrammarScript)
  , ("fraud_proofs/script_integrity_hash_missing/script_grammar.main.spend", scriptIntegrityHashMissingScriptGrammarScript)
  , ("fraud_proofs/script_integrity_hash_missing/script_scan.main.else", scriptIntegrityHashMissingScriptScanScript)
  , ("fraud_proofs/script_integrity_hash_missing/script_scan.main.spend", scriptIntegrityHashMissingScriptScanScript)
  , ("fraud_proofs/script_integrity_hash_missing/redeemer_grammar.main.else", scriptIntegrityHashMissingRedeemerGrammarScript)
  , ("fraud_proofs/script_integrity_hash_missing/redeemer_grammar.main.spend", scriptIntegrityHashMissingRedeemerGrammarScript)
  , ("fraud_proofs/script_integrity_hash_missing/step_04.main.else", scriptIntegrityHashMissingStep04Script)
  , ("fraud_proofs/script_integrity_hash_missing/step_04.main.spend", scriptIntegrityHashMissingStep04Script)
  , ("fraud_proofs/missing_script_source/family_entry.main.else", missingScriptSourceFamilyEntryScript)
  , ("fraud_proofs/missing_script_source/family_entry.main.spend", missingScriptSourceFamilyEntryScript)
  , ("fraud_proofs/missing_script_source/observed_decision.main.else", missingScriptSourceObservedDecisionScript)
  , ("fraud_proofs/missing_script_source/observed_decision.main.spend", missingScriptSourceObservedDecisionScript)
  , ("fraud_proofs/reference_input_no_idx/step_01.main.else", inputNoIdxStep01Script)
  , ("fraud_proofs/reference_input_no_idx/step_01.main.spend", inputNoIdxStep01Script)
  , ("fraud_proofs/reference_input_no_idx/step_02.main.else", referenceInputNoIdxStep02Script)
  , ("fraud_proofs/reference_input_no_idx/step_02.main.spend", referenceInputNoIdxStep02Script)
  , ("fraud_proofs/reference_input_no_idx/step_03.main.else", inputNoIdxStep03Script)
  , ("fraud_proofs/reference_input_no_idx/step_03.main.spend", inputNoIdxStep03Script)
  , ("fraud_proofs/reference_input_no_idx/step_04.main.else", inputNoIdxStep04Script)
  , ("fraud_proofs/reference_input_no_idx/step_04.main.spend", inputNoIdxStep04Script)
  , ("fraud_proofs/withdrawn_input/step_01.main.else", withdrawnInputStep01Script)
  , ("fraud_proofs/withdrawn_input/step_01.main.spend", withdrawnInputStep01Script)
  , ("fraud_proofs/withdrawn_input/step_02.main.else", withdrawnInputStep02Script)
  , ("fraud_proofs/withdrawn_input/step_02.main.spend", withdrawnInputStep02Script)
  , ("fraud_proofs/execution_source_script_decoding/terminal.main.else", executionSourceScriptDecodingTerminalScript)
  , ("fraud_proofs/execution_source_script_decoding/terminal.main.spend", executionSourceScriptDecodingTerminalScript)
  , ("fraud_proofs/invalid_range/step_01.main.else", invalidRangeStep01Script)
  , ("fraud_proofs/invalid_range/step_01.main.spend", invalidRangeStep01Script)
  , ("fraud_proofs/invalid_range/step_02.main.else", invalidRangeStep02Script)
  , ("fraud_proofs/invalid_range/step_02.main.spend", invalidRangeStep02Script)
  , ("fraud_proofs/invalid_signature/step_01.main.else", invalidSignatureStep01Script)
  , ("fraud_proofs/invalid_signature/step_01.main.spend", invalidSignatureStep01Script)
  , ("fraud_proofs/invalid_signature/step_02.main.else", invalidSignatureStep02Script)
  , ("fraud_proofs/invalid_signature/step_02.main.spend", invalidSignatureStep02Script)
  , ("fraud_proofs/min_fee/step_01.main.else", minFeeStep01Script)
  , ("fraud_proofs/min_fee/step_01.main.spend", minFeeStep01Script)
  , ("fraud_proofs/min_fee/step_02.main.else", minFeeStep02Script)
  , ("fraud_proofs/min_fee/step_02.main.spend", minFeeStep02Script)
  , ("fraud_proofs/observers_forbidden_on_untagged_network/step_01.main.else", observersForbiddenStep01Script)
  , ("fraud_proofs/observers_forbidden_on_untagged_network/step_01.main.spend", observersForbiddenStep01Script)
  , ("fraud_proofs/observers_forbidden_on_untagged_network/step_02.main.else", observersForbiddenStep02Script)
  , ("fraud_proofs/observers_forbidden_on_untagged_network/step_02.main.spend", observersForbiddenStep02Script)
  , ("fraud_proofs/protected_output_signer_missing/step_01.main.else", protectedOutputSignerMissingStep01Script)
  , ("fraud_proofs/protected_output_signer_missing/step_01.main.spend", protectedOutputSignerMissingStep01Script)
  , ("fraud_proofs/protected_output_signer_missing/step_02.main.else", protectedOutputSignerMissingStep02Script)
  , ("fraud_proofs/protected_output_signer_missing/step_02.main.spend", protectedOutputSignerMissingStep02Script)
  , ("fraud_proofs/signer_witness_scan/scan.main.else", signerWitnessScanScript)
  , ("fraud_proofs/signer_witness_scan/scan.main.spend", signerWitnessScanScript)
  , ("fraud_proofs/signer_witness_scan/terminal.main.else", signerWitnessScanTerminalScript)
  , ("fraud_proofs/signer_witness_scan/terminal.main.spend", signerWitnessScanTerminalScript)
  , ("fraud_proofs/zero_input/step_01.main.else", zeroInputStep01Script)
  , ("fraud_proofs/zero_input/step_01.main.spend", zeroInputStep01Script)
  , ("fraud_proofs/zero_input/step_02.main.else", zeroInputStep02Script)
  , ("fraud_proofs/zero_input/step_02.main.spend", zeroInputStep02Script)
  , ("fraud_proofs/mpf_chunked_proof/challenge.main.else", mpfChunkedProofChallengeScript)
  , ("fraud_proofs/mpf_chunked_proof/challenge.main.mint", mpfChunkedProofChallengeScript)
  , ("fraud_proofs/mpf_chunked_proof/challenge.main.spend", mpfChunkedProofChallengeScript)
  , ("fraud_proofs/spend_input_signer_missing/step_01.main.else", spendInputSignerMissingStep01Script)
  , ("fraud_proofs/spend_input_signer_missing/step_01.main.spend", spendInputSignerMissingStep01Script)
  , ("fraud_proofs/spend_input_signer_missing/step_01_pre_state.main.else", spendInputSignerMissingStep01PreStateScript)
  , ("fraud_proofs/spend_input_signer_missing/step_01_pre_state.main.spend", spendInputSignerMissingStep01PreStateScript)
  , ("fraud_proofs/spend_input_signer_missing/step_02.main.else", spendInputSignerMissingStep02Script)
  , ("fraud_proofs/spend_input_signer_missing/step_02.main.spend", spendInputSignerMissingStep02Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_01.main.else", transactionOutputNonCanonicalStep01Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_01.main.spend", transactionOutputNonCanonicalStep01Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_02.main.else", transactionOutputNonCanonicalStep02Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_02.main.spend", transactionOutputNonCanonicalStep02Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_03.main.else", transactionOutputNonCanonicalStep03Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_03.main.spend", transactionOutputNonCanonicalStep03Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_03_datum.main.else", transactionOutputNonCanonicalStep03DatumScript)
  , ("fraud_proofs/transaction_output_non_canonical/step_03_datum.main.spend", transactionOutputNonCanonicalStep03DatumScript)
  , ("fraud_proofs/transaction_output_non_canonical/step_04.main.else", transactionOutputNonCanonicalStep04Script)
  , ("fraud_proofs/transaction_output_non_canonical/step_04.main.spend", transactionOutputNonCanonicalStep04Script)
  , ("fraud_proofs/fabricated_deposit/step_01.main.else", fabricatedDepositStep01Script)
  , ("fraud_proofs/fabricated_deposit/step_01.main.spend", fabricatedDepositStep01Script)
  , ("fraud_proofs/fabricated_deposit/step_02.main.else", fabricatedDepositStep02Script)
  , ("fraud_proofs/fabricated_deposit/step_02.main.spend", fabricatedDepositStep02Script)
  , ("fraud_proofs/fabricated_deposit/step_03.main.else", fabricatedDepositStep03Script)
  , ("fraud_proofs/fabricated_deposit/step_03.main.spend", fabricatedDepositStep03Script)
  , ("fraud_proofs/fabricated_deposit/step_04.main.else", fabricatedDepositStep04Script)
  , ("fraud_proofs/fabricated_deposit/step_04.main.spend", fabricatedDepositStep04Script)
  , ("fraud_proofs/fabricated_withdrawal/step_01.main.else", fabricatedWithdrawalStep01Script)
  , ("fraud_proofs/fabricated_withdrawal/step_01.main.spend", fabricatedWithdrawalStep01Script)
  , ("fraud_proofs/fabricated_withdrawal/step_02.main.else", fabricatedWithdrawalStep02Script)
  , ("fraud_proofs/fabricated_withdrawal/step_02.main.spend", fabricatedWithdrawalStep02Script)
  , ("fraud_proofs/fabricated_withdrawal/step_03.main.else", fabricatedWithdrawalStep03Script)
  , ("fraud_proofs/fabricated_withdrawal/step_03.main.spend", fabricatedWithdrawalStep03Script)
  , ("fraud_proofs/fabricated_withdrawal/step_04.main.else", fabricatedWithdrawalStep04Script)
  , ("fraud_proofs/fabricated_withdrawal/step_04.main.spend", fabricatedWithdrawalStep04Script)
  , ("fraud_proofs/field_item_width_illegal/step_01.main.else", fieldItemWidthIllegalStep01Script)
  , ("fraud_proofs/field_item_width_illegal/step_01.main.spend", fieldItemWidthIllegalStep01Script)
  , ("fraud_proofs/field_item_width_illegal/step_02.main.else", fieldItemWidthIllegalStep02Script)
  , ("fraud_proofs/field_item_width_illegal/step_02.main.spend", fieldItemWidthIllegalStep02Script)
  , ("fraud_proofs/field_item_width_illegal/step_03.main.else", fieldItemWidthIllegalStep03Script)
  , ("fraud_proofs/field_item_width_illegal/step_03.main.spend", fieldItemWidthIllegalStep03Script)
  , ("fraud_proofs/field_preimage_length_mismatch/step_01.main.else", fieldPreimageLengthMismatchStep01Script)
  , ("fraud_proofs/field_preimage_length_mismatch/step_01.main.spend", fieldPreimageLengthMismatchStep01Script)
  , ("fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.else", fieldPreimageLengthMismatchStep02AcceptedScript)
  , ("fraud_proofs/field_preimage_length_mismatch/step_02_accepted.main.spend", fieldPreimageLengthMismatchStep02AcceptedScript)
  , ("fraud_proofs/field_preimage_length_mismatch/step_02_forced.main.else", fieldPreimageLengthMismatchStep02ForcedScript)
  , ("fraud_proofs/field_preimage_length_mismatch/step_02_forced.main.spend", fieldPreimageLengthMismatchStep02ForcedScript)
  , ("fraud_proofs/field_preimage_length_mismatch/step_03.main.else", fieldPreimageLengthMismatchStep03Script)
  , ("fraud_proofs/field_preimage_length_mismatch/step_03.main.spend", fieldPreimageLengthMismatchStep03Script)
  , ("fraud_proofs/distinct_asset_accumulation_limit/family_entry.main.else", daalFamilyEntryScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/family_entry.main.spend", daalFamilyEntryScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/input_rank.main.else", daalInputRankScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/input_rank.main.spend", daalInputRankScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/inputs.main.else", daalInputsScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/inputs.main.spend", daalInputsScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/inputs_resolve.main.else", daalInputsResolveScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/inputs_resolve.main.spend", daalInputsResolveScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/mint.main.else", daalMintScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/mint.main.spend", daalMintScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/mint_grammar.main.else", daalMintGrammarScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/mint_grammar.main.spend", daalMintGrammarScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/outputs.main.else", daalOutputsScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/outputs.main.spend", daalOutputsScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/outputs_grammar.main.else", daalOutputsGrammarScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/outputs_grammar.main.spend", daalOutputsGrammarScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/terminal.main.else", daalTerminalScript)
  , ("fraud_proofs/distinct_asset_accumulation_limit/terminal.main.spend", daalTerminalScript)
  , ("fraud_proofs/resolved_output_non_canonical/step_01.main.else", resolvedOutputNonCanonicalStep01Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_01.main.spend", resolvedOutputNonCanonicalStep01Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main.else", resolvedOutputNonCanonicalStep01PreStateScript)
  , ("fraud_proofs/resolved_output_non_canonical/step_01_pre_state.main.spend", resolvedOutputNonCanonicalStep01PreStateScript)
  , ("fraud_proofs/resolved_output_non_canonical/step_02.main.else", resolvedOutputNonCanonicalStep02Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_02.main.spend", resolvedOutputNonCanonicalStep02Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_03.main.else", resolvedOutputNonCanonicalStep03Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_03.main.spend", resolvedOutputNonCanonicalStep03Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_04.main.else", resolvedOutputNonCanonicalStep04Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_04.main.spend", resolvedOutputNonCanonicalStep04Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_04_datum.main.else", resolvedOutputNonCanonicalStep04DatumScript)
  , ("fraud_proofs/resolved_output_non_canonical/step_04_datum.main.spend", resolvedOutputNonCanonicalStep04DatumScript)
  , ("fraud_proofs/resolved_output_non_canonical/step_05.main.else", resolvedOutputNonCanonicalStep05Script)
  , ("fraud_proofs/resolved_output_non_canonical/step_05.main.spend", resolvedOutputNonCanonicalStep05Script)
  , ("fraud_proofs/missing_redeemer/family_entry.main.else", missingRedeemerFamilyEntryScript)
  , ("fraud_proofs/missing_redeemer/family_entry.main.spend", missingRedeemerFamilyEntryScript)
  , ("fraud_proofs/missing_redeemer/step_02.main.else", missingRedeemerStep02Script)
  , ("fraud_proofs/missing_redeemer/step_02.main.spend", missingRedeemerStep02Script)
  , ("fraud_proofs/missing_redeemer/step_03.main.else", missingRedeemerStep03Script)
  , ("fraud_proofs/missing_redeemer/step_03.main.spend", missingRedeemerStep03Script)
  , ("fraud_proofs/missing_redeemer/step_04.main.else", missingRedeemerStep04Script)
  , ("fraud_proofs/missing_redeemer/step_04.main.spend", missingRedeemerStep04Script)
  , ("fraud_proofs/direct_script_derivation/all_purposes_mint.main.else", dsdAllPurposesMintScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_mint.main.spend", dsdAllPurposesMintScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_mint_grammar.main.else", dsdAllPurposesMintGrammarScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_mint_grammar.main.spend", dsdAllPurposesMintGrammarScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_observe.main.else", dsdAllPurposesObserveScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_observe.main.spend", dsdAllPurposesObserveScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_observe_open.main.else", dsdAllPurposesObserveOpenScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_observe_open.main.spend", dsdAllPurposesObserveOpenScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_receive.main.else", dsdAllPurposesReceiveScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_receive.main.spend", dsdAllPurposesReceiveScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_receive_grammar.main.else", dsdAllPurposesReceiveGrammarScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_receive_grammar.main.spend", dsdAllPurposesReceiveGrammarScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_spend.main.else", dsdAllPurposesSpendScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_spend.main.spend", dsdAllPurposesSpendScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main.else", dsdAllPurposesSpendResolveScript)
  , ("fraud_proofs/direct_script_derivation/all_purposes_spend_resolve.main.spend", dsdAllPurposesSpendResolveScript)
  , ("fraud_proofs/validation_trace/award_v1.main.else", vtAwardV1Script)
  , ("fraud_proofs/validation_trace/award_v1.main.mint", vtAwardV1Script)
  , ("fraud_proofs/validation_trace/award_v1.main.spend", vtAwardV1Script)
  , ("fraud_proofs/validation_trace/boundary_v1.main.else", vtBoundaryV1Script)
  , ("fraud_proofs/validation_trace/boundary_v1.main.spend", vtBoundaryV1Script)
  , ("fraud_proofs/validation_trace/case_config_v1.main.else", vtCaseConfigV1Script)
  , ("fraud_proofs/validation_trace/case_config_v1.main.mint", vtCaseConfigV1Script)
  , ("fraud_proofs/validation_trace/case_v1.main.else", vtCaseV1Script)
  , ("fraud_proofs/validation_trace/case_v1.main.mint", vtCaseV1Script)
  , ("fraud_proofs/validation_trace/case_v1.main.spend", vtCaseV1Script)
  , ("fraud_proofs/validation_trace/dispute_bond_v1.main.else", vtDisputeBondV1Script)
  , ("fraud_proofs/validation_trace/dispute_bond_v1.main.spend", vtDisputeBondV1Script)
  , ("fraud_proofs/validation_trace/dispute_v1.main.else", vtDisputeV1Script)
  , ("fraud_proofs/validation_trace/dispute_v1.main.spend", vtDisputeV1Script)
  , ("fraud_proofs/validation_trace/game_v1.main.else", vtGameV1Script)
  , ("fraud_proofs/validation_trace/game_v1.main.spend", vtGameV1Script)
  , ("fraud_proofs/validation_trace/proof_item_v1.main.else", alwaysFailsScript)
  , ("fraud_proofs/validation_trace/source_v1.main.else", vtSourceV1Script)
  , ("fraud_proofs/validation_trace/source_v1.main.spend", vtSourceV1Script)
  , ("fraud_proofs/validation_trace/thread_expiry_v1.main.else", vtThreadExpiryV1Script)
  , ("fraud_proofs/validation_trace/thread_expiry_v1.main.withdraw", vtThreadExpiryV1Script)
  , ("fraud_proofs/validation_trace/timeout_v1.main.else", vtTimeoutV1Script)
  , ("fraud_proofs/validation_trace/timeout_v1.main.spend", vtTimeoutV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_v1.main.else", vtCanonicalDecodeV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_v1.main.spend", vtCanonicalDecodeV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_empty_semantic_v1.main.else", vtCanonicalDecodeEmptySemanticV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_empty_semantic_v1.main.spend", vtCanonicalDecodeEmptySemanticV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_semantic_v1.main.else", vtCanonicalDecodeItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_semantic_v1.main.spend", vtCanonicalDecodeItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_source_v1.main.else", vtCanonicalDecodeItemSourceV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_source_v1.main.spend", vtCanonicalDecodeItemSourceV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_observe_v1.main.else", vtCanonicalDecodeItemObserveV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_observe_v1.main.spend", vtCanonicalDecodeItemObserveV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_proof_v1.main.else", vtCanonicalDecodeItemProofV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_proof_v1.main.spend", vtCanonicalDecodeItemProofV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_settlement_v1.main.else", vtCanonicalDecodeItemSettlementV1Script)
  , ("fraud_proofs/validation_trace/canonical_decode_item_settlement_v1.main.spend", vtCanonicalDecodeItemSettlementV1Script)
  , ("fraud_proofs/validation_trace/cek_core_arm_case_constant.main.else", vtCekCoreArmCaseConstantScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_case_constant.main.spend", vtCekCoreArmCaseConstantScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_compute.main.else", vtCekCoreArmComputeScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_compute.main.spend", vtCekCoreArmComputeScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_machine.main.else", vtCekCoreArmMachineScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_machine.main.spend", vtCekCoreArmMachineScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_map_conversion.main.else", vtCekCoreArmMapConversionScript)
  , ("fraud_proofs/validation_trace/cek_core_arm_map_conversion.main.spend", vtCekCoreArmMapConversionScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_failure_material.main.else", vtCekCoreSemanticFailureMaterialScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_failure_material.main.spend", vtCekCoreSemanticFailureMaterialScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_choose.main.else", vtCekCoreSemanticChooseScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_choose.main.spend", vtCekCoreSemanticChooseScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_data_construct.main.else", vtCekCoreSemanticDataConstructScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_data_construct.main.spend", vtCekCoreSemanticDataConstructScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_data_misc.main.else", vtCekCoreSemanticDataMiscScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_data_misc.main.spend", vtCekCoreSemanticDataMiscScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main.else", vtCekCoreSemanticDataScalarScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_data_scalar.main.spend", vtCekCoreSemanticDataScalarScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_list_construct.main.else", vtCekCoreSemanticListConstructScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_list_construct.main.spend", vtCekCoreSemanticListConstructScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_list_select.main.else", vtCekCoreSemanticListSelectScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_list_select.main.spend", vtCekCoreSemanticListSelectScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_pair.main.else", vtCekCoreSemanticPairScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_pair.main.spend", vtCekCoreSemanticPairScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_result.main.else", vtCekCoreSemanticResultScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_result.main.spend", vtCekCoreSemanticResultScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main.else", vtCekCoreSemanticFailureRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_failure_roots.main.spend", vtCekCoreSemanticFailureRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main.else", vtCekCoreSemanticSerialiseLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main.spend", vtCekCoreSemanticSerialiseLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_bytes.main.else", vtCekCoreStagedBytesScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_bytes.main.spend", vtCekCoreStagedBytesScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_conversion.main.else", vtCekCoreStagedConversionScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_conversion.main.spend", vtCekCoreStagedConversionScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_failure.main.else", vtCekCoreStagedFailureScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_failure.main.spend", vtCekCoreStagedFailureScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_integer.main.else", vtCekCoreStagedIntegerScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_integer.main.spend", vtCekCoreStagedIntegerScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_product.main.else", vtCekCoreStagedProductScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_product.main.spend", vtCekCoreStagedProductScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main.else", vtCekCoreStagedWriteBitsLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main.spend", vtCekCoreStagedWriteBitsLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_msm_loop.main.else", vtCekCoreStagedMsmLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_msm_loop.main.spend", vtCekCoreStagedMsmLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main.else", vtCekCoreStagedPv11SeqLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main.spend", vtCekCoreStagedPv11SeqLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main.else", vtCekCoreStagedPv11ValueCoinLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main.spend", vtCekCoreStagedPv11ValueCoinLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main.else", vtCekCoreStagedPv11ValueMapLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main.spend", vtCekCoreStagedPv11ValueMapLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main.else", vtCekCoreStagedExpModGcdScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main.spend", vtCekCoreStagedExpModGcdScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main.else", vtCekCoreSemanticMemoryLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main.spend", vtCekCoreSemanticMemoryLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_bls_budget.main.else", vtCekCoreBlsBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_bls_budget.main.spend", vtCekCoreBlsBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_bls_roots.main.else", vtCekCoreBlsRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_bls_roots.main.spend", vtCekCoreBlsRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_bls_final.main.else", vtCekCoreBlsFinalScript)
  , ("fraud_proofs/validation_trace/cek_core_bls_final.main.spend", vtCekCoreBlsFinalScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main.else", vtCekCoreStagedBlsFinalLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main.spend", vtCekCoreStagedBlsFinalLoopScript)
  , ("fraud_proofs/validation_trace/cek_core_map_start_roots.main.else", vtCekCoreMapStartRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_map_start_roots.main.spend", vtCekCoreMapStartRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_map_start_budget.main.else", vtCekCoreMapStartBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_map_start_budget.main.spend", vtCekCoreMapStartBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_map_start_nodes.main.else", vtCekCoreMapStartNodesScript)
  , ("fraud_proofs/validation_trace/cek_core_map_start_nodes.main.spend", vtCekCoreMapStartNodesScript)
  , ("fraud_proofs/validation_trace/cek_core_type_failure_roots.main.else", vtCekCoreTypeFailureRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_type_failure_roots.main.spend", vtCekCoreTypeFailureRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_type_failure_kinds.main.else", vtCekCoreTypeFailureKindsScript)
  , ("fraud_proofs/validation_trace/cek_core_type_failure_kinds.main.spend", vtCekCoreTypeFailureKindsScript)
  , ("fraud_proofs/validation_trace/cek_core_direct_scalar.main.else", vtCekCoreDirectScalarScript)
  , ("fraud_proofs/validation_trace/cek_core_direct_scalar.main.spend", vtCekCoreDirectScalarScript)
  , ("fraud_proofs/validation_trace/cek_core_direct_structured.main.else", vtCekCoreDirectStructuredScript)
  , ("fraud_proofs/validation_trace/cek_core_direct_structured.main.spend", vtCekCoreDirectStructuredScript)
  , ("fraud_proofs/validation_trace/cek_core_failure_known.main.else", vtCekCoreFailureKnownScript)
  , ("fraud_proofs/validation_trace/cek_core_failure_known.main.spend", vtCekCoreFailureKnownScript)
  , ("fraud_proofs/validation_trace/cek_core_failure_bls_uncompress.main.else", vtCekCoreFailureBlsUncompressScript)
  , ("fraud_proofs/validation_trace/cek_core_failure_bls_uncompress.main.spend", vtCekCoreFailureBlsUncompressScript)
  , ("fraud_proofs/validation_trace/cek_core_failure_budget.main.else", vtCekCoreFailureBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_failure_budget.main.spend", vtCekCoreFailureBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_pv11_budget.main.else", vtCekCorePv11BudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_pv11_budget.main.spend", vtCekCorePv11BudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_pv11_semantics.main.else", vtCekCorePv11SemanticsScript)
  , ("fraud_proofs/validation_trace/cek_core_pv11_semantics.main.spend", vtCekCorePv11SemanticsScript)
  , ("fraud_proofs/validation_trace/cek_core_builtin_roots.main.else", vtCekCoreBuiltinRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_builtin_roots.main.spend", vtCekCoreBuiltinRootsScript)
  , ("fraud_proofs/validation_trace/cek_core_builtin_budget.main.else", vtCekCoreBuiltinBudgetScript)
  , ("fraud_proofs/validation_trace/cek_core_builtin_budget.main.spend", vtCekCoreBuiltinBudgetScript)
  , ("fraud_proofs/validation_trace/input_sets_v1.main.else", vtInputSetsV1Script)
  , ("fraud_proofs/validation_trace/input_sets_v1.main.spend", vtInputSetsV1Script)
  , ("fraud_proofs/validation_trace/input_sets_empty_semantic_v1.main.else", vtInputSetsEmptySemanticV1Script)
  , ("fraud_proofs/validation_trace/input_sets_empty_semantic_v1.main.spend", vtInputSetsEmptySemanticV1Script)
  , ("fraud_proofs/validation_trace/input_sets_item_semantic_v1.main.else", vtInputSetsItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/input_sets_item_semantic_v1.main.spend", vtInputSetsItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_v1.main.else", vtSignaturesV1Script)
  , ("fraud_proofs/validation_trace/signatures_v1.main.spend", vtSignaturesV1Script)
  , ("fraud_proofs/validation_trace/signatures_address_item_semantic_v1.main.else", vtSignaturesAddressItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_address_item_semantic_v1.main.spend", vtSignaturesAddressItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_advance_semantic_v1.main.else", vtSignaturesAdvanceSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_advance_semantic_v1.main.spend", vtSignaturesAdvanceSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_handoff_semantic_v1.main.else", vtSignaturesHandoffSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_handoff_semantic_v1.main.spend", vtSignaturesHandoffSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_required_item_semantic_v1.main.else", vtSignaturesRequiredItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/signatures_required_item_semantic_v1.main.spend", vtSignaturesRequiredItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_script_preconditions_v1.main.else", vtPhaseAScriptPreconditionsV1Script)
  , ("fraud_proofs/validation_trace/phase_a_script_preconditions_v1.main.spend", vtPhaseAScriptPreconditionsV1Script)
  , ("fraud_proofs/validation_trace/phase_a_script_preconditions_item_semantic_v1.main.else", vtPhaseAScriptPreconditionsItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_script_preconditions_item_semantic_v1.main.spend", vtPhaseAScriptPreconditionsItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1.main.else", vtPhaseAScriptPreconditionsSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1.main.spend", vtPhaseAScriptPreconditionsSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_asset_fold_yield.main.else", vtValueAndMintAssetFoldYieldScript)
  , ("fraud_proofs/validation_trace/value_and_mint_asset_fold_yield.main.withdraw", vtValueAndMintAssetFoldYieldScript)
  , ("fraud_proofs/validation_trace/value_and_mint_begin_semantic_v1.main.else", vtValueAndMintBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_begin_semantic_v1.main.spend", vtValueAndMintBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_finalize_semantic_v1.main.else", vtValueAndMintFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_finalize_semantic_v1.main.spend", vtValueAndMintFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_mint_asset_semantic_v1.main.else", vtValueAndMintMintAssetSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_mint_asset_semantic_v1.main.spend", vtValueAndMintMintAssetSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_mint_finish_semantic_v1.main.else", vtValueAndMintMintFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_mint_finish_semantic_v1.main.spend", vtValueAndMintMintFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_output_asset_semantic_v1.main.else", vtValueAndMintOutputAssetSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_output_asset_semantic_v1.main.spend", vtValueAndMintOutputAssetSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_output_descriptor_semantic_v1.main.else", vtValueAndMintOutputDescriptorSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_output_descriptor_semantic_v1.main.spend", vtValueAndMintOutputDescriptorSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_output_finish_semantic_v1.main.else", vtValueAndMintOutputFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_output_finish_semantic_v1.main.spend", vtValueAndMintOutputFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_asset_semantic_v1.main.else", vtValueAndMintReplayAssetSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_asset_semantic_v1.main.spend", vtValueAndMintReplayAssetSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_begin_semantic_v1.main.else", vtValueAndMintReplayBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_begin_semantic_v1.main.spend", vtValueAndMintReplayBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_finish_semantic_v1.main.else", vtValueAndMintReplayFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_finish_semantic_v1.main.spend", vtValueAndMintReplayFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_input_semantic_v1.main.else", vtValueAndMintReplayInputSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_replay_input_semantic_v1.main.spend", vtValueAndMintReplayInputSemanticV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_v1.main.else", vtValueAndMintV1Script)
  , ("fraud_proofs/validation_trace/value_and_mint_v1.main.spend", vtValueAndMintV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_map_executor_v1.main.else", vtSsS1RedeemerFoldMapExecutorV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_map_executor_v1.main.spend", vtSsS1RedeemerFoldMapExecutorV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finalize_frame_executor_v1.main.else", vtSsS1RedeemerFinalizeFrameExecutorV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finalize_frame_executor_v1.main.spend", vtSsS1RedeemerFinalizeFrameExecutorV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_header_executor.main.else", vtSsS1RedeemerOpenHeaderExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_header_executor.main.spend", vtSsS1RedeemerOpenHeaderExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_tail_executor.main.else", vtSsS1RedeemerOpenTailExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_open_tail_executor.main.spend", vtSsS1RedeemerOpenTailExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_scalar_executor.main.else", vtSsS1RedeemerHeadScalarExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_scalar_executor.main.spend", vtSsS1RedeemerHeadScalarExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_sequence_executor.main.else", vtSsS1RedeemerHeadSequenceExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_sequence_executor.main.spend", vtSsS1RedeemerHeadSequenceExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_map_executor.main.else", vtSsS1RedeemerHeadMapExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_map_executor.main.spend", vtSsS1RedeemerHeadMapExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_large_constructor_executor.main.else", vtSsS1RedeemerHeadLargeConstructorExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_head_large_constructor_executor.main.spend", vtSsS1RedeemerHeadLargeConstructorExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_integer_executor.main.else", vtSsS1RedeemerAttachIntegerExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_integer_executor.main.spend", vtSsS1RedeemerAttachIntegerExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_bytes_executor.main.else", vtSsS1RedeemerAttachBytesExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_attach_bytes_executor.main.spend", vtSsS1RedeemerAttachBytesExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_list_executor.main.else", vtSsS1RedeemerFoldListExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_fold_list_executor.main.spend", vtSsS1RedeemerFoldListExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_integer_executor.main.else", vtSsS1RedeemerAdvanceIntegerExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_integer_executor.main.spend", vtSsS1RedeemerAdvanceIntegerExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_bytes_executor.main.else", vtSsS1RedeemerAdvanceBytesExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_bytes_executor.main.spend", vtSsS1RedeemerAdvanceBytesExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_constructor_executor.main.else", vtSsS1RedeemerAdvanceLargeConstructorExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_constructor_executor.main.spend", vtSsS1RedeemerAdvanceLargeConstructorExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_fields_executor.main.else", vtSsS1RedeemerAdvanceLargeFieldsExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_advance_large_fields_executor.main.spend", vtSsS1RedeemerAdvanceLargeFieldsExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_close_executor.main.else", vtSsS1RedeemerCloseExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_close_executor.main.spend", vtSsS1RedeemerCloseExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finish_data_executor.main.else", vtSsS1RedeemerFinishDataExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_finish_data_executor.main.spend", vtSsS1RedeemerFinishDataExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_header_executor.main.else", vtSsS1RedeemerInvalidHeaderExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_header_executor.main.spend", vtSsS1RedeemerInvalidHeaderExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_tail_executor.main.else", vtSsS1RedeemerInvalidTailExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_tail_executor.main.spend", vtSsS1RedeemerInvalidTailExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_data_executor.main.else", vtSsS1RedeemerInvalidDataExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_data_executor.main.spend", vtSsS1RedeemerInvalidDataExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_scalar_data_executor.main.else", vtSsS1RedeemerInvalidScalarDataExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_invalid_scalar_data_executor.main.spend", vtSsS1RedeemerInvalidScalarDataExecutorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_envelope.main.else", vtSsS1RedeemerCekEnvelopeScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_envelope.main.spend", vtSsS1RedeemerCekEnvelopeScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_settlement.main.else", vtSsS1RedeemerCekSettlementScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_settlement.main.spend", vtSsS1RedeemerCekSettlementScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_envelope_v1.main.else", vtSsS1RedeemerEnvelopeV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_envelope_v1.main.spend", vtSsS1RedeemerEnvelopeV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_execution_settlement_v1.main.else", vtSsS1RedeemerExecutionSettlementV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_execution_settlement_v1.main.spend", vtSsS1RedeemerExecutionSettlementV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_outer_normalizer_v1.main.else", vtSsS1RedeemerOuterNormalizerV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_outer_normalizer_v1.main.spend", vtSsS1RedeemerOuterNormalizerV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_source_authenticator.main.else", vtSsS1RedeemerSourceAuthenticatorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_source_authenticator.main.spend", vtSsS1RedeemerSourceAuthenticatorScript)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_traversal_normalizer_v1.main.else", vtSsS1RedeemerTraversalNormalizerV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_traversal_normalizer_v1.main.spend", vtSsS1RedeemerTraversalNormalizerV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_begin_semantic_v1.main.else", vtSsStageZeroBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_begin_semantic_v1.main.spend", vtSsStageZeroBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_finish_semantic_v1.main.else", vtSsStageZeroFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_finish_semantic_v1.main.spend", vtSsStageZeroFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_hash_advance_semantic_v1.main.else", vtSsStageZeroHashAdvanceSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_hash_advance_semantic_v1.main.spend", vtSsStageZeroHashAdvanceSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_hash_block_semantic_v1.main.else", vtSsStageZeroHashBlockSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_hash_block_semantic_v1.main.spend", vtSsStageZeroHashBlockSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_hash_terminal_semantic_v1.main.else", vtSsStageZeroHashTerminalSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_zero_hash_terminal_semantic_v1.main.spend", vtSsStageZeroHashTerminalSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_finish_semantic_v1.main.else", vtSsStageOneFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_finish_semantic_v1.main.spend", vtSsStageOneFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_semantic_v1.main.else", vtSsStageOneRedeemerSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_one_redeemer_semantic_v1.main.spend", vtSsStageOneRedeemerSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_two_advance.else", vtSsMidStageTwoAdvanceScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_two_advance.withdraw", vtSsMidStageTwoAdvanceScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_replay.else", vtSsMidStageThreeReplayScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_replay.withdraw", vtSsMidStageThreeReplayScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_finish.else", vtSsMidStageThreeFinishScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_finish.withdraw", vtSsMidStageThreeFinishScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_begin.else", vtSsMidStageFourBeginScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_begin.withdraw", vtSsMidStageFourBeginScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_finish.else", vtSsMidStageFourFinishScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_finish.withdraw", vtSsMidStageFourFinishScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_begin_policy.else", vtSsMidStageSixBeginPolicyScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_begin_policy.withdraw", vtSsMidStageSixBeginPolicyScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_fold_asset.else", vtSsMidStageSixFoldAssetScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_fold_asset.withdraw", vtSsMidStageSixFoldAssetScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_finish.else", vtSsMidStageSixFinishScript)
  , ("fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_finish.withdraw", vtSsMidStageSixFinishScript)
  , ("fraud_proofs/validation_trace/script_sources_v1.main.else", vtScriptSourcesV1Script)
  , ("fraud_proofs/validation_trace/script_sources_v1.main.spend", vtScriptSourcesV1Script)
  , ("fraud_proofs/validation_trace/script_sources_non_output_semantic_v1.main.else", vtSsNonOutputSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_non_output_semantic_v1.main.spend", vtSsNonOutputSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_begin_semantic_v1.main.else", vtSsOutputProofBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_begin_semantic_v1.main.spend", vtSsOutputProofBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_step_semantic_v1.main.else", vtSsOutputProofStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_step_semantic_v1.main.spend", vtSsOutputProofStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1.main.else", vtSsOutputProofFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1.main.spend", vtSsOutputProofFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_finish_semantic_v1.main.else", vtSsOutputProofFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_output_proof_finish_semantic_v1.main.spend", vtSsOutputProofFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_finish_semantic_v1.main.else", vtSsStageSevenFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_finish_semantic_v1.main.spend", vtSsStageSevenFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_receive_semantic_v1.main.else", vtSsStageSevenReceiveSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_receive_semantic_v1.main.spend", vtSsStageSevenReceiveSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_observer_semantic_v1.main.else", vtSsStageSevenObserverSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_observer_semantic_v1.main.spend", vtSsStageSevenObserverSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_observer_bound_yield_v1.main.else", vtSsStageSevenObserverBoundYieldV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_observer_bound_yield_v1.main.withdraw", vtSsStageSevenObserverBoundYieldV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_observer_item_yield_v1.main.else", vtSsStageSevenObserverItemYieldV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_seven_observer_item_yield_v1.main.withdraw", vtSsStageSevenObserverItemYieldV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eight_finish_semantic_v1.main.else", vtSsStageEightFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eight_finish_semantic_v1.main.spend", vtSsStageEightFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eight_purpose_semantic_v1.main.else", vtSsStageEightPurposeSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eight_purpose_semantic_v1.main.spend", vtSsStageEightPurposeSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_native_match_semantic_v1.main.else", vtSsStageNineNativeMatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_native_match_semantic_v1.main.spend", vtSsStageNineNativeMatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_effectful_match_semantic_v1.main.else", vtSsStageNineEffectfulMatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_effectful_match_semantic_v1.main.spend", vtSsStageNineEffectfulMatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_mismatch_semantic_v1.main.else", vtSsStageNineMismatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_mismatch_semantic_v1.main.spend", vtSsStageNineMismatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_missing_semantic_v1.main.else", vtSsStageNineMissingSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_nine_missing_semantic_v1.main.spend", vtSsStageNineMissingSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1.main.else", vtSsStageTenMatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1.main.spend", vtSsStageTenMatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_ten_mismatch_semantic_v1.main.else", vtSsStageTenMismatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_ten_mismatch_semantic_v1.main.spend", vtSsStageTenMismatchSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_ten_missing_semantic_v1.main.else", vtSsStageTenMissingSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_ten_missing_semantic_v1.main.spend", vtSsStageTenMissingSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eleven_finish_semantic_v1.main.else", vtSsStageElevenFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eleven_finish_semantic_v1.main.spend", vtSsStageElevenFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eleven_source_semantic_v1.main.else", vtSsStageElevenSourceSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_eleven_source_semantic_v1.main.spend", vtSsStageElevenSourceSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_twelve_finish_semantic_v1.main.else", vtSsStageTwelveFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_twelve_finish_semantic_v1.main.spend", vtSsStageTwelveFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1.main.else", vtSsStageTwelveRedeemerSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1.main.spend", vtSsStageTwelveRedeemerSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_sources_redeemer_item_step_yield_v1.main.else", vtSsRedeemerItemStepYieldV1Script)
  , ("fraud_proofs/validation_trace/script_sources_redeemer_item_step_yield_v1.main.withdraw", vtSsRedeemerItemStepYieldV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_v1.main.else", vtResolveInputsV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_v1.main.spend", vtResolveInputsV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1.main.else", vtResolveInputsInitialSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1.main.spend", vtResolveInputsInitialSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1.main.else", vtResolveInputsMembershipBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1.main.spend", vtResolveInputsMembershipBeginSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1.main.else", vtResolveInputsMembershipStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1.main.spend", vtResolveInputsMembershipStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1.main.else", vtResolveInputsMembershipFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1.main.spend", vtResolveInputsMembershipFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_non_membership_semantic_v1.main.else", vtResolveInputsNonMembershipSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_non_membership_semantic_v1.main.spend", vtResolveInputsNonMembershipSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_finish_semantic_v1.main.else", vtResolveInputsFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/resolve_inputs_finish_semantic_v1.main.spend", vtResolveInputsFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_fold_map_yield.main.else", vtLopDatumFoldMapYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_fold_map_yield.main.withdraw", vtLopDatumFoldMapYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_finalize_frame_yield.main.else", vtLopDatumFinalizeFrameYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_finalize_frame_yield.main.withdraw", vtLopDatumFinalizeFrameYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_scalar_yield.main.else", vtLopDatumHeadScalarYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_scalar_yield.main.withdraw", vtLopDatumHeadScalarYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_fold_list_yield.main.else", vtLopDatumFoldListYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_fold_list_yield.main.withdraw", vtLopDatumFoldListYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_sequence_yield.main.else", vtLopDatumHeadSequenceYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_sequence_yield.main.withdraw", vtLopDatumHeadSequenceYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_map_yield.main.else", vtLopDatumHeadMapYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_map_yield.main.withdraw", vtLopDatumHeadMapYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_finish_yield.main.else", vtLopDatumFinishYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_finish_yield.main.withdraw", vtLopDatumFinishYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_close_yield.main.else", vtLopDatumCloseYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_close_yield.main.withdraw", vtLopDatumCloseYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_attach_integer_yield.main.else", vtLopDatumAttachIntegerYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_attach_integer_yield.main.withdraw", vtLopDatumAttachIntegerYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_advance_integer_yield.main.else", vtLopDatumAdvanceIntegerYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_advance_integer_yield.main.withdraw", vtLopDatumAdvanceIntegerYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_large_constructor_yield.main.else", vtLopDatumHeadLargeConstructorYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_head_large_constructor_yield.main.withdraw", vtLopDatumHeadLargeConstructorYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_attach_bytes_yield.main.else", vtLopDatumAttachBytesYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_attach_bytes_yield.main.withdraw", vtLopDatumAttachBytesYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_advance_bytes_yield.main.else", vtLopDatumAdvanceBytesYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_advance_bytes_yield.main.withdraw", vtLopDatumAdvanceBytesYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_large_constructor_yield.main.else", vtLopDatumLargeConstructorYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_large_constructor_yield.main.withdraw", vtLopDatumLargeConstructorYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_large_fields_yield.main.else", vtLopDatumLargeFieldsYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_datum_large_fields_yield.main.withdraw", vtLopDatumLargeFieldsYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_datum_summary_yield.main.else", vtLoDescDatumSummaryYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_datum_summary_yield.main.withdraw", vtLoDescDatumSummaryYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_reference_script_yield.main.else", vtLoDescReferenceScriptYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_reference_script_yield.main.withdraw", vtLoDescReferenceScriptYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_scan_facts_yield.main.else", vtLoDescScanFactsYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_scan_facts_yield.main.withdraw", vtLoDescScanFactsYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_value_summary_yield.main.else", vtLoDescValueSummaryYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_descriptor_value_summary_yield.main.withdraw", vtLoDescValueSummaryYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_yield.main.else", vtLopStructureYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_yield.main.withdraw", vtLopStructureYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_value_yield.main.else", vtLopValueYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_value_yield.main.withdraw", vtLopValueYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_reference_script_yield.main.else", vtLopReferenceScriptYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_reference_script_yield.main.withdraw", vtLopReferenceScriptYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_script_hash_yield.main.else", vtLopScriptHashYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_script_hash_yield.main.withdraw", vtLopScriptHashYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_native_script_yield.main.else", vtLopNativeScriptYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_native_script_yield.main.withdraw", vtLopNativeScriptYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_assets_yield.main.else", vtLopStructureAssetsYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_assets_yield.main.withdraw", vtLopStructureAssetsYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_optional_yield.main.else", vtLopStructureOptionalYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_optional_yield.main.withdraw", vtLopStructureOptionalYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_finish_yield.main.else", vtLopStructureFinishYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_structure_finish_yield.main.withdraw", vtLopStructureFinishYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_scalar_integer_yield.main.else", vtLopScalarIntegerYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_scalar_integer_yield.main.withdraw", vtLopScalarIntegerYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_scalar_bytes_yield.main.else", vtLopScalarBytesYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_scalar_bytes_yield.main.withdraw", vtLopScalarBytesYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_span_yield.main.else", vtLopSpanYieldScript)
  , ("fraud_proofs/validation_trace/ledger_output_proof_span_yield.main.withdraw", vtLopSpanYieldScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_authenticate.main.else", vtCekContextFinalizeAuthenticateScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_authenticate.main.spend", vtCekContextFinalizeAuthenticateScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_midgard.main.else", vtCekContextFinalizeMidgardScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_midgard.main.spend", vtCekContextFinalizeMidgardScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_mint.main.else", vtCekContextFinalizeMintScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_mint.main.spend", vtCekContextFinalizeMintScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_observe.main.else", vtCekContextFinalizeObserveScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_observe.main.spend", vtCekContextFinalizeObserveScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_spend.main.else", vtCekContextFinalizeSpendScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_spend.main.spend", vtCekContextFinalizeSpendScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_withdraw.main.else", vtCekContextFinalizeWithdrawScript)
  , ("fraud_proofs/validation_trace/cek_context_finalize_withdraw.main.spend", vtCekContextFinalizeWithdrawScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_begin.main.else", vtCekContextRedeemerBeginScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_begin.main.spend", vtCekContextRedeemerBeginScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_authenticate.main.else", vtCekContextRedeemerSelectAuthenticateScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_authenticate.main.spend", vtCekContextRedeemerSelectAuthenticateScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_initialize.main.else", vtCekContextRedeemerSelectInitializeScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_initialize.main.spend", vtCekContextRedeemerSelectInitializeScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_hash.main.else", vtCekContextRedeemerSelectHashScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_hash.main.spend", vtCekContextRedeemerSelectHashScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_finish.main.else", vtCekContextRedeemerSelectFinishScript)
  , ("fraud_proofs/validation_trace/cek_context_redeemer_select_finish.main.spend", vtCekContextRedeemerSelectFinishScript)
  , ("fraud_proofs/validation_trace/cek_context_item_bind.main.else", vtCekContextItemBindScript)
  , ("fraud_proofs/validation_trace/cek_context_item_bind.main.spend", vtCekContextItemBindScript)
  , ("fraud_proofs/validation_trace/cek_context_item_data_continue.main.else", vtCekContextItemDataContinueScript)
  , ("fraud_proofs/validation_trace/cek_context_item_data_continue.main.spend", vtCekContextItemDataContinueScript)
  , ("fraud_proofs/validation_trace/cek_context_item_data_finish_descriptor.main.else", vtCekContextItemDataFinishDescriptorScript)
  , ("fraud_proofs/validation_trace/cek_context_item_data_finish_descriptor.main.spend", vtCekContextItemDataFinishDescriptorScript)
  , ("fraud_proofs/validation_trace/cek_context_item_data_finish_value.main.else", vtCekContextItemDataFinishValueScript)
  , ("fraud_proofs/validation_trace/cek_context_item_data_finish_value.main.spend", vtCekContextItemDataFinishValueScript)
  , ("fraud_proofs/validation_trace/cek_context_item_finalize.main.else", vtCekContextItemFinalizeScript)
  , ("fraud_proofs/validation_trace/cek_context_item_finalize.main.spend", vtCekContextItemFinalizeScript)
  , ("fraud_proofs/validation_trace/cek_context_item_hash.main.else", vtCekContextItemHashScript)
  , ("fraud_proofs/validation_trace/cek_context_item_hash.main.spend", vtCekContextItemHashScript)
  , ("fraud_proofs/validation_trace/cek_context_item_return.main.else", vtCekContextItemReturnScript)
  , ("fraud_proofs/validation_trace/cek_context_item_return.main.spend", vtCekContextItemReturnScript)
  , ("fraud_proofs/validation_trace/cek_context_item_selection_continue.main.else", vtCekContextItemSelectionContinueScript)
  , ("fraud_proofs/validation_trace/cek_context_item_selection_continue.main.spend", vtCekContextItemSelectionContinueScript)
  , ("fraud_proofs/validation_trace/cek_context_item_selection_finish.main.else", vtCekContextItemSelectionFinishScript)
  , ("fraud_proofs/validation_trace/cek_context_item_selection_finish.main.spend", vtCekContextItemSelectionFinishScript)
  , ("fraud_proofs/validation_trace/cek_context_assemble.main.else", vtCekContextAssembleScript)
  , ("fraud_proofs/validation_trace/cek_context_assemble.main.spend", vtCekContextAssembleScript)
  , ("fraud_proofs/validation_trace/cek_context_mint_init.main.else", vtCekContextMintInitScript)
  , ("fraud_proofs/validation_trace/cek_context_mint_init.main.spend", vtCekContextMintInitScript)
  , ("fraud_proofs/validation_trace/cek_context_mint_item.main.else", vtCekContextMintItemScript)
  , ("fraud_proofs/validation_trace/cek_context_mint_item.main.spend", vtCekContextMintItemScript)
  , ("fraud_proofs/validation_trace/cek_context_observer_fold.main.else", vtCekContextObserverFoldScript)
  , ("fraud_proofs/validation_trace/cek_context_observer_fold.main.spend", vtCekContextObserverFoldScript)
  , ("fraud_proofs/validation_trace/cek_context_output.main.else", vtCekContextOutputScript)
  , ("fraud_proofs/validation_trace/cek_context_output.main.spend", vtCekContextOutputScript)
  , ("fraud_proofs/validation_trace/cek_context_reference.main.else", vtCekContextReferenceScript)
  , ("fraud_proofs/validation_trace/cek_context_reference.main.spend", vtCekContextReferenceScript)
  , ("fraud_proofs/validation_trace/cek_context_signer.main.else", vtCekContextSignerScript)
  , ("fraud_proofs/validation_trace/cek_context_signer.main.spend", vtCekContextSignerScript)
  , ("fraud_proofs/validation_trace/cek_context_spend.main.else", vtCekContextSpendScript)
  , ("fraud_proofs/validation_trace/cek_context_spend.main.spend", vtCekContextSpendScript)
  , ("fraud_proofs/validation_trace/cek_context_control.main.else", vtCekContextControlScript)
  , ("fraud_proofs/validation_trace/cek_context_control.main.spend", vtCekContextControlScript)
  , ("fraud_proofs/validation_trace/cek_context_observer_authenticate.main.else", vtCekContextObserverAuthenticateScript)
  , ("fraud_proofs/validation_trace/cek_context_observer_authenticate.main.spend", vtCekContextObserverAuthenticateScript)
  , ("fraud_proofs/validation_trace/cek_context_seed.main.else", vtCekContextSeedScript)
  , ("fraud_proofs/validation_trace/cek_context_seed.main.spend", vtCekContextSeedScript)
  , ("fraud_proofs/validation_trace/cek_context_settle.main.else", vtCekContextSettleScript)
  , ("fraud_proofs/validation_trace/cek_context_settle.main.spend", vtCekContextSettleScript)
  , ("fraud_proofs/validation_trace/cek_context_step_semantic_v1.main.else", vtCekContextStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_context_step_semantic_v1.main.spend", vtCekContextStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_context_tx_info.main.else", vtCekContextTxInfoScript)
  , ("fraud_proofs/validation_trace/cek_context_tx_info.main.spend", vtCekContextTxInfoScript)
  , ("fraud_proofs/validation_trace/cek_v1.main.else", vtCekV1Script)
  , ("fraud_proofs/validation_trace/cek_v1.main.spend", vtCekV1Script)
  , ("fraud_proofs/validation_trace/cek_finish_semantic_v1.main.else", vtCekFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_finish_semantic_v1.main.spend", vtCekFinishSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_execution_selection_semantic_v1.main.else", vtCekExecutionSelectionSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_execution_selection_semantic_v1.main.spend", vtCekExecutionSelectionSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_execution_selection_yields.authenticate.else", vtCekExecutionSelectionAuthYieldV1Script)
  , ("fraud_proofs/validation_trace/cek_execution_selection_yields.authenticate.withdraw", vtCekExecutionSelectionAuthYieldV1Script)
  , ("fraud_proofs/validation_trace/cek_execution_selection_yields.successor.else", vtCekExecutionSelectionSuccYieldV1Script)
  , ("fraud_proofs/validation_trace/cek_execution_selection_yields.successor.withdraw", vtCekExecutionSelectionSuccYieldV1Script)
  , ("fraud_proofs/validation_trace/cek_core_settle.main.else", vtCekCoreSettleV1Script)
  , ("fraud_proofs/validation_trace/cek_core_settle.main.spend", vtCekCoreSettleV1Script)
  , ("fraud_proofs/validation_trace/cek_core_step_semantic_v1.main.else", vtCekCoreStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/cek_core_step_semantic_v1.main.spend", vtCekCoreStepSemanticV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_v1.main.else", vtNativeScriptsV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_v1.main.spend", vtNativeScriptsV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_terminal_semantic_v1.main.else", vtNativeScriptsTerminalSemanticV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_terminal_semantic_v1.main.spend", vtNativeScriptsTerminalSemanticV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_native_semantic_v1.main.else", vtNativeScriptsNativeSemanticV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_native_semantic_v1.main.spend", vtNativeScriptsNativeSemanticV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_effectful_semantic_v1.main.else", vtNativeScriptsEffectfulSemanticV1Script)
  , ("fraud_proofs/validation_trace/native_scripts_effectful_semantic_v1.main.spend", vtNativeScriptsEffectfulSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_v1.main.else", vtPhaseANativeScriptsV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_v1.main.spend", vtPhaseANativeScriptsV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_advance_semantic_v1.main.else", vtPhaseANativeScriptsAdvanceSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_advance_semantic_v1.main.spend", vtPhaseANativeScriptsAdvanceSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_frame_semantic_v1.main.else", vtPhaseANativeScriptsFrameSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_frame_semantic_v1.main.spend", vtPhaseANativeScriptsFrameSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_item_semantic_v1.main.else", vtPhaseANativeScriptsItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_item_semantic_v1.main.spend", vtPhaseANativeScriptsItemSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_token_head_semantic_v1.main.else", vtPhaseANativeScriptsTokenHeadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_token_head_semantic_v1.main.spend", vtPhaseANativeScriptsTokenHeadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_container_frame_payload_semantic_v1.main.else", vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_container_frame_payload_semantic_v1.main.spend", vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_empty_container_payload_semantic_v1.main.else", vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_all_or_any_empty_container_payload_semantic_v1.main.spend", vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_at_least_container_frame_payload_semantic_v1.main.else", vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_at_least_container_frame_payload_semantic_v1.main.spend", vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_at_least_empty_container_payload_semantic_v1.main.else", vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_at_least_empty_container_payload_semantic_v1.main.spend", vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_timelock_payload_semantic_v1.main.else", vtPhaseANativeScriptsTimelockPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_timelock_payload_semantic_v1.main.spend", vtPhaseANativeScriptsTimelockPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_empty_payload_semantic_v1.main.else", vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_empty_payload_semantic_v1.main.spend", vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_below_first_payload_semantic_v1.main.else", vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_below_first_payload_semantic_v1.main.spend", vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_above_last_payload_semantic_v1.main.else", vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_above_last_payload_semantic_v1.main.spend", vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_between_payload_semantic_v1.main.else", vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_between_payload_semantic_v1.main.spend", vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_membership_payload_semantic_v1.main.else", vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_signature_membership_payload_semantic_v1.main.spend", vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.native.else", vtPhaseANativeScriptsItemYieldsNativeV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.native.withdraw", vtPhaseANativeScriptsItemYieldsNativeV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.foreign.else", vtPhaseANativeScriptsItemYieldsForeignV1Script)
  , ("fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.foreign.withdraw", vtPhaseANativeScriptsItemYieldsForeignV1Script)
  , ("fraud_proofs/validation_trace/compact_binding_v1.main.else", vtCompactBindingScript)
  , ("fraud_proofs/validation_trace/compact_binding_v1.main.spend", vtCompactBindingScript)
  , ("fraud_proofs/validation_trace/compact_binding_semantic_v1.main.else", vtCompactBindingSemanticScript)
  , ("fraud_proofs/validation_trace/compact_binding_semantic_v1.main.spend", vtCompactBindingSemanticScript)
  , ("fraud_proofs/validation_trace/static_ledger_rules_v1.main.else", vtStaticLedgerRulesScript)
  , ("fraud_proofs/validation_trace/static_ledger_rules_v1.main.spend", vtStaticLedgerRulesScript)
  , ("fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main.else", vtStaticLedgerRulesSemanticScript)
  , ("fraud_proofs/validation_trace/static_ledger_rules_semantic_v1.main.spend", vtStaticLedgerRulesSemanticScript)
  , ("fraud_proofs/validation_trace/script_integrity_v1.main.else", vtScriptIntegrityV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_v1.main.spend", vtScriptIntegrityV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_authentication_semantic_v1.main.else", vtScriptIntegrityAuthenticationSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_authentication_semantic_v1.main.spend", vtScriptIntegrityAuthenticationSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_compact_semantic_v1.main.else", vtScriptIntegrityCompactSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_compact_semantic_v1.main.spend", vtScriptIntegrityCompactSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_witness_set_semantic_v1.main.else", vtScriptIntegrityWitnessSetSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_witness_set_semantic_v1.main.spend", vtScriptIntegrityWitnessSetSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_finalize_semantic_v1.main.else", vtScriptIntegrityFinalizeSemanticV1Script)
  , ("fraud_proofs/validation_trace/script_integrity_finalize_semantic_v1.main.spend", vtScriptIntegrityFinalizeSemanticV1Script)
  , ("fraud_proofs/direct_script_derivation/source_authenticate.main.else", dsdSourceAuthenticateScript)
  , ("fraud_proofs/direct_script_derivation/source_authenticate.main.spend", dsdSourceAuthenticateScript)
  , ("fraud_proofs/direct_script_derivation/source_finish.main.else", dsdSourceFinishScript)
  , ("fraud_proofs/direct_script_derivation/source_finish.main.spend", dsdSourceFinishScript)
  , ("fraud_proofs/direct_script_derivation/source_grammar.main.else", dsdSourceGrammarScript)
  , ("fraud_proofs/direct_script_derivation/source_grammar.main.spend", dsdSourceGrammarScript)
  , ("fraud_proofs/direct_script_derivation/source_input_finish.main.else", dsdSourceInputFinishScript)
  , ("fraud_proofs/direct_script_derivation/source_input_finish.main.spend", dsdSourceInputFinishScript)
  , ("fraud_proofs/direct_script_derivation/source_lookup.main.else", dsdSourceLookupScript)
  , ("fraud_proofs/direct_script_derivation/source_lookup.main.spend", dsdSourceLookupScript)
  , ("fraud_proofs/direct_script_derivation/source_map.main.else", dsdSourceMapScript)
  , ("fraud_proofs/direct_script_derivation/source_map.main.spend", dsdSourceMapScript)
  , ("fraud_proofs/direct_script_derivation/source_resolved.main.else", dsdSourceResolvedScript)
  , ("fraud_proofs/direct_script_derivation/source_resolved.main.spend", dsdSourceResolvedScript)
  , ("fraud_proofs/direct_script_derivation/source_start.main.else", dsdSourceStartScript)
  , ("fraud_proofs/direct_script_derivation/source_start.main.spend", dsdSourceStartScript)
  , ("fraud_proofs/direct_script_derivation/source_witnesses.main.else", dsdSourceWitnessesScript)
  , ("fraud_proofs/direct_script_derivation/source_witnesses.main.spend", dsdSourceWitnessesScript)
  , ("fraud_proofs/direct_script_derivation/claim_start.main.else", dsdClaimStartScript)
  , ("fraud_proofs/direct_script_derivation/claim_start.main.spend", dsdClaimStartScript)
  , ("fraud_proofs/direct_script_derivation/claim_spend_start.main.else", dsdClaimSpendStartScript)
  , ("fraud_proofs/direct_script_derivation/claim_spend_start.main.spend", dsdClaimSpendStartScript)
  , ("fraud_proofs/direct_script_derivation/claim_spend_scan.main.else", dsdClaimSpendScanScript)
  , ("fraud_proofs/direct_script_derivation/claim_spend_scan.main.spend", dsdClaimSpendScanScript)
  , ("fraud_proofs/direct_script_derivation/claim_mint_grammar.main.else", dsdClaimMintGrammarScript)
  , ("fraud_proofs/direct_script_derivation/claim_mint_grammar.main.spend", dsdClaimMintGrammarScript)
  , ("fraud_proofs/direct_script_derivation/claim_mint_scan.main.else", dsdClaimMintScanScript)
  , ("fraud_proofs/direct_script_derivation/claim_mint_scan.main.spend", dsdClaimMintScanScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_grammar.main.else", dsdClaimReceiveGrammarScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_grammar.main.spend", dsdClaimReceiveGrammarScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_outputs.main.else", dsdClaimReceiveOutputsScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_outputs.main.spend", dsdClaimReceiveOutputsScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_finish.main.else", dsdClaimReceiveFinishScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_finish.main.spend", dsdClaimReceiveFinishScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_declaration.main.else", dsdClaimReceiveDeclarationScript)
  , ("fraud_proofs/direct_script_derivation/claim_receive_declaration.main.spend", dsdClaimReceiveDeclarationScript)
  , ("fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main.else", dsdClaimedRedeemerGrammarScript)
  , ("fraud_proofs/direct_script_derivation/claimed_redeemer_grammar.main.spend", dsdClaimedRedeemerGrammarScript)
  , ("fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main.else", dsdClaimedRedeemerScanScript)
  , ("fraud_proofs/direct_script_derivation/claimed_redeemer_scan.main.spend", dsdClaimedRedeemerScanScript)
  , ("fraud_proofs/direct_script_derivation/claim_adjudicate.main.else", dsdClaimAdjudicateScript)
  , ("fraud_proofs/direct_script_derivation/claim_adjudicate.main.spend", dsdClaimAdjudicateScript)
  , ("fraud_proofs/redeemer_canonicity/step_01.main.else", redeemerCanonicityStep01Script)
  , ("fraud_proofs/redeemer_canonicity/step_01.main.spend", redeemerCanonicityStep01Script)
  , ("fraud_proofs/redeemer_canonicity/step_02.main.else", redeemerCanonicityStep02Script)
  , ("fraud_proofs/redeemer_canonicity/step_02.main.spend", redeemerCanonicityStep02Script)
  , ("fraud_proofs/redeemer_canonicity/step_02_data.main.else", redeemerCanonicityStep02DataScript)
  , ("fraud_proofs/redeemer_canonicity/step_02_data.main.spend", redeemerCanonicityStep02DataScript)
  , ("fraud_proofs/redeemer_canonicity/step_03.main.else", redeemerCanonicityStep03Script)
  , ("fraud_proofs/redeemer_canonicity/step_03.main.spend", redeemerCanonicityStep03Script)
  , ("fraud_proofs/unused_script_witness/family_entry.main.else", unusedScriptWitnessFamilyEntryScript)
  , ("fraud_proofs/unused_script_witness/family_entry.main.spend", unusedScriptWitnessFamilyEntryScript)
  , ("fraud_proofs/unused_script_witness/terminal.main.else", unusedScriptWitnessTerminalScript)
  , ("fraud_proofs/unused_script_witness/terminal.main.spend", unusedScriptWitnessTerminalScript)
  , ("fraud_proofs/unused_script_witness/witness_entry.main.else", unusedScriptWitnessWitnessEntryScript)
  , ("fraud_proofs/unused_script_witness/witness_entry.main.spend", unusedScriptWitnessWitnessEntryScript)
  , ("fraud_proofs/unused_script_witness/witness_grammar.main.else", unusedScriptWitnessWitnessGrammarScript)
  , ("fraud_proofs/unused_script_witness/witness_grammar.main.spend", unusedScriptWitnessWitnessGrammarScript)
  , ("fraud_proofs/unused_script_witness/witness_scan.main.else", unusedScriptWitnessWitnessScanScript)
  , ("fraud_proofs/unused_script_witness/witness_scan.main.spend", unusedScriptWitnessWitnessScanScript)
  , ("fraud_proofs/unused_redeemer/family_entry.main.else", unusedRedeemerFamilyEntryScript)
  , ("fraud_proofs/unused_redeemer/family_entry.main.spend", unusedRedeemerFamilyEntryScript)
  , ("fraud_proofs/unused_redeemer/redeemer_grammar.main.else", unusedRedeemerGrammarScript)
  , ("fraud_proofs/unused_redeemer/redeemer_grammar.main.spend", unusedRedeemerGrammarScript)
  , ("fraud_proofs/unused_redeemer/redeemer_scan.main.else", unusedRedeemerScanScript)
  , ("fraud_proofs/unused_redeemer/redeemer_scan.main.spend", unusedRedeemerScanScript)
  , ("fraud_proofs/mint_declared_asset_limit/step_01.main.else", mintDeclaredAssetLimitStep01Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_01.main.spend", mintDeclaredAssetLimitStep01Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_02.main.else", mintDeclaredAssetLimitStep02Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_02.main.spend", mintDeclaredAssetLimitStep02Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_03.main.else", mintDeclaredAssetLimitStep03Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_03.main.spend", mintDeclaredAssetLimitStep03Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_04.main.else", mintDeclaredAssetLimitStep04Script)
  , ("fraud_proofs/mint_declared_asset_limit/step_04.main.spend", mintDeclaredAssetLimitStep04Script)
  , ("fraud_proofs/mint_item_non_canonical/step_01.main.else", mintItemNonCanonicalStep01Script)
  , ("fraud_proofs/mint_item_non_canonical/step_01.main.spend", mintItemNonCanonicalStep01Script)
  , ("fraud_proofs/mint_item_non_canonical/step_02.main.else", mintItemNonCanonicalStep02Script)
  , ("fraud_proofs/mint_item_non_canonical/step_02.main.spend", mintItemNonCanonicalStep02Script)
  , ("fraud_proofs/mint_item_non_canonical/step_03.main.else", mintItemNonCanonicalStep03Script)
  , ("fraud_proofs/mint_item_non_canonical/step_03.main.spend", mintItemNonCanonicalStep03Script)
  , ("fraud_proofs/mint_item_non_canonical/step_04.main.else", mintItemNonCanonicalStep04Script)
  , ("fraud_proofs/mint_item_non_canonical/step_04.main.spend", mintItemNonCanonicalStep04Script)
  , ("fraud_proofs/input_set_uniqueness/step_01.main.else", inputSetUniquenessStep01Script)
  , ("fraud_proofs/input_set_uniqueness/step_01.main.spend", inputSetUniquenessStep01Script)
  , ("fraud_proofs/input_set_uniqueness/step_02.main.else", inputSetUniquenessStep02Script)
  , ("fraud_proofs/input_set_uniqueness/step_02.main.spend", inputSetUniquenessStep02Script)
  , ("fraud_proofs/input_set_uniqueness/step_03.main.else", inputSetUniquenessStep03Script)
  , ("fraud_proofs/input_set_uniqueness/step_03.main.spend", inputSetUniquenessStep03Script)
  , ("fraud_proofs/input_set_uniqueness/step_04.main.else", inputSetUniquenessStep04Script)
  , ("fraud_proofs/input_set_uniqueness/step_04.main.spend", inputSetUniquenessStep04Script)
  , ("fraud_proofs/network_id/step_01.main.else", networkIdStep01Script)
  , ("fraud_proofs/network_id/step_01.main.spend", networkIdStep01Script)
  , ("fraud_proofs/network_id/forced_step.main.else", networkIdForcedStepScript)
  , ("fraud_proofs/network_id/forced_step.main.spend", networkIdForcedStepScript)
  , ("fraud_proofs/network_id/forced_scan.main.else", networkIdForcedScanScript)
  , ("fraud_proofs/network_id/forced_scan.main.spend", networkIdForcedScanScript)
  , ("fraud_proofs/network_id/step_02.main.else", networkIdStep02Script)
  , ("fraud_proofs/network_id/step_02.main.spend", networkIdStep02Script)
  , ("fraud_proofs/no_input/step_01.main.else", inputExistenceStep01Script)
  , ("fraud_proofs/no_input/step_01.main.spend", inputExistenceStep01Script)
  , ("fraud_proofs/no_input/step_02.main.else", noInputStep02Script)
  , ("fraud_proofs/no_input/step_02.main.spend", noInputStep02Script)
  , ("fraud_proofs/no_input/step_03.main.else", inputExistenceStep03Script)
  , ("fraud_proofs/no_input/step_03.main.spend", inputExistenceStep03Script)
  , ("fraud_proofs/no_input/step_04.main.else", inputExistenceStep04Script)
  , ("fraud_proofs/no_input/step_04.main.spend", inputExistenceStep04Script)
  , ("fraud_proofs/no_reference_input/step_01.main.else", inputExistenceStep01Script)
  , ("fraud_proofs/no_reference_input/step_01.main.spend", inputExistenceStep01Script)
  , ("fraud_proofs/no_reference_input/step_02.main.else", noReferenceInputStep02Script)
  , ("fraud_proofs/no_reference_input/step_02.main.spend", noReferenceInputStep02Script)
  , ("fraud_proofs/no_reference_input/step_03.main.else", inputExistenceStep03Script)
  , ("fraud_proofs/no_reference_input/step_03.main.spend", inputExistenceStep03Script)
  , ("fraud_proofs/no_reference_input/step_04.main.else", inputExistenceStep04Script)
  , ("fraud_proofs/no_reference_input/step_04.main.spend", inputExistenceStep04Script)
  , ("fraud_proofs/observer_order_invalid/step_01.main.else", observerOrderInvalidStep01Script)
  , ("fraud_proofs/observer_order_invalid/step_01.main.spend", observerOrderInvalidStep01Script)
  , ("fraud_proofs/observer_order_invalid/step_02.main.else", observerOrderInvalidStep02Script)
  , ("fraud_proofs/observer_order_invalid/step_02.main.spend", observerOrderInvalidStep02Script)
  , ("fraud_proofs/observer_order_invalid/step_03.main.else", observerOrderInvalidStep03Script)
  , ("fraud_proofs/observer_order_invalid/step_03.main.spend", observerOrderInvalidStep03Script)
  , ("fraud_proofs/observer_order_invalid/step_04.main.else", observerOrderInvalidStep04Script)
  , ("fraud_proofs/observer_order_invalid/step_04.main.spend", observerOrderInvalidStep04Script)
  , ("fraud_proofs/direct_script_derivation/step_01.main.else", directScriptDerivationStep01Script)
  , ("fraud_proofs/direct_script_derivation/step_01.main.spend", directScriptDerivationStep01Script)
  , ("fraud_proofs/min_ada/step_01.main.else", minAdaStep01Script)
  , ("fraud_proofs/min_ada/step_01.main.spend", minAdaStep01Script)
  , ("fraud_proofs/min_ada/step_02.main.else", minAdaStep02Script)
  , ("fraud_proofs/min_ada/step_02.main.spend", minAdaStep02Script)
  , ("fraud_proofs/min_ada/step_02_yields.tx.else", minAdaStep02YieldTxScript)
  , ("fraud_proofs/min_ada/step_02_yields.tx.withdraw", minAdaStep02YieldTxScript)
  , ("fraud_proofs/min_ada/step_03.main.else", minAdaStep03Script)
  , ("fraud_proofs/min_ada/step_03.main.spend", minAdaStep03Script)
  , ("fraud_proofs/receive_purpose_language/family_entry.main.else", receivePurposeLanguageFamilyEntryScript)
  , ("fraud_proofs/receive_purpose_language/family_entry.main.spend", receivePurposeLanguageFamilyEntryScript)
  , ("fraud_proofs/receive_purpose_language/lookup.main.else", receivePurposeLanguageLookupScript)
  , ("fraud_proofs/receive_purpose_language/lookup.main.spend", receivePurposeLanguageLookupScript)
  , ("fraud_proofs/receive_purpose_language/terminal.main.else", receivePurposeLanguageTerminalScript)
  , ("fraud_proofs/receive_purpose_language/terminal.main.spend", receivePurposeLanguageTerminalScript)
  , ("fraud_proofs/script_integrity_hash_mismatch/step_01.main.else", directScriptDerivationStep01Script)
  , ("fraud_proofs/script_integrity_hash_mismatch/step_01.main.spend", directScriptDerivationStep01Script)
  , ("fraud_proofs/script_integrity_hash_mismatch/family_entry.main.else", scriptIntegrityHashMismatchFamilyEntryScript)
  , ("fraud_proofs/script_integrity_hash_mismatch/family_entry.main.spend", scriptIntegrityHashMismatchFamilyEntryScript)
  , ("fraud_proofs/script_integrity_hash_mismatch/terminal.main.else", scriptIntegrityHashMismatchTerminalScript)
  , ("fraud_proofs/script_integrity_hash_mismatch/terminal.main.spend", scriptIntegrityHashMismatchTerminalScript)
  , ("fraud_proofs/withdrawal_mistag/step_01.main.else", withdrawalMistagStep01Script)
  , ("fraud_proofs/withdrawal_mistag/step_01.main.spend", withdrawalMistagStep01Script)
  , ("fraud_proofs/withdrawal_mistag/step_02.main.else", withdrawalMistagStep02Script)
  , ("fraud_proofs/withdrawal_mistag/step_02.main.spend", withdrawalMistagStep02Script)
  , ("fraud_proofs/withdrawal_mistag/step_03.main.else", withdrawalMistagStep03Script)
  , ("fraud_proofs/withdrawal_mistag/step_03.main.spend", withdrawalMistagStep03Script)
  , ("fraud_proofs/withdrawal_mistag/step_04.main.else", withdrawalMistagStep04Script)
  , ("fraud_proofs/withdrawal_mistag/step_04.main.spend", withdrawalMistagStep04Script)
  , ("fraud_proofs/withdrawal_mistag/step_05.main.else", withdrawalMistagStep05Script)
  , ("fraud_proofs/withdrawal_mistag/step_05.main.spend", withdrawalMistagStep05Script)
  , ("fraud_proofs/withdrawn_input/step_03.main.else", withdrawnFinalizeScript)
  , ("fraud_proofs/withdrawn_input/step_03.main.spend", withdrawnFinalizeScript)
  , ("fraud_proofs/withdrawn_reference_input/step_01.main.else", withdrawnReferenceInputStep01Script)
  , ("fraud_proofs/withdrawn_reference_input/step_01.main.spend", withdrawnReferenceInputStep01Script)
  , ("fraud_proofs/withdrawn_reference_input/step_02.main.else", withdrawnReferenceInputStep02Script)
  , ("fraud_proofs/withdrawn_reference_input/step_02.main.spend", withdrawnReferenceInputStep02Script)
  , ("fraud_proofs/withdrawn_reference_input/step_03.main.else", withdrawnFinalizeScript)
  , ("fraud_proofs/withdrawn_reference_input/step_03.main.spend", withdrawnFinalizeScript)
  , ("fraud_proofs/witness_script_decoding/step_01.main.else", witnessScriptDecodingStep01Script)
  , ("fraud_proofs/witness_script_decoding/step_01.main.spend", witnessScriptDecodingStep01Script)
  , ("fraud_proofs/witness_script_decoding/step_02.main.else", witnessScriptDecodingStep02Script)
  , ("fraud_proofs/witness_script_decoding/step_02.main.spend", witnessScriptDecodingStep02Script)
  , ("fraud_proofs/witness_script_decoding/step_03.main.else", witnessScriptDecodingStep03Script)
  , ("fraud_proofs/witness_script_decoding/step_03.main.spend", witnessScriptDecodingStep03Script)
  , ("fraud_proofs/witness_script_decoding/step_04.main.else", witnessScriptDecodingStep04Script)
  , ("fraud_proofs/witness_script_decoding/step_04.main.spend", witnessScriptDecodingStep04Script)
  , ("fraud_proofs/output_reference_script_decoding/step_01.main.else", outputReferenceScriptDecodingStep01Script)
  , ("fraud_proofs/output_reference_script_decoding/step_01.main.spend", outputReferenceScriptDecodingStep01Script)
  , ("fraud_proofs/output_reference_script_decoding/step_02.main.else", outputReferenceScriptDecodingStep02Script)
  , ("fraud_proofs/output_reference_script_decoding/step_02.main.spend", outputReferenceScriptDecodingStep02Script)
  , ("fraud_proofs/output_reference_script_decoding/step_03.main.else", outputReferenceScriptDecodingStep03Script)
  , ("fraud_proofs/output_reference_script_decoding/step_03.main.spend", outputReferenceScriptDecodingStep03Script)
  , ("fraud_proofs/output_reference_script_decoding/step_04.main.else", outputReferenceScriptDecodingStep04Script)
  , ("fraud_proofs/output_reference_script_decoding/step_04.main.spend", outputReferenceScriptDecodingStep04Script)
  , ("fraud_proofs/output_reference_script_decoding/step_05.main.else", outputReferenceScriptDecodingStep05Script)
  , ("fraud_proofs/output_reference_script_decoding/step_05.main.spend", outputReferenceScriptDecodingStep05Script)
  , ("fraud_proofs/output_reference_script_decoding/step_06.main.else", outputReferenceScriptDecodingStep06Script)
  , ("fraud_proofs/output_reference_script_decoding/step_06.main.spend", outputReferenceScriptDecodingStep06Script)
  , ("fraud_proofs/native_script_decoding/step_01.main.else", nativeScriptDecodingStep01Script)
  , ("fraud_proofs/native_script_decoding/step_01.main.spend", nativeScriptDecodingStep01Script)
  , ("fraud_proofs/native_script_decoding/step_02.main.else", nativeScriptDecodingStep02Script)
  , ("fraud_proofs/native_script_decoding/step_02.main.spend", nativeScriptDecodingStep02Script)
  , ("fraud_proofs/native_script_decoding/step_03_open_subject.main.else", nativeScriptDecodingStep03OpenSubjectScript)
  , ("fraud_proofs/native_script_decoding/step_03_open_subject.main.spend", nativeScriptDecodingStep03OpenSubjectScript)
  , ("fraud_proofs/native_script_decoding/step_03_bind_descriptor.main.else", nativeScriptDecodingStep03BindDescriptorScript)
  , ("fraud_proofs/native_script_decoding/step_03_bind_descriptor.main.spend", nativeScriptDecodingStep03BindDescriptorScript)
  , ("fraud_proofs/native_script_decoding/step_03_advance_or_close.main.else", nativeScriptDecodingStep03AdvanceOrCloseScript)
  , ("fraud_proofs/native_script_decoding/step_03_advance_or_close.main.spend", nativeScriptDecodingStep03AdvanceOrCloseScript)
  , ("fraud_proofs/native_script_decoding/step_04.main.else", nativeScriptDecodingStep04Script)
  , ("fraud_proofs/native_script_decoding/step_04.main.spend", nativeScriptDecodingStep04Script)
  , ("fraud_proofs/native_script_invalid/step_01.main.else", nativeScriptInvalidStep01Script)
  , ("fraud_proofs/native_script_invalid/step_01.main.spend", nativeScriptInvalidStep01Script)
  , ("fraud_proofs/native_script_invalid/step_02.main.else", nativeScriptInvalidStep02Script)
  , ("fraud_proofs/native_script_invalid/step_02.main.spend", nativeScriptInvalidStep02Script)
  , ("fraud_proofs/native_script_invalid/step_03.main.else", nativeScriptInvalidStep03Script)
  , ("fraud_proofs/native_script_invalid/step_03.main.spend", nativeScriptInvalidStep03Script)
  , ("fraud_proofs/native_script_invalid/step_04.main.else", nativeScriptInvalidStep04Script)
  , ("fraud_proofs/native_script_invalid/step_04.main.spend", nativeScriptInvalidStep04Script)
  , ("fraud_proofs/native_script_invalid/step_05.main.else", nativeScriptInvalidStep05Script)
  , ("fraud_proofs/native_script_invalid/step_05.main.spend", nativeScriptInvalidStep05Script)
  , ("fraud_proofs/mint_authorization/step_01.main.else", mintAuthorizationStep01Script)
  , ("fraud_proofs/mint_authorization/step_01.main.spend", mintAuthorizationStep01Script)
  , ("fraud_proofs/mint_authorization/step_02.main.else", mintAuthorizationStep02Script)
  , ("fraud_proofs/mint_authorization/step_02.main.spend", mintAuthorizationStep02Script)
  , ("fraud_proofs/mint_authorization/step_03.main.else", mintAuthorizationStep03Script)
  , ("fraud_proofs/mint_authorization/step_03.main.spend", mintAuthorizationStep03Script)
  , ("fraud_proofs/mint_authorization/step_04.main.else", mintAuthorizationStep04Script)
  , ("fraud_proofs/mint_authorization/step_04.main.spend", mintAuthorizationStep04Script)
  , ("fraud_proofs/mint_authorization/evaluate.main.else", mintAuthorizationEvaluateScript)
  , ("fraud_proofs/mint_authorization/evaluate.main.spend", mintAuthorizationEvaluateScript)
  , ("fraud_proofs/mint_authorization/witness_scan.main.else", mintAuthorizationWitnessScanScript)
  , ("fraud_proofs/mint_authorization/witness_scan.main.spend", mintAuthorizationWitnessScanScript)
  , ("fraud_proofs/execution_native_script_invalid/family_entry.main.else", executionNativeScriptInvalidFamilyEntryScript)
  , ("fraud_proofs/execution_native_script_invalid/family_entry.main.spend", executionNativeScriptInvalidFamilyEntryScript)
  , ("fraud_proofs/execution_native_script_invalid/lookup.main.else", executionNativeScriptInvalidLookupScript)
  , ("fraud_proofs/execution_native_script_invalid/lookup.main.spend", executionNativeScriptInvalidLookupScript)
  , ("fraud_proofs/execution_native_script_invalid/signers.main.else", executionNativeScriptInvalidSignersScript)
  , ("fraud_proofs/execution_native_script_invalid/signers.main.spend", executionNativeScriptInvalidSignersScript)
  , ("fraud_proofs/execution_native_script_invalid/evaluate.main.else", executionNativeScriptInvalidEvaluateScript)
  , ("fraud_proofs/execution_native_script_invalid/evaluate.main.spend", executionNativeScriptInvalidEvaluateScript)
  , ("fraud_proofs/execution_native_script_invalid/spend_key.main.else", executionNativeScriptInvalidSpendKeyScript)
  , ("fraud_proofs/execution_native_script_invalid/spend_key.main.spend", executionNativeScriptInvalidSpendKeyScript)
  , ("fraud_proofs/execution_native_script_invalid/spend_rank.main.else", executionNativeScriptInvalidSpendRankScript)
  , ("fraud_proofs/execution_native_script_invalid/spend_rank.main.spend", executionNativeScriptInvalidSpendRankScript)
  , ("fraud_proofs/execution_native_script_invalid/terminal.main.else", executionNativeScriptInvalidTerminalScript)
  , ("fraud_proofs/execution_native_script_invalid/terminal.main.spend", executionNativeScriptInvalidTerminalScript)
  , ("fraud_proofs/value_not_preserved/step_01.main.else", valueNotPreservedStep01Script)
  , ("fraud_proofs/value_not_preserved/step_01.main.spend", valueNotPreservedStep01Script)
  , ("fraud_proofs/value_not_preserved/step_02.main.else", valueNotPreservedStep02Script)
  , ("fraud_proofs/value_not_preserved/step_02.main.spend", valueNotPreservedStep02Script)
  , ("fraud_proofs/value_not_preserved/step_03.main.else", valueNotPreservedStep03Script)
  , ("fraud_proofs/value_not_preserved/step_03.main.spend", valueNotPreservedStep03Script)
  , ("fraud_proofs/value_not_preserved/union_accepted_source.main.else", valueNotPreservedUnionAcceptedSourceScript)
  , ("fraud_proofs/value_not_preserved/union_accepted_source.main.spend", valueNotPreservedUnionAcceptedSourceScript)
  , ("fraud_proofs/value_not_preserved/union_forced_source.main.else", valueNotPreservedUnionForcedSourceScript)
  , ("fraud_proofs/value_not_preserved/union_forced_source.main.spend", valueNotPreservedUnionForcedSourceScript)
  , ("fraud_proofs/value_not_preserved/union_event.main.else", valueNotPreservedUnionEventScript)
  , ("fraud_proofs/value_not_preserved/union_event.main.spend", valueNotPreservedUnionEventScript)
  , ("fraud_proofs/value_not_preserved/union_pre_state.main.else", valueNotPreservedUnionPreStateScript)
  , ("fraud_proofs/value_not_preserved/union_pre_state.main.spend", valueNotPreservedUnionPreStateScript)
  , ("fraud_proofs/value_not_preserved/union_inputs.main.else", valueNotPreservedUnionInputsScript)
  , ("fraud_proofs/value_not_preserved/union_inputs.main.spend", valueNotPreservedUnionInputsScript)
  , ("fraud_proofs/value_not_preserved/union_input_value.main.else", valueNotPreservedUnionInputValueScript)
  , ("fraud_proofs/value_not_preserved/union_input_value.main.spend", valueNotPreservedUnionInputValueScript)
  , ("fraud_proofs/value_not_preserved/union_assets.main.else", valueNotPreservedUnionAssetsScript)
  , ("fraud_proofs/value_not_preserved/union_assets.main.spend", valueNotPreservedUnionAssetsScript)
  , ("fraud_proofs/value_not_preserved/union_field_grammar.main.else", valueNotPreservedUnionFieldGrammarScript)
  , ("fraud_proofs/value_not_preserved/union_field_grammar.main.spend", valueNotPreservedUnionFieldGrammarScript)
  , ("fraud_proofs/value_not_preserved/union_outputs.main.else", valueNotPreservedUnionOutputsScript)
  , ("fraud_proofs/value_not_preserved/union_outputs.main.spend", valueNotPreservedUnionOutputsScript)
  , ("fraud_proofs/value_not_preserved/union_output_scan.main.else", valueNotPreservedUnionOutputScanScript)
  , ("fraud_proofs/value_not_preserved/union_output_scan.main.spend", valueNotPreservedUnionOutputScanScript)
  , ("fraud_proofs/value_not_preserved/union_mint.main.else", valueNotPreservedUnionMintScript)
  , ("fraud_proofs/value_not_preserved/union_mint.main.spend", valueNotPreservedUnionMintScript)
  , ("fraud_proofs/value_not_preserved/union_update.main.else", valueNotPreservedUnionUpdateScript)
  , ("fraud_proofs/value_not_preserved/union_update.main.spend", valueNotPreservedUnionUpdateScript)
  , ("fraud_proofs/value_not_preserved/union_terminal.main.else", valueNotPreservedUnionTerminalScript)
  , ("fraud_proofs/value_not_preserved/union_terminal.main.spend", valueNotPreservedUnionTerminalScript)
  , ("fraud_proofs/transition_trace/control_v1.main.else", transitionTraceControlV1Script)
  , ("fraud_proofs/transition_trace/control_v1.main.spend", transitionTraceControlV1Script)
  , ("fraud_proofs/transition_trace/duplicate_v1.main.else", transitionTraceDuplicateV1Script)
  , ("fraud_proofs/transition_trace/duplicate_v1.main.spend", transitionTraceDuplicateV1Script)
  , ("fraud_proofs/transition_trace/source_v1.main.else", transitionTraceSourceV1Script)
  , ("fraud_proofs/transition_trace/source_v1.main.spend", transitionTraceSourceV1Script)
  , ("fraud_proofs/transition_trace/withdrawal_v1.main.else", transitionTraceWithdrawalV1Script)
  , ("fraud_proofs/transition_trace/withdrawal_v1.main.spend", transitionTraceWithdrawalV1Script)
  , ("fraud_proofs/transition_trace/forced_v1.main.else", transitionTraceForcedV1Script)
  , ("fraud_proofs/transition_trace/forced_v1.main.spend", transitionTraceForcedV1Script)
  , ("fraud_proofs/transition_trace/route_v1.main.else", transitionTraceRouteV1Script)
  , ("fraud_proofs/transition_trace/route_v1.main.spend", transitionTraceRouteV1Script)
  , ("fraud_proofs/transition_trace/accepted_transaction_v1.main.else", transitionTraceAcceptedTransactionV1Script)
  , ("fraud_proofs/transition_trace/accepted_transaction_v1.main.spend", transitionTraceAcceptedTransactionV1Script)
  , ("fraud_proofs/transition_trace/deposit_v1.main.else", transitionTraceDepositV1Script)
  , ("fraud_proofs/transition_trace/deposit_v1.main.spend", transitionTraceDepositV1Script)
  , ("fraud_proofs/transition_trace/l1_event_v1.main.else", transitionTraceL1EventV1Script)
  , ("fraud_proofs/transition_trace/l1_event_v1.main.spend", transitionTraceL1EventV1Script)
  , ("fraud_proofs/transition_trace/l1_event_yield.timing.else", transitionTraceL1EventYieldTimingScript)
  , ("fraud_proofs/transition_trace/l1_event_yield.timing.withdraw", transitionTraceL1EventYieldTimingScript)
  , ("fraud_proofs/transition_trace/l1_event_yield.forced_timing.else", transitionTraceL1EventYieldForcedTimingScript)
  , ("fraud_proofs/transition_trace/l1_event_yield.forced_timing.withdraw", transitionTraceL1EventYieldForcedTimingScript)
  , ("fraud_proofs/transition_trace/output_step.descriptor.else", transitionTraceOutputStepDescriptorScript)
  , ("fraud_proofs/transition_trace/output_step.descriptor.withdraw", transitionTraceOutputStepDescriptorScript)
  , ("fraud_proofs/transition_trace/output_step.summary.else", transitionTraceOutputStepSummaryScript)
  , ("fraud_proofs/transition_trace/output_step.summary.withdraw", transitionTraceOutputStepSummaryScript)
  , ("fraud_proofs/transition_trace/output_scan.scan_output.else", transitionTraceOutputScanScript)
  , ("fraud_proofs/transition_trace/output_scan.scan_output.withdraw", transitionTraceOutputScanScript)
  , ("fraud_proofs/transition_trace/output_value.value_output.else", transitionTraceOutputValueScript)
  , ("fraud_proofs/transition_trace/output_value.value_output.withdraw", transitionTraceOutputValueScript)
  , ("fraud_proofs/transition_trace/output_summaries.summaries.else", transitionTraceOutputSummariesScript)
  , ("fraud_proofs/transition_trace/output_summaries.summaries.withdraw", transitionTraceOutputSummariesScript)
  , ("fraud_proofs/transition_trace/output_assembly.assembly.else", transitionTraceOutputAssemblyScript)
  , ("fraud_proofs/transition_trace/output_assembly.assembly.withdraw", transitionTraceOutputAssemblyScript)
  , ("fraud_proofs/transition_trace/deposit_summaries.summaries.else", transitionTraceDepositSummariesScript)
  , ("fraud_proofs/transition_trace/deposit_summaries.summaries.withdraw", transitionTraceDepositSummariesScript)
  , ("fraud_proofs/transition_trace/deposit_value.value_output.else", transitionTraceDepositValueScript)
  , ("fraud_proofs/transition_trace/deposit_value.value_output.withdraw", transitionTraceDepositValueScript)
  , ("fraud_proofs/transition_trace/deposit_yields.projection.else", transitionTraceDepositYieldsProjectionScript)
  , ("fraud_proofs/transition_trace/deposit_yields.projection.withdraw", transitionTraceDepositYieldsProjectionScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_open.else", transitionTraceL2OpenScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_open.withdraw", transitionTraceL2OpenScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_delete.else", transitionTraceL2DeleteScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_delete.withdraw", transitionTraceL2DeleteScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_outputs.else", transitionTraceL2OutputsScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_outputs.withdraw", transitionTraceL2OutputsScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_output_step.else", transitionTraceL2OutputStepScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_output_step.withdraw", transitionTraceL2OutputStepScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.else", transitionTraceL2ReplayScript)
  , ("fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay.withdraw", transitionTraceL2ReplayScript)
  , ("hub_oracle.mint.else", hubOracleMintScript)
  , ("hub_oracle.mint.mint", hubOracleMintScript)
  , ("mpf_chunked_verify.verify.else", mpfChunkedVerifyScript)
  , ("mpf_chunked_verify.verify.withdraw", mpfChunkedVerifyScript)
  , ("operator_directory/active_operators.mint.else", activeOperatorsMintScript)
  , ("operator_directory/active_operators.mint.mint", activeOperatorsMintScript)
  , ("operator_directory/active_operators.spend.else", activeOperatorsSpendScript)
  , ("operator_directory/active_operators.spend.spend", activeOperatorsSpendScript)
  , ("operator_directory/registered_operators.mint.else", registeredOperatorsMintScript)
  , ("operator_directory/registered_operators.mint.mint", registeredOperatorsMintScript)
  , ("operator_directory/registered_operators.spend.else", operatorDirectorySpendScript)
  , ("operator_directory/registered_operators.spend.spend", operatorDirectorySpendScript)
  , ("operator_directory/retired_operators.mint.else", retiredOperatorsMintScript)
  , ("operator_directory/retired_operators.mint.mint", retiredOperatorsMintScript)
  , ("operator_directory/retired_operators.spend.else", operatorDirectorySpendScript)
  , ("operator_directory/retired_operators.spend.spend", operatorDirectorySpendScript)
  , ("pexcludes.exclusion.else", pexcludesScript)
  , ("pexcludes.exclusion.withdraw", pexcludesScript)
  , ("phas.membership.else", phasScript)
  , ("phas.membership.withdraw", phasScript)
  , ("protocol_params.protocol_params.else", protocolParamsScript)
  , ("protocol_params.protocol_params.mint", protocolParamsScript)
  , ("protocol_params.protocol_params.spend", protocolParamsScript)
  , ("protocol_params_updater.multisig.else", protocolParamsMultisigUpdaterScript)
  , ("protocol_params_updater.multisig.withdraw", protocolParamsMultisigUpdaterScript)
  , ("reserve.spend.else", reserveSpendScript)
  , ("reserve.spend.spend", reserveSpendScript)
  , ("reserve.withdraw.else", reserveObserverScript)
  , ("reserve.withdraw.publish", reserveObserverScript)
  , ("reserve.withdraw.withdraw", reserveObserverScript)
  , ("scheduler.mint.else", schedulerMintScript)
  , ("scheduler.mint.mint", schedulerMintScript)
  , ("scheduler.spend.else", schedulerSpendScript)
  , ("scheduler.spend.spend", schedulerSpendScript)
  , ("script_decode_v1.script_decode_bytes_v1.else", scriptDecodeBytesScript)
  , ("script_decode_v1.script_decode_bytes_v1.withdraw", scriptDecodeBytesScript)
  , ("script_decode_v1.script_decode_data_v1.else", scriptDecodeDataScript)
  , ("script_decode_v1.script_decode_data_v1.withdraw", scriptDecodeDataScript)
  , ("script_decode_v1.script_decode_fold_v1.else", scriptDecodeFoldScript)
  , ("script_decode_v1.script_decode_fold_v1.withdraw", scriptDecodeFoldScript)
  , ("script_decode_v1.script_decode_list_v1.else", scriptDecodeListScript)
  , ("script_decode_v1.script_decode_list_v1.withdraw", scriptDecodeListScript)
  , ("script_decode_v1.script_decode_term_v1.else", scriptDecodeTermScript)
  , ("script_decode_v1.script_decode_term_v1.withdraw", scriptDecodeTermScript)
  , ("script_decode_v1.script_decode_value_v1.else", scriptDecodeValueScript)
  , ("script_decode_v1.script_decode_value_v1.withdraw", scriptDecodeValueScript)
  , ("script_decode_v1.script_decode_v1.else", scriptDecodeScript)
  , ("script_decode_v1.script_decode_v1.mint", scriptDecodeScript)
  , ("script_decode_v1.script_decode_v1.spend", scriptDecodeScript)
  , ("state_queue.mint.else", stateQueueMintScript)
  , ("state_queue.mint.mint", stateQueueMintScript)
  , ("state_queue.spend.else", stateQueueSpendScript)
  , ("state_queue.spend.spend", stateQueueSpendScript)
  , ("state_queue_yields.commit.else", commitYieldScript)
  , ("state_queue_yields.commit.withdraw", commitYieldScript)
  , ("state_queue_yields.merge.else", mergeYieldScript)
  , ("state_queue_yields.merge.withdraw", mergeYieldScript)
  , ("state_queue_yields.remove_fraudulent.else", fraudulentYieldScript)
  , ("state_queue_yields.remove_fraudulent.withdraw", fraudulentYieldScript)
  , ("state_queue_yields.remove_unavailable.else", unavailableYieldScript)
  , ("state_queue_yields.remove_unavailable.withdraw", unavailableYieldScript)
  , ("user_events/history.history.else", historyScript)
  , ("user_events/history.history.mint", historyScript)
  , ("user_events/history.history.publish", historyScript)
  , ("user_events/history.history.spend", historyScript)
  , ("user_events/history.history.withdraw", historyScript)
  , ("user_events/history_data.retention.else", historyDataRetentionScript)
  , ("user_events/history_data.retention.spend", historyDataRetentionScript)
  , ("user_events/history_retirement.retirement_observer.else", historyRetirementObserverScript)
  , ("user_events/history_retirement.retirement_observer.withdraw", historyRetirementObserverScript)
  , ("user_events/tx_order_v1.mint.else", txOrderMintScript)
  , ("user_events/tx_order_v1.mint.mint", txOrderMintScript)
  , ("user_events/tx_order_v1.spend.else", txOrderSpendScript)
  , ("user_events/tx_order_v1.spend.spend", txOrderSpendScript)
  , ("user_events/witness.main.else", witnessScript)
  , ("user_events/witness.main.publish", witnessScript)
  ]
    <> concat
      [ [(title <> ".spend", finalizer), (title <> ".else", finalizer)]
      | Finalizer title term <- finalizers
      , let finalizer = compiled term
      ]
  where
    activeOperatorsMintScript = compiled (activeOperatorsMint env)
    activeOperatorsSpendScript = compiled (activeOperatorsSpend env)
    alwaysFailsScript = compiled alwaysFails
    availabilityChallengeScript = compiled (availabilityChallenge env)
    fieldGrammarCertificateScript = compiled fieldGrammarCertificate
    fieldPreimageCertificateScript = compiled fieldPreimageCertificate
    canonicalDecodabilityStep01Script = compiled (canonicalDecodabilityStep01 env)
    committedFieldShapeStep01Script = compiled (committedFieldShapeStep01 env)
    daHashPreimageStep01Script = compiled (daHashPreimageStep01 env)
    executionSourceScriptDecodingTerminalScript = compiled executionSourceScriptDecodingTerminal
    invalidRangeStep01Script = compiled (invalidRangeStep01 env)
    invalidRangeStep02Script = compiled invalidRangeStep02
    invalidSignatureStep01Script = compiled (invalidSignatureStep01 env)
    invalidSignatureStep02Script = compiled invalidSignatureStep02
    minFeeStep01Script = compiled (minFeeStep01 env)
    minFeeStep02Script = compiled minFeeStep02
    observersForbiddenStep01Script = compiled (observersForbiddenStep01 env)
    observersForbiddenStep02Script = compiled observersForbiddenStep02
    protectedOutputSignerMissingStep01Script = compiled (protectedOutputSignerMissingStep01 env)
    protectedOutputSignerMissingStep02Script = compiled protectedOutputSignerMissingStep02
    signerWitnessScanScript = compiled signerWitnessScan
    signerWitnessScanTerminalScript = compiled signerWitnessScanTerminal
    zeroInputStep01Script = compiled (zeroInputStep01 env)
    zeroInputStep02Script = compiled zeroInputStep02
    mpfChunkedProofChallengeScript = compiled mpfChunkedProofChallenge
    spendInputSignerMissingStep01Script = compiled (spendInputSignerMissingStep01 env)
    spendInputSignerMissingStep01PreStateScript = compiled spendInputSignerMissingStep01PreState
    spendInputSignerMissingStep02Script = compiled (spendInputSignerMissingStep02 env)
    transactionOutputNonCanonicalStep01Script = compiled (transactionOutputNonCanonicalStep01 env)
    transactionOutputNonCanonicalStep02Script = compiled transactionOutputNonCanonicalStep02
    transactionOutputNonCanonicalStep03Script = compiled transactionOutputNonCanonicalStep03
    transactionOutputNonCanonicalStep03DatumScript = compiled transactionOutputNonCanonicalStep03Datum
    transactionOutputNonCanonicalStep04Script = compiled transactionOutputNonCanonicalStep04
    fieldItemWidthIllegalStep01Script = compiled (fieldItemWidthIllegalStep01 env)
    fieldItemWidthIllegalStep02Script = compiled fieldItemWidthIllegalStep02
    fieldItemWidthIllegalStep03Script = compiled fieldItemWidthIllegalStep03
    fieldPreimageLengthMismatchStep01Script = compiled (fieldPreimageLengthMismatchStep01 env)
    fieldPreimageLengthMismatchStep02AcceptedScript = compiled fieldPreimageLengthMismatchStep02Accepted
    fieldPreimageLengthMismatchStep02ForcedScript = compiled fieldPreimageLengthMismatchStep02Forced
    fieldPreimageLengthMismatchStep03Script = compiled fieldPreimageLengthMismatchStep03
    observerOrderInvalidStep01Script = compiled (observerOrderInvalidStep01 env)
    observerOrderInvalidStep02Script = compiled observerOrderInvalidStep02
    observerOrderInvalidStep03Script = compiled observerOrderInvalidStep03
    observerOrderInvalidStep04Script = compiled observerOrderInvalidStep04
    mintDeclaredAssetLimitStep04Script = compiled mintDeclaredAssetLimitStep04
    directScriptDerivationStep01Script = compiled (directScriptDerivationStep01 env)
    minAdaStep01Script = compiled (minAdaStep01 env)
    minAdaStep02Script = compiled minAdaStep02
    minAdaStep02YieldTxScript = compiled minAdaStep02YieldTx
    minAdaStep03Script = compiled (minAdaStep03 env)
    mintDeclaredAssetLimitStep01Script = compiled (mintDeclaredAssetLimitStep01 env)
    mintDeclaredAssetLimitStep02Script = compiled mintDeclaredAssetLimitStep02
    mintDeclaredAssetLimitStep03Script = compiled mintDeclaredAssetLimitStep03
    mintItemNonCanonicalStep01Script = compiled (mintItemNonCanonicalStep01 env)
    mintItemNonCanonicalStep02Script = compiled mintItemNonCanonicalStep02
    mintItemNonCanonicalStep03Script = compiled mintItemNonCanonicalStep03
    mintItemNonCanonicalStep04Script = compiled mintItemNonCanonicalStep04
    inputExistenceStep01Script = compiled (inputExistenceStep01 env)
    noInputStep02Script = compiled (inputExistenceStep02 env spendInputsFieldIndex)
    noReferenceInputStep02Script = compiled (inputExistenceStep02 env referenceInputsFieldIndex)
    inputExistenceStep03Script = compiled (inputExistenceStep03 env)
    inputExistenceStep04Script = compiled (inputExistenceStep04 env)
    inputSetUniquenessStep01Script = compiled (inputSetUniquenessStep01 env)
    inputSetUniquenessStep02Script = compiled inputSetUniquenessStep02
    inputSetUniquenessStep03Script = compiled inputSetUniquenessStep03
    inputSetUniquenessStep04Script = compiled inputSetUniquenessStep04
    networkIdStep01Script = compiled (networkIdStep01 env)
    networkIdForcedStepScript = compiled (networkIdForcedStep env)
    networkIdForcedScanScript = compiled (networkIdForcedScan env)
    networkIdStep02Script = compiled (networkIdStep02 env)
    receivePurposeLanguageFamilyEntryScript = compiled receivePurposeLanguageFamilyEntry
    receivePurposeLanguageLookupScript = compiled receivePurposeLanguageLookup
    receivePurposeLanguageTerminalScript = compiled receivePurposeLanguageTerminal
    scriptIntegrityHashMismatchFamilyEntryScript = compiled scriptIntegrityHashMismatchFamilyEntry
    scriptIntegrityHashMismatchTerminalScript = compiled scriptIntegrityHashMismatchTerminal
    withdrawalMistagStep01Script = compiled withdrawalMistagStep01
    withdrawalMistagStep02Script = compiled withdrawalMistagStep02
    withdrawalMistagStep03Script = compiled withdrawalMistagStep03
    withdrawalMistagStep04Script = compiled (withdrawalMistagStep04 env)
    withdrawalMistagStep05Script = compiled withdrawalMistagStep05
    claimTerminalScript = compiled claimTerminal
    missingSignatureStep01Script = compiled (missingSignatureStep01 env)
    missingSignatureStep02Script = compiled missingSignatureStep02
    missingSignatureStep04Script = compiled missingSignatureStep04
    missingSignatureForcedStepScript = compiled missingSignatureForcedStep
    missingSignatureForcedSignerScript = compiled missingSignatureForcedSigner
    missingSignatureForcedWitnessScript = compiled missingSignatureForcedWitness
    scriptIntegrityHashMissingStep01Script = compiled (scriptIntegrityHashMissingStep01 env)
    scriptIntegrityHashMissingStep02Script = compiled scriptIntegrityHashMissingStep02
    scriptIntegrityHashMissingStep03Script = compiled scriptIntegrityHashMissingStep03
    scriptIntegrityHashMissingScriptGrammarScript = compiled scriptIntegrityHashMissingScriptGrammar
    scriptIntegrityHashMissingScriptScanScript = compiled scriptIntegrityHashMissingScriptScan
    scriptIntegrityHashMissingRedeemerGrammarScript = compiled scriptIntegrityHashMissingRedeemerGrammar
    scriptIntegrityHashMissingStep04Script = compiled scriptIntegrityHashMissingStep04
    daalFamilyEntryScript = compiled daalFamilyEntry
    daalInputRankScript = compiled daalInputRank
    daalInputsScript = compiled daalInputs
    daalInputsResolveScript = compiled daalInputsResolve
    daalMintScript = compiled daalMint
    daalMintGrammarScript = compiled daalMintGrammar
    daalOutputsScript = compiled daalOutputs
    daalOutputsGrammarScript = compiled daalOutputsGrammar
    daalTerminalScript = compiled daalTerminal
    resolvedOutputNonCanonicalStep01Script = compiled (resolvedOutputNonCanonicalStep01 env)
    resolvedOutputNonCanonicalStep01PreStateScript = compiled resolvedOutputNonCanonicalStep01PreState
    resolvedOutputNonCanonicalStep02Script = compiled resolvedOutputNonCanonicalStep02
    resolvedOutputNonCanonicalStep03Script = compiled (resolvedOutputNonCanonicalStep03 env)
    resolvedOutputNonCanonicalStep04Script = compiled resolvedOutputNonCanonicalStep04
    resolvedOutputNonCanonicalStep04DatumScript = compiled resolvedOutputNonCanonicalStep04Datum
    resolvedOutputNonCanonicalStep05Script = compiled resolvedOutputNonCanonicalStep05
    missingRedeemerFamilyEntryScript = compiled missingRedeemerFamilyEntry
    missingRedeemerStep02Script = compiled missingRedeemerStep02
    missingRedeemerStep03Script = compiled missingRedeemerStep03
    missingRedeemerStep04Script = compiled missingRedeemerStep04
    dsdBindEventScript = compiled (dsdBindEvent env)
    dsdBindPreStateScript = compiled (dsdBindPreState env)
    dsdPurposeSelectScript = compiled dsdPurposeSelect
    dsdSpendSelectScript = compiled (dsdSpendSelect env)
    dsdSpendScanScript = compiled dsdSpendScan
    dsdMintGrammarScript = compiled dsdMintGrammar
    dsdMintScanScript = compiled dsdMintScan
    dsdReceiveStartScript = compiled dsdReceiveStart
    dsdReceiveGrammarScript = compiled dsdReceiveGrammar
    dsdReceiveOutputsScript = compiled dsdReceiveOutputs
    dsdReceiveFinishScript = compiled dsdReceiveFinish
    dsdReceiveDeclarationScript = compiled dsdReceiveDeclaration
    dsdAllPurposesMintScript = compiled dsdAllPurposesMint
    dsdAllPurposesMintGrammarScript = compiled dsdAllPurposesMintGrammar
    dsdAllPurposesObserveScript = compiled dsdAllPurposesObserve
    dsdAllPurposesObserveOpenScript = compiled dsdAllPurposesObserveOpen
    dsdAllPurposesReceiveScript = compiled dsdAllPurposesReceive
    dsdAllPurposesReceiveGrammarScript = compiled dsdAllPurposesReceiveGrammar
    dsdAllPurposesSpendScript = compiled dsdAllPurposesSpend
    dsdAllPurposesSpendResolveScript = compiled dsdAllPurposesSpendResolve
    vtAwardV1Script = compiled vtAwardV1
    vtBoundaryV1Script = compiled (vtBoundaryV1 env)
    vtCaseConfigV1Script = compiled vtCaseConfigV1
    vtCaseV1Script = compiled (vtCaseV1 env)
    vtDisputeBondV1Script = compiled disputeBondValidator
    vtDisputeV1Script = compiled (vtDisputeV1 env)
    vtGameV1Script = compiled (vtGameV1 env)
    vtSourceV1Script = compiled (vtSourceV1 env)
    vtThreadExpiryV1Script = compiled (threadExpiryValidator env)
    vtTimeoutV1Script = compiled vtTimeoutV1
    vtCanonicalDecodeV1Script = compiled (vtCanonicalDecodeV1 env)
    vtCanonicalDecodeEmptySemanticV1Script = compiled (vtCanonicalDecodeEmptySemanticV1 env)
    vtCanonicalDecodeItemSemanticV1Script = compiled (vtCanonicalDecodeItemSemanticV1 env)
    vtCanonicalDecodeItemSourceV1Script = compiled (vtCanonicalDecodeItemSourceV1 env)
    vtCanonicalDecodeItemObserveV1Script = compiled (vtCanonicalDecodeItemObserveV1 env)
    vtCanonicalDecodeItemProofV1Script = compiled (vtCanonicalDecodeItemProofV1 env)
    vtCanonicalDecodeItemSettlementV1Script = compiled (vtCanonicalDecodeItemSettlementV1 env)
    vtCekCoreArmCaseConstantScript = compiled (vtCekCoreArmCaseConstant env)
    vtCekCoreArmComputeScript = compiled (vtCekCoreArmCompute env)
    vtCekCoreArmMachineScript = compiled (vtCekCoreArmMachine env)
    vtCekCoreArmMapConversionScript = compiled (vtCekCoreArmMapConversion env)
    vtCekCoreSemanticFailureMaterialScript = compiled (vtCekCoreSemanticFailureMaterial env)
    vtCekCoreSemanticChooseScript = compiled (vtCekCoreSemanticChoose env)
    vtCekCoreSemanticDataConstructScript = compiled (vtCekCoreSemanticDataConstruct env)
    vtCekCoreSemanticDataMiscScript = compiled (vtCekCoreSemanticDataMisc env)
    vtCekCoreSemanticDataScalarScript = compiled (vtCekCoreSemanticDataScalar env)
    vtCekCoreSemanticListConstructScript = compiled (vtCekCoreSemanticListConstruct env)
    vtCekCoreSemanticListSelectScript = compiled (vtCekCoreSemanticListSelect env)
    vtCekCoreSemanticPairScript = compiled (vtCekCoreSemanticPair env)
    vtCekCoreSemanticResultScript = compiled (vtCekCoreSemanticResult env)
    vtCekCoreSemanticFailureRootsScript = compiled (vtCekCoreSemanticFailureRoots env)
    vtCekCoreSemanticSerialiseLoopScript = compiled (vtCekCoreSemanticSerialiseLoop env)
    vtCekCoreStagedBytesScript = compiled (vtCekCoreStagedBytes env)
    vtCekCoreStagedConversionScript = compiled (vtCekCoreStagedConversion env)
    vtCekCoreStagedFailureScript = compiled (vtCekCoreStagedFailure env)
    vtCekCoreStagedIntegerScript = compiled (vtCekCoreStagedInteger env)
    vtCekCoreStagedProductScript = compiled (vtCekCoreStagedProduct env)
    vtCekCoreStagedWriteBitsLoopScript = compiled (vtCekCoreStagedWriteBitsLoop env)
    vtCekCoreStagedMsmLoopScript = compiled (vtCekCoreStagedMsmLoop env)
    vtCekCoreStagedPv11SeqLoopScript = compiled (vtCekCoreStagedPv11SeqLoop env)
    vtCekCoreStagedPv11ValueCoinLoopScript = compiled (vtCekCoreStagedPv11ValueCoinLoop env)
    vtCekCoreStagedPv11ValueMapLoopScript = compiled (vtCekCoreStagedPv11ValueMapLoop env)
    vtCekCoreStagedExpModGcdScript = compiled (vtCekCoreStagedExpModGcd env)
    vtCekCoreSemanticMemoryLoopScript = compiled (vtCekCoreSemanticMemoryLoop env)
    vtCekCoreBlsBudgetScript = compiled (vtCekCoreBlsBudget env)
    vtCekCoreBlsRootsScript = compiled (vtCekCoreBlsRoots env)
    vtCekCoreBlsFinalScript = compiled (vtCekCoreBlsFinal env)
    vtCekCoreStagedBlsFinalLoopScript = compiled (vtCekCoreStagedBlsFinalLoop env)
    vtCekCoreMapStartRootsScript = compiled (vtCekCoreMapStartRoots env)
    vtCekCoreMapStartBudgetScript = compiled (vtCekCoreMapStartBudget env)
    vtCekCoreMapStartNodesScript = compiled (vtCekCoreMapStartNodes env)
    vtCekCoreTypeFailureRootsScript = compiled (vtCekCoreTypeFailureRoots env)
    vtCekCoreTypeFailureKindsScript = compiled (vtCekCoreTypeFailureKinds env)
    vtCekCoreDirectScalarScript = compiled (vtCekCoreDirectScalar env)
    vtCekCoreDirectStructuredScript = compiled (vtCekCoreDirectStructured env)
    vtCekCoreFailureKnownScript = compiled (vtCekCoreFailureKnown env)
    vtCekCoreFailureBlsUncompressScript = compiled (vtCekCoreFailureBlsUncompress env)
    vtCekCoreFailureBudgetScript = compiled (vtCekCoreFailureBudget env)
    vtCekCorePv11BudgetScript = compiled (vtCekCorePv11Budget env)
    vtCekCorePv11SemanticsScript = compiled (vtCekCorePv11Semantics env)
    vtCekCoreBuiltinRootsScript = compiled (vtCekCoreBuiltinRoots env)
    vtCekCoreBuiltinBudgetScript = compiled (vtCekCoreBuiltinBudget env)
    vtInputSetsV1Script = compiled (vtInputSetsV1 env)
    vtInputSetsEmptySemanticV1Script = compiled (vtInputSetsEmptySemanticV1 env)
    vtInputSetsItemSemanticV1Script = compiled (vtInputSetsItemSemanticV1 env)
    vtSignaturesV1Script = compiled (vtSignaturesV1 env)
    vtSignaturesAddressItemSemanticV1Script = compiled (vtSignaturesAddressItemSemanticV1 env)
    vtSignaturesAdvanceSemanticV1Script = compiled (vtSignaturesAdvanceSemanticV1 env)
    vtSignaturesHandoffSemanticV1Script = compiled (vtSignaturesHandoffSemanticV1 env)
    vtSignaturesRequiredItemSemanticV1Script = compiled (vtSignaturesRequiredItemSemanticV1 env)
    vtPhaseAScriptPreconditionsV1Script = compiled (vtPhaseAScriptPreconditionsV1 env)
    vtPhaseAScriptPreconditionsItemSemanticV1Script = compiled (vtPhaseAScriptPreconditionsItemSemanticV1 env)
    vtPhaseAScriptPreconditionsSemanticV1Script = compiled (vtPhaseAScriptPreconditionsSemanticV1 env)
    vtValueAndMintAssetFoldYieldScript = compiled vtValueAndMintAssetFoldYield
    vtValueAndMintBeginSemanticV1Script = compiled (vtValueAndMintBeginSemanticV1 env)
    vtValueAndMintFinalizeSemanticV1Script = compiled (vtValueAndMintFinalizeSemanticV1 env)
    vtValueAndMintMintAssetSemanticV1Script = compiled (vtValueAndMintMintAssetSemanticV1 env)
    vtValueAndMintMintFinishSemanticV1Script = compiled (vtValueAndMintMintFinishSemanticV1 env)
    vtValueAndMintOutputAssetSemanticV1Script = compiled (vtValueAndMintOutputAssetSemanticV1 env)
    vtValueAndMintOutputDescriptorSemanticV1Script = compiled (vtValueAndMintOutputDescriptorSemanticV1 env)
    vtValueAndMintOutputFinishSemanticV1Script = compiled (vtValueAndMintOutputFinishSemanticV1 env)
    vtValueAndMintReplayAssetSemanticV1Script = compiled (vtValueAndMintReplayAssetSemanticV1 env)
    vtValueAndMintReplayBeginSemanticV1Script = compiled (vtValueAndMintReplayBeginSemanticV1 env)
    vtValueAndMintReplayFinishSemanticV1Script = compiled (vtValueAndMintReplayFinishSemanticV1 env)
    vtValueAndMintReplayInputSemanticV1Script = compiled (vtValueAndMintReplayInputSemanticV1 env)
    vtValueAndMintV1Script = compiled (vtValueAndMintV1 env)
    vtSsS1RedeemerFoldMapExecutorV1Script = compiled (vtSsS1RedeemerFoldMapExecutorV1 env)
    vtSsS1RedeemerFinalizeFrameExecutorV1Script = compiled (vtSsS1RedeemerFinalizeFrameExecutorV1 env)
    vtSsS1RedeemerOpenHeaderExecutorScript = compiled (vtSsS1RedeemerOpenHeaderExecutor env)
    vtSsS1RedeemerOpenTailExecutorScript = compiled (vtSsS1RedeemerOpenTailExecutor env)
    vtSsS1RedeemerHeadScalarExecutorScript = compiled (vtSsS1RedeemerHeadScalarExecutor env)
    vtSsS1RedeemerHeadSequenceExecutorScript = compiled (vtSsS1RedeemerHeadSequenceExecutor env)
    vtSsS1RedeemerHeadMapExecutorScript = compiled (vtSsS1RedeemerHeadMapExecutor env)
    vtSsS1RedeemerHeadLargeConstructorExecutorScript = compiled (vtSsS1RedeemerHeadLargeConstructorExecutor env)
    vtSsS1RedeemerAttachIntegerExecutorScript = compiled (vtSsS1RedeemerAttachIntegerExecutor env)
    vtSsS1RedeemerAttachBytesExecutorScript = compiled (vtSsS1RedeemerAttachBytesExecutor env)
    vtSsS1RedeemerFoldListExecutorScript = compiled (vtSsS1RedeemerFoldListExecutor env)
    vtSsS1RedeemerAdvanceIntegerExecutorScript = compiled (vtSsS1RedeemerAdvanceIntegerExecutor env)
    vtSsS1RedeemerAdvanceBytesExecutorScript = compiled (vtSsS1RedeemerAdvanceBytesExecutor env)
    vtSsS1RedeemerAdvanceLargeConstructorExecutorScript = compiled (vtSsS1RedeemerAdvanceLargeConstructorExecutor env)
    vtSsS1RedeemerAdvanceLargeFieldsExecutorScript = compiled (vtSsS1RedeemerAdvanceLargeFieldsExecutor env)
    vtSsS1RedeemerCloseExecutorScript = compiled (vtSsS1RedeemerCloseExecutor env)
    vtSsS1RedeemerFinishDataExecutorScript = compiled (vtSsS1RedeemerFinishDataExecutor env)
    vtSsS1RedeemerInvalidHeaderExecutorScript = compiled (vtSsS1RedeemerInvalidHeaderExecutor env)
    vtSsS1RedeemerInvalidTailExecutorScript = compiled (vtSsS1RedeemerInvalidTailExecutor env)
    vtSsS1RedeemerInvalidDataExecutorScript = compiled (vtSsS1RedeemerInvalidDataExecutor env)
    vtSsS1RedeemerInvalidScalarDataExecutorScript = compiled (vtSsS1RedeemerInvalidScalarDataExecutor env)
    vtSsS1RedeemerCekEnvelopeScript = compiled (vtSsS1RedeemerCekEnvelope env)
    vtSsS1RedeemerCekSettlementScript = compiled (vtSsS1RedeemerCekSettlement env)
    vtSsS1RedeemerEnvelopeV1Script = compiled (vtSsS1RedeemerEnvelopeV1 env)
    vtSsS1RedeemerExecutionSettlementV1Script = compiled (vtSsS1RedeemerExecutionSettlementV1 env)
    vtSsS1RedeemerOuterNormalizerV1Script = compiled (vtSsS1RedeemerOuterNormalizerV1 env)
    vtSsS1RedeemerSourceAuthenticatorScript = compiled (vtSsS1RedeemerSourceAuthenticator env)
    vtSsS1RedeemerTraversalNormalizerV1Script = compiled (vtSsS1RedeemerTraversalNormalizerV1 env)
    vtSsStageZeroBeginSemanticV1Script = compiled (vtSsStageZeroBeginSemanticV1 env)
    vtSsStageZeroFinishSemanticV1Script = compiled (vtSsStageZeroFinishSemanticV1 env)
    vtSsStageZeroHashAdvanceSemanticV1Script = compiled (vtSsStageZeroHashAdvanceSemanticV1 env)
    vtSsStageZeroHashBlockSemanticV1Script = compiled (vtSsStageZeroHashBlockSemanticV1 env)
    vtSsStageZeroHashTerminalSemanticV1Script = compiled (vtSsStageZeroHashTerminalSemanticV1 env)
    vtSsStageOneFinishSemanticV1Script = compiled (vtSsStageOneFinishSemanticV1 env)
    vtSsStageOneRedeemerSemanticV1Script = compiled (vtSsStageOneRedeemerSemanticV1 env)
    vtSsMidStageTwoAdvanceScript = compiled vtSsMidStageTwoAdvance
    vtSsMidStageThreeReplayScript = compiled vtSsMidStageThreeReplay
    vtSsMidStageThreeFinishScript = compiled vtSsMidStageThreeFinish
    vtSsMidStageFourBeginScript = compiled vtSsMidStageFourBegin
    vtSsMidStageFourFinishScript = compiled vtSsMidStageFourFinish
    vtSsMidStageSixBeginPolicyScript = compiled vtSsMidStageSixBeginPolicy
    vtSsMidStageSixFoldAssetScript = compiled vtSsMidStageSixFoldAsset
    vtSsMidStageSixFinishScript = compiled vtSsMidStageSixFinish
    vtScriptSourcesV1Script = compiled (vtScriptSourcesV1 env)
    vtSsNonOutputSemanticV1Script = compiled (vtSsNonOutputSemanticV1 env)
    vtSsOutputProofBeginSemanticV1Script = compiled (vtSsOutputProofBeginSemanticV1 env)
    vtSsOutputProofStepSemanticV1Script = compiled (vtSsOutputProofStepSemanticV1 env)
    vtSsOutputProofFinalizeSemanticV1Script = compiled (vtSsOutputProofFinalizeSemanticV1 env)
    vtSsOutputProofFinishSemanticV1Script = compiled (vtSsOutputProofFinishSemanticV1 env)
    vtSsStageSevenFinishSemanticV1Script = compiled (vtSsStageSevenFinishSemanticV1 env)
    vtSsStageSevenReceiveSemanticV1Script = compiled (vtSsStageSevenReceiveSemanticV1 env)
    vtSsStageSevenObserverSemanticV1Script = compiled (vtSsStageSevenObserverSemanticV1 env)
    vtSsStageSevenObserverBoundYieldV1Script = compiled vtSsStageSevenObserverBoundYieldV1
    vtSsStageSevenObserverItemYieldV1Script = compiled vtSsStageSevenObserverItemYieldV1
    vtSsStageEightFinishSemanticV1Script = compiled (vtSsStageEightFinishSemanticV1 env)
    vtSsStageEightPurposeSemanticV1Script = compiled (vtSsStageEightPurposeSemanticV1 env)
    vtSsStageNineNativeMatchSemanticV1Script = compiled (vtSsStageNineNativeMatchSemanticV1 env)
    vtSsStageNineEffectfulMatchSemanticV1Script = compiled (vtSsStageNineEffectfulMatchSemanticV1 env)
    vtSsStageNineMismatchSemanticV1Script = compiled (vtSsStageNineMismatchSemanticV1 env)
    vtSsStageNineMissingSemanticV1Script = compiled (vtSsStageNineMissingSemanticV1 env)
    vtSsStageTenMatchSemanticV1Script = compiled (vtSsStageTenMatchSemanticV1 env)
    vtSsStageTenMismatchSemanticV1Script = compiled (vtSsStageTenMismatchSemanticV1 env)
    vtSsStageTenMissingSemanticV1Script = compiled (vtSsStageTenMissingSemanticV1 env)
    vtSsStageElevenFinishSemanticV1Script = compiled (vtSsStageElevenFinishSemanticV1 env)
    vtSsStageElevenSourceSemanticV1Script = compiled (vtSsStageElevenSourceSemanticV1 env)
    vtSsStageTwelveFinishSemanticV1Script = compiled (vtSsStageTwelveFinishSemanticV1 env)
    vtSsStageTwelveRedeemerSemanticV1Script = compiled (vtSsStageTwelveRedeemerSemanticV1 env)
    vtSsRedeemerItemStepYieldV1Script = compiled vtSsRedeemerItemStepYieldV1
    vtResolveInputsV1Script = compiled (vtResolveInputsV1 env)
    vtResolveInputsInitialSemanticV1Script = compiled (vtResolveInputsInitialSemanticV1 env)
    vtResolveInputsMembershipBeginSemanticV1Script = compiled (vtResolveInputsMembershipBeginSemanticV1 env)
    vtResolveInputsMembershipStepSemanticV1Script = compiled (vtResolveInputsMembershipStepSemanticV1 env)
    vtResolveInputsMembershipFinalizeSemanticV1Script = compiled (vtResolveInputsMembershipFinalizeSemanticV1 env)
    vtResolveInputsNonMembershipSemanticV1Script = compiled (vtResolveInputsNonMembershipSemanticV1 env)
    vtResolveInputsFinishSemanticV1Script = compiled (vtResolveInputsFinishSemanticV1 env)
    vtLopDatumFoldMapYieldScript = compiled vtLopDatumFoldMapYield
    vtLopDatumFinalizeFrameYieldScript = compiled vtLopDatumFinalizeFrameYield
    vtLopDatumHeadScalarYieldScript = compiled vtLopDatumHeadScalarYield
    vtLopDatumFoldListYieldScript = compiled vtLopDatumFoldListYield
    vtLopDatumHeadSequenceYieldScript = compiled vtLopDatumHeadSequenceYield
    vtLopDatumHeadMapYieldScript = compiled vtLopDatumHeadMapYield
    vtLopDatumFinishYieldScript = compiled vtLopDatumFinishYield
    vtLopDatumCloseYieldScript = compiled vtLopDatumCloseYield
    vtLopDatumAttachIntegerYieldScript = compiled vtLopDatumAttachIntegerYield
    vtLopDatumAdvanceIntegerYieldScript = compiled vtLopDatumAdvanceIntegerYield
    vtLopDatumHeadLargeConstructorYieldScript = compiled vtLopDatumHeadLargeConstructorYield
    vtLopDatumAttachBytesYieldScript = compiled vtLopDatumAttachBytesYield
    vtLopDatumAdvanceBytesYieldScript = compiled vtLopDatumAdvanceBytesYield
    vtLopDatumLargeConstructorYieldScript = compiled vtLopDatumLargeConstructorYield
    vtLopDatumLargeFieldsYieldScript = compiled vtLopDatumLargeFieldsYield
    vtLoDescDatumSummaryYieldScript = compiled vtLoDescDatumSummaryYield
    vtLoDescReferenceScriptYieldScript = compiled vtLoDescReferenceScriptYield
    vtLoDescScanFactsYieldScript = compiled vtLoDescScanFactsYield
    vtLoDescValueSummaryYieldScript = compiled vtLoDescValueSummaryYield
    vtLopStructureYieldScript = compiled vtLopStructureYield
    vtLopValueYieldScript = compiled vtLopValueYield
    vtLopReferenceScriptYieldScript = compiled vtLopReferenceScriptYield
    vtLopScriptHashYieldScript = compiled vtLopScriptHashYield
    vtLopNativeScriptYieldScript = compiled vtLopNativeScriptYield
    vtLopStructureAssetsYieldScript = compiled vtLopStructureAssetsYield
    vtLopStructureOptionalYieldScript = compiled vtLopStructureOptionalYield
    vtLopStructureFinishYieldScript = compiled vtLopStructureFinishYield
    vtLopScalarIntegerYieldScript = compiled vtLopScalarIntegerYield
    vtLopScalarBytesYieldScript = compiled vtLopScalarBytesYield
    vtLopSpanYieldScript = compiled vtLopSpanYield
    vtCekContextFinalizeAuthenticateScript = compiled (vtCekContextFinalizeAuthenticate env)
    vtCekContextFinalizeMidgardScript = compiled (vtCekContextFinalizeMidgard env)
    vtCekContextFinalizeMintScript = compiled (vtCekContextFinalizeMint env)
    vtCekContextFinalizeObserveScript = compiled vtCekContextFinalizeObserve
    vtCekContextFinalizeSpendScript = compiled (vtCekContextFinalizeSpend env)
    vtCekContextFinalizeWithdrawScript = compiled (vtCekContextFinalizeWithdraw env)
    vtCekContextRedeemerBeginScript = compiled (vtCekContextRedeemerBegin env)
    vtCekContextRedeemerSelectAuthenticateScript = compiled (vtCekContextRedeemerSelectAuthenticate env)
    vtCekContextRedeemerSelectInitializeScript = compiled (vtCekContextRedeemerSelectInitialize env)
    vtCekContextRedeemerSelectHashScript = compiled (vtCekContextRedeemerSelectHash env)
    vtCekContextRedeemerSelectFinishScript = compiled (vtCekContextRedeemerSelectFinish env)
    vtCekContextItemBindScript = compiled (vtCekContextItemBind env)
    vtCekContextItemDataContinueScript = compiled (vtCekContextItemDataContinue env)
    vtCekContextItemDataFinishDescriptorScript = compiled (vtCekContextItemDataFinishDescriptor env)
    vtCekContextItemDataFinishValueScript = compiled (vtCekContextItemDataFinishValue env)
    vtCekContextItemFinalizeScript = compiled (vtCekContextItemFinalize env)
    vtCekContextItemHashScript = compiled (vtCekContextItemHash env)
    vtCekContextItemReturnScript = compiled (vtCekContextItemReturn env)
    vtCekContextItemSelectionContinueScript = compiled (vtCekContextItemSelectionContinue env)
    vtCekContextItemSelectionFinishScript = compiled (vtCekContextItemSelectionFinish env)
    vtCekContextAssembleScript = compiled (vtCekContextAssemble env)
    vtCekContextMintInitScript = compiled (vtCekContextMintInit env)
    vtCekContextMintItemScript = compiled (vtCekContextMintItem env)
    vtCekContextObserverFoldScript = compiled (vtCekContextObserverFold env)
    vtCekContextOutputScript = compiled (vtCekContextOutput env)
    vtCekContextReferenceScript = compiled (vtCekContextReference env)
    vtCekContextSignerScript = compiled (vtCekContextSigner env)
    vtCekContextSpendScript = compiled (vtCekContextSpend env)
    vtCekContextControlScript = compiled (vtCekContextControl env)
    vtCekContextObserverAuthenticateScript = compiled (vtCekContextObserverAuthenticate env)
    vtCekContextSeedScript = compiled (vtCekContextSeed env)
    vtCekContextSettleScript = compiled (vtCekContextSettle env)
    vtCekContextStepSemanticV1Script = compiled (vtCekContextStepSemanticV1 env)
    vtCekContextTxInfoScript = compiled (vtCekContextTxInfo env)
    vtCekV1Script = compiled (vtCekV1 env)
    vtCekFinishSemanticV1Script = compiled (vtCekFinishSemanticV1 env)
    vtCekExecutionSelectionSemanticV1Script = compiled (vtCekExecutionSelectionSemanticV1 env)
    vtCekExecutionSelectionAuthYieldV1Script = compiled vtCekExecutionSelectionAuthYieldV1
    vtCekExecutionSelectionSuccYieldV1Script = compiled vtCekExecutionSelectionSuccYieldV1
    vtCekCoreSettleV1Script = compiled (vtCekCoreSettleV1 env)
    vtCekCoreStepSemanticV1Script = compiled (vtCekCoreStepSemanticV1 env)
    vtNativeScriptsV1Script = compiled (vtNativeScriptsV1 env)
    vtNativeScriptsTerminalSemanticV1Script = compiled (vtNativeScriptsTerminalSemanticV1 env)
    vtNativeScriptsNativeSemanticV1Script = compiled (vtNativeScriptsNativeSemanticV1 env)
    vtNativeScriptsEffectfulSemanticV1Script = compiled (vtNativeScriptsEffectfulSemanticV1 env)
    vtPhaseANativeScriptsV1Script = compiled (vtPhaseANativeScriptsV1 env)
    vtPhaseANativeScriptsAdvanceSemanticV1Script = compiled (vtPhaseANativeScriptsAdvanceSemanticV1 env)
    vtPhaseANativeScriptsFrameSemanticV1Script = compiled (vtPhaseANativeScriptsFrameSemanticV1 env)
    vtPhaseANativeScriptsItemSemanticV1Script = compiled (vtPhaseANativeScriptsItemSemanticV1 env)
    vtPhaseANativeScriptsTokenHeadSemanticV1Script = compiled (vtPhaseANativeScriptsTokenHeadSemanticV1 env)
    vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1Script = compiled (vtPhaseANativeScriptsAllOrAnyContainerFramePayloadSemanticV1 env)
    vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsAllOrAnyEmptyContainerPayloadSemanticV1 env)
    vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1Script = compiled (vtPhaseANativeScriptsAtLeastContainerFramePayloadSemanticV1 env)
    vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsAtLeastEmptyContainerPayloadSemanticV1 env)
    vtPhaseANativeScriptsTimelockPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsTimelockPayloadSemanticV1 env)
    vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsSignatureEmptyPayloadSemanticV1 env)
    vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsSignatureBelowFirstPayloadSemanticV1 env)
    vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsSignatureAboveLastPayloadSemanticV1 env)
    vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsSignatureBetweenPayloadSemanticV1 env)
    vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1Script = compiled (vtPhaseANativeScriptsSignatureMembershipPayloadSemanticV1 env)
    vtPhaseANativeScriptsItemYieldsNativeV1Script = compiled vtPhaseANativeScriptsItemYieldsNativeV1
    vtPhaseANativeScriptsItemYieldsForeignV1Script = compiled vtPhaseANativeScriptsItemYieldsForeignV1
    vtCompactBindingScript = compiled (compactBindingValidator env)
    vtCompactBindingSemanticScript = compiled (compactBindingSemanticValidator env)
    vtStaticLedgerRulesScript = compiled (staticLedgerRulesValidator env)
    vtStaticLedgerRulesSemanticScript = compiled (staticLedgerRulesSemanticValidator env)
    vtScriptIntegrityV1Script = compiled (vtScriptIntegrityV1 env)
    vtScriptIntegrityAuthenticationSemanticV1Script = compiled (vtScriptIntegrityAuthenticationSemanticV1 env)
    vtScriptIntegrityCompactSemanticV1Script = compiled (vtScriptIntegrityCompactSemanticV1 env)
    vtScriptIntegrityWitnessSetSemanticV1Script = compiled (vtScriptIntegrityWitnessSetSemanticV1 env)
    vtScriptIntegrityFinalizeSemanticV1Script = compiled (vtScriptIntegrityFinalizeSemanticV1 env)
    dsdSourceAuthenticateScript = compiled dsdSourceAuthenticate
    dsdSourceFinishScript = compiled dsdSourceFinish
    dsdSourceGrammarScript = compiled dsdSourceGrammar
    dsdSourceInputFinishScript = compiled dsdSourceInputFinish
    dsdSourceLookupScript = compiled dsdSourceLookup
    dsdSourceMapScript = compiled dsdSourceMap
    dsdSourceResolvedScript = compiled dsdSourceResolved
    dsdSourceStartScript = compiled dsdSourceStart
    dsdSourceWitnessesScript = compiled dsdSourceWitnesses
    dsdClaimStartScript = compiled claimStartMain
    dsdClaimSpendStartScript = compiled (claimSpendStartMain env)
    dsdClaimSpendScanScript = compiled claimSpendScanMain
    dsdClaimMintGrammarScript = compiled claimMintGrammarMain
    dsdClaimMintScanScript = compiled claimMintScanMain
    dsdClaimReceiveGrammarScript = compiled claimReceiveGrammarMain
    dsdClaimReceiveOutputsScript = compiled claimReceiveOutputsMain
    dsdClaimReceiveFinishScript = compiled claimReceiveFinishMain
    dsdClaimReceiveDeclarationScript = compiled claimReceiveDeclarationMain
    dsdClaimedRedeemerGrammarScript = compiled claimedRedeemerGrammarMain
    dsdClaimedRedeemerScanScript = compiled claimedRedeemerScanMain
    dsdClaimAdjudicateScript = compiled claimAdjudicateMain
    redeemerCanonicityStep01Script = compiled (redeemerCanonicityStep01 env)
    redeemerCanonicityStep02Script = compiled redeemerCanonicityStep02
    redeemerCanonicityStep02DataScript = compiled redeemerCanonicityStep02Data
    redeemerCanonicityStep03Script = compiled redeemerCanonicityStep03
    unusedScriptWitnessFamilyEntryScript = compiled unusedScriptWitnessFamilyEntry
    unusedScriptWitnessTerminalScript = compiled unusedScriptWitnessTerminal
    unusedScriptWitnessWitnessEntryScript = compiled unusedScriptWitnessWitnessEntry
    unusedScriptWitnessWitnessGrammarScript = compiled unusedScriptWitnessWitnessGrammar
    unusedScriptWitnessWitnessScanScript = compiled unusedScriptWitnessWitnessScan
    unusedRedeemerFamilyEntryScript = compiled unusedRedeemerFamilyEntry
    unusedRedeemerGrammarScript = compiled unusedRedeemerGrammar
    unusedRedeemerScanScript = compiled unusedRedeemerScan
    fabricatedDepositStep01Script = compiled (fabricatedDepositStep01 env)
    fabricatedDepositStep02Script = compiled (fabricatedDepositStep02 env)
    fabricatedDepositStep03Script = compiled (fabricatedDepositStep03 env)
    fabricatedDepositStep04Script = compiled (fabricatedDepositStep04 env)
    fabricatedWithdrawalStep01Script = compiled (fabricatedWithdrawalStep01 env)
    fabricatedWithdrawalStep02Script = compiled (fabricatedWithdrawalStep02 env)
    fabricatedWithdrawalStep03Script = compiled (fabricatedWithdrawalStep03 env)
    fabricatedWithdrawalStep04Script = compiled (fabricatedWithdrawalStep04 env)
    l2TxMistagStep01Script = compiled (l2TxMistagStep01 env)
    inputNoIdxStep01Script = compiled (forwardDisputedTx env)
    inputNoIdxStep02Script = compiled (selectInput spendInputsFieldIndex)
    inputNoIdxStep03Script = compiled (forwardProducingTx env)
    inputNoIdxStep04Script = compiled outputIndexAbsent
    referenceInputNoIdxStep02Script = compiled (selectInput referenceInputsFieldIndex)
    doubleWithdrawStep01Script = compiled doubleWithdrawStep01
    doubleWithdrawStep02Script = compiled doubleWithdrawStep02
    doubleSpendStep01Script = compiled (doubleSpendStep01 env)
    doubleSpendStep02Script = compiled (doubleSpendStep02 env)
    doubleSpendStep03Script = compiled doubleSpendStep03
    doubleSpendStep04Script = compiled doubleSpendStep04
    withdrawnInputStep01Script = compiled (withdrawnInputStep01 env)
    withdrawnInputStep02Script = compiled (withdrawnSelectInput spendInputsFieldIndex)
    withdrawnReferenceInputStep01Script = compiled (withdrawnReferenceInputStep01 env)
    withdrawnReferenceInputStep02Script = compiled (withdrawnSelectInput referenceInputsFieldIndex)
    withdrawnFinalizeScript = compiled withdrawnFinalize
    witnessScriptDecodingStep01Script = compiled (witnessScriptDecodingStep01 env)
    witnessScriptDecodingStep02Script = compiled witnessScriptDecodingStep02
    witnessScriptDecodingStep03Script = compiled witnessScriptDecodingStep03
    witnessScriptDecodingStep04Script = compiled witnessScriptDecodingStep04
    outputReferenceScriptDecodingStep01Script = compiled (outputReferenceScriptDecodingStep01 env)
    outputReferenceScriptDecodingStep02Script = compiled outputReferenceScriptDecodingStep02
    outputReferenceScriptDecodingStep03Script = compiled outputReferenceScriptDecodingStep03
    outputReferenceScriptDecodingStep04Script = compiled outputReferenceScriptDecodingStep04
    outputReferenceScriptDecodingStep05Script = compiled outputReferenceScriptDecodingStep05
    outputReferenceScriptDecodingStep06Script = compiled outputReferenceScriptDecodingStep06
    nativeScriptDecodingStep01Script = compiled (nativeScriptDecodingStep01 env)
    nativeScriptDecodingStep02Script = compiled (nativeScriptDecodingStep02 env)
    nativeScriptDecodingStep03OpenSubjectScript = compiled nativeScriptDecodingStep03OpenSubject
    nativeScriptDecodingStep03BindDescriptorScript = compiled nativeScriptDecodingStep03BindDescriptor
    nativeScriptDecodingStep03AdvanceOrCloseScript = compiled nativeScriptDecodingStep03AdvanceOrClose
    nativeScriptDecodingStep04Script = compiled nativeScriptDecodingStep04
    nativeScriptInvalidStep01Script = compiled (nativeScriptInvalidStep01 env)
    nativeScriptInvalidStep02Script = compiled nativeScriptInvalidStep02
    nativeScriptInvalidStep03Script = compiled nativeScriptInvalidStep03
    nativeScriptInvalidStep04Script = compiled nativeScriptInvalidStep04
    nativeScriptInvalidStep05Script = compiled nativeScriptInvalidStep05
    mintAuthorizationStep01Script = compiled (mintAuthorizationStep01 env)
    mintAuthorizationStep02Script = compiled mintAuthorizationStep02
    mintAuthorizationStep03Script = compiled mintAuthorizationStep03
    mintAuthorizationStep04Script = compiled mintAuthorizationStep04
    mintAuthorizationEvaluateScript = compiled mintAuthorizationEvaluate
    mintAuthorizationWitnessScanScript = compiled mintAuthorizationWitnessScan
    executionNativeScriptInvalidFamilyEntryScript = compiled executionNativeScriptInvalidFamilyEntry
    executionNativeScriptInvalidLookupScript = compiled executionNativeScriptInvalidLookup
    executionNativeScriptInvalidSignersScript = compiled executionNativeScriptInvalidSigners
    executionNativeScriptInvalidEvaluateScript = compiled executionNativeScriptInvalidEvaluate
    executionNativeScriptInvalidSpendKeyScript = compiled (executionNativeScriptInvalidSpendKey env)
    executionNativeScriptInvalidSpendRankScript = compiled executionNativeScriptInvalidSpendRank
    executionNativeScriptInvalidTerminalScript = compiled executionNativeScriptInvalidTerminal
    valueNotPreservedStep01Script = compiled (valueNotPreservedStep01 env)
    valueNotPreservedStep02Script = compiled valueNotPreservedStep02
    valueNotPreservedStep03Script = compiled valueNotPreservedStep03
    valueNotPreservedUnionAcceptedSourceScript = compiled (valueNotPreservedUnionAcceptedSource env)
    valueNotPreservedUnionForcedSourceScript = compiled valueNotPreservedUnionForcedSource
    valueNotPreservedUnionEventScript = compiled valueNotPreservedUnionEvent
    valueNotPreservedUnionPreStateScript = compiled valueNotPreservedUnionPreState
    valueNotPreservedUnionInputsScript = compiled valueNotPreservedUnionInputs
    valueNotPreservedUnionInputValueScript = compiled valueNotPreservedUnionInputValue
    valueNotPreservedUnionAssetsScript = compiled valueNotPreservedUnionAssets
    valueNotPreservedUnionFieldGrammarScript = compiled valueNotPreservedUnionFieldGrammar
    valueNotPreservedUnionOutputsScript = compiled valueNotPreservedUnionOutputs
    valueNotPreservedUnionOutputScanScript = compiled valueNotPreservedUnionOutputScan
    valueNotPreservedUnionMintScript = compiled valueNotPreservedUnionMint
    valueNotPreservedUnionUpdateScript = compiled valueNotPreservedUnionUpdate
    valueNotPreservedUnionTerminalScript = compiled valueNotPreservedUnionTerminal
    transitionTraceControlV1Script = compiled transitionTraceControlV1
    transitionTraceDuplicateV1Script = compiled transitionTraceDuplicateV1
    transitionTraceSourceV1Script = compiled transitionTraceSourceV1
    transitionTraceWithdrawalV1Script = compiled transitionTraceWithdrawalV1
    transitionTraceForcedV1Script = compiled transitionTraceForcedV1
    transitionTraceRouteV1Script = compiled transitionTraceRouteV1
    transitionTraceAcceptedTransactionV1Script = compiled transitionTraceAcceptedTransactionV1
    transitionTraceDepositV1Script = compiled (transitionTraceDepositV1 env)
    transitionTraceL1EventV1Script = compiled (transitionTraceL1EventV1 env)
    transitionTraceL1EventYieldTimingScript = compiled (transitionTraceL1EventYieldTiming env)
    transitionTraceL1EventYieldForcedTimingScript = compiled transitionTraceL1EventYieldForcedTiming
    transitionTraceOutputStepDescriptorScript = compiled transitionTraceOutputStepDescriptor
    transitionTraceOutputStepSummaryScript = compiled transitionTraceOutputStepSummary
    transitionTraceOutputScanScript = compiled transitionTraceOutputScan
    transitionTraceOutputValueScript = compiled transitionTraceOutputValue
    transitionTraceOutputSummariesScript = compiled transitionTraceOutputSummaries
    transitionTraceOutputAssemblyScript = compiled transitionTraceOutputAssembly
    transitionTraceDepositSummariesScript = compiled transitionTraceDepositSummaries
    transitionTraceDepositValueScript = compiled transitionTraceDepositValue
    transitionTraceDepositYieldsProjectionScript = compiled (transitionTraceDepositYieldsProjection env)
    transitionTraceL2OpenScript = compiled transitionTraceL2Open
    transitionTraceL2DeleteScript = compiled transitionTraceL2Delete
    transitionTraceL2OutputsScript = compiled transitionTraceL2Outputs
    transitionTraceL2OutputStepScript = compiled transitionTraceL2OutputStep
    transitionTraceL2ReplayScript = compiled transitionTraceL2Replay
    missingScriptSourceFamilyEntryScript = compiled missingScriptSourceFamilyEntry
    missingScriptSourceObservedDecisionScript = compiled missingScriptSourceObservedDecision
    mpfChunkedVerifyScript = compiled mpfChunkedVerify
    pexcludesScript = compiled pexcludesExclusion
    phasScript = compiled phasMembership
    scriptDecodeScript = compiled scriptDecode
    scriptDecodeBytesScript = compiled scriptDecodeBytes
    scriptDecodeDataScript = compiled scriptDecodeData
    scriptDecodeFoldScript = compiled scriptDecodeFold
    scriptDecodeListScript = compiled scriptDecodeList
    scriptDecodeTermScript = compiled scriptDecodeTerm
    scriptDecodeValueScript = compiled scriptDecodeValue
    availabilityYieldCloseScript = compiled availabilityYieldClose
    availabilityYieldOpenScript = compiled (availabilityYieldOpen env)
    availabilityYieldSettleScript = compiled availabilityYieldSettle
    availabilityYieldTimeoutScript = compiled availabilityYieldTimeout
    computationThreadMintScript = compiled (computationThreadMint env)
    daBondPoolScript = compiled (daBondPool env)
    historyDataRetentionScript = compiled historyDataRetention
    historyRetirementObserverScript = compiled (historyRetirementObserver env)
    historyScript = compiled (history env)
    txOrderMintScript = compiled (txOrderMint env)
    txOrderSpendScript = compiled txOrderSpend
    daParamsGovernorScript = compiled daParamsGovernor
    operatorDirectorySpendScript = compiled operatorDirectorySpend
    registeredOperatorsMintScript = compiled (registeredOperatorsMint env)
    retiredOperatorsMintScript = compiled (retiredOperatorsMint env)
    protocolParamsScript = compiled protocolParams
    protocolParamsMultisigUpdaterScript = compiled protocolParamsMultisigUpdater
    reserveSpendScript = compiled reserveSpend
    reserveObserverScript = compiled reserveObserver
    correctionLockScript = compiled correctionLockSpend
    daVerifierCelestiaScript = compiled daVerifierCelestia
    daVerifierCommitteeScript = compiled daVerifierCommittee
    feeAccountsMintScript = compiled feeAccountsMint
    feeAccountsSpendScript = compiled feeAccountsSpend
    fraudProofMintScript = compiled fraudProofMint
    fraudProofCatalogueMintScript = compiled fraudProofCatalogueMint
    hubOracleMintScript = compiled hubOracleMint
    schedulerMintScript = compiled schedulerMint
    schedulerSpendScript = compiled (schedulerSpend env)
    witnessScript = compiled witnessPublish
    stateQueueMintScript = compiled (stateQueueMint env)
    stateQueueSpendScript = compiled (stateQueueSpend env)
    commitYieldScript = compiled (stateQueueYieldsCommit env)
    mergeYieldScript = compiled (stateQueueYieldsMerge env)
    fraudulentYieldScript = compiled (stateQueueYieldsRemoveFraudulent env)
    unavailableYieldScript = compiled stateQueueYieldsRemoveUnavailable

script :: Env -> Text -> Script
script env title =
  case lookup title (scripts env) of
    Just s -> s
    Nothing -> error $ "no script is titled " <> Text.unpack title
