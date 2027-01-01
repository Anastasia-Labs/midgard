module Main (main) where

import AdversarialMatrix.Slice1 qualified as AdversarialMatrixSlice1
import AdversarialMatrix.Slice2 qualified as AdversarialMatrixSlice2
import AdversarialMatrix.Slice3 qualified as AdversarialMatrixSlice3
import AdversarialMatrix.Slice4 qualified as AdversarialMatrixSlice4
import Data.Aeson (FromJSON (parseJSON), eitherDecodeFileStrict, withObject, (.:))
import Data.ByteString.Short qualified as SBS
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Midgard.Env (preprodTesting)
import Midgard.Scripts (scripts)
import Plutarch.Script (serialiseScript)
import PlutusLedgerApi.Common (MajorProtocolVersion (MajorProtocolVersion), PlutusLedgerLanguage (PlutusV3), deserialiseScript)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)
import Kernels.ValidationMerkle qualified as KernelsValidationMerkle
import Kernels.FaultProofCommon qualified as KernelsFaultProofCommon
import Kernels.CanonicalPlutusData qualified as KernelsCanonicalPlutusData
import Kernels.FirstFault qualified as KernelsFirstFault
import Kernels.NativeTx qualified as KernelsNativeTx
import Kernels.Cbor qualified as KernelsCbor
import Kernels.CekData qualified as KernelsCekData
import Kernels.CekData1 qualified as KernelsCekData1
import Kernels.CekData2 qualified as KernelsCekData2
import Kernels.CekData3 qualified as KernelsCekData3
import Kernels.NativeTxAdvance qualified as KernelsNativeTxAdvance
import Kernels.ScriptProof qualified as KernelsScriptProof
import Kernels.NativeScript qualified as KernelsNativeScript
import Kernels.DataWalk qualified as KernelsDataWalk
import Kernels.FieldOpening qualified as KernelsFieldOpening
import Kernels.LedgerOutput qualified as KernelsLedgerOutput
import Kernels.Cek1 qualified as KernelsCek1
import Kernels.NativeTxCodec qualified as KernelsNativeTxCodec
import Kernels.NativeTxCompact qualified as KernelsNativeTxCompact
import Kernels.Cek2 qualified as KernelsCek2
import Kernels.Cek3 qualified as KernelsCek3
import Kernels.Cek4 qualified as KernelsCek4
import Kernels.Cek5 qualified as KernelsCek5
import Kernels.CekMachine1 qualified as KernelsCekMachine1
import Kernels.CekMachine2 qualified as KernelsCekMachine2
import Kernels.CekStaged1 qualified as KernelsCekStaged1
import Kernels.CekStaged2 qualified as KernelsCekStaged2
import Kernels.ScriptContext qualified as KernelsScriptContext
import Kernels.ProofThreadSubstrate qualified as KernelsProofThreadSubstrate
import Kernels.LedgerOutputScan qualified as KernelsLedgerOutputScan
import Kernels.LoProof1 qualified as KernelsLoProof1
import Kernels.TransitionTrace qualified as KernelsTransitionTrace
import Kernels.Inclusion qualified as KernelsInclusion
import Kernels.Blake2bTrace qualified as KernelsBlake2bTrace
import Kernels.MpfProof qualified as KernelsMpfProof
import Kernels.Events qualified as KernelsEvents
import Kernels.ValidationTraceCore qualified as KernelsValidationTraceCore
import Kernels.ValidationTraceCase qualified as KernelsValidationTraceCase
import Kernels.VmDecode qualified as KernelsVmDecode
import Kernels.VmShared qualified as KernelsVmShared
import Kernels.VmWitness1 qualified as KernelsVmWitness1
import Kernels.VmWitness2 qualified as KernelsVmWitness2
import Kernels.VmSsRedeemer qualified as KernelsVmSsRedeemer
import Validators.CastProbe qualified as CastProbe
import Validators.DaBondPool qualified as DaBondPool
import Validators.DaParamsGovernor qualified as DaParamsGovernor
import Validators.ProtocolParams qualified as ProtocolParams
import Validators.DaVerifier qualified as DaVerifier
import Validators.FraudProof qualified as FraudProof
import Validators.FraudProofCatalogue qualified as FraudProofCatalogue
import Validators.HubOracle qualified as HubOracle
import Validators.Scheduler qualified as Scheduler
import Validators.StateQueue qualified as StateQueue
import Validators.StateQueueYields.Commit qualified as Commit
import Validators.StateQueueYields.Merge qualified as Merge
import Validators.UserEvents.Witness qualified as Witness
import Validators.FeeAccounts qualified as FeeAccounts
import Validators.Reserve qualified as Reserve
import Validators.SchedulerSpend qualified as SchedulerSpend
import Validators.StateQueueYields.RemoveFraudulent qualified as StateQueueYieldsRemoveFraudulent
import Validators.StateQueueYields.RemoveUnavailable qualified as StateQueueYieldsRemoveUnavailable
import Validators.CorrectionLock qualified as CorrectionLock
import Validators.AvailabilityChallenge qualified as AvailabilityChallenge
import Validators.OperatorDirectory.ActiveOperators qualified as OperatorDirectoryActiveOperators
import Validators.OperatorDirectory.RegisteredOperators qualified as OperatorDirectoryRegisteredOperators
import Validators.OperatorDirectory.RetiredOperators qualified as OperatorDirectoryRetiredOperators
import Validators.AvailabilityChallengeYields.Close qualified as AvailabilityChallengeYieldsClose
import Validators.AvailabilityChallengeYields.Timeout qualified as AvailabilityChallengeYieldsTimeout
import Validators.AvailabilityChallengeYields.Open qualified as AvailabilityChallengeYieldsOpen
import Validators.AvailabilityChallengeYields.Settle qualified as AvailabilityChallengeYieldsSettle
import Validators.FaultProofs.Finalizers qualified as FaultProofsFinalizers
import Validators.ComputationThread qualified as ComputationThread
import Validators.AlwaysFails qualified as AlwaysFails
import Validators.UserEvents.History qualified as UserEventsHistory
import Validators.UserEvents.TxOrder qualified as UserEventsTxOrder
import Validators.UserEvents.HistoryRetirement qualified as UserEventsHistoryRetirement
import Validators.UserEvents.HistoryData qualified as UserEventsHistoryData
import Validators.FieldPreimageCertificate qualified as FieldPreimageCertificate
import Validators.ScriptDecode qualified as ScriptDecode
import Validators.Mpf.Phas qualified as MpfPhas
import Validators.Mpf.Pexcludes qualified as MpfPexcludes
import Validators.Mpf.ChunkedVerify qualified as MpfChunkedVerify
import Validators.FaultProofs.L2TxMistag qualified as FaultProofsL2TxMistag
import Validators.FieldGrammarCertificate qualified as FieldGrammarCertificate
import Validators.FaultProofs.MissingScriptSource qualified as FaultProofsMissingScriptSource
import Validators.ScriptDecode.Term qualified as ScriptDecodeTerm
import Validators.ScriptDecode.Bytes qualified as ScriptDecodeBytes
import Validators.ScriptDecode.List qualified as ScriptDecodeList
import Validators.FaultProofs.DirectScriptDerivation.ClaimTerminal qualified as FaultProofsDirectScriptDerivationClaimTerminal
import Validators.ScriptDecode.Data qualified as ScriptDecodeData
import Validators.FaultProofs.InputNoIdx qualified as FaultProofsInputNoIdx
import Validators.FaultProofs.CanonicalDecodability qualified as FaultProofsCanonicalDecodability
import Validators.FaultProofs.CommittedFieldShape qualified as FaultProofsCommittedFieldShape
import Validators.ScriptDecode.Value qualified as ScriptDecodeValue
import Validators.ScriptDecode.Fold qualified as ScriptDecodeFold
import Validators.FaultProofs.DoubleWithdraw qualified as FaultProofsDoubleWithdraw
import Validators.FaultProofs.WithdrawnInput qualified as FaultProofsWithdrawnInput
import Validators.FaultProofs.DoubleSpend qualified as FaultProofsDoubleSpend
import Validators.FaultProofs.DaHashPreimage qualified as FaultProofsDaHashPreimage
import Validators.FaultProofs.ExecutionSourceScriptDecoding qualified as FaultProofsExecutionSourceScriptDecoding
import Validators.FaultProofs.InvalidRange qualified as FaultProofsInvalidRange
import Validators.FaultProofs.InvalidSignature qualified as FaultProofsInvalidSignature
import Validators.FaultProofs.MinFee qualified as FaultProofsMinFee
import Validators.FaultProofs.ObserversForbidden qualified as FaultProofsObserversForbidden
import Validators.FaultProofs.ProtectedOutputSignerMissing qualified as FaultProofsProtectedOutputSignerMissing
import Validators.FaultProofs.SignerWitnessScan qualified as FaultProofsSignerWitnessScan
import Validators.FaultProofs.ZeroInput qualified as FaultProofsZeroInput
import Validators.FaultProofs.MpfChunkedProof qualified as FaultProofsMpfChunkedProof
import Validators.FaultProofs.SpendInputSignerMissing qualified as FaultProofsSpendInputSignerMissing
import Validators.FaultProofs.TransactionOutputNonCanonical qualified as FaultProofsTransactionOutputNonCanonical
import Validators.FaultProofs.FieldItemWidthIllegal qualified as FaultProofsFieldItemWidthIllegal
import Validators.FaultProofs.FieldPreimageLengthMismatch qualified as FaultProofsFieldPreimageLengthMismatch
import Validators.FaultProofs.ObserverOrderInvalid qualified as FaultProofsObserverOrderInvalid
import Validators.FaultProofs.WithdrawalMistag qualified as FaultProofsWithdrawalMistag
import Validators.FaultProofs.DirectScriptDerivationEntry qualified as FaultProofsDirectScriptDerivationEntry
import Validators.FaultProofs.MinAda qualified as FaultProofsMinAda
import Validators.FaultProofs.MintDeclaredAssetLimit qualified as FaultProofsMintDeclaredAssetLimit
import Validators.FaultProofs.MintItemNonCanonical qualified as FaultProofsMintItemNonCanonical
import Validators.FaultProofs.InputExistence qualified as FaultProofsInputExistence
import Validators.FaultProofs.InputSetUniqueness qualified as FaultProofsInputSetUniqueness
import Validators.FaultProofs.NetworkId qualified as FaultProofsNetworkId
import Validators.FaultProofs.FabricatedEvents qualified as FaultProofsFabricatedEvents
import Validators.FaultProofs.DsdRedeemers qualified as FaultProofsDsdRedeemers
import Validators.FaultProofs.DirectScriptDerivationSource qualified as FaultProofsDirectScriptDerivationSource
import Validators.FaultProofs.RedeemerCanonicity qualified as FaultProofsRedeemerCanonicity
import Validators.FaultProofs.UnusedScriptWitness qualified as FaultProofsUnusedScriptWitness
import Validators.FaultProofs.DirectScriptDerivationAllPurposes qualified as FaultProofsDirectScriptDerivationAllPurposes
import Validators.FaultProofs.ValidationTraceEntry qualified as FaultProofsValidationTraceEntry
import Validators.FaultProofs.ValidationTraceCase qualified as FaultProofsValidationTraceCase
import Validators.FaultProofs.ValidationTraceExpiry qualified as FaultProofsValidationTraceExpiry
import Validators.FaultProofs.MissingSignature qualified as FaultProofsMissingSignature
import Validators.FaultProofs.ScriptIntegrityHashMissing qualified as FaultProofsScriptIntegrityHashMissing
import Validators.FaultProofs.DirectScriptDerivationMain qualified as FaultProofsDirectScriptDerivationMain
import Validators.FaultProofs.DirectScriptDerivationClaim qualified as FaultProofsDirectScriptDerivationClaim
import Validators.FaultProofs.ResolvedOutputNonCanonical qualified as FaultProofsResolvedOutputNonCanonical
import Validators.FaultProofs.DistinctAssetAccumulationLimit qualified as FaultProofsDistinctAssetAccumulationLimit
import Validators.FaultProofs.ValidationTraceCanonicalDecode qualified as FaultProofsValidationTraceCanonicalDecode
import Validators.FaultProofs.ValidationTraceCekCore1 qualified as FaultProofsValidationTraceCekCore1
import Validators.FaultProofs.ValidationTraceScriptIntegrity qualified as FaultProofsValidationTraceScriptIntegrity
import Validators.FaultProofs.ValidationTraceCekCore2 qualified as FaultProofsValidationTraceCekCore2
import Validators.FaultProofs.ValidationTraceCekBlsStaged qualified as FaultProofsValidationTraceCekBlsStaged
import Validators.FaultProofs.ValidationTraceCekPv11Msm qualified as FaultProofsValidationTraceCekPv11Msm
import Validators.FaultProofs.ValidationTraceCekPv11SeqMem qualified as FaultProofsValidationTraceCekPv11SeqMem
import Validators.FaultProofs.ValidationTraceCekPv11Value qualified as FaultProofsValidationTraceCekPv11Value
import Validators.FaultProofs.WitnessScriptDecoding qualified as FaultProofsWitnessScriptDecoding
import Validators.FaultProofs.OutputReferenceScriptDecoding qualified as FaultProofsOutputReferenceScriptDecoding
import Validators.FaultProofs.NativeScriptDecoding qualified as FaultProofsNativeScriptDecoding
import Validators.FaultProofs.ValidationTracePhaseACore qualified as FaultProofsValidationTracePhaseACore
import Validators.FaultProofs.NativeScriptInvalid qualified as FaultProofsNativeScriptInvalid
import Validators.FaultProofs.ValidationTraceValueAndMint qualified as FaultProofsValidationTraceValueAndMint
import Validators.FaultProofs.ValidationTraceSsS1Exec qualified as FaultProofsValidationTraceSsS1Exec
import Validators.FaultProofs.ValidationTraceSsS1Rest qualified as FaultProofsValidationTraceSsS1Rest
import Validators.FaultProofs.ValidationTraceNativeScripts qualified as FaultProofsValidationTraceNativeScripts
import Validators.FaultProofs.MintAuthorization qualified as FaultProofsMintAuthorization
import Validators.FaultProofs.ExecutionNativeScriptInvalid qualified as FaultProofsExecutionNativeScriptInvalid
import Validators.FaultProofs.ValidationTraceSsEarly qualified as FaultProofsValidationTraceSsEarly
import Validators.FaultProofs.ValidationTraceSsMiddle qualified as FaultProofsValidationTraceSsMiddle
import Validators.FaultProofs.ValidationTraceSsLate qualified as FaultProofsValidationTraceSsLate
import Validators.FaultProofs.ValidationTraceResolveInputs qualified as FaultProofsValidationTraceResolveInputs
import Validators.FaultProofs.ValidationTraceLoDatum qualified as FaultProofsValidationTraceLoDatum
import Validators.FaultProofs.ValidationTraceLoRest qualified as FaultProofsValidationTraceLoRest
import Validators.FaultProofs.ValidationTraceCekContextBatch1 qualified as FaultProofsValidationTraceCekContextBatch1
import Validators.FaultProofs.ValidationTraceCekContextBatch2 qualified as FaultProofsValidationTraceCekContextBatch2
import Validators.FaultProofs.ValidationTraceCekRest qualified as FaultProofsValidationTraceCekRest
import Validators.FaultProofs.ValueNotPreserved qualified as FaultProofsValueNotPreserved
import Validators.FaultProofs.TransitionTrace qualified as FaultProofsTransitionTrace

newtype BlueprintTitle = BlueprintTitle Text

instance FromJSON BlueprintTitle where
  parseJSON = withObject "validator" $ \o -> BlueprintTitle <$> o .: "title"

newtype BlueprintIndex = BlueprintIndex [BlueprintTitle]

instance FromJSON BlueprintIndex where
  parseJSON = withObject "blueprint" $ \o -> BlueprintIndex <$> o .: "validators"

blueprintCompleteness :: TestTree
blueprintCompleteness = testCase "Midgard.Scripts matches blueprint-schema.json 1:1 (1,201 handlers, 0 missing/extra/duplicates, all < 15,872 B, all PV11-decodable)" $ do
  let path = "blueprint-schema.json"
  BlueprintIndex entries <- eitherDecodeFileStrict path >>= either (\err -> fail $ "cannot read schema at " <> path <> ": " <> err) pure
  let schemaList = [t | BlueprintTitle t <- entries]
      portScripts = scripts preprodTesting
      portList = fst <$> portScripts
      schemaSet = Set.fromList schemaList
      portSet = Set.fromList portList
      missing = Set.toList (Set.difference schemaSet portSet)
      extra = Set.toList (Set.difference portSet schemaSet)
      schemaDupCount = length schemaList - Set.size schemaSet
      portDupCount = length portList - Set.size portSet
      oversized = [(t, n) | (t, s) <- portScripts, let n = SBS.length (serialiseScript s), n >= 15_872]
      badDecode =
        [ (t, show err)
        | (t, s) <- portScripts
        , Left err <- [deserialiseScript PlutusV3 (MajorProtocolVersion 11) (serialiseScript s)]
        ]
  case (missing, extra, oversized, badDecode, schemaDupCount, portDupCount) of
    ([], [], [], [], 0, 0) -> pure ()
    _ ->
      assertFailure . unlines $
        [ "blueprint completeness mismatch:"
        , "  missing (" <> show (length missing) <> "): " <> unwords (Text.unpack <$> take 10 missing)
        , "  extra (" <> show (length extra) <> "): " <> unwords (Text.unpack <$> take 10 extra)
        , "  oversized >= 15,872 B (" <> show (length oversized) <> "): " <> unwords [Text.unpack t <> "=" <> show n <> "B" | (t, n) <- take 10 oversized]
        , "  PV11 decode failures (" <> show (length badDecode) <> "): " <> unwords [Text.unpack t <> "=" <> e | (t, e) <- take 5 badDecode]
        , "  schema duplicates: " <> show schemaDupCount
        , "  Midgard.Scripts duplicates: " <> show portDupCount
        ]

main :: IO ()
main =
  defaultMain
    ( testGroup
        "Midgard Plutarch validator and kernel tests"
        [ blueprintCompleteness
        , CastProbe.tests
        , DaBondPool.tests
        , DaParamsGovernor.tests
        , ProtocolParams.tests
        , DaVerifier.tests
        , FraudProof.tests
        , FraudProofCatalogue.tests
        , HubOracle.tests
        , Scheduler.tests
        , StateQueue.tests
        , Commit.tests
        , Merge.tests
        , Witness.tests
        , FeeAccounts.tests
        , Reserve.tests
        , SchedulerSpend.tests
        , StateQueueYieldsRemoveFraudulent.tests
        , StateQueueYieldsRemoveUnavailable.tests
        , CorrectionLock.tests
        , AvailabilityChallenge.tests
        , OperatorDirectoryActiveOperators.tests
        , OperatorDirectoryRegisteredOperators.tests
        , OperatorDirectoryRetiredOperators.tests
        , AvailabilityChallengeYieldsClose.tests
        , AvailabilityChallengeYieldsTimeout.tests
        , AvailabilityChallengeYieldsOpen.tests
        , AvailabilityChallengeYieldsSettle.tests
        , FaultProofsFinalizers.tests
        , ComputationThread.tests
        , AlwaysFails.tests
        , UserEventsHistory.tests
        , UserEventsTxOrder.tests
        , UserEventsHistoryRetirement.tests
        , UserEventsHistoryData.tests
        , FieldPreimageCertificate.tests
        , ScriptDecode.tests
        , MpfPhas.tests
        , MpfPexcludes.tests
        , MpfChunkedVerify.tests
        , FaultProofsL2TxMistag.tests
        , FieldGrammarCertificate.tests
        , KernelsValidationMerkle.tests
        , FaultProofsMissingScriptSource.tests
        , KernelsFaultProofCommon.tests
        , KernelsCanonicalPlutusData.tests
        , ScriptDecodeTerm.tests
        , ScriptDecodeBytes.tests
        , KernelsFirstFault.tests
        , KernelsNativeTx.tests
        , KernelsCbor.tests
        , KernelsCekData.tests
        , KernelsCekData1.tests
        , KernelsCekData2.tests
        , KernelsCekData3.tests
        , KernelsNativeTxAdvance.tests
        , KernelsScriptProof.tests
        , ScriptDecodeList.tests
        , FaultProofsDirectScriptDerivationClaimTerminal.tests
        , KernelsNativeScript.tests
        , KernelsDataWalk.tests
        , KernelsFieldOpening.tests
        , ScriptDecodeData.tests
        , KernelsLedgerOutput.tests
        , KernelsCek1.tests
        , FaultProofsInputNoIdx.tests
        , FaultProofsCanonicalDecodability.tests
        , FaultProofsCommittedFieldShape.tests
        , ScriptDecodeValue.tests
        , ScriptDecodeFold.tests
        , KernelsNativeTxCodec.tests
        , KernelsNativeTxCompact.tests
        , KernelsCek2.tests
        , KernelsCek3.tests
        , KernelsCek4.tests
        , KernelsCek5.tests
        , KernelsCekMachine1.tests
        , KernelsCekMachine2.tests
        , KernelsCekStaged1.tests
        , KernelsCekStaged2.tests
        , KernelsScriptContext.tests
        , KernelsProofThreadSubstrate.tests
        , KernelsLedgerOutputScan.tests
        , KernelsLoProof1.tests
        , KernelsTransitionTrace.tests
        , KernelsInclusion.tests
        , KernelsBlake2bTrace.tests
        , KernelsMpfProof.tests
        , KernelsEvents.tests
        , KernelsValidationTraceCore.tests
        , KernelsValidationTraceCase.tests
        , KernelsVmDecode.tests
        , KernelsVmShared.tests
        , KernelsVmWitness1.tests
        , KernelsVmWitness2.tests
        , KernelsVmSsRedeemer.tests
        , FaultProofsDoubleWithdraw.tests
        , FaultProofsWithdrawnInput.tests
        , FaultProofsDoubleSpend.tests
        , FaultProofsDaHashPreimage.tests
        , FaultProofsExecutionSourceScriptDecoding.tests
        , FaultProofsInvalidRange.tests
        , FaultProofsInvalidSignature.tests
        , FaultProofsMinFee.tests
        , FaultProofsObserversForbidden.tests
        , FaultProofsProtectedOutputSignerMissing.tests
        , FaultProofsSignerWitnessScan.tests
        , FaultProofsZeroInput.tests
        , FaultProofsMpfChunkedProof.tests
        , FaultProofsSpendInputSignerMissing.tests
        , FaultProofsTransactionOutputNonCanonical.tests
        , FaultProofsFieldItemWidthIllegal.tests
        , FaultProofsFieldPreimageLengthMismatch.tests
        , FaultProofsObserverOrderInvalid.tests
        , FaultProofsWithdrawalMistag.tests
        , FaultProofsDirectScriptDerivationEntry.tests
        , FaultProofsMinAda.tests
        , FaultProofsMintDeclaredAssetLimit.tests
        , FaultProofsMintItemNonCanonical.tests
        , FaultProofsInputExistence.tests
        , FaultProofsInputSetUniqueness.tests
        , FaultProofsNetworkId.tests
        , FaultProofsFabricatedEvents.tests
        , FaultProofsDsdRedeemers.tests
        , FaultProofsDirectScriptDerivationSource.tests
        , FaultProofsRedeemerCanonicity.tests
        , FaultProofsUnusedScriptWitness.tests
        , FaultProofsDirectScriptDerivationAllPurposes.tests
        , FaultProofsValidationTraceEntry.tests
        , FaultProofsValidationTraceCase.tests
        , FaultProofsValidationTraceExpiry.tests
        , FaultProofsMissingSignature.tests
        , FaultProofsScriptIntegrityHashMissing.tests
        , FaultProofsDirectScriptDerivationMain.tests
        , FaultProofsDirectScriptDerivationClaim.tests
        , FaultProofsResolvedOutputNonCanonical.tests
        , FaultProofsDistinctAssetAccumulationLimit.tests
        , FaultProofsValidationTraceCanonicalDecode.tests
        , FaultProofsValidationTraceCekCore1.tests
        , FaultProofsValidationTraceScriptIntegrity.tests
        , FaultProofsValidationTraceCekCore2.tests
        , FaultProofsValidationTraceCekBlsStaged.tests
        , FaultProofsValidationTraceCekPv11Msm.tests
        , FaultProofsValidationTraceCekPv11SeqMem.tests
        , FaultProofsValidationTraceCekPv11Value.tests
        , FaultProofsWitnessScriptDecoding.tests
        , FaultProofsOutputReferenceScriptDecoding.tests
        , FaultProofsNativeScriptDecoding.tests
        , FaultProofsValidationTracePhaseACore.tests
        , FaultProofsNativeScriptInvalid.tests
        , FaultProofsValidationTraceValueAndMint.tests
        , FaultProofsValidationTraceSsS1Exec.tests
        , FaultProofsValidationTraceSsS1Rest.tests
        , FaultProofsValidationTraceNativeScripts.tests
        , FaultProofsMintAuthorization.tests
        , FaultProofsExecutionNativeScriptInvalid.tests
        , FaultProofsValidationTraceSsEarly.tests
        , FaultProofsValidationTraceSsMiddle.tests
        , FaultProofsValidationTraceSsLate.tests
        , FaultProofsValidationTraceResolveInputs.tests
        , FaultProofsValidationTraceLoDatum.tests
        , FaultProofsValidationTraceLoRest.tests
        , FaultProofsValidationTraceCekContextBatch1.tests
        , FaultProofsValidationTraceCekContextBatch2.tests
        , FaultProofsValidationTraceCekRest.tests
        , FaultProofsValueNotPreserved.tests
        , FaultProofsTransitionTrace.tests
        , testGroup
            "AdversarialMatrix"
            [ AdversarialMatrixSlice1.tests
            , AdversarialMatrixSlice2.tests
            , AdversarialMatrixSlice3.tests
            , AdversarialMatrixSlice4.tests
            ]
        ]
    )
