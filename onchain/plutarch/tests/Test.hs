module Main (main) where

import AdversarialMatrix.Slice1 qualified as AdversarialMatrixSlice1
import AdversarialMatrix.Slice2 qualified as AdversarialMatrixSlice2
import AdversarialMatrix.Slice3 qualified as AdversarialMatrixSlice3
import AdversarialMatrix.Slice4 qualified as AdversarialMatrixSlice4
import Captured qualified as Captured
import Control.Exception (finally)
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
import Testing.Differential (newLedger, renderLedger)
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
main = do
  ledger <- newLedger
  defaultMain
    ( testGroup
        "Midgard Plutarch validator and kernel tests"
        [ blueprintCompleteness
        , CastProbe.tests ledger
        , DaBondPool.tests ledger
        , DaParamsGovernor.tests ledger
        , ProtocolParams.tests ledger
        , DaVerifier.tests ledger
        , FraudProof.tests ledger
        , FraudProofCatalogue.tests ledger
        , HubOracle.tests ledger
        , Scheduler.tests ledger
        , StateQueue.tests ledger
        , Commit.tests ledger
        , Merge.tests ledger
        , Witness.tests ledger
        , FeeAccounts.tests ledger
        , Reserve.tests ledger
        , SchedulerSpend.tests ledger
        , StateQueueYieldsRemoveFraudulent.tests ledger
        , StateQueueYieldsRemoveUnavailable.tests ledger
        , CorrectionLock.tests ledger
        , AvailabilityChallenge.tests ledger
        , OperatorDirectoryActiveOperators.tests ledger
        , OperatorDirectoryRegisteredOperators.tests ledger
        , OperatorDirectoryRetiredOperators.tests ledger
        , AvailabilityChallengeYieldsClose.tests ledger
        , AvailabilityChallengeYieldsTimeout.tests ledger
        , AvailabilityChallengeYieldsOpen.tests ledger
        , AvailabilityChallengeYieldsSettle.tests ledger
        , FaultProofsFinalizers.tests ledger
        , ComputationThread.tests ledger
        , AlwaysFails.tests ledger
        , UserEventsHistory.tests ledger
        , UserEventsTxOrder.tests ledger
        , UserEventsHistoryRetirement.tests ledger
        , UserEventsHistoryData.tests ledger
        , FieldPreimageCertificate.tests ledger
        , ScriptDecode.tests ledger
        , MpfPhas.tests ledger
        , MpfPexcludes.tests ledger
        , MpfChunkedVerify.tests ledger
        , FaultProofsL2TxMistag.tests ledger
        , FieldGrammarCertificate.tests ledger
        , KernelsValidationMerkle.tests ledger
        , Captured.tests ledger
        , FaultProofsMissingScriptSource.tests ledger
        , KernelsFaultProofCommon.tests ledger
        , KernelsCanonicalPlutusData.tests ledger
        , ScriptDecodeTerm.tests ledger
        , ScriptDecodeBytes.tests ledger
        , KernelsFirstFault.tests ledger
        , KernelsNativeTx.tests ledger
        , KernelsCbor.tests ledger
        , KernelsCekData.tests ledger
        , KernelsCekData1.tests ledger
        , KernelsCekData2.tests ledger
        , KernelsCekData3.tests ledger
        , KernelsNativeTxAdvance.tests ledger
        , KernelsScriptProof.tests ledger
        , ScriptDecodeList.tests ledger
        , FaultProofsDirectScriptDerivationClaimTerminal.tests ledger
        , KernelsNativeScript.tests ledger
        , KernelsDataWalk.tests ledger
        , KernelsFieldOpening.tests ledger
        , ScriptDecodeData.tests ledger
        , KernelsLedgerOutput.tests ledger
        , KernelsCek1.tests ledger
        , FaultProofsInputNoIdx.tests ledger
        , FaultProofsCanonicalDecodability.tests ledger
        , FaultProofsCommittedFieldShape.tests ledger
        , ScriptDecodeValue.tests ledger
        , ScriptDecodeFold.tests ledger
        , KernelsNativeTxCodec.tests ledger
        , KernelsNativeTxCompact.tests ledger
        , KernelsCek2.tests ledger
        , KernelsCek3.tests ledger
        , KernelsCek4.tests ledger
        , KernelsCek5.tests ledger
        , KernelsCekMachine1.tests ledger
        , KernelsCekMachine2.tests ledger
        , KernelsCekStaged1.tests ledger
        , KernelsCekStaged2.tests ledger
        , KernelsScriptContext.tests ledger
        , KernelsProofThreadSubstrate.tests ledger
        , KernelsLedgerOutputScan.tests ledger
        , KernelsLoProof1.tests ledger
        , KernelsTransitionTrace.tests ledger
        , KernelsInclusion.tests ledger
        , KernelsBlake2bTrace.tests ledger
        , KernelsMpfProof.tests ledger
        , KernelsEvents.tests ledger
        , KernelsValidationTraceCore.tests ledger
        , KernelsValidationTraceCase.tests ledger
        , KernelsVmDecode.tests ledger
        , KernelsVmShared.tests ledger
        , KernelsVmWitness1.tests ledger
        , KernelsVmWitness2.tests ledger
        , KernelsVmSsRedeemer.tests ledger
        , FaultProofsDoubleWithdraw.tests ledger
        , FaultProofsWithdrawnInput.tests ledger
        , FaultProofsDoubleSpend.tests ledger
        , FaultProofsDaHashPreimage.tests ledger
        , FaultProofsExecutionSourceScriptDecoding.tests ledger
        , FaultProofsInvalidRange.tests ledger
        , FaultProofsInvalidSignature.tests ledger
        , FaultProofsMinFee.tests ledger
        , FaultProofsObserversForbidden.tests ledger
        , FaultProofsProtectedOutputSignerMissing.tests ledger
        , FaultProofsSignerWitnessScan.tests ledger
        , FaultProofsZeroInput.tests ledger
        , FaultProofsMpfChunkedProof.tests ledger
        , FaultProofsSpendInputSignerMissing.tests ledger
        , FaultProofsTransactionOutputNonCanonical.tests ledger
        , FaultProofsFieldItemWidthIllegal.tests ledger
        , FaultProofsFieldPreimageLengthMismatch.tests ledger
        , FaultProofsObserverOrderInvalid.tests ledger
        , FaultProofsWithdrawalMistag.tests ledger
        , FaultProofsDirectScriptDerivationEntry.tests ledger
        , FaultProofsMinAda.tests ledger
        , FaultProofsMintDeclaredAssetLimit.tests ledger
        , FaultProofsMintItemNonCanonical.tests ledger
        , FaultProofsInputExistence.tests ledger
        , FaultProofsInputSetUniqueness.tests ledger
        , FaultProofsNetworkId.tests ledger
        , FaultProofsFabricatedEvents.tests ledger
        , FaultProofsDsdRedeemers.tests ledger
        , FaultProofsDirectScriptDerivationSource.tests ledger
        , FaultProofsRedeemerCanonicity.tests ledger
        , FaultProofsUnusedScriptWitness.tests ledger
        , FaultProofsDirectScriptDerivationAllPurposes.tests ledger
        , FaultProofsValidationTraceEntry.tests ledger
        , FaultProofsValidationTraceCase.tests ledger
        , FaultProofsValidationTraceExpiry.tests
        , FaultProofsMissingSignature.tests ledger
        , FaultProofsScriptIntegrityHashMissing.tests ledger
        , FaultProofsDirectScriptDerivationMain.tests ledger
        , FaultProofsDirectScriptDerivationClaim.tests ledger
        , FaultProofsResolvedOutputNonCanonical.tests ledger
        , FaultProofsDistinctAssetAccumulationLimit.tests ledger
        , FaultProofsValidationTraceCanonicalDecode.tests ledger
        , FaultProofsValidationTraceCekCore1.tests ledger
        , FaultProofsValidationTraceScriptIntegrity.tests ledger
        , FaultProofsValidationTraceCekCore2.tests ledger
        , FaultProofsValidationTraceCekBlsStaged.tests
        , FaultProofsValidationTraceCekPv11Msm.tests
        , FaultProofsValidationTraceCekPv11SeqMem.tests
        , FaultProofsValidationTraceCekPv11Value.tests
        , FaultProofsWitnessScriptDecoding.tests ledger
        , FaultProofsOutputReferenceScriptDecoding.tests ledger
        , FaultProofsNativeScriptDecoding.tests ledger
        , FaultProofsValidationTracePhaseACore.tests ledger
        , FaultProofsNativeScriptInvalid.tests ledger
        , FaultProofsValidationTraceValueAndMint.tests ledger
        , FaultProofsValidationTraceSsS1Exec.tests ledger
        , FaultProofsValidationTraceSsS1Rest.tests ledger
        , FaultProofsValidationTraceNativeScripts.tests ledger
        , FaultProofsMintAuthorization.tests ledger
        , FaultProofsExecutionNativeScriptInvalid.tests ledger
        , FaultProofsValidationTraceSsEarly.tests ledger
        , FaultProofsValidationTraceSsMiddle.tests ledger
        , FaultProofsValidationTraceSsLate.tests ledger
        , FaultProofsValidationTraceResolveInputs.tests ledger
        , FaultProofsValidationTraceLoDatum.tests ledger
        , FaultProofsValidationTraceLoRest.tests ledger
        , FaultProofsValidationTraceCekContextBatch1.tests ledger
        , FaultProofsValidationTraceCekContextBatch2.tests ledger
        , FaultProofsValidationTraceCekRest.tests ledger
        , FaultProofsValueNotPreserved.tests ledger
        , FaultProofsTransitionTrace.tests ledger
        , testGroup
            "AdversarialMatrix"
            [ AdversarialMatrixSlice1.tests
            , AdversarialMatrixSlice2.tests
            , AdversarialMatrixSlice3.tests
            , AdversarialMatrixSlice4.tests
            ]
        ]
    )
    `finally` (renderLedger ledger >>= putStr >> Captured.report >>= putStr)
