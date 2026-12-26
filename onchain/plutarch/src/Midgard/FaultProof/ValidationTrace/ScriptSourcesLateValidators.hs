{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace @ScriptSources@ late-stage semantic & yield validators
(19 real blueprint validators / 38 handlers @.spend@+@.else@ and
@.withdraw@+@.else@, all @Env@-free):

* Stage 7 (5):
  'vtSsStageSevenFinishSemanticV1',
  'vtSsStageSevenReceiveSemanticV1',
  'vtSsStageSevenObserverSemanticV1',
  'vtSsStageSevenObserverBoundYieldV1',
  'vtSsStageSevenObserverItemYieldV1'
* Stage 8 (2):
  'vtSsStageEightFinishSemanticV1',
  'vtSsStageEightPurposeSemanticV1'
* Stage 9 (4):
  'vtSsStageNineNativeMatchSemanticV1',
  'vtSsStageNineEffectfulMatchSemanticV1',
  'vtSsStageNineMismatchSemanticV1',
  'vtSsStageNineMissingSemanticV1'
* Stage 10 (3):
  'vtSsStageTenMatchSemanticV1',
  'vtSsStageTenMismatchSemanticV1',
  'vtSsStageTenMissingSemanticV1'
* Stage 11 (2):
  'vtSsStageElevenFinishSemanticV1',
  'vtSsStageElevenSourceSemanticV1'
* Stage 12 (2):
  'vtSsStageTwelveFinishSemanticV1',
  'vtSsStageTwelveRedeemerSemanticV1'
* Redeemer item step yield (1):
  'vtSsRedeemerItemStepYieldV1'

All 16 spend validators route through
"Midgard.FaultProof.ValidationTrace.Resolution"'s 'pcontinueWinning' /
'semanticWinningValidator' (enforcing @Anyone@ mover, @ThreadFee
maxDisputeMoveFeeLovelace@, and D2 same-name sibling-thread uniqueness via
'pthreadInput'). All 4 yield-dispatching spend validators force every
'prequireSemanticYieldV1' call via 'pevaluated'.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ contains zero
redeemer decoders for any of these 19 validators.
-}
module Midgard.FaultProof.ValidationTrace.ScriptSourcesLateValidators (
  -- * Stage 7 (5)
  vtSsStageSevenFinishSemanticV1,
  vtSsStageSevenReceiveSemanticV1,
  vtSsStageSevenObserverSemanticV1,
  vtSsStageSevenObserverBoundYieldV1,
  vtSsStageSevenObserverItemYieldV1,

  -- * Stage 8 (2)
  vtSsStageEightFinishSemanticV1,
  vtSsStageEightPurposeSemanticV1,

  -- * Stage 9 (4)
  vtSsStageNineNativeMatchSemanticV1,
  vtSsStageNineEffectfulMatchSemanticV1,
  vtSsStageNineMismatchSemanticV1,
  vtSsStageNineMissingSemanticV1,

  -- * Stage 10 (3)
  vtSsStageTenMatchSemanticV1,
  vtSsStageTenMismatchSemanticV1,
  vtSsStageTenMissingSemanticV1,

  -- * Stage 11 (2)
  vtSsStageElevenFinishSemanticV1,
  vtSsStageElevenSourceSemanticV1,

  -- * Stage 12 (2)
  vtSsStageTwelveFinishSemanticV1,
  vtSsStageTwelveRedeemerSemanticV1,

  -- * Redeemer item step yield (1)
  vtSsRedeemerItemStepYieldV1,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem (
  pdescriptorAuxiliary,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  auxNoAuxiliaryWitness,
  auxTransactionFieldChunkWitness,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesLate78 (
  auxRedeemerScanBeginWitness,
  auxScriptPurposeScanWitness,
  auxScriptSourceScanWitness,
  pverifyScriptSourcesStageEightFinishSemanticsV1,
  pverifyScriptSourcesStageEightPurposeSemanticsV1,
  pverifyScriptSourcesStageSevenFinishSemanticsV1,
  pverifyScriptSourcesStageSevenObserverBoundSemanticsV1,
  pverifyScriptSourcesStageSevenObserverItemFactsV1,
  pverifyScriptSourcesStageSevenReceiveSemanticsV1,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesLate912 (
  pverifyDescriptorBeginTen,
  pverifyDescriptorBeginTwelve,
  pverifyDescriptorMatch,
  pverifyDescriptorMismatch,
  pverifyDescriptorStepClaim,
  pverifyDescriptorUsed,
  pverifyScriptSourcesStageElevenFinishSemanticsV1,
  pverifyScriptSourcesStageElevenSourceSemanticsV1,
  pverifyScriptSourcesStageNineEffectfulMatchSemanticsV1,
  pverifyScriptSourcesStageNineMismatchSemanticsV1,
  pverifyScriptSourcesStageNineMissingSemanticsV1,
  pverifyScriptSourcesStageNineNativeMatchSemanticsV1,
  pverifyScriptSourcesStageTenMissingSemanticsV1,
  pverifyScriptSourcesStageTwelveFinishSemanticsV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (phaseScriptSources)
import Midgard.FaultProof.ValidationTrace.Resolution (
  semanticWinningActionValidator,
  semanticWinningActionValidator3,
 )
import Midgard.FaultProof.ValidationTrace.Yields (
  observerBoundRole,
  observerItemRole,
  prequireSemanticYieldV1,
  puniqueSemanticDispatchV1,
 )
import Midgard.Lib.Context (
  pscriptContext,
  purposeRewarding,
  txReferenceInputs,
 )
import Midgard.Lib.Data (
  pat,
  pcaseInt,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pevaluated,
  pfieldsN,
  pguard,
  pnoMore,
  (#&&),
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr, I))

-- Constants --------------------------------------------------------------------

redeemerItemStepYieldRole :: ByteString
redeemerItemStepYieldRole = "V1VtSsRedeemerItemStepYield"

-- Shared builders --------------------------------------------------------------

-- | 2-param @NoAuxiliaryWitness@ ScriptSources semantic validator.
noAuxValidator ::
  Env ->
  (forall s. Term s (PData :--> PData :--> PBool)) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
noAuxValidator env verifyFn =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstant (Constr auxNoAuxiliaryWitness []))
          (\pre -> verifyFn # pre # transition)
      _ -> \_ -> perror

-- | 2-param @ScriptPurposeScanWitness@ validator (stage 7 receive & stage 8 purpose).
purposeScanValidator ::
  Env ->
  ( forall s.
    Term
      s
      ( PData
          :--> PData
          :--> PInteger
          :--> PInteger
          :--> PByteString
          :--> PByteString
          :--> PBuiltinList PData
          :--> PBool
      )
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
purposeScanValidator env verifyFn =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 8 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, pkD, piD, shD, subD, sibsD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxScriptPurposeScanWitness [pkD, piD, shD, subD, sibsD])
          ( \pre ->
              verifyFn
                # pre
                # transition
                # (pasInt # pkD)
                # (pasInt # piD)
                # (pasByteStr # shD)
                # (pasByteStr # subD)
                # (pasList # sibsD)
          )
      _ -> \_ -> perror

-- | 2-param @ScriptSourceScanWitness@ validator (stage 9 effectful/mismatch & stage 11 source).
sourceScanValidator ::
  Env ->
  ( forall s.
    Term
      s
      ( PData
          :--> PData
          :--> PInteger
          :--> PInteger
          :--> PByteString
          :--> PInteger
          :--> PByteString
          :--> PInteger
          :--> PByteString
          :--> PBuiltinList PData
          :--> PBool
      )
  ) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
sourceScanValidator env verifyFn =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 11 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, siD, okD, skD, ltD, shD, tlD, icD, sibsD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxScriptSourceScanWitness [siD, okD, skD, ltD, shD, tlD, icD, sibsD])
          ( \pre ->
              verifyFn
                # pre
                # transition
                # (pasInt # siD)
                # (pasInt # okD)
                # (pasByteStr # skD)
                # (pasInt # ltD)
                # (pasByteStr # shD)
                # (pasInt # tlD)
                # (pasByteStr # icD)
                # (pasList # sibsD)
          )
      _ -> \_ -> perror

-- | Two-arm redeemer validator (stage 10 mismatch & stage 12 redeemer).
twoArmRedeemerValidator ::
  Env ->
  (forall s. Term s (PData :--> PData :--> PData :--> PBool)) ->
  ( forall s.
    Term
      s
      ( PData
          :--> PData
          :--> PInteger
          :--> PInteger
          :--> PInteger
          :--> PByteString
          :--> PBuiltinList PData
          :--> PBool
      )
  ) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
twoArmRedeemerValidator env stepVerifyFn beginVerifyFn =
  semanticWinningActionValidator3 env phaseScriptSources $ \refAuthPolicy action tx k ->
    pconstr action $ \aTag aFs ->
      pcaseInt
        aTag
        [ -- 0: VerifyRedeemerItemStep
          pfieldsN 5 aFs $ \case
            [inIdxD, outIdxD, transition, claimD, yieldRefIdxD] -> \_ ->
              pevaluated
                (prequireSemanticYieldV1 tx refAuthPolicy (pconstant redeemerItemStepYieldRole) (pasInt # yieldRefIdxD))
                $ k
                  (pasInt # inIdxD)
                  (pasInt # outIdxD)
                  transition
                  (pdescriptorAuxiliary # claimD)
                  (\pre -> stepVerifyFn # pre # transition # claimD)
            _ -> \_ -> perror
        , -- 1: VerifyRedeemerScanBegin
          pfieldsN 8 aFs $ \case
            [inIdxD, outIdxD, transition, iiD, icD, tlD, commD, sibsD] -> \_ ->
              k
                (pasInt # inIdxD)
                (pasInt # outIdxD)
                transition
                (pconstrOf auxRedeemerScanBeginWitness [iiD, icD, tlD, commD, sibsD])
                ( \pre ->
                    beginVerifyFn
                      # pre
                      # transition
                      # (pasInt # iiD)
                      # (pasInt # icD)
                      # (pasInt # tlD)
                      # (pasByteStr # commD)
                      # (pasList # sibsD)
                )
            _ -> \_ -> perror
        ]

-- | Extract @state.resolution.pre_state@ from @PreparedResolution@.
ppreStateOf :: Term s PData -> Term s PData
ppreStateOf prepared = pat 1 (pconstrFields (pat 1 (pconstrFields prepared)))

-- Stage 7 (5 validators) -------------------------------------------------------

-- | 1. @fraud_proofs/validation_trace/script_sources_stage_seven_finish_semantic_v1.main@.
vtSsStageSevenFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageSevenFinishSemanticV1 env = noAuxValidator env pverifyScriptSourcesStageSevenFinishSemanticsV1

-- | 2. @fraud_proofs/validation_trace/script_sources_stage_seven_receive_semantic_v1.main@.
vtSsStageSevenReceiveSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageSevenReceiveSemanticV1 env = purposeScanValidator env pverifyScriptSourcesStageSevenReceiveSemanticsV1

-- | 3. @fraud_proofs/validation_trace/script_sources_stage_seven_observer_semantic_v1.main@.
vtSsStageSevenObserverSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsStageSevenObserverSemanticV1 env =
  semanticWinningActionValidator3 env phaseScriptSources $ \refAuthPolicy action tx k ->
    pfieldsN 10 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, fiD, iiD, carriageD, hashD, countD, itemRefIdxD, boundRefIdxD] -> \_ ->
        plet refAuthPolicy $ \policy ->
          pevaluated (prequireSemanticYieldV1 tx policy (pconstant observerItemRole) (pasInt # itemRefIdxD)) $
            pevaluated (prequireSemanticYieldV1 tx policy (pconstant observerBoundRole) (pasInt # boundRefIdxD)) $
              k
                (pasInt # inIdxD)
                (pasInt # outIdxD)
                transition
                (pconstrOf auxTransactionFieldChunkWitness [fiD, iiD, carriageD])
                (\_ -> 0 #< pasInt # countD #&& plengthBS # (pasByteStr # hashD) #== 28)
      _ -> \_ -> perror

-- | 4. @fraud_proofs/validation_trace/script_sources_stage_seven_observer_bound_yield_v1.main@.
vtSsStageSevenObserverBoundYieldV1 :: Term s (PData :--> PData :--> PUnit)
vtSsStageSevenObserverBoundYieldV1 = plam $ \dispHashD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pcheck $
        puniqueSemanticDispatchV1 (pconsBuiltin # dispHashD # pcon PNil) tx $ \prepared transition extra ->
          pfieldsN 7 extra $ \case
            [_, _, _, hashD, countD, _, _] -> \more ->
              pnoMore more $
                pverifyScriptSourcesStageSevenObserverBoundSemanticsV1
                  # ppreStateOf prepared
                  # transition
                  # (pasByteStr # hashD)
                  # (pasInt # countD)
            _ -> \_ -> perror

-- | 5. @fraud_proofs/validation_trace/script_sources_stage_seven_observer_item_yield_v1.main@.
vtSsStageSevenObserverItemYieldV1 :: Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageSevenObserverItemYieldV1 = plam $ \dispHashD certPolicyD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pcheck $
        puniqueSemanticDispatchV1 (pconsBuiltin # dispHashD # pcon PNil) tx $ \prepared transition extra ->
          pfieldsN 7 extra $ \case
            [fiD, iiD, carriageD, hashD, countD, _, _] -> \more ->
              pnoMore more $
                let door =
                      MachineFieldDoor
                        (pasList # pat txReferenceInputs tx)
                        (pasByteStr # certPolicyD)
                 in pverifyScriptSourcesStageSevenObserverItemFactsV1
                      door
                      (ppreStateOf prepared)
                      transition
                      (pasInt # fiD)
                      (pasInt # iiD)
                      carriageD
                      (pasByteStr # hashD)
                      (pasInt # countD)
            _ -> \_ -> perror

-- Stage 8 (2 validators) -------------------------------------------------------

-- | 6. @fraud_proofs/validation_trace/script_sources_stage_eight_finish_semantic_v1.main@.
vtSsStageEightFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageEightFinishSemanticV1 env = noAuxValidator env pverifyScriptSourcesStageEightFinishSemanticsV1

-- | 7. @fraud_proofs/validation_trace/script_sources_stage_eight_purpose_semantic_v1.main@.
vtSsStageEightPurposeSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageEightPurposeSemanticV1 env = purposeScanValidator env pverifyScriptSourcesStageEightPurposeSemanticsV1

-- Stage 9 (4 validators) -------------------------------------------------------

-- | 8. @fraud_proofs/validation_trace/script_sources_stage_nine_native_match_semantic_v1.main@.
vtSsStageNineNativeMatchSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageNineNativeMatchSemanticV1 env =
  semanticWinningActionValidator env phaseScriptSources $ \action _ k ->
    pfieldsN 10 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, siD, okD, skD, shD, tlD, icD, sibsD] -> \_ ->
        k
          (pasInt # inIdxD)
          (pasInt # outIdxD)
          transition
          (pconstrOf auxScriptSourceScanWitness [siD, okD, skD, pconstant (I 0), shD, tlD, icD, sibsD])
          ( \pre ->
              pverifyScriptSourcesStageNineNativeMatchSemanticsV1
                # pre
                # transition
                # (pasInt # siD)
                # (pasInt # okD)
                # (pasByteStr # skD)
                # (pasByteStr # shD)
                # (pasInt # tlD)
                # (pasByteStr # icD)
                # (pasList # sibsD)
          )
      _ -> \_ -> perror

-- | 9. @fraud_proofs/validation_trace/script_sources_stage_nine_effectful_match_semantic_v1.main@.
vtSsStageNineEffectfulMatchSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageNineEffectfulMatchSemanticV1 env = sourceScanValidator env pverifyScriptSourcesStageNineEffectfulMatchSemanticsV1

-- | 10. @fraud_proofs/validation_trace/script_sources_stage_nine_mismatch_semantic_v1.main@.
vtSsStageNineMismatchSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageNineMismatchSemanticV1 env = sourceScanValidator env pverifyScriptSourcesStageNineMismatchSemanticsV1

-- | 11. @fraud_proofs/validation_trace/script_sources_stage_nine_missing_semantic_v1.main@.
vtSsStageNineMissingSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageNineMissingSemanticV1 env = noAuxValidator env pverifyScriptSourcesStageNineMissingSemanticsV1

-- Stage 10 (3 validators) ------------------------------------------------------

-- | 12. @fraud_proofs/validation_trace/script_sources_stage_ten_match_semantic_v1.main@.
vtSsStageTenMatchSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsStageTenMatchSemanticV1 env =
  semanticWinningActionValidator3 env phaseScriptSources $ \refAuthPolicy action tx k ->
    pfieldsN 5 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transition, claimD, yieldRefIdxD] -> \_ ->
        pevaluated
          (prequireSemanticYieldV1 tx refAuthPolicy (pconstant redeemerItemStepYieldRole) (pasInt # yieldRefIdxD))
          $ k
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            transition
            (pdescriptorAuxiliary # claimD)
            (\pre -> pverifyDescriptorMatch # pre # transition # claimD)
      _ -> \_ -> perror

-- | 13. @fraud_proofs/validation_trace/script_sources_stage_ten_mismatch_semantic_v1.main@.
vtSsStageTenMismatchSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsStageTenMismatchSemanticV1 env =
  twoArmRedeemerValidator env pverifyDescriptorMismatch pverifyDescriptorBeginTen

-- | 14. @fraud_proofs/validation_trace/script_sources_stage_ten_missing_semantic_v1.main@.
vtSsStageTenMissingSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageTenMissingSemanticV1 env = noAuxValidator env pverifyScriptSourcesStageTenMissingSemanticsV1

-- Stage 11 (2 validators) ------------------------------------------------------

-- | 15. @fraud_proofs/validation_trace/script_sources_stage_eleven_finish_semantic_v1.main@.
vtSsStageElevenFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageElevenFinishSemanticV1 env = noAuxValidator env pverifyScriptSourcesStageElevenFinishSemanticsV1

-- | 16. @fraud_proofs/validation_trace/script_sources_stage_eleven_source_semantic_v1.main@.
vtSsStageElevenSourceSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageElevenSourceSemanticV1 env = sourceScanValidator env pverifyScriptSourcesStageElevenSourceSemanticsV1

-- Stage 12 (2 validators) ------------------------------------------------------

-- | 17. @fraud_proofs/validation_trace/script_sources_stage_twelve_finish_semantic_v1.main@.
vtSsStageTwelveFinishSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtSsStageTwelveFinishSemanticV1 env = noAuxValidator env pverifyScriptSourcesStageTwelveFinishSemanticsV1

-- | 18. @fraud_proofs/validation_trace/script_sources_stage_twelve_redeemer_semantic_v1.main@.
vtSsStageTwelveRedeemerSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsStageTwelveRedeemerSemanticV1 env =
  twoArmRedeemerValidator env pverifyDescriptorUsed pverifyDescriptorBeginTwelve

-- Redeemer item step yield (1 validator) ---------------------------------------

-- | 19. @fraud_proofs/validation_trace/script_sources_redeemer_item_step_yield_v1.main@.
vtSsRedeemerItemStepYieldV1 :: Term s (PData :--> PData :--> PUnit)
vtSsRedeemerItemStepYieldV1 = plam $ \dispatchersD ctx ->
  pscriptContext ctx $ \tx _redeemer purpose _purposeFields ->
    pguard (purpose #== pconstant purposeRewarding) $
      pcheck $
        puniqueSemanticDispatchV1 (pasList # dispatchersD) tx $ \_ transition extra ->
          pfieldsN 2 extra $ \case
            [claimD, _] -> \more ->
              pnoMore more $
                pverifyDescriptorStepClaim # transition # claimD
            _ -> \_ -> perror
