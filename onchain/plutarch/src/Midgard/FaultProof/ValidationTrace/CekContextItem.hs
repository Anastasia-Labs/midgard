{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace CEK context redeemer-item validators (P122: 9 validators
\/ 18 handlers, all @Env@-free):

* @fraud_proofs/validation_trace/cek_context_item_bind.main@
  ('vtCekContextItemBind')
* @fraud_proofs/validation_trace/cek_context_item_data_continue.main@
  ('vtCekContextItemDataContinue')
* @fraud_proofs/validation_trace/cek_context_item_data_finish_descriptor.main@
  ('vtCekContextItemDataFinishDescriptor')
* @fraud_proofs/validation_trace/cek_context_item_data_finish_value.main@
  ('vtCekContextItemDataFinishValue')
* @fraud_proofs/validation_trace/cek_context_item_finalize.main@
  ('vtCekContextItemFinalize')
* @fraud_proofs/validation_trace/cek_context_item_hash.main@
  ('vtCekContextItemHash')
* @fraud_proofs/validation_trace/cek_context_item_return.main@
  ('vtCekContextItemReturn')
* @fraud_proofs/validation_trace/cek_context_item_selection_continue.main@
  ('vtCekContextItemSelectionContinue')
* @fraud_proofs/validation_trace/cek_context_item_selection_finish.main@
  ('vtCekContextItemSelectionFinish')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/one-step-context*.ts@
only encodes @VerifyContext@ \/ @VerifyItem@ spend redeemers and never decodes
them. All 9 spend validators route through 'pcontinueValidationTrace'
(@ProverOnly@) and enforce D2 same-name sibling-thread uniqueness; unread
trailing fields on @ContextAction@ \/ @ItemAction@ are D1 @ShapeOnly@.

Optimizations over the Aiken sources:

* 'vtCekContextItemSelectionFinish' fuses
  @hash_cek_redeemer_context_control_v1(initial_cek_redeemer_context_control_v1(purpose_count))@
  into a compile-time constant byte-string prefix plus @serialiseData@ of raw
  @purpose_count@ @Data@ and updates fields 0, 8, 9, 10 of @CekContextControlV1@
  in a single @pfieldsN 11@ pass leaving fields 11..23 untouched.
* 'vtCekContextItemSelectionContinue' reuses 'pupdateContextHash' (leaving
  fields 9..23 untouched) and 'vtCekContextItemDataContinue' updates field 2 of
  @CekRedeemerContextControlV1@ in place via @pfieldsN 3@ leaving fields 3..6
  untouched.
-}
module Midgard.FaultProof.ValidationTrace.CekContextItem (
  vtCekContextItemBind,
  vtCekContextItemDataContinue,
  vtCekContextItemDataFinishDescriptor,
  vtCekContextItemDataFinishValue,
  vtCekContextItemFinalize,
  vtCekContextItemHash,
  vtCekContextItemReturn,
  vtCekContextItemSelectionContinue,
  vtCekContextItemSelectionFinish,
) where

import Data.ByteString (ByteString)
import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (ProverOnly))
import Midgard.FaultProof.ValidationMachine.CekContext (
  pauxiliaryIsBound,
  pcontextSuccessor,
  pcontinueContextVerified,
  pitemHashResult,
  pitemValueResult,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem qualified as RedeemerItem
import Midgard.FaultProof.ValidationMachine.SharedExt (ppurposeKindToRedeemerTag)
import Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  cekRedeemerContextDomain,
  pemptyDataSummaryV1,
  phashCekRedeemerContextControlV1,
  pupdateContextHash,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
  pwithVtContextStep,
  pwithVtSpendUnpacked,
 )
import Midgard.Lib.CekData (emptyDataPairRoot, pprependDataPairSummary)
import Midgard.Lib.Context (pindexFrom0)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (predeemerItemLeafHash)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, I))

-- Shared spend skeletons ------------------------------------------------------

-- | Unpack @Constr 18 [Constr 0 [current], _, _]@ from @action.auxiliary@.
pwithAuxRedeemerControl :: Term s PData -> (Term s PData -> Term s r) -> Term s r
pwithAuxRedeemerControl auxD k =
  pconstr auxD $ \aTag aFs ->
    pguard (aTag #== 18) $
      pfieldsN 3 aFs $ \case
        [redeemersD, _, _] -> \more ->
          pnoMore more $
            pconstr redeemersD $ \rTag rFs ->
              pguard (rTag #== 0) $
                pnonEmpty rFs $ \currentD rMore ->
                  pnoMore rMore (k currentD)
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | Compile-time prefix of
-- @hash_cek_redeemer_context_control_v1(initial_cek_redeemer_context_control_v1(purpose_count))@
-- up to @cbor.serialise(purpose_count)@.
initialRedeemerCtxHashPrefix :: ByteString
initialRedeemerCtxHashPrefix =
  cekRedeemerContextDomain
    <> "\x87\x00\x84\x58\x20"
    <> emptyDataPairRoot
    <> "\x00\x00\x00\x40\x40\x83\x40\x00\x00\x83\x40\x00\x00"

-- 1. cek_context_item_bind ----------------------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_bind.main@.
vtCekContextItemBind :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemBind env = plam $ \itemEntryHashD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD stagedD actionD ->
      pats [0, 1, 3, 4] (pconstrFields actionD) $ \case
        [inIdxD, outIdxD, auxD, claimedNextD] ->
          pcontinueValidationTraceUnpacked
            env
            ProverOnly
            threadPolicy
            proverD
            expiryHeaderD
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            ownOutRef
            txFields
            $ \_ _ _ outHash outState ->
              pfieldsN 3 (pconstrFields stagedD) $ \case
                [boundD, contextD, nativeD] -> \_ ->
                  pguard (pauxiliaryIsBound # boundD # auxD) $
                    pconstr auxD $ \aTag aFs ->
                      pguard (aTag #== 18) $
                        pfieldsN 3 aFs $ \case
                          [redeemersD, controlD, witnessD] -> \more ->
                            pnoMore more $
                              pats [0, 3, 4, 7, 8] (pconstrFields contextD) $ \case
                                [stageD, purpKindD, purpIdxD, redLeafD, redCtxHashD] ->
                                  plet (pasInt # stageD) $ \stage ->
                                    plet (pasByteStr # redCtxHashD) $ \redCtxHash ->
                                      plet
                                        ( pif
                                            (stage #== 0)
                                            ( pconstr redeemersD $ \rTag' rFs' ->
                                                pguard (rTag' #== 1 #&& pisEmpty rFs') $
                                                  pats [1, 3, 4, 5, 6, 7, 8] (pconstrFields controlD) $ \case
                                                    [modeD, itemIdxD, itemCntD, totLenD, commD, expTagD, expPtrD] ->
                                                      pguard
                                                        ( pasInt # itemCntD #== pasInt # pat 8 (pconstrFields nativeD)
                                                            #&& pasInt # modeD #== pconstant RedeemerItem.modeDescriptor
                                                            #&& pasInt # expTagD #== ppurposeKindToRedeemerTag # (pasInt # purpKindD)
                                                            #&& pasInt # expPtrD #== pasInt # purpIdxD
                                                            #&& predeemerItemLeafHash (pasInt # itemIdxD) (pasInt # totLenD) (pasByteStr # commD)
                                                              #== pasByteStr # redLeafD
                                                        )
                                                        redCtxHash
                                                    _ -> perror
                                            )
                                            ( pguard (stage #== 9) $
                                                pconstr redeemersD $ \rTag' rFs' ->
                                                  pguard (rTag' #== 0) $
                                                    pnonEmpty rFs' $ \currentD rMore ->
                                                      pnoMore rMore $
                                                        pguard (phashCekRedeemerContextControlV1 # currentD #== redCtxHash) $
                                                          pasByteStr # pat 2 (pconstrFields currentD)
                                            )
                                        )
                                        $ \expectedHash ->
                                          pguard (RedeemerItem.phashControlV1 # controlD #== expectedHash) $
                                            outHash #== pasByteStr # itemEntryHashD
                                              #&& outState
                                                #== pconstrOf
                                                  0
                                                  [ stagedD
                                                  , controlD
                                                  , pB (pblake2b_256 # (pserialiseData # witnessD))
                                                  , claimedNextD
                                                  ]
                                _ -> perror
                          _ -> \_ -> error "pfieldsN 3 binds three fields"
                _ -> \_ -> error "pfieldsN 3 binds three fields"
        _ -> perror

-- 2. cek_context_item_data_continue -------------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_data_continue.main@.
vtCekContextItemDataContinue :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemDataContinue env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ resultD auxD outHash outState ->
    pfieldsN 2 (pconstrFields resultD) $ \case
      [verifiedD, nextHashD] -> \_ ->
        pfieldsN 2 (pconstrFields verifiedD) $ \case
          [stagedD, nextItemD] -> \_ ->
            pfieldsN 2 (pconstrFields stagedD) $ \case
              [boundD, contextD] -> \_ ->
                pguard
                  ( pauxiliaryIsBound # boundD # auxD
                      #&& pasInt # pat 0 (pconstrFields contextD) #== 9
                      #&& pasInt # pat 2 (pconstrFields nextItemD) #/= pconstant RedeemerItem.stageTerminal
                  )
                  $ pwithAuxRedeemerControl auxD
                  $ \currentD ->
                    pfieldsN 3 (pconstrFields currentD) $ \case
                      [cursorD, mapItemsD, _] -> \tail3 ->
                        plet
                          ( pforgetData
                              ( pconstrBuiltin
                                  # 0
                                  # ( pconsBuiltin
                                        # cursorD
                                        # (pconsBuiltin # mapItemsD # (pconsBuiltin # nextHashD # tail3))
                                    )
                              )
                          )
                          $ \nextRedeemersD ->
                            outHash #== pasByteStr # settleHashD
                              #&& outState #== pcontinueContextVerified stagedD (pcontextSuccessor # stagedD # nextRedeemersD)
                      _ -> \_ -> error "pfieldsN 3 binds three fields"
              _ -> \_ -> error "pfieldsN 2 binds two fields"
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- 3. cek_context_item_data_finish_descriptor ----------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_data_finish_descriptor.main@.
vtCekContextItemDataFinishDescriptor :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemDataFinishDescriptor env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ verifiedD auxD outHash outState ->
    pfieldsN 2 (pconstrFields verifiedD) $ \case
      [stagedD, nextItemD] -> \_ ->
        pfieldsN 2 (pconstrFields stagedD) $ \case
          [boundD, contextD] -> \_ ->
            pats [1, 2] (pconstrFields nextItemD) $ \case
              [modeD, itemStageD] ->
                pguard
                  ( pauxiliaryIsBound # boundD # auxD
                      #&& pasInt # pat 0 (pconstrFields contextD) #== 9
                      #&& pasInt # itemStageD #== pconstant RedeemerItem.stageTerminal
                      #&& pasInt # modeD #== pconstant RedeemerItem.modeDescriptor
                  )
                  $ pwithAuxRedeemerControl auxD
                  $ \currentD ->
                    pfieldsN 7 (pconstrFields currentD) $ \case
                      [cursorD, mapItemsD, _, _, _, curRedD, purpBoundD] -> \_ ->
                        plet
                          ( pconstrOf
                              0
                              [ pI (pasInt # cursorD + 1)
                              , mapItemsD
                              , pconstant (B "")
                              , pconstant (B "")
                              , pemptyDataSummaryV1
                              , curRedD
                              , purpBoundD
                              ]
                          )
                          $ \nextRedeemersD ->
                            outHash #== pasByteStr # settleHashD
                              #&& outState #== pcontinueContextVerified stagedD (pcontextSuccessor # stagedD # nextRedeemersD)
                      _ -> \_ -> error "pfieldsN 7 binds seven fields"
              _ -> perror
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- 4. cek_context_item_data_finish_value ---------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_data_finish_value.main@.
vtCekContextItemDataFinishValue :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemDataFinishValue env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ resultD auxD outHash outState ->
    pfieldsN 2 (pconstrFields resultD) $ \case
      [verifiedD, summaryD] -> \_ ->
        pfieldsN 2 (pconstrFields verifiedD) $ \case
          [stagedD, nextItemD] -> \_ ->
            pfieldsN 2 (pconstrFields stagedD) $ \case
              [boundD, contextD] -> \_ ->
                pats [0, 7] (pconstrFields contextD) $ \case
                  [ctxStageD, ctxRedLeafD] ->
                    pats [1, 2] (pconstrFields nextItemD) $ \case
                      [modeD, itemStageD] ->
                        pguard
                          ( pauxiliaryIsBound # boundD # auxD
                              #&& pasInt # ctxStageD #== 9
                              #&& pasInt # itemStageD #== pconstant RedeemerItem.stageTerminal
                              #&& pasInt # modeD #/= pconstant RedeemerItem.modeDescriptor
                          )
                          $ pwithAuxRedeemerControl auxD
                          $ \currentD ->
                            pfieldsN 7 (pconstrFields currentD) $ \case
                              [cursorD, mapItemsD, _, activeLeafD, activePurpD, curRedD, purpBoundD] -> \_ ->
                                plet
                                  ( pconstrOf
                                      0
                                      [ pI (pasInt # cursorD + 1)
                                      , pprependDataPairSummary # activePurpD # summaryD # mapItemsD
                                      , pconstant (B "")
                                      , pconstant (B "")
                                      , pemptyDataSummaryV1
                                      , pif (pasByteStr # activeLeafD #== pasByteStr # ctxRedLeafD) summaryD curRedD
                                      , purpBoundD
                                      ]
                                  )
                                  $ \nextRedeemersD ->
                                    outHash #== pasByteStr # settleHashD
                                      #&& outState #== pcontinueContextVerified stagedD (pcontextSuccessor # stagedD # nextRedeemersD)
                              _ -> \_ -> error "pfieldsN 7 binds seven fields"
                      _ -> perror
                  _ -> perror
              _ -> \_ -> error "pfieldsN 2 binds two fields"
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- 5. cek_context_item_finalize ------------------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_finalize.main@.
vtCekContextItemFinalize :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemFinalize env = plam $ \finishHashD threadPolicyD ctx ->
  pwithVtContextStep env False (pasByteStr # threadPolicyD) ctx $ \_ verifiedD _ outHash outState ->
    plet (pat 1 (pconstrFields verifiedD)) $ \nextItemD ->
      pats [1, 2] (pconstrFields nextItemD) $ \case
        [modeD, itemStageD] ->
          pguard
            ( pasInt # itemStageD #== pconstant RedeemerItem.stageTerminal
                #&& pasInt # modeD #== pconstant RedeemerItem.modeData
            )
            $ pmatch (RedeemerItem.pfinalizeV1 # nextItemD)
            $ \case
              PJust summaryD ->
                outHash #== pasByteStr # finishHashD
                  #&& outState #== pitemValueResult verifiedD summaryD
              PNothing -> perror
        _ -> perror

-- 6. cek_context_item_hash ----------------------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_hash.main@.
vtCekContextItemHash :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemHash env = plam $ \finishHashD threadPolicyD ctx ->
  pwithVtContextStep env False (pasByteStr # threadPolicyD) ctx $ \_ verifiedD _ outHash outState ->
    plet (pat 1 (pconstrFields verifiedD)) $ \nextItemD ->
      pguard (pasInt # pat 2 (pconstrFields nextItemD) #/= pconstant RedeemerItem.stageTerminal) $
        outHash #== pasByteStr # finishHashD
          #&& outState #== pitemHashResult verifiedD (RedeemerItem.phashControlV1 # nextItemD)

-- 7. cek_context_item_return --------------------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_return.main@.
vtCekContextItemReturn :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemReturn env = plam $ \returnHashesD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ verifiedD auxD outHash outState ->
    pfieldsN 2 (pconstrFields verifiedD) $ \case
      [stagedD, nextItemD] -> \_ ->
        pfieldsN 2 (pconstrFields stagedD) $ \case
          [boundD, contextD] -> \_ ->
            pguard (pauxiliaryIsBound # boundD # auxD) $
              plet (pasInt # pat 0 (pconstrFields contextD)) $ \ctxStage ->
                pats [1, 2] (pconstrFields nextItemD) $ \case
                  [modeD, itemStageD] ->
                    plet (pasInt # itemStageD) $ \itemStage ->
                      plet
                        ( pif
                            (ctxStage #== 0)
                            (pif (itemStage #== pconstant RedeemerItem.stageTerminal) 1 0)
                            ( pguard (ctxStage #== 9) $
                                pif
                                  (itemStage #/= pconstant RedeemerItem.stageTerminal)
                                  2
                                  (pif (pasInt # modeD #== pconstant RedeemerItem.modeDescriptor) 3 4)
                            )
                        )
                        $ \route ->
                          outHash #== pasByteStr # pindexFrom0 route (pasList # returnHashesD)
                            #&& outState #== verifiedD
                  _ -> perror
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- 8. cek_context_item_selection_continue --------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_selection_continue.main@.
vtCekContextItemSelectionContinue :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemSelectionContinue env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ resultD auxD outHash outState ->
    pfieldsN 2 (pconstrFields resultD) $ \case
      [verifiedD, nextHashD] -> \_ ->
        pfieldsN 2 (pconstrFields verifiedD) $ \case
          [stagedD, nextItemD] -> \_ ->
            pfieldsN 2 (pconstrFields stagedD) $ \case
              [boundD, contextD] -> \_ ->
                pguard
                  ( pauxiliaryIsBound # boundD # auxD
                      #&& pasInt # pat 0 (pconstrFields contextD) #== 0
                      #&& pasInt # pat 2 (pconstrFields nextItemD) #/= pconstant RedeemerItem.stageTerminal
                  )
                  $ outHash #== pasByteStr # settleHashD
                    #&& outState #== pcontinueContextVerified stagedD (pupdateContextHash # contextD # (pasByteStr # nextHashD))
              _ -> \_ -> error "pfieldsN 2 binds two fields"
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- 9. cek_context_item_selection_finish ----------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_item_selection_finish.main@.
vtCekContextItemSelectionFinish :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextItemSelectionFinish env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ verifiedD auxD outHash outState ->
    pfieldsN 2 (pconstrFields verifiedD) $ \case
      [stagedD, nextItemD] -> \_ ->
        pfieldsN 3 (pconstrFields stagedD) $ \case
          [boundD, contextD, nativeD] -> \_ ->
            pguard (pauxiliaryIsBound # boundD # auxD) $
              pats [2, 13, 14] (pconstrFields nextItemD) $ \case
                [itemStageD, exMemD, exStepsD] ->
                  pfieldsN 11 (pconstrFields contextD) $ \case
                    [stageD, f1, f2, f3, f4, f5, f6, f7, _, _, _] -> \tail11 ->
                      pguard
                        ( pasInt # stageD #== 0
                            #&& pasInt # itemStageD #== pconstant RedeemerItem.stageTerminal
                        )
                        $ plet
                          ( pblake2b_256
                              # ( pconstant initialRedeemerCtxHashPrefix
                                    <> (pserialiseData # pat 10 (pconstrFields nativeD))
                                )
                          )
                        $ \initRedHash ->
                          plet
                            ( pforgetData
                                ( pconstrBuiltin
                                    # 0
                                    # foldr
                                      (\x acc -> pconsBuiltin # x # acc)
                                      tail11
                                      [pconstant (I 1), f1, f2, f3, f4, f5, f6, f7, pB initRedHash, exMemD, exStepsD]
                                )
                            )
                            $ \nextContextD ->
                              outHash #== pasByteStr # settleHashD
                                #&& outState #== pcontinueContextVerified stagedD nextContextD
                    _ -> \_ -> error "pfieldsN 11 binds eleven fields"
                _ -> perror
          _ -> \_ -> error "pfieldsN 3 binds three fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"
