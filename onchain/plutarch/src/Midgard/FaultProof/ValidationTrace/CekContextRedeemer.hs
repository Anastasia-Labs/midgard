{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace CEK context redeemer-selection validators (P121: 5
validators / 10 handlers, all @Env@-free):

* @fraud_proofs/validation_trace/cek_context_redeemer_begin.main@
  ('vtCekContextRedeemerBegin')
* @fraud_proofs/validation_trace/cek_context_redeemer_select_authenticate.main@
  ('vtCekContextRedeemerSelectAuthenticate')
* @fraud_proofs/validation_trace/cek_context_redeemer_select_initialize.main@
  ('vtCekContextRedeemerSelectInitialize')
* @fraud_proofs/validation_trace/cek_context_redeemer_select_hash.main@
  ('vtCekContextRedeemerSelectHash')
* @fraud_proofs/validation_trace/cek_context_redeemer_select_finish.main@
  ('vtCekContextRedeemerSelectFinish')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/one-step-context-redeemer-select.ts@
reads @ContextControl@, @NativeFacts@, and auxiliary evidence only and never
decodes spend redeemers. All 5 validators route through
'pcontinueValidationTrace' (@ProverOnly@) and enforce D2 same-name
sibling-thread uniqueness; unread trailing fields on @ContextAction@ are D1
@ShapeOnly@.

Key optimizations:

* 'vtCekContextRedeemerBegin' and 'vtCekContextRedeemerSelectHash' hash the
  initial redeemer-item control directly via 'RedeemerItem.pinitialControlHash'
  without constructing a 16-field @RedeemerItemProofControlV1@ or linking
  @CekData.Traverse@.
* 'vtCekContextRedeemerSelectAuthenticate' reuses the 6-field CBOR prefix from
  authenticating @control@ when hashing the updated @purpose_bound = frontier@
  on the tag-36 native-execution skip branch.
-}
module Midgard.FaultProof.ValidationTrace.CekContextRedeemer (
  vtCekContextRedeemerBegin,
  vtCekContextRedeemerSelectAuthenticate,
  vtCekContextRedeemerSelectInitialize,
  vtCekContextRedeemerSelectHash,
  vtCekContextRedeemerSelectFinish,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.ValidationMachine.CekContext (
  pauxiliaryIsBound,
  pcontextSuccessor,
  pcontinueContextVerified,
  pexecutionFrontier,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem (
  modeData,
  modeDescriptor,
  pinitialControlHash,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (ppurposeKindToRedeemerTag)
import Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  cekRedeemerContextDomain,
  pencodeCekRedeemerContextPrefix,
  pupdateContextHash,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (pwithVtContextStep)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.ScriptContext (pscriptPurposeSummary)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (
  pexecutionLeafHashUnchecked,
  ppurposeLeafHashUnchecked,
  predeemerItemLeafHash,
  predeemerItemLeafHashUnchecked,
 )
import Midgard.Lib.ValidationMerkle (pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Validators ------------------------------------------------------------------

{- | @fraud_proofs/validation_trace/cek_context_redeemer_begin.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextRedeemerBegin :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextRedeemerBegin env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ stagedD auxD outHash outState ->
    pats [0, 1, 2] (pconstrFields stagedD) $ \case
      [boundD, contextD, nativeD] ->
        pats [0, 3, 4, 7, 8] (pconstrFields contextD) $ \case
          [stageD, purpKindD, purpIdxD, redLeafD, redCtxHashD] ->
            pguard
              ( pasInt # stageD #== 0
                  #&& pasByteStr # redCtxHashD #== pconstant ""
                  #&& (pauxiliaryIsBound # boundD # auxD)
              )
              $ pconstr auxD $ \aTag aFs ->
                pguard (aTag #== 10) $
                  pfieldsN 5 aFs $ \case
                    [idxD, cntD, lenD, commD, sibsD] -> \more ->
                      pnoMore more $
                        plet (pasInt # idxD) $ \idx ->
                          plet (pasInt # cntD) $ \cnt ->
                            plet (pasInt # lenD) $ \len ->
                              plet (pasByteStr # commD) $ \comm ->
                                plet (predeemerItemLeafHash idx len comm) $ \leaf ->
                                  pats [8, 9] (pconstrFields nativeD) $ \case
                                    [redCntD, redPeaksD] ->
                                      plet (pasInt # redCntD) $ \redCnt ->
                                        pguard
                                          ( cnt #== redCnt
                                              #&& leaf #== (pasByteStr # redLeafD)
                                              #&& pverifyMembership # redCnt # (pasList # redPeaksD) # idx # leaf # (pasList # sibsD)
                                          )
                                          $ plet (pasInt # purpIdxD) $ \purpIdx ->
                                            plet
                                              ( pinitialControlHash
                                                  # pconstant modeDescriptor
                                                  # idx
                                                  # cnt
                                                  # len
                                                  # comm
                                                  # (ppurposeKindToRedeemerTag # (pasInt # purpKindD))
                                                  # purpIdx
                                              )
                                              $ \ctrlHash ->
                                                outHash #== pasByteStr # settleHashD
                                                  #&& outState #== pcontinueContextVerified stagedD (pupdateContextHash # contextD # ctrlHash)
                                    _ -> perror
                    _ -> \_ -> error "pfieldsN 5 binds five fields"
          _ -> perror
      _ -> perror

{- | @fraud_proofs/validation_trace/cek_context_redeemer_select_authenticate.main@.

Parameters: @initialize_script_hash@, @settle_script_hash@,
@computation_thread_policy_id@.
-}
vtCekContextRedeemerSelectAuthenticate :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtCekContextRedeemerSelectAuthenticate env = plam $ \initHashD settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ stagedD auxD outHash outState ->
    pats [0, 1, 2] (pconstrFields stagedD) $ \case
      [boundD, contextD, nativeD] ->
        pats [0, 8] (pconstrFields contextD) $ \case
          [stageD, redCtxHashD] ->
            pguard (pasInt # stageD #== 9 #&& (pauxiliaryIsBound # boundD # auxD)) $
              pconstr auxD $ \aTag aFs ->
                pnonEmpty aFs $ \ctrlD tailFs ->
                  pencodeCekRedeemerContextPrefix ctrlD $ \prefix6 purpBoundD scanHash ->
                    plet (pasInt # purpBoundD) $ \purpBound ->
                      pguard
                        ( scanHash #== pconstant ""
                            #&& pblake2b_256 # (pconstant cekRedeemerContextDomain <> prefix6 <> (pserialiseData # pI purpBound)) #== (pasByteStr # redCtxHashD)
                        )
                        $ plet (purpBound - 1) $ \frontier ->
                          pexecutionFrontier (pat 1 (pconstrFields boundD)) $ \execCnt execPeaks ->
                            pif
                              (aTag #== 17)
                              ( pfieldsN 10 tailFs $ \case
                                  [idxD, lenD, commD, pkD, piD, shD, subjD, langD, srcLeafD, sibsD] -> \more ->
                                    pnoMore more $
                                      plet (pasInt # idxD) $ \idx ->
                                        plet (pasInt # lenD) $ \len ->
                                          plet (pasByteStr # commD) $ \comm ->
                                            plet (pasInt # pkD) $ \pk ->
                                              plet (pasInt # piD) $ \piIdx ->
                                                plet (pasByteStr # shD) $ \sh ->
                                                  plet (pasByteStr # subjD) $ \subj ->
                                                    plet (predeemerItemLeafHashUnchecked idx len comm) $ \leaf ->
                                                      pguard
                                                        ( pverifyMembership
                                                            # execCnt
                                                            # execPeaks
                                                            # frontier
                                                            # pexecutionLeafHashUnchecked
                                                              (pasInt # langD)
                                                              (ppurposeLeafHashUnchecked pk piIdx sh subj)
                                                              (pasByteStr # srcLeafD)
                                                              leaf
                                                            # (pasList # sibsD)
                                                        )
                                                        $ outHash #== pasByteStr # initHashD
                                                          #&& outState
                                                            #== pconstrOf
                                                              0
                                                              [ stagedD
                                                              , ctrlD
                                                              , pI idx
                                                              , pat 8 (pconstrFields nativeD)
                                                              , pI len
                                                              , pB comm
                                                              , pB leaf
                                                              , pI frontier
                                                              , pI pk
                                                              , pI piIdx
                                                              , pB sh
                                                              , pB subj
                                                              ]
                                  _ -> \_ -> error "pfieldsN 10 binds ten fields"
                              )
                              ( pguard (aTag #== 36) $
                                  pfieldsN 3 tailFs $ \case
                                    [purpLeafD, srcLeafD, sibsD] -> \more ->
                                      pnoMore more $
                                        pguard
                                          ( pverifyMembership
                                              # execCnt
                                              # execPeaks
                                              # frontier
                                              # pexecutionLeafHashUnchecked 0 (pasByteStr # purpLeafD) (pasByteStr # srcLeafD) (pconstant "")
                                              # (pasList # sibsD)
                                          )
                                          $ plet
                                            (pblake2b_256 # (pconstant cekRedeemerContextDomain <> prefix6 <> (pserialiseData # pI frontier)))
                                            $ \nextRedHash ->
                                              outHash #== pasByteStr # settleHashD
                                                #&& outState #== pcontinueContextVerified stagedD (pupdateContextHash # contextD # nextRedHash)
                                    _ -> \_ -> error "pfieldsN 3 binds three fields"
                              )
          _ -> perror
      _ -> perror

{- | @fraud_proofs/validation_trace/cek_context_redeemer_select_initialize.main@.

Parameters: @hash_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextRedeemerSelectInitialize :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextRedeemerSelectInitialize env = plam $ \hashHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ pendingD auxD outHash outState ->
    pats [0, 8, 10, 11] (pconstrFields pendingD) $ \case
      [stagedD, pkD, shD, subjD] ->
        pats [0, 1] (pconstrFields stagedD) $ \case
          [boundD, contextD] ->
            pats [0, 1] (pconstrFields contextD) $ \case
              [stageD, langD] ->
                pguard (pasInt # stageD #== 9 #&& (pauxiliaryIsBound # boundD # auxD)) $
                  plet (pasInt # langD) $ \lang ->
                    plet (pasInt # pkD) $ \pk ->
                      plet
                        ( pmatch (pscriptPurposeSummary # pk # (pasByteStr # shD) # (pasByteStr # subjD) # (lang #== 128)) $ \case
                            PNothing -> pguard (pk #== 3 #&& lang #== 3) (pconstant (Constr 1 []))
                            PJust s -> pconstrOf 0 [s]
                        )
                        $ \purposeOptD ->
                          outHash #== pasByteStr # hashHashD
                            #&& outState #== pconstrOf 0 [pendingD, purposeOptD]
              _ -> perror
          _ -> perror
      _ -> perror

{- | @fraud_proofs/validation_trace/cek_context_redeemer_select_hash.main@.

Parameters: @finish_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextRedeemerSelectHash :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextRedeemerSelectHash env = plam $ \finishHashD threadPolicyD ctx ->
  pwithVtContextStep env False (pasByteStr # threadPolicyD) ctx $ \_ pendingD _ outHash outState ->
    pats [0, 1] (pconstrFields pendingD) $ \case
      [selD, purpOptD] ->
        plet
          ( pconstr purpOptD $ \pTag pFs ->
              pcaseInt pTag [pnonEmpty pFs (\_ more -> pnoMore more (pconstant modeData)), pnoMore pFs (pconstant modeDescriptor)]
          )
          $ \mode ->
            pats [2, 3, 4, 5, 8, 9] (pconstrFields selD) $ \case
              [itemIdxD, itemCntD, totLenD, itemCommD, pkD, piD] ->
                plet
                  ( pinitialControlHash
                      # mode
                      # (pasInt # itemIdxD)
                      # (pasInt # itemCntD)
                      # (pasInt # totLenD)
                      # (pasByteStr # itemCommD)
                      # (ppurposeKindToRedeemerTag # (pasInt # pkD))
                      # (pasInt # piD)
                  )
                  $ \initHash ->
                    outHash #== pasByteStr # finishHashD
                      #&& outState #== pconstrOf 0 [selD, purpOptD, pB initHash]
              _ -> perror
      _ -> perror

{- | @fraud_proofs/validation_trace/cek_context_redeemer_select_finish.main@.

Parameters: @settle_script_hash@, @computation_thread_policy_id@.
-}
vtCekContextRedeemerSelectFinish :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextRedeemerSelectFinish env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ pendingD auxD outHash outState ->
    pats [0, 1, 2] (pconstrFields pendingD) $ \case
      [selD, purpOptD, initHashD] ->
        pats [0, 1, 6, 7] (pconstrFields selD) $ \case
          [stagedD, curRedCtrlD, redLeafD, purpFrontierD] ->
            pats [0, 1] (pconstrFields stagedD) $ \case
              [boundD, contextD] ->
                pguard (pasInt # pat 0 (pconstrFields contextD) #== 9 #&& (pauxiliaryIsBound # boundD # auxD)) $
                  pfieldsN 7 (pconstrFields curRedCtrlD) $ \case
                    [cursorD, mapItemsD, _, _, actPurpD, curRedD, _] -> \_ ->
                      plet
                        ( pconstr purpOptD $ \pTag pFs ->
                            pcaseInt pTag [pnonEmpty pFs (\s more -> pnoMore more s), pnoMore pFs actPurpD]
                        )
                        $ \nextActPurp ->
                          plet
                            ( pconstrOf
                                0
                                [ cursorD
                                , mapItemsD
                                , initHashD
                                , redLeafD
                                , nextActPurp
                                , curRedD
                                , purpFrontierD
                                ]
                            )
                            $ \nextRedeemers ->
                              outHash #== pasByteStr # settleHashD
                                #&& outState #== pcontinueContextVerified stagedD (pcontextSuccessor # stagedD # nextRedeemers)
                    _ -> \_ -> error "pfieldsN 7 binds seven fields"
              _ -> perror
          _ -> perror
      _ -> perror
