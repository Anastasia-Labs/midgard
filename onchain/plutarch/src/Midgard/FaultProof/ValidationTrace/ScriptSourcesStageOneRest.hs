{-# LANGUAGE OverloadedStrings #-}

{- | Validation-trace ScriptSources stage-one redeemer pipeline validators
(Batch 2: 7 real blueprint validators, 14 handlers `.spend` + `.else`) under
@onchain/aiken/validators/fraud-proofs/validation-trace/@:

* @script_sources_stage_one_redeemer_cek_envelope.main@ ('vtSsS1RedeemerCekEnvelope')
* @script_sources_stage_one_redeemer_cek_settlement.main@ ('vtSsS1RedeemerCekSettlement')
* @script_sources_stage_one_redeemer_envelope_v1.main@ ('vtSsS1RedeemerEnvelopeV1')
* @script_sources_stage_one_redeemer_execution_settlement_v1.main@ ('vtSsS1RedeemerExecutionSettlementV1')
* @script_sources_stage_one_redeemer_outer_normalizer_v1.main@ ('vtSsS1RedeemerOuterNormalizerV1')
* @script_sources_stage_one_redeemer_source_authenticator.main@ ('vtSsS1RedeemerSourceAuthenticator')
* @script_sources_stage_one_redeemer_traversal_normalizer_v1.main@ ('vtSsS1RedeemerTraversalNormalizerV1')

All 7 validators are @Env@-free and enforce @ThreadFee maxDisputeMoveFeeLovelace@
and D2 same-name sibling-thread uniqueness via 'pcontinueValidationTraceUnpacked'
(and 'pthreadInput'). Six use @ProverOnly@;
'vtSsS1RedeemerExecutionSettlementV1' uses @Anyone@.

Off-chain decoder audit: @demo/midgard-fault-proofs/src/@ never decodes spend
redeemers for any of these 7 validators.
-}
module Midgard.FaultProof.ValidationTrace.ScriptSourcesStageOneRest (
  vtSsS1RedeemerCekEnvelope,
  vtSsS1RedeemerCekSettlement,
  vtSsS1RedeemerEnvelopeV1,
  vtSsS1RedeemerExecutionSettlementV1,
  vtSsS1RedeemerOuterNormalizerV1,
  vtSsS1RedeemerSourceAuthenticator,
  vtSsS1RedeemerTraversalNormalizerV1,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (Anyone, ProverOnly))
import Midgard.FaultProof.ValidationMachine.ScriptSources.ItemNormalization (
  pauxiliaryItemFields,
  pcheckedOptionalTraversalCbor,
  pexecutionOutput,
  pexecutorIndex,
  prawDataHash,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem (
  modeData,
  modeDescriptor,
  pauthenticateSourceWindow,
  phashOuterWithCheckedOptionalTraversal,
  pprevalidatedNextSourceSpan,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerNorm (
  auxiliaryIdentityDomain,
  cekContextCarrier,
  envelopeDomain,
  finishDataFamily,
  foldMapFamily,
  invalidFamily,
  pcanonicalActionHashV1,
  pcanonicalAuxiliaryHashV1,
  pcanonicalItemActionHashWithCbor,
  pcarrierIdentity,
  penvelopeCommitmentV1,
  penvelopeStateIsBoundV1,
  pexecutionAttestationIsBoundToEnvelopeV1,
  pexecutionAttestationSettlementIsExactV1,
  pverifyRawEnvelopeV1,
  scriptSourcesCarrier,
  version,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phaseScriptSources,
  pstructuralTransitionIsValid,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
  phashOneStepEvidence,
  ppreparedResolutionIsWellFormed,
  pwithVtSpendUnpacked,
 )
import Midgard.Lib.Context (pscriptHashOf)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I))

-- Shared thread-continuation & list helpers -----------------------------------

-- | Spend-only validation-trace continuation parameterized by 'Mover'.
pcontinueStageOne ::
  Env ->
  Mover ->
  Term s PData ->
  Term s PData ->
  ( Term s PData ->
    ( Term s PInteger ->
      Term s PInteger ->
      (Term s PByteString -> Term s PData -> Term s PByteString -> Term s PData -> Term s PBool) ->
      Term s PBool
    ) ->
    Term s PBool
  ) ->
  Term s PUnit
pcontinueStageOne env mover threadPolicyData ctx runAction =
  plet (pasByteStr # threadPolicyData) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \tx ownRef proverD expiryHeaderD stateD action ->
      runAction action $ \inIdx outIdx kBody ->
        pcontinueValidationTraceUnpacked
          env
          mover
          threadPolicy
          proverD
          expiryHeaderD
          inIdx
          outIdx
          ownRef
          tx
          $ \inAddr _ _ outputScriptHash outputState ->
            kBody (pscriptHashOf inAddr) stateD outputScriptHash outputState

-- | Index into a @PBuiltinList PData@ at runtime integer @idx@ (failing if out of range).
pindexAt :: Term s (PBuiltinList PData :--> PInteger :--> PData)
pindexAt = phoistAcyclic $
  pfix $ \self -> plam $ \xs idx ->
    pguard (0 #<= idx) $
      pcaseList xs perror $ \x rest ->
        pif (idx #== 0) x (self # rest # (idx - 1))

-- 1. script_sources_stage_one_redeemer_cek_envelope.main ----------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_envelope.main@.

Parameters in blueprint order: @deployment_id@,
@traversal_normalizer_script_hash@, @outer_normalizer_script_hash@,
@semantic_executor_script_hashes@, @settlement_script_hash@,
@computation_thread_policy_id@.
-}
vtSsS1RedeemerCekEnvelope ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerCekEnvelope env = plam $ \depIdD travNormD outerNormD execHashesD settleD threadPolicyD ctx ->
  pcontinueStageOne env ProverOnly threadPolicyD ctx $ \action k ->
    pfieldsN 6 (pconstrFields action) $ \case
      [inIdxD, outIdxD, witnessD, curCtrlHD, nextCtrlHD, famD] -> \_ ->
        k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash pendingD outputScriptHash outputState ->
          plet (pasInt # famD) $ \family ->
            pguard (pconstant foldMapFamily #<= family #&& family #<= pconstant finishDataFamily) $
              pfieldsN 4 (pconstrFields pendingD) $ \case
                [_stagedD, curD, itemWitHD, nextD] -> \_ ->
                  plet (pserialiseData # witnessD) $ \witCbor ->
                    pguard (pblake2b_256 # witCbor #== pasByteStr # itemWitHD) $
                      plet (pasByteStr # depIdD) $ \depId ->
                        plet (pasByteStr # travNormD) $ \travNorm ->
                          plet (pasByteStr # outerNormD) $ \outerNorm ->
                            plet (pasByteStr # settleD) $ \settleH ->
                              plet (pasByteStr # curCtrlHD) $ \curCtrlH ->
                                plet (pasByteStr # nextCtrlHD) $ \nextCtrlH ->
                                  plet (pserialiseData # curD) $ \curCbor ->
                                    plet
                                      ( pblake2b_256
                                          # ( pconstant (auxiliaryIdentityDomain <> "\xd9\x05\x0b\x9f\xd8\x7a\x80")
                                                <> (curCbor <> (witCbor <> pconstant "\xff"))
                                            )
                                      )
                                      $ \canonAuxH ->
                                        plet (pcanonicalItemActionHashWithCbor # curCbor # witnessD # witCbor # family) $ \canonActH ->
                                          plet (pcarrierIdentity pendingD) $ \carId ->
                                            plet (prawDataHash nextD) $ \nextDataH ->
                                              plet (pasByteStr # (pindexAt # (pasList # execHashesD) # (pexecutorIndex # curD # witnessD # family))) $ \execH ->
                                                pats [3, 4] (pconstrFields curD) $ \case
                                                  [itemIdxD, itemCntD] ->
                                                    plet
                                                      ( penvelopeCommitmentV1
                                                          depId
                                                          (pconstant cekContextCarrier)
                                                          carId
                                                          family
                                                          canonAuxH
                                                          canonActH
                                                          curCtrlH
                                                          nextCtrlH
                                                          (pasInt # itemIdxD)
                                                          (pasInt # itemCntD)
                                                          inputScriptHash
                                                          travNorm
                                                          outerNorm
                                                          execH
                                                          settleH
                                                          nextDataH
                                                      )
                                                      $ \commitment ->
                                                        outputScriptHash #== travNorm
                                                          #&& outputState
                                                            #== pconstrOf
                                                              0
                                                              [ pconstant (I version)
                                                              , pconstant (B envelopeDomain)
                                                              , depIdD
                                                              , pconstant (I cekContextCarrier)
                                                              , pendingD
                                                              , pB carId
                                                              , pB nextDataH
                                                              , famD
                                                              , pB canonAuxH
                                                              , pB canonActH
                                                              , curCtrlHD
                                                              , nextCtrlHD
                                                              , itemIdxD
                                                              , itemCntD
                                                              , pB inputScriptHash
                                                              , travNormD
                                                              , outerNormD
                                                              , pB execH
                                                              , settleD
                                                              , pB commitment
                                                              ]
                                                  _ -> perror
                _ -> \_ -> perror
      _ -> \_ -> perror

-- 2. script_sources_stage_one_redeemer_cek_settlement.main --------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_cek_settlement.main@.

Parameters in blueprint order: @deployment_id@,
@expected_traversal_normalizer_script_hash@,
@expected_outer_normalizer_script_hash@, @expected_executor_script_hashes@,
@return_script_hash@, @computation_thread_policy_id@.
-}
vtSsS1RedeemerCekSettlement ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerCekSettlement env = plam $ \depIdD expTravNormD expOuterNormD expExecHsD retHashD threadPolicyD ctx ->
  pcontinueStageOne env ProverOnly threadPolicyD ctx $ \action k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, origEnvD] -> \_ ->
        k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash stateD outputScriptHash outputState ->
          pats [3, 4, 6, 7] (pconstrFields origEnvD) $ \case
            [carD, baseD, expNextDataHD, actFamD] ->
              pguard
                ( pasInt # carD #== pconstant cekContextCarrier
                    #&& pasInt # actFamD #<= pconstant finishDataFamily
                )
                $ pconstr baseD
                $ \bTag bFs ->
                  pguard (bTag #== 0) $
                    pfieldsN 4 bFs $ \case
                      [stagedD, _icD, _iwhD, claimedNextD] -> \moreB ->
                        pnoMore moreB $
                          pguard (prawDataHash claimedNextD #== pasByteStr # expNextDataHD) $
                            outputScriptHash #== pasByteStr # retHashD
                              #&& outputState #== pconstrOf 0 [stagedD, claimedNextD]
                              #&& pexecutionAttestationIsBoundToEnvelopeV1
                                stateD
                                origEnvD
                                (pasByteStr # depIdD)
                                (pasByteStr # pat 4 (pconstrFields stateD))
                                (pasByteStr # expTravNormD)
                                (pasByteStr # expOuterNormD)
                                (pasList # expExecHsD)
                                inputScriptHash
                      _ -> \_ -> perror
            _ -> perror
      _ -> \_ -> perror

-- 3. script_sources_stage_one_redeemer_envelope_v1.main -----------------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_envelope_v1.main@.

Parameters in blueprint order: @deployment_id@,
@traversal_normalizer_script_hash@, @outer_normalizer_script_hash@,
@semantic_executor_script_hashes@, @settlement_script_hash@,
@computation_thread_policy_id@.
-}
vtSsS1RedeemerEnvelopeV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerEnvelopeV1 env = plam $ \depIdD travNormD outerNormD execHashesD settleD threadPolicyD ctx ->
  pcontinueStageOne env ProverOnly threadPolicyD ctx $ \action k ->
    pfieldsN 6 (pconstrFields action) $ \case
      [inIdxD, outIdxD, transD, auxD, expNextHD, actFamD] -> \_ ->
        k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash baseD outputScriptHash outputState ->
          plet (pasByteStr # travNormD) $ \travNorm ->
            pfieldsN 3 (pconstrFields baseD) $ \case
              [_bVerD, resD, evHashD] -> \_ ->
                plet (pat 1 (pconstrFields resD)) $ \preStateD ->
                  pauxiliaryItemFields auxD $ \curD witD ->
                    plet (pasInt # actFamD) $ \actFam ->
                      plet (pasByteStr # (pindexAt # (pasList # execHashesD) # (pexecutorIndex # curD # witD # actFam))) $ \execH ->
                        outputScriptHash #== travNorm
                          #&& plengthBS # inputScriptHash #== 28
                          #&& pconstrTag (pat 7 (pconstrFields preStateD)) #== pconstant phaseScriptSources
                          #&& phashOneStepEvidence transD auxD #== pasByteStr # evHashD
                          #&& ppreparedResolutionIsWellFormed # baseD
                          #&& pstructuralTransitionIsValid # preStateD # transD
                          #&& plet (pasByteStr # expNextHD)
                            ( \expNextH ->
                                pmatch (pverifyRawEnvelopeV1 # preStateD # transD # auxD # expNextH # actFam) $ \case
                                  PNothing -> pconstant False
                                  PJust factsD ->
                                    pfieldsN 5 (pconstrFields factsD) $ \case
                                      [curPendHD, redCntD, redTotCntD, canonAuxHD, canonActHD] -> \_ ->
                                        plet (pcarrierIdentity baseD) $ \carId ->
                                          plet
                                            ( penvelopeCommitmentV1
                                                (pasByteStr # depIdD)
                                                (pconstant scriptSourcesCarrier)
                                                carId
                                                actFam
                                                (pasByteStr # canonAuxHD)
                                                (pasByteStr # canonActHD)
                                                (pasByteStr # curPendHD)
                                                expNextH
                                                (pasInt # redCntD)
                                                (pasInt # redTotCntD)
                                                inputScriptHash
                                                travNorm
                                                (pasByteStr # outerNormD)
                                                execH
                                                (pasByteStr # settleD)
                                                (pconstant "")
                                            )
                                            $ \commitment ->
                                              outputState
                                                #== pconstrOf
                                                  0
                                                  [ pconstant (I version)
                                                  , pconstant (B envelopeDomain)
                                                  , depIdD
                                                  , pconstant (I scriptSourcesCarrier)
                                                  , baseD
                                                  , pB carId
                                                  , pconstant (B "")
                                                  , actFamD
                                                  , canonAuxHD
                                                  , canonActHD
                                                  , curPendHD
                                                  , expNextHD
                                                  , redCntD
                                                  , redTotCntD
                                                  , pB inputScriptHash
                                                  , travNormD
                                                  , outerNormD
                                                  , pB execH
                                                  , settleD
                                                  , pB commitment
                                                  ]
                                      _ -> \_ -> perror
                            )
              _ -> \_ -> perror
      _ -> \_ -> perror

-- 4. script_sources_stage_one_redeemer_execution_settlement_v1.main -----------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_execution_settlement_v1.main@.

Parameters in blueprint order: @deployment_id@,
@expected_traversal_normalizer_script_hash@,
@expected_outer_normalizer_script_hash@, @expected_executor_script_hashes@,
@expected_award_script_hash@, @computation_thread_policy_id@.

Note: uses 'Anyone' mover (matches Aiken).
-}
vtSsS1RedeemerExecutionSettlementV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerExecutionSettlementV1 env = plam $ \depIdD expTravNormD expOuterNormD expExecHsD expAwardD threadPolicyD ctx ->
  pcontinueStageOne env Anyone threadPolicyD ctx $ \action k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, envD] -> \_ ->
        k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash stateD outputScriptHash outputState ->
          pexecutionAttestationSettlementIsExactV1
            stateD
            envD
            (pasByteStr # depIdD)
            (pasByteStr # pat 4 (pconstrFields stateD))
            (pasByteStr # expTravNormD)
            (pasByteStr # expOuterNormD)
            (pasList # expExecHsD)
            inputScriptHash
            (pasByteStr # expAwardD)
            outputScriptHash
            outputState
      _ -> \_ -> perror

-- 5. script_sources_stage_one_redeemer_outer_normalizer_v1.main ---------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_outer_normalizer_v1.main@.

Parameters in blueprint order: @deployment_id@, @computation_thread_policy_id@,
@source_authenticator_script_hash@.
-}
vtSsS1RedeemerOuterNormalizerV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerOuterNormalizerV1 env = plam $ \depIdD threadPolicyD srcAuthD ctx ->
  pcontinueStageOne env ProverOnly threadPolicyD ctx $ \action k ->
    pfieldsN 2 (pconstrFields action) $ \case
      [inIdxD, outIdxD] -> \_ ->
        k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash stateD outputScriptHash outputState ->
          pfieldsN 6 (pconstrFields stateD) $ \case
            [checkingNextD, envD, curCtrlD, claimedNextD, witHD, checkedTravCborD] -> \_ ->
              pats [2, 3, 7, 10, 11, 12, 13, 15, 16] (pconstrFields envD) $ \case
                [eDepD, eCarD, eFamD, eCurPendHD, eExpNextHD, eRedCntD, eRedTotD, eTravNormD, eOuterNormD] ->
                  pguard
                    ( pasByteStr # eDepD #== pasByteStr # depIdD
                        #&& inputScriptHash #== pasByteStr # eOuterNormD
                    )
                    $ plet (pasByteStr # checkedTravCborD)
                    $ \checkedCbor ->
                      pif
                        (pconstrTag checkingNextD #== 1)
                        ( pguard
                            ( phashOuterWithCheckedOptionalTraversal # claimedNextD # checkedCbor #== pasByteStr # eExpNextHD
                                #&& outputScriptHash #== pasByteStr # srcAuthD
                            )
                            (outputState #== pconstrOf 0 [envD, curCtrlD, claimedNextD, witHD])
                        )
                        ( pats [1, 3, 4] (pconstrFields curCtrlD) $ \case
                            [cModeD, cItemIdxD, cItemCntD] ->
                              plet (pasInt # eCarD) $ \car ->
                                plet (pasInt # cModeD) $ \mode ->
                                  pguard
                                    ( pif
                                        (car #== pconstant scriptSourcesCarrier)
                                        (mode #== pconstant modeData)
                                        (car #== pconstant cekContextCarrier #&& (mode #== pconstant modeDescriptor #|| mode #== pconstant modeData))
                                        #&& pasInt # cItemIdxD #== pasInt # eRedCntD
                                        #&& pasInt # cItemCntD #== pasInt # eRedTotD
                                        #&& phashOuterWithCheckedOptionalTraversal # curCtrlD # checkedCbor #== pasByteStr # eCurPendHD
                                    )
                                    $ pif
                                      (pasInt # eFamD #== pconstant invalidFamily)
                                      ( pguard
                                          ( car #== pconstant scriptSourcesCarrier
                                              #&& claimedNextD #== pconstant (Constr 1 [])
                                              #&& outputScriptHash #== pasByteStr # srcAuthD
                                          )
                                          (outputState #== pconstrOf 0 [envD, curCtrlD, curCtrlD, witHD])
                                      )
                                      ( pguard
                                          (outputScriptHash #== pasByteStr # eTravNormD)
                                          (outputState #== pconstrOf 0 [envD, curCtrlD, claimedNextD, witHD])
                                      )
                            _ -> perror
                        )
                _ -> perror
            _ -> \_ -> perror
      _ -> \_ -> perror

-- 6. script_sources_stage_one_redeemer_source_authenticator.main --------------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_source_authenticator.main@.

Parameters in blueprint order: @deployment_id@, @computation_thread_policy_id@.
-}
vtSsS1RedeemerSourceAuthenticator ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerSourceAuthenticator env = plam $ \depIdD threadPolicyD ctx ->
  pcontinueStageOne env ProverOnly threadPolicyD ctx $ \action k ->
    pfieldsN 3 (pconstrFields action) $ \case
      [inIdxD, outIdxD, witnessD] -> \_ ->
        k (pasInt # inIdxD) (pasInt # outIdxD) $ \_inputScriptHash stateD outputScriptHash outputState ->
          pfieldsN 4 (pconstrFields stateD) $ \case
            [envD, curCtrlD, nextCtrlD, witHD] -> \_ ->
              pats [2, 7, 17] (pconstrFields envD) $ \case
                [eDepD, eFamD, eExecD] ->
                  plet (pasByteStr # witHD) $ \witH ->
                    pguard
                      ( pasByteStr # eDepD #== pasByteStr # depIdD
                          #&& outputScriptHash #== pasByteStr # eExecD
                          #&& prawDataHash witnessD #== witH
                      )
                      $ plet
                        ( pmatch (pprevalidatedNextSourceSpan # curCtrlD) $ \case
                            PNothing -> pconstant (Constr 1 [])
                            PJust spD -> pconstrOf 0 [spD]
                        )
                      $ \spanOptD ->
                        pconstr (pauthenticateSourceWindow # curCtrlD # spanOptD # witnessD) $ \aTag aFs ->
                          pguard (aTag #== 0) $
                            pnonEmpty aFs $ \srcBytesOptD _ ->
                              plet (pexecutionOutput # envD # witH) $ \outD ->
                                plet (pat 0 (pconstrFields witnessD)) $ \witActD ->
                                  pconstr witActD $ \wActTag wActFs ->
                                    pif
                                      (wActTag #== 2)
                                      ( pif
                                          (pasInt # eFamD #== pconstant invalidFamily)
                                          ( pguard (nextCtrlD #== curCtrlD) $
                                              outputState #== pconstrOf 0 [outD, curCtrlD, nextCtrlD, witActD, srcBytesOptD]
                                          )
                                          ( pnonEmpty wActFs $ \travActD moreWA ->
                                              pnoMore moreWA $
                                                pfieldsN 16 (pconstrFields curCtrlD) $ \case
                                                  [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, curTrOpt] -> \_ ->
                                                    pconstr curTrOpt $ \ctTag ctFs ->
                                                      pguard (ctTag #== 0) $
                                                        pnonEmpty ctFs $ \curTravD _ ->
                                                          pconstr (pat 15 (pconstrFields nextCtrlD)) $ \ntTag ntFs ->
                                                            pguard (ntTag #== 0) $
                                                              pnonEmpty ntFs $ \nextTravD _ ->
                                                                pguard
                                                                  ( nextCtrlD
                                                                      #== pconstrOf
                                                                        0
                                                                        [v, m, st, ii, ic, tl, cm, et, ep, pt, pi', doff, dlen, em, es, pconstrOf 0 [nextTravD]]
                                                                  )
                                                                  $ outputState #== pconstrOf 0 [outD, curTravD, nextTravD, travActD, srcBytesOptD]
                                                  _ -> \_ -> perror
                                          )
                                      )
                                      (outputState #== pconstrOf 0 [outD, curCtrlD, nextCtrlD, witActD, srcBytesOptD])
                _ -> perror
            _ -> \_ -> perror
      _ -> \_ -> perror

-- 7. script_sources_stage_one_redeemer_traversal_normalizer_v1.main -----------

{- | @fraud_proofs/validation_trace/script_sources_stage_one_redeemer_traversal_normalizer_v1.main@.

Parameters in blueprint order: @deployment_id@, @computation_thread_policy_id@.
-}
vtSsS1RedeemerTraversalNormalizerV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PUnit)
vtSsS1RedeemerTraversalNormalizerV1 env = plam $ \depIdD threadPolicyD ctx ->
  pcontinueStageOne env ProverOnly threadPolicyD ctx $ \action k ->
    pconstr action $ \aTag aFs ->
      pif
        (aTag #== 0)
        ( pfieldsN 4 aFs $ \case
            [inIdxD, outIdxD, auxD, claimedNextD] -> \_ ->
              k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash envD outputScriptHash outputState ->
                pats [3, 6, 7, 8, 9, 14, 15, 16] (pconstrFields envD) $ \case
                  [eCarD, eExpNextDataHD, eFamD, eAuxHD, eActHD, eBindD, eTravNormD, eOuterNormD] ->
                    plet (pasInt # eFamD) $ \fam ->
                      pguard
                        ( penvelopeStateIsBoundV1 # envD # (pasByteStr # depIdD) # (pasByteStr # eBindD)
                            #&& inputScriptHash #== pasByteStr # eTravNormD
                            #&& pcanonicalAuxiliaryHashV1 auxD #== pasByteStr # eAuxHD
                            #&& pcanonicalActionHashV1 # auxD # fam #== pasByteStr # eActHD
                        )
                        $ pauxiliaryItemFields auxD
                        $ \curD witD ->
                          pconstr curD $ \cTag _ ->
                            pguard
                              ( cTag #== 0
                                  #&& ( pasInt # eCarD #== pconstant scriptSourcesCarrier
                                          #|| prawDataHash claimedNextD #== pasByteStr # eExpNextDataHD
                                      )
                              )
                              $ outputScriptHash #== pasByteStr # eOuterNormD
                                #&& outputState
                                  #== pconstrOf
                                    0
                                    [ pconstant (Constr 0 [])
                                    , envD
                                    , curD
                                    , claimedNextD
                                    , pB (prawDataHash witD)
                                    , pB (pcheckedOptionalTraversalCbor # curD)
                                    ]
                  _ -> perror
            _ -> \_ -> perror
        )
        ( pguard (aTag #== 1) $
            pfieldsN 2 aFs $ \case
              [inIdxD, outIdxD] -> \_ ->
                k (pasInt # inIdxD) (pasInt # outIdxD) $ \inputScriptHash curCheckedD outputScriptHash outputState ->
                  pfieldsN 4 (pconstrFields curCheckedD) $ \case
                    [envD, curCtrlD, claimedNextD, witHD] -> \_ ->
                      pats [2, 15, 16] (pconstrFields envD) $ \case
                        [eDepD, eTravNormD, eOuterNormD] ->
                          pconstr claimedNextD $ \nTag _ ->
                            pguard
                              ( nTag #== 0
                                  #&& pasByteStr # eDepD #== pasByteStr # depIdD
                                  #&& inputScriptHash #== pasByteStr # eTravNormD
                              )
                              $ outputScriptHash #== pasByteStr # eOuterNormD
                                #&& outputState
                                  #== pconstrOf
                                    0
                                    [ pconstant (Constr 1 [])
                                    , envD
                                    , curCtrlD
                                    , claimedNextD
                                    , witHD
                                    , pB (pcheckedOptionalTraversalCbor # claimedNextD)
                                    ]
                        _ -> perror
                    _ -> \_ -> perror
              _ -> \_ -> perror
        )
