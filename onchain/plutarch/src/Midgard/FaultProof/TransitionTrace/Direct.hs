{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Batch 1 of the @fraud_proofs/transition_trace@ family (11 validators / 22
handlers — all nine spend validators plus both L1-event timing withdraw yields):

* @fraud_proofs/transition_trace/control_v1.main@ ('transitionTraceControlV1')
* @fraud_proofs/transition_trace/duplicate_v1.main@ ('transitionTraceDuplicateV1')
* @fraud_proofs/transition_trace/forced_v1.main@ ('transitionTraceForcedV1')
* @fraud_proofs/transition_trace/source_v1.main@ ('transitionTraceSourceV1')
* @fraud_proofs/transition_trace/withdrawal_v1.main@ ('transitionTraceWithdrawalV1')
* @fraud_proofs/transition_trace/route_v1.main@ ('transitionTraceRouteV1')
* @fraud_proofs/transition_trace/accepted_transaction_v1.main@ ('transitionTraceAcceptedTransactionV1')
* @fraud_proofs/transition_trace/deposit_v1.main@ ('transitionTraceDepositV1')
* @fraud_proofs/transition_trace/l1_event_v1.main@ ('transitionTraceL1EventV1')
* @fraud_proofs/transition_trace/l1_event_yield.timing@ ('transitionTraceL1EventYieldTiming')
* @fraud_proofs/transition_trace/l1_event_yield.forced_timing@ ('transitionTraceL1EventYieldForcedTiming')
-}
module Midgard.FaultProof.TransitionTrace.Direct (
  transitionTraceControlV1,
  transitionTraceDuplicateV1,
  transitionTraceForcedV1,
  transitionTraceSourceV1,
  transitionTraceWithdrawalV1,
  transitionTraceRouteV1,
  transitionTraceAcceptedTransactionV1,
  transitionTraceDepositV1,
  transitionTraceL1EventV1,
  transitionTraceL1EventYieldTiming,
  transitionTraceL1EventYieldForcedTiming,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Common (prequireCompletedFraudWitness)
import Midgard.FaultProof.Step (Final (..), Finish (..), Move (..), classicStep, finalStep)
import Midgard.FaultProof.StructuredDataCarriage (presolve)
import Midgard.FaultProof.Thread (Mover (ProverOnly), Thread (..), ValueRule (Preserve))
import Midgard.FaultProof.TransitionTrace.Proof (
  depositAssemblyRole,
  depositProjectionRole,
  depositReplayRole,
  depositScanRole,
  depositSummariesRole,
  depositValueRole,
  l2AssemblyRole,
  l2DeleteRole,
  l2OpenRole,
  l2OutputStepRole,
  l2OutputsRole,
  l2ReplayRole,
  l2ScanRole,
  l2SummariesRole,
  l2ValueRole,
  pcarriageChunks,
  pcarriageFields,
  pcarriageRead,
  pdispatchL1Event,
  pinitialYieldState,
  pinitialYieldStateStructured,
  poneStepWitness,
  presolveL1EventProof,
  proleForL1Event,
  ptimedEventFault,
  pupdateYieldState,
  pvalidateControlFaultProof,
  pvalidateDepositOneStepBinding,
  pvalidateDuplicateFaultProof,
  pvalidateForcedFaultProof,
  pvalidateForcedL1EventFault,
  pvalidateForcedValidOneStepBinding,
  pvalidateL2OneStepBinding,
  pvalidateSourceFaultProof,
  pvalidateTransitionHeaderEnvelope,
  pvalidateWithdrawalFaultProof,
  pverifyYieldCarriageEnvelope,
  pyieldStructuredCommitment,
 )
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Context (
  pindexFrom0,
  pinput,
  poutput,
  ptokens,
  txInputs,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txValidRange,
  txWithdrawals,
 )
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pcaseList,
  pcheck,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.Hub (phubFields, phubStateQueue)
import Midgard.Lib.Mpf (pwithdrawOnly)
import Midgard.Lib.ScriptDecode.Exec (pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (I))

-- Shared builder for the 5 direct final_v1 spend validators -------------------

directFinalV1 ::
  (Term s PData -> Term s PByteString -> Term s PBool) ->
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
directFinalV1 validate = plam $ \threadPolicy proofPolicy proofAddress ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs]
    ( \finish ->
        pats [0, 2] finish.arguments $ \case
          [outIdxD, proofIdxD] ->
            finish.closes (pasInt # outIdxD) (pasInt # proofIdxD)
              #&& pconstr
                finish.thread.state
                ( \oTag oFs ->
                    oTag #== 0
                      #&& plet
                        ( plet (pat 0 oFs) $ \stateD ->
                            pconstr stateD $ \sTag sFs ->
                              pcaseInt
                                sTag
                                [ -- 0: Inline TransitionFaultProof (legacy)
                                  stateD
                                , -- 1: Carried state Constr 1 [B headerHash28]; StructuredDataCarriage at arguments[3]
                                  pnonEmpty sFs $ \expHashD sRest ->
                                    pnoMore sRest $
                                      plet (presolve # pat 3 finish.arguments # (pasList # finish.field txReferenceInputs)) $ \proofD ->
                                        pconstr proofD $ \pTag pFs ->
                                          pguard (pTag #== 0 #&& pasByteStr # pat 0 pFs #== pasByteStr # expHashD) proofD
                                ]
                        )
                        (\proofD -> validate proofD finish.thread.name)
                )
          _ -> perror
    )
    ctx

-- 1..5: control_v1, duplicate_v1, forced_v1, source_v1, withdrawal_v1 ---------

transitionTraceControlV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceControlV1 = directFinalV1 pvalidateControlFaultProof

transitionTraceDuplicateV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceDuplicateV1 = directFinalV1 pvalidateDuplicateFaultProof

transitionTraceForcedV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceForcedV1 = directFinalV1 pvalidateForcedFaultProof

transitionTraceSourceV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceSourceV1 = directFinalV1 pvalidateSourceFaultProof

transitionTraceWithdrawalV1 :: Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceWithdrawalV1 = directFinalV1 pvalidateWithdrawalFaultProof

-- 6. route_v1.main ------------------------------------------------------------
-- params: final_validator_script_hashes, computation_thread_token_policy_id

prouteIndex :: Term s PData -> Term s PInteger
prouteIndex proofD =
  pconstr (pat 2 (pconstrFields proofD)) $ \fTag fFs ->
    pcaseInt
      fTag
      [ 0 -- 0: TraceBoundaryFault
      , 0 -- 1: TraceLinkFault
      , 0 -- 2: EventToStepMismatch
      , 1 -- 3: SourceMembershipMismatch
      , -- 4: InvalidOneStepTransition { witness }
        pconstr (pat 0 fFs) $ \wTag _ ->
          pcaseInt
            wTag
            [ 2 -- 0: ValidWithdrawalTransition
            , 2 -- 1: InvalidWithdrawalNoOpTransition
            , 3 -- 2: InvalidForcedTransactionNoOpTransition
            , 5 -- 3: ValidDepositTransition
            , 4 -- 4: L2TransactionTransition
            , 4 -- 5: ValidForcedTransactionTransition
            ]
      , 6 -- 5: OmittedDueL1Event
      , 7 -- 6: DuplicateTraceEvent
      , 6 -- 7: OutOfWindowSourceEvent
      , 0 -- 8: CountFault
      , 3 -- 9: StepFeeFault
      ]

transitionTraceRouteV1 :: Term s (PData :--> PData :--> PData :--> PUnit)
transitionTraceRouteV1 = plam $ \finalHashesD threadPolicy ctx ->
  classicStep
    threadPolicy
    [txReferenceInputs]
    ( \action continue ->
        pconstr action $ \actTag actFs ->
          pfieldsN 2 actFs $ \case
            [inIdxD, outIdxD] -> \afterIdxs ->
              continue (pasInt # inIdxD) (pasInt # outIdxD) $ \move ->
                pguard (pisNone # move.thread.state) $
                  pcaseInt
                    actTag
                    [ -- 0: Legacy Args { input_index, output_index, inline_proof_opt, ref_indices }
                      pfieldsN 2 afterIdxs $ \case
                        [proofOptD, refIdxsD] -> \_ ->
                          pconstr proofOptD $ \pTag pFs ->
                            pcaseInt
                              pTag
                              [ -- 0: Some(inline_proof)
                                pguard (pisEmpty (pasList # refIdxsD)) $
                                  plet (pat 0 pFs) $ \inlineProofD ->
                                    plet (prouteIndex inlineProofD) $ \idx ->
                                      pguard (idx #/= 4 #&& idx #/= 5) $
                                        move.nextHash #== pasByteStr # pindexFrom0 idx (pasList # finalHashesD)
                                          #&& move.nextState #== inlineProofD
                              , -- 1: None -> proof_carriage.open
                                plet (pcarriageChunks # (pasList # refIdxsD) # (pasList # move.field txReferenceInputs)) $ \bytes ->
                                  pconstr move.nextState $ \nsTag nsFs ->
                                    pguard (nsTag #== 0) $
                                      pfieldsN 3 nsFs $ \case
                                        [hashD, headerD, faultD] -> \nsRest ->
                                          pcaseList
                                            nsRest
                                            ( -- 3-field TransitionFaultProof: L1Event (fTag == 5 || 7) or
                                              -- InvalidOneStepTransition withdrawal (fTag == 4, wTag == 0 || 1),
                                              -- envelope CBOR decode
                                              pguard (pdecode # pconstant envelopeBound # bytes #== move.nextState) $
                                                pconstr faultD $ \fTag fFs ->
                                                  pnonEmpty fFs $ \witnessD wRest ->
                                                    pnoMore wRest $
                                                      pguard (pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # move.thread.name) $
                                                        pconstr witnessD $ \wTag _ ->
                                                          plet
                                                            ( pif
                                                                (fTag #== 5 #|| fTag #== 7)
                                                                (pguard (0 #<= wTag #&& wTag #<= 2) 6)
                                                                (pguard (fTag #== 4 #&& (wTag #== 0 #|| wTag #== 1)) 2)
                                                            )
                                                            $ \idx ->
                                                              move.nextHash #== pasByteStr # pindexFrom0 idx (pasList # finalHashesD)
                                            )
                                            ( \_ _ ->
                                                -- 21-field final_yield.State: yield carriage (fTag == 4), zero-allocation CBOR scan
                                                pverifyYieldCarriageEnvelope bytes move.thread.name $ \wTag ->
                                                  plet
                                                    ( pif
                                                        (wTag #== 3)
                                                        1
                                                        (pif (wTag #== 4) 0 (pguard (wTag #== 5) 2))
                                                    )
                                                    $ \kind ->
                                                      plet (pif (kind #== 1) 5 4) $ \idx ->
                                                        move.nextHash #== pasByteStr # pindexFrom0 idx (pasList # finalHashesD)
                                                          #&& move.nextState #== pinitialYieldState kind (pblake2b_256 # bytes)
                                            )
                                        _ -> \_ -> perror
                              ]
                        _ -> \_ -> perror
                    , -- 1: StructuredCarriage { input_index, output_index, evidence }
                      -- Resolves TransitionFaultProof via StructuredDataCarriage.presolve (zero CBOR pdecode)
                      -- and routes ALL 8 finals with compact datums.
                      pnonEmpty afterIdxs $ \evidenceD _ ->
                        plet (presolve # evidenceD # (pasList # move.field txReferenceInputs)) $ \proofD ->
                          pconstr proofD $ \pTag pFs ->
                            pguard (pTag #== 0) $
                              pfieldsN 3 pFs $ \case
                                [hashD, headerD, faultD] -> \pRest ->
                                  pnoMore pRest $
                                    pguard (pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # move.thread.name) $
                                      plet (prouteIndex proofD) $ \idx ->
                                        move.nextHash #== pasByteStr # pindexFrom0 idx (pasList # finalHashesD)
                                          #&& pif
                                            (idx #== 4 #|| idx #== 5)
                                            ( pconstr faultD $ \_ fFs ->
                                                pconstr (pat 0 fFs) $ \wTag _ ->
                                                  plet (pif (idx #== 5) 1 (pif (wTag #== 4) 0 (pguard (wTag #== 5) 2))) $ \kind ->
                                                    move.nextState
                                                      #== pinitialYieldStateStructured kind (pyieldStructuredCommitment # proofD)
                                            )
                                            ( pif
                                                (idx #== 6)
                                                ( pconstr faultD $ \_ fFs ->
                                                    pnonEmpty fFs $ \wD wRest ->
                                                      pnoMore wRest $
                                                        pconstr wD $ \wTag _ ->
                                                          pguard (0 #<= wTag #&& wTag #<= 2) $
                                                            move.nextState #== pconstrOf 1 [hashD, pI wTag]
                                                )
                                                (move.nextState #== pconstrOf 1 [hashD])
                                            )
                                _ -> \_ -> perror
                    ]
            _ -> \_ -> perror
    )
    ctx

-- Shared helper for requiring an authenticated zero yield from tx fields ------

pcheckYieldFrom ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PBool ->
  Term s PBool
pcheckYieldFrom authPolicy role idx refsD withdrawalsD k =
  pinput (pindexFrom0 idx (pasList # refsD)) $ \_ yieldRef ->
    poutput yieldRef $ \_ value _ referenceScript ->
      pconstr referenceScript $ \scriptTag scriptFields ->
        pcaseInt
          scriptTag
          [ plet (pasByteStr # pat 0 scriptFields) $ \scriptHash ->
              pnonEmpty (pasMap # value) (\_ rest -> psoleTokenRole # role # (ptokens # authPolicy # rest))
                #&& pzeroWithdrawal # scriptHash # (pasMap # withdrawalsD)
                #&& k
          ]
  where
    psoleTokenRole = phoistAcyclic $ plam $ \r tokens ->
      pnonEmpty tokens $ \entry more ->
        pnoMore more $
          punpair entry $ \nm qty -> pasByteStr # nm #== r #&& pasInt # qty #== 1
    pzeroWithdrawal = phoistAcyclic $ pfix $ \self -> plam $ \sh ws ->
      pnonEmpty ws $ \entry rest ->
        punpair entry $ \cred amt ->
          pconstr cred $ \cTag cFs ->
            pif (cTag #== 1 #&& pasByteStr # pat 0 cFs #== sh) (pasInt # amt #== 0) (self # sh # rest)

-- 7. accepted_transaction_v1.main ---------------------------------------------
-- params: thread_policy, proof_policy, proof_addr, ref_script_auth_policy

transitionTraceAcceptedTransactionV1 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceAcceptedTransactionV1 = plam $ \threadPolicy proofPolicy proofAddress authPolicyD ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs, txWithdrawals]
    ( \finish ->
        pconstr finish.thread.state $ \oTag oFs ->
          pguard (oTag #== 0) $
            plet (pat 0 oFs) $ \stateD ->
              pats [0, 1, 2] (pconstrFields stateD) $ \case
                [kindD, phaseD, commitD] ->
                  plet (pasInt # kindD) $ \kind ->
                    pguard (kind #== 0 #|| kind #== 2) $
                      plet (pasInt # phaseD) $ \phase ->
                        pats [0, 2, 3, 4] finish.arguments $ \case
                          [outIdxD, proofIdxD, yieldIdxsD, proofRefIdxsD] ->
                            plet (pasByteStr # authPolicyD) $ \authPolicy ->
                              pif
                                (phase #== 5)
                                ( finish.closes (pasInt # outIdxD) (pasInt # proofIdxD)
                                    #&& pnonEmpty
                                      (pasList # yieldIdxsD)
                                      ( \yIdxD yRest ->
                                          pnoMore yRest $
                                            pcheckYieldFrom
                                              authPolicy
                                              (pconstant l2ReplayRole)
                                              (pasInt # yIdxD)
                                              (finish.field txReferenceInputs)
                                              (finish.field txWithdrawals)
                                              (pconstant True)
                                      )
                                )
                                ( let roleForPhase =
                                        pcaseInt
                                          phase
                                          [ pconstant l2OpenRole -- 0
                                          , pconstant l2DeleteRole -- 1
                                          , pconstant l2ScanRole -- 2
                                          , pconstant l2AssemblyRole -- 3
                                          , pconstant l2ReplayRole -- 4
                                          , perror -- 5 (handled above)
                                          , perror -- 6 (handled above)
                                          , pconstant l2ValueRole -- 7
                                          , pconstant l2SummariesRole -- 8
                                          , perror -- 9 (deposit only)
                                          , pconstant l2OutputsRole -- 10
                                          , pconstant l2OutputStepRole -- 11
                                          ]
                                   in finish.moves
                                        ProverOnly
                                        Preserve
                                        (pasInt # outIdxD)
                                        ( \nextHash nextState ->
                                            nextHash #== finish.thread.ownHash
                                              #&& pif
                                                (phase #== 6)
                                                ( pisEmpty (pasList # yieldIdxsD)
                                                    #&& nextState #== pupdateYieldState stateD [(1, pconstant (I 0))]
                                                    #&& pcarriageFields
                                                      (pcarriageRead commitD proofRefIdxsD (pasList # finish.field txReferenceInputs))
                                                      ( \headerD faultD ->
                                                          plet (kind #== 2) $ \forced ->
                                                            pfieldsN 3 (poneStepWitness faultD (pif forced 5 4)) $ \case
                                                              [tpD, evD, srcD] -> \wRest ->
                                                                pnoMore wRest $
                                                                  pif
                                                                    forced
                                                                    (pvalidateForcedValidOneStepBinding # headerD # tpD # evD # srcD)
                                                                    (pvalidateL2OneStepBinding # headerD # tpD # evD # srcD)
                                                              _ -> \_ -> perror
                                                      )
                                                )
                                                ( pnonEmpty (pasList # yieldIdxsD) $ \yIdxD yRest ->
                                                    pnoMore yRest $
                                                      pcheckYieldFrom
                                                        authPolicy
                                                        roleForPhase
                                                        (pasInt # yIdxD)
                                                        (finish.field txReferenceInputs)
                                                        (finish.field txWithdrawals)
                                                        (pconstant True)
                                                )
                                        )
                                )
                          _ -> perror
                _ -> perror
    )
    ctx

-- 8. deposit_v1.main ----------------------------------------------------------
-- params: thread_policy, proof_policy, proof_addr, ref_script_auth_policy, hub_oracle (Env)

transitionTraceDepositV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceDepositV1 env = plam $ \threadPolicy proofPolicy proofAddress authPolicyD hubOracleD ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs, txWithdrawals, txValidRange]
    ( \finish ->
        pconstr finish.thread.state $ \oTag oFs ->
          pguard (oTag #== 0) $
            plet (pat 0 oFs) $ \stateD ->
              pats [0, 1, 2] (pconstrFields stateD) $ \case
                [kindD, phaseD, commitD] ->
                  pguard (pasInt # kindD #== 1) $
                    plet (pasInt # phaseD) $ \phase ->
                      pats [0, 1, 2, 3, 4, 9] finish.arguments $ \case
                        [outIdxD, hubIdxD, proofIdxD, yieldIdxsD, proofRefIdxsD, compWitnessOptD] ->
                          plet (pasByteStr # authPolicyD) $ \authPolicy ->
                            pif
                              (phase #== 5)
                              ( pnonEmpty (pasList # yieldIdxsD) $ \yIdxD yRest ->
                                  pnoMore yRest $
                                    pcheckYieldFrom
                                      authPolicy
                                      (pconstant depositReplayRole)
                                      (pasInt # yIdxD)
                                      (finish.field txReferenceInputs)
                                      (finish.field txWithdrawals)
                                      ( finish.closes (pasInt # outIdxD) (pasInt # proofIdxD)
                                          #&& pconstr
                                            compWitnessOptD
                                            ( \cTag cFs ->
                                                cTag #== 0
                                                  #&& prequireCompletedFraudWitness
                                                    env
                                                    (phubStateQueue (pasByteStr # hubOracleD) (pasList # finish.field txReferenceInputs) (pasInt # hubIdxD))
                                                    finish.thread.name
                                                    (pat 0 cFs)
                                                    (pasList # finish.field txOutputs)
                                                    (pasList # finish.field txReferenceInputs)
                                                    (finish.field txValidRange)
                                            )
                                      )
                              )
                              ( finish.moves ProverOnly Preserve (pasInt # outIdxD) $ \nextHash nextState ->
                                  nextHash #== finish.thread.ownHash
                                    #&& pif
                                      (phase #== 6)
                                      ( pisEmpty (pasList # yieldIdxsD)
                                          #&& nextState #== pupdateYieldState stateD [(1, pconstant (I 0))]
                                          #&& pcarriageFields
                                            (pcarriageRead commitD proofRefIdxsD (pasList # finish.field txReferenceInputs))
                                            ( \headerD faultD ->
                                                pfieldsN 4 (poneStepWitness faultD 3) $ \case
                                                  [tpD, evD, srcD, _] -> \wRest ->
                                                    pnoMore wRest $
                                                      pvalidateDepositOneStepBinding # headerD # tpD # evD # srcD
                                                  _ -> \_ -> perror
                                            )
                                      )
                                      ( let roleForPhase =
                                              pcaseInt
                                                phase
                                                [ pconstant depositProjectionRole -- 0
                                                , perror -- 1
                                                , pconstant depositScanRole -- 2
                                                , pconstant depositAssemblyRole -- 3
                                                , pconstant depositReplayRole -- 4
                                                , perror -- 5 (handled above)
                                                , perror -- 6 (handled above)
                                                , pconstant depositValueRole -- 7
                                                , pconstant depositSummariesRole -- 8
                                                , pconstant depositReplayRole -- 9
                                                , pconstant depositProjectionRole -- 10
                                                ]
                                         in pnonEmpty (pasList # yieldIdxsD) $ \yIdxD yRest ->
                                              pnoMore yRest $
                                                pcheckYieldFrom
                                                  authPolicy
                                                  roleForPhase
                                                  (pasInt # yIdxD)
                                                  (finish.field txReferenceInputs)
                                                  (finish.field txWithdrawals)
                                                  (pconstant True)
                                      )
                              )
                        _ -> perror
                _ -> perror
    )
    ctx

-- 9. l1_event_v1.main ---------------------------------------------------------
-- params: thread_policy, proof_policy, proof_addr, ref_script_auth_policy, hub_oracle (Env)

transitionTraceL1EventV1 ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceL1EventV1 env = plam $ \threadPolicy proofPolicy proofAddress authPolicyD hubOracleD ctx ->
  finalStep
    Final {proofPolicy, proofAddress, threadPolicy}
    [txReferenceInputs, txWithdrawals, txValidRange]
    ( \finish ->
        pats [0, 1, 2, 4, 5] finish.arguments $ \case
          [outIdxD, hubIdxD, proofIdxD, compWitnessD, yieldIdxD] ->
            finish.closes (pasInt # outIdxD) (pasInt # proofIdxD)
              #&& prequireCompletedFraudWitness
                env
                (phubStateQueue (pasByteStr # hubOracleD) (pasList # finish.field txReferenceInputs) (pasInt # hubIdxD))
                finish.thread.name
                compWitnessD
                (pasList # finish.field txOutputs)
                (pasList # finish.field txReferenceInputs)
                (finish.field txValidRange)
              #&& pconstr
                finish.thread.state
                ( \oTag oFs ->
                    oTag #== 0
                      #&& pcheckYieldFrom
                        (pasByteStr # authPolicyD)
                        (proleForL1Event (pat 0 oFs))
                        (pasInt # yieldIdxD)
                        (finish.field txReferenceInputs)
                        (finish.field txWithdrawals)
                        (pconstant True)
                )
          _ -> perror
    )
    ctx

-- Shared thread-token name extractor for l1_event_yield.{timing,forced_timing}

pthreadAssetNameOf :: Term s PByteString -> Term s PData -> Term s PByteString
pthreadAssetNameOf threadPolicy inpD =
  pinput inpD $ \_ out ->
    poutput out $ \_ val _ _ ->
      pnonEmpty (pasMap # val) $ \_ rest ->
        pnonEmpty (ptokens # threadPolicy # rest) $ \entry more ->
          pnoMore more $
            punpair entry $ \nm qty ->
              pguard (pasInt # qty #== 1) (pasByteStr # nm)

-- 10. l1_event_yield.timing ---------------------------------------------------
-- params: dispatcher, thread_policy, hub_oracle, dep_ret_addr, wd_ret_addr, inline_limit, max_payload_bytes (Env)

transitionTraceL1EventYieldTiming ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceL1EventYieldTiming env =
  plam $ \dispatcherD threadPolicyD hubOracleD depRetAddrD wdRetAddrD inlineLimitD maxPayloadD ctx ->
    pwithdrawOnly ctx $ \tx _ ->
      pats [txInputs, txReferenceInputs, txValidRange, txRedeemers] tx $ \case
        [inputsD, refsD, rangeD, redsD] ->
          pdispatchL1Event (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \inpD _ stateOptD argsD ->
            pconstr stateOptD $ \oTag oFs ->
              pguard (oTag #== 0) $
                plet (pasList # refsD) $ \refs ->
                  plet (presolveL1EventProof (pat 0 oFs) argsD refs) $ \proofD ->
                    pfieldsN 3 (pconstrFields proofD) $ \case
                      [hashD, headerD, faultD] -> \rRest ->
                        pnoMore rRest $
                          pconstr faultD $ \fTag fFs ->
                            pnonEmpty fFs $ \witnessD wRest ->
                              pnoMore wRest $
                                plet (pthreadAssetNameOf (pasByteStr # threadPolicyD) inpD) $ \assetName ->
                                  pguard (pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName) $
                                    pats [2, 4] (pconstrFields argsD) $ \case
                                      [hubIdxD, evRefD] ->
                                        pats [7, 8, 17, 18] (phubFields (pasByteStr # hubOracleD) refs (pasInt # hubIdxD)) $ \case
                                          [depPolD, wdPolD, depAddrD, wdAddrD] ->
                                            plet (pasInt # inlineLimitD) $ \inlineLimit ->
                                              plet (pasInt # maxPayloadD) $ \maxPayload ->
                                                pcheck $
                                                  pconstr witnessD $ \wTag wFs ->
                                                    pnonEmpty wFs $ \srcD sRest ->
                                                      pnoMore sRest $
                                                        ptimedEventFault
                                                          env
                                                          tx
                                                          rangeD
                                                          fTag
                                                          wTag
                                                          depPolD
                                                          wdPolD
                                                          depAddrD
                                                          wdAddrD
                                                          depRetAddrD
                                                          wdRetAddrD
                                                          evRefD
                                                          inlineLimit
                                                          maxPayload
                                                          headerD
                                                          srcD
                                          _ -> perror
                                      _ -> perror
                      _ -> \_ -> perror
        _ -> perror

-- 11. l1_event_yield.forced_timing --------------------------------------------
-- params: dispatcher, computation_thread_policy, hub_oracle

transitionTraceL1EventYieldForcedTiming ::
  Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceL1EventYieldForcedTiming = plam $ \dispatcherD threadPolicyD hubOracleD ctx ->
  pwithdrawOnly ctx $ \tx _ ->
    pats [txInputs, txReferenceInputs, txRedeemers] tx $ \case
      [inputsD, refsD, redsD] ->
        pdispatchL1Event (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \inpD _ stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pasList # refsD) $ \refs ->
                plet (presolveL1EventProof (pat 0 oFs) argsD refs) $ \proofD ->
                  pfieldsN 3 (pconstrFields proofD) $ \case
                    [hashD, headerD, faultD] -> \rRest ->
                      pnoMore rRest $
                        pconstr faultD $ \fTag fFs ->
                          pnonEmpty fFs $ \witnessD wRest ->
                            pnoMore wRest $
                              plet (pthreadAssetNameOf (pasByteStr # threadPolicyD) inpD) $ \assetName ->
                                pguard (pvalidateTransitionHeaderEnvelope # (pasByteStr # hashD) # headerD # assetName) $
                                  pats [2, 4] (pconstrFields argsD) $ \case
                                    [hubIdxD, evRefD] ->
                                      pfieldsN 2 (pconstrFields evRefD) $ \case
                                        [orderIdxD, extOptD] -> \_ ->
                                          pguard (pisNone # extOptD) $
                                            pconstr witnessD $ \wTag wFs ->
                                              pguard (wTag #== 2) $
                                                pfieldsN 4 wFs $ \case
                                                  [_, evAssetD, valD, srcD] -> \wRest2 ->
                                                    pnoMore wRest2 $
                                                      plet (pasByteStr # pat 9 (phubFields (pasByteStr # hubOracleD) refs (pasInt # hubIdxD))) $ \txOrderPol ->
                                                        pcheck $
                                                          pvalidateForcedL1EventFault
                                                            headerD
                                                            fTag
                                                            (pasByteStr # evAssetD)
                                                            valD
                                                            srcD
                                                            txOrderPol
                                                            refs
                                                            (pasInt # orderIdxD)
                                                  _ -> \_ -> perror
                                        _ -> \_ -> perror
                                    _ -> perror
                    _ -> \_ -> perror
      _ -> perror
