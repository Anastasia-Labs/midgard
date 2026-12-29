{-# LANGUAGE OverloadedStrings #-}

{- | Remaining validation-trace CEK context validators (P156 + P157: 14
validators \/ 28 handlers, all @Env@-free, completing 34\/34 = 100% of
@cek_context_*@):

P156 (8 stage & fold validators):

* @fraud_proofs/validation_trace/cek_context_assemble.main@ ('vtCekContextAssemble')
* @fraud_proofs/validation_trace/cek_context_mint_init.main@ ('vtCekContextMintInit')
* @fraud_proofs/validation_trace/cek_context_mint_item.main@ ('vtCekContextMintItem')
* @fraud_proofs/validation_trace/cek_context_observer_fold.main@ ('vtCekContextObserverFold')
* @fraud_proofs/validation_trace/cek_context_output.main@ ('vtCekContextOutput')
* @fraud_proofs/validation_trace/cek_context_reference.main@ ('vtCekContextReference')
* @fraud_proofs/validation_trace/cek_context_signer.main@ ('vtCekContextSigner')
* @fraud_proofs/validation_trace/cek_context_spend.main@ ('vtCekContextSpend')

P157 (6 control, entry, observer-auth, seed, settle, and tx-info validators):

* @fraud_proofs/validation_trace/cek_context_control.main@ ('vtCekContextControl')
* @fraud_proofs/validation_trace/cek_context_observer_authenticate.main@ ('vtCekContextObserverAuthenticate')
* @fraud_proofs/validation_trace/cek_context_seed.main@ ('vtCekContextSeed')
* @fraud_proofs/validation_trace/cek_context_settle.main@ ('vtCekContextSettle')
* @fraud_proofs/validation_trace/cek_context_step_semantic_v1.main@ ('vtCekContextStepSemanticV1')
* @fraud_proofs/validation_trace/cek_context_tx_info.main@ ('vtCekContextTxInfo')

Off-chain decoder audit:
@demo/midgard-fault-proofs/src/validation-trace-dispute/one-step-context*.ts@
only encodes @VerifyContext@ spend redeemers and never decodes them. All 14
validators route through 'pcontinueValidationTrace' (13 @ProverOnly@,
@cek_context_settle.main@ @Anyone@) and enforce D2 same-name sibling-thread
uniqueness; unread trailing fields on @ContextAction@ are D1 @ShapeOnly@.

Optimizations over the Aiken sources:

* 'vtCekContextObserverAuthenticate' opens fixed-stride field 3 once via
  @pmaterialisedFieldView EnvelopeFixed (Commitment txId reqObsHash)@ instead of
  Aiken's double open (@machine_field_count@ + @open_machine_field_item@) and
  never links the variable-width CBOR field walker.
* 'vtCekContextSettle' factors 'pencodeCekWitnessV1' into a single shared
  continuation across both @ContinueContext@ and @StartExecution@ branches so
  the 25-field 'pencodeNativeScriptsControlV1' encoder is compiled once rather
  than duplicated.
-}
module Midgard.FaultProof.ValidationTrace.CekContextRest (
  -- * P156 (8 stage & fold validators)
  vtCekContextAssemble,
  vtCekContextMintInit,
  vtCekContextMintItem,
  vtCekContextObserverFold,
  vtCekContextOutput,
  vtCekContextReference,
  vtCekContextSigner,
  vtCekContextSpend,

  -- * P157 (6 control, auth, seed, settle, entry, and tx-info validators)
  vtCekContextControl,
  vtCekContextObserverAuthenticate,
  vtCekContextSeed,
  vtCekContextSettle,
  vtCekContextStepSemanticV1,
  vtCekContextTxInfo,
) where

import Midgard.Env (Env)
import Midgard.FaultProof.Thread (Mover (Anyone, ProverOnly))
import Midgard.FaultProof.ValidationMachine.CekContext (
  pauxiliaryIsBound,
  pcontinueContextVerified,
  pnativeFacts,
  pnextAssemble,
  pnextMintInit,
  pnextMintItem,
  pnextObserver,
  pnextOutput,
  pnextResolved,
  pnextSigner,
  pnextTxInfo,
  pseedHash,
  pstartExecutionVerified,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  pcekContextControlFromCbor,
  pcekContextControlIsWellFormed,
  pencodeCekContextControlV1,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  pencodeCekWitnessV1,
  pnativeScriptsControlFromData,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  pcekControlIsContextStepV1,
  pcekWitnessControlToData,
  pcekWitnessControlV1,
  pcekWitnessIsWellFormedV1Fast,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phaseCek,
 )
import Midgard.FaultProof.ValidationTrace.Resolution (
  pcontinueValidationTraceUnpacked,
  phashOneStepEvidence,
  ppreparedResolutionIsWellFormed,
  pwinningResolution,
  pwithVtContextStep,
  pwithVtSpendUnpacked,
 )
import Midgard.Lib.Cek.Machine.Core (startupCpu, startupMemory)
import Midgard.Lib.ProtocolParams (pfindProtocolParamsSlotConfig)
import Midgard.Lib.Context (pindexFrom0, txReferenceInputs)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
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
  (#||),
 )
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pdecodeTxCompactViewV1)
import Midgard.Lib.NativeTx.FieldAccess.Doors (
  Envelope (EnvelopeFixed),
  Source (Commitment),
  emptyFieldCommitment,
  pmaterialisedFieldView,
 )
import Midgard.Lib.NativeTx.FieldAccess.Views (FieldView (..), pfieldItemCount, pfieldItemExtent)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (Constr))

-- Shared spend skeletons ------------------------------------------------------

-- | Shared body for staged @ContinueContext@ step validators checking
-- @staged.context.stage == expectedStage@ and @auxiliary_is_bound@.
pstagedContinueValidator ::
  Env ->
  Integer ->
  (Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PData) ->
  Term s (PData :--> PData :--> PData :--> PUnit)
pstagedContinueValidator env expectedStage computeNext = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ stagedD auxD outHash outState ->
    pfieldsN 3 (pconstrFields stagedD) $ \case
      [boundD, contextD, nativeD] -> \_ ->
        pguard
          ( pasInt # pat 0 (pconstrFields contextD) #== pconstant expectedStage
              #&& pauxiliaryIsBound # boundD # auxD
          )
          $ outHash #== pasByteStr # settleHashD
            #&& outState #== pcontinueContextVerified stagedD (computeNext boundD contextD nativeD auxD)
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- P156: 8 stage & fold validators ---------------------------------------------

-- | @fraud_proofs/validation_trace/cek_context_assemble.main@ (stage 11).
vtCekContextAssemble :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextAssemble env =
  pstagedContinueValidator env 11 $ \boundD contextD _ auxD ->
    pnextAssemble # contextD # (pasByteStr # pat 3 (pconstrFields boundD)) # auxD

-- | @fraud_proofs/validation_trace/cek_context_mint_init.main@ (stage 6).
vtCekContextMintInit :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextMintInit env =
  pstagedContinueValidator env 6 $ \_ contextD nativeD auxD ->
    pnextMintInit # contextD # nativeD # auxD

-- | @fraud_proofs/validation_trace/cek_context_mint_item.main@ (stage 8).
vtCekContextMintItem :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextMintItem env =
  pstagedContinueValidator env 8 $ \_ contextD nativeD auxD ->
    pnextMintItem # contextD # nativeD # auxD

-- | @fraud_proofs/validation_trace/cek_context_observer_fold.main@ (stage 5).
vtCekContextObserverFold :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextObserverFold env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ pendingD auxD outHash outState ->
    pfieldsN 2 (pconstrFields pendingD) $ \case
      [stagedD, openingD] -> \_ ->
        pfieldsN 2 (pconstrFields stagedD) $ \case
          [boundD, contextD] -> \_ ->
            pguard
              ( pasInt # pat 0 (pconstrFields contextD) #== 5
                  #&& pauxiliaryIsBound # boundD # auxD
              )
              $ outHash #== pasByteStr # settleHashD
                #&& outState #== pconstrOf 0 [stagedD, pnextObserver # stagedD # openingD]
          _ -> \_ -> error "pfieldsN 2 binds two fields"
      _ -> \_ -> error "pfieldsN 2 binds two fields"

-- | @fraud_proofs/validation_trace/cek_context_output.main@ (stage 3).
vtCekContextOutput :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextOutput env =
  pstagedContinueValidator env 3 $ \_ contextD nativeD auxD ->
    pnextOutput # contextD # nativeD # auxD

-- | @fraud_proofs/validation_trace/cek_context_reference.main@ (stage 1).
vtCekContextReference :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextReference env =
  pstagedContinueValidator env 1 $ \_ contextD nativeD auxD ->
    pnextResolved # contextD # nativeD # auxD # 1

-- | @fraud_proofs/validation_trace/cek_context_signer.main@ (stage 4).
vtCekContextSigner :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextSigner env =
  pstagedContinueValidator env 4 $ \_ contextD nativeD auxD ->
    pnextSigner # contextD # nativeD # auxD

-- | @fraud_proofs/validation_trace/cek_context_spend.main@ (stage 2).
vtCekContextSpend :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextSpend env =
  pstagedContinueValidator env 2 $ \_ contextD nativeD auxD ->
    pnextResolved # contextD # nativeD # auxD # 0

-- P157: 6 control, auth, seed, settle, entry, and tx-info validators ----------

-- | @fraud_proofs/validation_trace/cek_context_control.main@.
vtCekContextControl :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextControl env = plam $ \stageHashesD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ boundD auxD outHash outState ->
    plet (pat 1 (pconstrFields boundD)) $ \cekD ->
      pats [0, 1, 2, 6, 7, 8] (pconstrFields cekD) $ \case
        [nativeCtrlD, ctxCborD, execCurD, progHashD, cpuLimD, memLimD] ->
          plet (pasByteStr # ctxCborD) $ \ctxCbor ->
            plet (pcekContextControlFromCbor # ctxCbor) $ \contextD ->
              pats [0, 5, 8] (pconstrFields contextD) $ \case
                [stageD, ctxScriptHashD, redCtxHashD] ->
                  plet (pasInt # stageD) $ \stage ->
                    pguard
                      ( pauxiliaryIsBound # boundD # auxD
                          #&& pasInt # execCurD #< pasInt # pat 20 (pconstrFields nativeCtrlD)
                          #&& pasInt # cpuLimD #== 0
                          #&& pasInt # memLimD #== 0
                          #&& pasByteStr # progHashD #== pasByteStr # ctxScriptHashD
                          #&& ctxCbor #== pencodeCekContextControlV1 # contextD
                          #&& pcekContextControlIsWellFormed # nativeCtrlD # contextD
                          #&& stage #/= 7
                      )
                      $ plet
                        ( pif
                            (stage #== 0)
                            (pif (pasByteStr # redCtxHashD #== pconstant "") 0 1)
                            ( pif
                                (1 #<= stage #&& stage #<= 6)
                                (stage + 1)
                                ( pif
                                    (stage #== 8)
                                    8
                                    ( pif
                                        (stage #== 9)
                                        (pif (pconstrTag auxD #== 18) 1 9)
                                        stage
                                    )
                                )
                            )
                        )
                      $ \route ->
                        outHash #== pasByteStr # pindexFrom0 route (pasList # stageHashesD)
                          #&& outState #== pconstrOf 0 [boundD, contextD, pnativeFacts # nativeCtrlD, execCurD]
                _ -> perror
        _ -> perror

-- | @fraud_proofs/validation_trace/cek_context_observer_authenticate.main@.
vtCekContextObserverAuthenticate :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtCekContextObserverAuthenticate env = plam $ \foldHashD threadPolicyD certPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \txFields stagedD auxD outHash outState ->
    pfieldsN 3 (pconstrFields stagedD) $ \case
      [boundD, contextD, nativeD] -> \_ ->
        pats [0, 15, 16] (pconstrFields contextD) $ \case
          [stageD, obsCntD, obsItemsD] ->
            pguard
              ( pasInt # stageD #== 5
                  #&& pauxiliaryIsBound # boundD # auxD
              )
              $ pats [3, 4] (pconstrFields boundD)
              $ \case
                [txIdD, srcKindD] ->
                  plet (pat 0 (pconstrFields nativeD)) $ \compactD ->
                    plet (pasByteStr # txIdD) $ \txId ->
                      pdecodeTxCompactViewV1 (pconstrTag srcKindD) (pasByteStr # compactD) $ \txView ->
                            plet txView.body.requiredObserversHash $ \reqObsHash ->
                              plet (pasInt # obsCntD) $ \obsCnt ->
                                plet (pasInt # pat 1 (pconstrFields obsItemsD)) $ \obsLen ->
                                  let finish openingD =
                                        outHash #== pasByteStr # foldHashD
                                          #&& outState #== pconstrOf 0 [stagedD, openingD]
                                      expectUnitAux openingD =
                                        pconstr auxD $ \aTag aFs ->
                                          pguard (aTag #== 0 #&& pisEmpty aFs) (finish openingD)
                                   in pif
                                        (reqObsHash #== pconstant emptyFieldCommitment)
                                        (expectUnitAux (pconstant (Constr 0 [])))
                                        ( pif
                                            (0 #< obsCnt #&& obsLen #== obsCnt)
                                            (expectUnitAux (pconstant (Constr 1 [])))
                                            ( pconstr auxD $ \aTag aFs ->
                                                pguard (aTag #== 1) $
                                                  pfieldsN 3 aFs $ \case
                                                    [fieldD, idxD, carriageD] -> \more ->
                                                      pnoMore more $
                                                        pmaterialisedFieldView
                                                          EnvelopeFixed
                                                          (Commitment txId reqObsHash)
                                                          3
                                                          carriageD
                                                          (pasList # pat txReferenceInputs txFields)
                                                          (pasByteStr # certPolicyD)
                                                          $ \_ fView ->
                                                            plet (pfieldItemCount fView) $ \viewCnt ->
                                                              pguard (obsCnt #== 0 #|| viewCnt #== obsCnt) $
                                                                plet (viewCnt - obsLen - 1) $ \expectedIdx ->
                                                                  pguard
                                                                    ( pasInt # fieldD #== 3
                                                                        #&& pasInt # idxD #== expectedIdx
                                                                        #&& 0 #<= expectedIdx
                                                                    )
                                                                    $ pfieldItemExtent fView expectedIdx
                                                                    $ \itemOff itemLen ->
                                                                      pguard (itemLen #== 28) $
                                                                        finish (pconstrOf 2 [pI viewCnt, pB (fView.fvRead # itemOff # itemLen)])
                                                    _ -> \_ -> error "pfieldsN 3 binds three fields"
                                            )
                                        )
                _ -> perror
          _ -> perror
      _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @fraud_proofs/validation_trace/cek_context_seed.main@ (stage 13).
vtCekContextSeed :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextSeed env = plam $ \settleHashD threadPolicyD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \_ stagedD auxD outHash outState ->
    pfieldsN 4 (pconstrFields stagedD) $ \case
      [boundD, contextD, _, execCurD] -> \_ ->
        pats [0, 3, 4, 9, 10] (pconstrFields contextD) $ \case
          [stageD, purpKindD, purpIdxD, memLimD, cpuLimD] ->
            pguard
              ( pasInt # stageD #== 13
                  #&& pauxiliaryIsBound # boundD # auxD
              )
              $ plet (pseedHash # contextD # (pasInt # execCurD) # auxD)
              $ \initStateHash ->
                outHash #== pasByteStr # settleHashD
                  #&& outState
                    #== pstartExecutionVerified
                      stagedD
                      initStateHash
                      (pasInt # cpuLimD)
                      (pasInt # memLimD)
                      (pasInt # purpKindD)
                      (pasInt # purpIdxD)
          _ -> perror
      _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @fraud_proofs/validation_trace/cek_context_settle.main@ (@Anyone@ mover).
vtCekContextSettle :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextSettle env = plam $ \awardHashD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD verifiedD actionD ->
      pfieldsN 4 (pconstrFields actionD) $ \case
        [inIdxD, outIdxD, transD, auxD] -> \_ ->
          pcontinueValidationTraceUnpacked
            env
            Anyone
            threadPolicy
            proverD
            expiryHeaderD
            (pasInt # inIdxD)
            (pasInt # outIdxD)
            ownOutRef
            txFields
            $ \_ _ _ outHash outState ->
              pfieldsN 2 (pconstrFields verifiedD) $ \case
                [stagedD, successorD] -> \_ ->
                  pconstr stagedD $ \sTag sFs ->
                    pguard (sTag #== 0) $
                      pfieldsN 4 sFs $ \case
                        [boundD, _, _, _] -> \sMore ->
                          pnoMore sMore $
                            pfieldsN 2 (pconstrFields boundD) $ \case
                              [preparedD, controlD] -> \_ ->
                                pats [1, 2] (pconstrFields preparedD) $ \case
                                  [resolutionD, evidenceHashD] ->
                                    pguard
                                      ( pauxiliaryIsBound # boundD # auxD
                                          #&& phashOneStepEvidence transD auxD #== pasByteStr # evidenceHashD
                                      )
                                      $ pats [0, 2, 3, 4, 6] (pconstrFields controlD)
                                      $ \case
                                        [nativeCtrlD, execCurD, compCpuD, compMemD, progHashD] ->
                                          pnativeScriptsControlFromData nativeCtrlD $ \natCtrl ->
                                            plet
                                              ( plam $ \ctxCtrlCbor activeHash cpuLim memLim progHash purpKind purpIdx sCpu sMem ->
                                                  plet
                                                    ( pencodeCekWitnessV1
                                                        natCtrl
                                                        ctxCtrlCbor
                                                        (pasInt # execCurD)
                                                        (pasInt # compCpuD)
                                                        (pasInt # compMemD)
                                                        activeHash
                                                        cpuLim
                                                        memLim
                                                        progHash
                                                        purpKind
                                                        purpIdx
                                                    )
                                                    $ \nextWork ->
                                                      plet (pat 1 (pconstrFields resolutionD)) $ \preStateD ->
                                                        plet (pat 1 (pconstrFields transD)) $ \postStateD ->
                                                          pats [8, 10, 11] (pconstrFields preStateD) $ \case
                                                            [prePcD, preCpuD, preMemD] ->
                                                              pats [7, 9, 10, 11] (pconstrFields postStateD) $ \case
                                                                [postPhaseD, postWorkD, postCpuD, postMemD] ->
                                                                  pconstrTag postPhaseD #== pconstant phaseCek
                                                                    #&& pasInt # postCpuD #== pasInt # preCpuD + sCpu
                                                                    #&& pasInt # postMemD #== pasInt # preMemD + sMem
                                                                    #&& pasByteStr # postWorkD
                                                                      #== phashWorkWitness # pconstant phaseCek # (pasInt # prePcD + 1) # nextWork
                                                                    #&& outHash #== pasByteStr # awardHashD
                                                                    #&& outState #== pwinningResolution
                                                                _ -> perror
                                                            _ -> perror
                                              )
                                              $ \finish ->
                                                pconstr successorD $ \succTag succFs ->
                                                  pcaseInt
                                                    succTag
                                                    [ pnonEmpty succFs $ \nextCtxD more ->
                                                        pnoMore more $
                                                          finish
                                                            # (pencodeCekContextControlV1 # nextCtxD)
                                                            # pconstant ""
                                                            # 0
                                                            # 0
                                                            # (pasByteStr # pat 5 (pconstrFields nextCtxD))
                                                            # (-1)
                                                            # (-1)
                                                            # 0
                                                            # 0
                                                    , pfieldsN 5 succFs $ \case
                                                        [initHashD, cpuLimD, memLimD, purpKindD, purpIdxD] -> \more ->
                                                          pnoMore more $
                                                            finish
                                                              # pconstant ""
                                                              # (pasByteStr # initHashD)
                                                              # (pasInt # cpuLimD)
                                                              # (pasInt # memLimD)
                                                              # (pasByteStr # progHashD)
                                                              # (pasInt # purpKindD)
                                                              # (pasInt # purpIdxD)
                                                              # pconstant startupCpu
                                                              # pconstant startupMemory
                                                        _ -> \_ -> error "pfieldsN 5 binds five fields"
                                                    ]
                                        _ -> perror
                                  _ -> perror
                              _ -> \_ -> error "pfieldsN 2 binds two fields"
                        _ -> \_ -> error "pfieldsN 4 binds four fields"
                _ -> \_ -> error "pfieldsN 2 binds two fields"
        _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @fraud_proofs/validation_trace/cek_context_step_semantic_v1.main@.
vtCekContextStepSemanticV1 :: Env -> Term s (PData :--> PData :--> PData :--> PUnit)
vtCekContextStepSemanticV1 env = plam $ \controlHashD threadPolicyD ctx ->
  plet (pasByteStr # threadPolicyD) $ \threadPolicy ->
    pwithVtSpendUnpacked threadPolicy ctx $ \txFields ownOutRef proverD expiryHeaderD preparedD actionD ->
      pfieldsN 4 (pconstrFields actionD) $ \case
        [inIdxD, outIdxD, transD, auxD] -> \_ ->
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
              pcekWitnessControlV1 transD $ \cek ->
                pats [1, 2] (pconstrFields preparedD) $ \case
                  [resolutionD, evidenceHashD] ->
                    plet (pat 1 (pconstrFields resolutionD)) $ \preStateD ->
                      pats [2, 5, 7] (pconstrFields preStateD) $ \case
                        [txIdD, srcKindD, phaseD] ->
                          pguard
                            ( ppreparedResolutionIsWellFormed # preparedD
                                #&& pconstrTag phaseD #== pconstant phaseCek
                                #&& phashOneStepEvidence transD auxD #== pasByteStr # evidenceHashD
                                #&& pcekWitnessIsWellFormedV1Fast preStateD transD cek
                                #&& pcekControlIsContextStepV1 cek
                            )
                            $ outHash #== pasByteStr # controlHashD
                              #&& outState
                                #== pconstrOf
                                  0
                                  [ preparedD
                                  , pcekWitnessControlToData cek
                                  , pB (pblake2b_256 # (pserialiseData # auxD))
                                  , txIdD
                                  , srcKindD
                                  ]
                        _ -> perror
                  _ -> perror
        _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @fraud_proofs/validation_trace/cek_context_tx_info.main@ (stage 12).
vtCekContextTxInfo :: Env -> Term s (PData :--> PData :--> PData :--> PData :--> PUnit)
vtCekContextTxInfo env = plam $ \settleHashD threadPolicyD paramsD ctx ->
  pwithVtContextStep env True (pasByteStr # threadPolicyD) ctx $ \tx stagedD auxD outHash outState ->
    pfieldsN 3 (pconstrFields stagedD) $ \case
      [boundD, contextD, nativeD] -> \_ ->
        pguard
          ( pasInt # pat 0 (pconstrFields contextD) #== 12
              #&& pauxiliaryIsBound # boundD # auxD
          )
          $ outHash #== pasByteStr # settleHashD
            #&& outState
              #== pcontinueContextVerified
                stagedD
                (pnextTxInfo # pfindProtocolParamsSlotConfig (pasByteStr # paramsD) (pasList # pat txReferenceInputs tx) # pat 4 (pconstrFields boundD) # contextD # nativeD # auxD)
      _ -> \_ -> error "pfieldsN 3 binds three fields"
