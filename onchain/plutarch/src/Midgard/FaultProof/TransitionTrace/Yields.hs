{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Batch 2 of the @fraud_proofs/transition_trace@ family (all 14 remaining
withdraw yields — completing 25 / 25 @transition_trace@ validators):

* @fraud_proofs/transition_trace/output_step.descriptor@
* @fraud_proofs/transition_trace/output_step.summary@
* @fraud_proofs/transition_trace/output_scan.scan_output@
* @fraud_proofs/transition_trace/output_value.value_output@
* @fraud_proofs/transition_trace/output_summaries.summaries@
* @fraud_proofs/transition_trace/output_assembly.assembly@
* @fraud_proofs/transition_trace/deposit_summaries.summaries@
* @fraud_proofs/transition_trace/deposit_value.value_output@
* @fraud_proofs/transition_trace/deposit_yields.projection@
* @fraud_proofs/transition_trace/accepted_transaction_yields.l2_open@
* @fraud_proofs/transition_trace/accepted_transaction_yields.l2_delete@
* @fraud_proofs/transition_trace/accepted_transaction_yields.l2_outputs@
* @fraud_proofs/transition_trace/accepted_transaction_yields.l2_output_step@
* @fraud_proofs/transition_trace/accepted_transaction_yields.l2_replay@
-}
module Midgard.FaultProof.TransitionTrace.Yields (
  transitionTraceOutputStepDescriptor,
  transitionTraceOutputStepSummary,
  transitionTraceOutputScan,
  transitionTraceOutputValue,
  transitionTraceOutputSummaries,
  transitionTraceOutputAssembly,
  transitionTraceDepositSummaries,
  transitionTraceDepositValue,
  transitionTraceDepositYieldsProjection,
  transitionTraceL2Open,
  transitionTraceL2Delete,
  transitionTraceL2Outputs,
  transitionTraceL2OutputStep,
  transitionTraceL2Replay,
) where

import Midgard.Env (Env (..))
import Midgard.FaultProof.FieldOpening (
  Anchor (BodyAnchor),
  TxOpening (BodyTxOpening),
  outputsFieldIndex,
  panchoredFieldWalk,
  panchoredNativeTx,
  presumeOpenedFieldWalk,
  punanchoredValidityCodeOf,
  spendInputsFieldIndex,
 )
import Midgard.FaultProof.TransitionTrace.Proof (
  pacceptedForcedLeaf,
  pacceptedL2Leaf,
  padvanceYield,
  papplyDeleteWitness,
  papplyInsertWitness,
  pcarriageFields,
  pcarriageRead,
  pdispatchYield,
  pdispatchedYield,
  pledgerOutrefKey,
  poneStepWitness,
  poutputBytes,
  poutputSkeleton,
  pupdateYieldState,
 )
import Midgard.Lib.BridgedAsset (pbridgedL2PolicyId)
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Context (
  prewardingRedeemer,
  txInputs,
  txOutputs,
  txRedeemers,
  txReferenceInputs,
  txValidRange,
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
  pdropList,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnilPairs,
  pnoMore,
  pnonEmpty,
  punpair,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.DataWalk.Summary (emptyStackRoot, presume, rootFrame)
import Midgard.Lib.EventHistory (pcaptureOpenWith, pcapturedAfterCoverage, popens)
import Midgard.Lib.Hub (phubFields)
import Midgard.Lib.Interval (pclosedBounds)
import Midgard.Lib.LedgerOutput (CanonicalAddress (..), pcanonicalAddress)
import Midgard.Lib.LedgerOutput.Commitment (
  PCommitment (..),
  pdescriptorIsWellFormed,
  pencode,
  poutputItemCommitment,
 )
import Midgard.Lib.LedgerOutput.Descriptor (passemble)
import Midgard.Lib.LedgerOutput.Scan (
  PScanControl,
  PScanControlFields (..),
  pdecodeWrittenControl,
  pencodeControl,
  pfinishWellFormed,
  pfromControlData,
  pinitialControl,
  pstepWellFormed,
  pterminalIsExactWellFormed,
  ptoControlData,
  pwithScanControl,
  stageAsset,
  stageOptionalField,
  stageRequiredFields,
  stageTerminal,
 )
import Midgard.Lib.LedgerOutput.Value (PValueControl (..))
import Midgard.Lib.LedgerOutput.Value qualified as Val
import Midgard.Lib.Mpf (pwithdrawOnly)
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Compact (pverifyTxCompactCborV1)
import Midgard.Lib.NativeTx.Components (midgardTxInputItemBytes)
import Midgard.Lib.NativeTx.Components.Decode (MidgardTxOutput (..), paddressData, pdecodeMidgardTxOutputCbor)
import Midgard.Lib.NativeTx.Components.Encode (pencodeMidgardTxOutput)
import Midgard.Lib.NativeTx.FieldAccess.Views (
  Door (Resumable),
  FieldView (..),
  Half (BodyField),
  Verified (Verified),
  noWitnessSet,
  pfieldItemHeaderAt,
  pfieldView,
  pprovisionalFieldItemCount,
 )
import Midgard.Lib.NativeTx.MachineWalk (grammarCheckpointDomain)
import Midgard.Lib.NativeTx.MachineWalk.Advance (pwalkFold, pwalkIsComplete, pwalkNext, pwalkRemaining)
import Midgard.Lib.NativeTx.MachineWalk.Opening (
  FieldGrammarCheckpoint (..),
  pcertifyFieldGrammarBudget,
  pdecodeFieldGrammarCheckpoint,
  pfieldGrammarCheckpointHash,
  pfieldGrammarIsComplete,
  pfieldWalkCheckpointHash,
  pwalkAtStartWithCount,
 )
import Midgard.Lib.ScriptContext (pledgerOutputSummariesOfAuthenticatedParts)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pencodeMidgardTxInput)
import Midgard.Lib.ValidationMerkle (pfrontierCommitment)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))

-- Shared output-pipeline helpers (output-pipeline.ak & output-summaries.ak) ---

-- | @output_pipeline.scan_batch(control, bytes, start, end, remaining)@.
pscanBatch ::
  Term s PScanControl ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PScanControl -> Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pscanBatch initCtrl bytesTerm initStart initEnd initRem k =
  plet bytesTerm $ \bytes ->
    plet (plengthBS # bytes) $ \len ->
      let go = pfix $ \self -> plam $ \ctrl start end rem ->
            pif
              (rem #== 0 #|| pterminalIsExactWellFormed # ctrl # len)
              (k ctrl start end)
              ( pwithScanControl ctrl $ \cf ->
                  plet (pasInt # cf.stage) $ \st ->
                    plet
                      ( pmatch (pfinishWellFormed # ctrl # len) $ \case
                          PJust finished -> finished
                          PNothing ->
                            pmatch (pstepWellFormed # ctrl # len # bytes # (pasInt # cf.cursor)) $ \case
                              PJust next -> next
                              PNothing -> perror
                      )
                      $ \nextCtrl ->
                        pwithScanControl nextCtrl $ \nf ->
                          plet (pasInt # nf.cursor) $ \nextCur ->
                            let nextStart = pif (st #== pconstant stageRequiredFields) nextCur start
                                nextEnd = pif (st #<= pconstant stageAsset #&& pasInt # nf.stage #== pconstant stageOptionalField) nextCur end
                             in self # nextCtrl # nextStart # nextEnd # (rem - 1)
              )
       in go # initCtrl # initStart # initEnd # initRem

-- | @output_pipeline.scan_whole(bytes)@ returning @(facts, value_start)@.
pscanWhole ::
  Term s PByteString ->
  (Term s PScanControl -> Term s PInteger -> Term s r) ->
  Term s r
pscanWhole bytesTerm k =
  plet bytesTerm $ \bytes ->
    plet (plengthBS # bytes) $ \len ->
      let go = pfix $ \self -> plam $ \ctrl vStart ->
            pwithScanControl ctrl $ \cf ->
              plet (pasInt # cf.stage) $ \st ->
                pif
                  (st #== pconstant stageTerminal)
                  (pguard (pterminalIsExactWellFormed # ctrl # len) (k ctrl vStart))
                  ( plet
                      ( pmatch (pfinishWellFormed # ctrl # len) $ \case
                          PJust finished -> finished
                          PNothing ->
                            pmatch (pstepWellFormed # ctrl # len # bytes # (pasInt # cf.cursor)) $ \case
                              PJust next -> next
                              PNothing -> perror
                      )
                      $ \nextCtrl ->
                        let nextVStart =
                              pif
                                (st #== pconstant stageRequiredFields)
                                (pwithScanControl nextCtrl (\nf -> pasInt # nf.cursor))
                                vStart
                         in self # nextCtrl # nextVStart
                  )
       in go # pinitialControl # 0

-- | @output_pipeline.value_batch(control, facts, witnesses)@.
pvalueBatch ::
  Term s PValueControl ->
  PScanControlFields s ->
  Term s (PBuiltinList PData) ->
  Term s PValueControl
pvalueBatch initCtrl cf witnesses =
  plet (pasInt # cf.assetCount) $ \assetCnt ->
    plet (pasInt # cf.lovelace) $ \coin ->
      let go = pfix $ \self -> plam $ \ctrl ws ->
            pcaseList ws ctrl $ \w rest ->
              pmatch (Val.pstep # ctrl # assetCnt # cf.assetPeaks # coin # w) $ \case
                PJust next -> self # next # rest
                PNothing -> perror
       in go # initCtrl # witnesses

-- | @output_pipeline.metadata_skeleton(facts, value_start, bytes)@.
pmetadataSkeleton ::
  PScanControlFields s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString
pmetadataSkeleton cf valueStart bytes =
  plet (pasInt # cf.referenceScriptItemOffset) $ \refOff ->
    plet
      ( pif (refOff #== -1) (pconstant "\xa2") (pconstant "\xa3")
          <> (psliceBS # 1 # (valueStart - 1) # bytes)
          <> pconstant "\x01\x82\x00\xa0"
      )
      $ \prefix ->
        pif
          (refOff #== -1)
          prefix
          (prefix <> pconstant "\x03" <> (psliceBS # refOff # (plengthBS # bytes - refOff) # bytes))

-- | @output_pipeline.descriptor_cbor(index, bytes, facts, value_start, s1, s2, s3)@.
pdescriptorCbor ::
  Term s PInteger ->
  Term s PByteString ->
  PScanControlFields s ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PByteString
pdescriptorCbor idx bytes cf valueStart s1 s2 s3 =
  plet (pmetadataSkeleton cf valueStart bytes) $ \skeleton ->
    pdecodeMidgardTxOutputCbor skeleton $ \decoded ->
      pmatch (passemble # idx # paddressData decoded.address # decoded.scriptRef # skeleton # s1 # s2 # s3) $ \case
        PNothing -> perror
        PJust base ->
          pmatch base $ \b ->
            plet (pasInt # cf.assetCount) $ \assetCnt ->
              plet
                ( pcon
                    b
                      { totalLength = plengthBS # bytes
                      , itemCommitment = poutputItemCommitment idx bytes
                      , lovelace = pasInt # cf.lovelace
                      , assetCount = assetCnt
                      , assetFrontierCommitment = pfrontierCommitment # assetCnt # cf.assetPeaks
                      , cardanoValueSize = pasInt # cf.cardanoValueSize
                      }
                )
                $ \desc ->
                  pguard (pdescriptorIsWellFormed # desc) (pencode # desc)

-- | @output_summaries.summary_of(facts, bytes, value, datum)@.
psummaryOf ::
  PScanControlFields s ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData
psummaryOf cf bytes valSumD datumOptD =
  pcanonicalAddress (pasByteStr # cf.address) perror $ \ca ->
    let cred isScript hash = pforgetData $ pconstrBuiltin # pif isScript 1 0 # (pconsBuiltin # pB hash # pcon PNil)
        addrD =
          pconstrOf
            0
            [ pif ca.protected (pconstant (Constr 1 [])) (pconstant (Constr 0 []))
            , pI ca.networkId
            , cred ca.paymentIsScript ca.paymentHash
            , pif ca.hasStake (pconstrOf 0 [cred ca.stakeIsScript ca.stakeHash]) (pconstant (Constr 1 []))
            ]
        refOff = pasInt # cf.referenceScriptItemOffset
        scriptRefOptD =
          pif
            (refOff #== -1)
            (pconstant (Constr 1 []))
            ( plet (pasInt # cf.referenceScriptLanguage) $ \lang ->
                let langD =
                      pif
                        (lang #== 0)
                        (pconstant (Constr 0 []))
                        (pif (lang #== 3) (pconstant (Constr 1 [])) (pguard (lang #== 128) (pconstant (Constr 2 []))))
                    scriptBytes = psliceBS # (pasInt # cf.referenceScriptOffset) # (pasInt # cf.referenceScriptLength) # bytes
                 in pconstrOf 0 [pconstrOf 0 [langD, pB scriptBytes]]
            )
        outputD = pconstrOf 0 [addrD, pconstant (Constr 0 [I 0, List []]), pconstant (Constr 1 []), scriptRefOptD]
     in pledgerOutputSummariesOfAuthenticatedParts # outputD # valSumD # datumOptD

-- | @output_summaries.resume_datum(facts, bytes, offset, frame, stackRoot, witness)@.
presumeDatum ::
  PScanControlFields s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PData ->
  (Term s PInteger -> Term s PData -> Term s PByteString -> Term s r) ->
  (Term s PData -> Term s r) ->
  Term s r ->
  Term s r
presumeDatum cf bytes offset frame stackRoot witnessD onWalking onSummarised onUnreadable =
  pfieldsN 3 (pconstrFields witnessD) $ \case
    [restoreD, baseD, stepsD] -> \_ ->
      presume
        bytes
        (pasInt # cf.datumOffset + pasInt # cf.datumLength)
        offset
        frame
        stackRoot
        (pasList # restoreD)
        (pasByteStr # baseD)
        (pasInt # stepsD)
        onWalking
        onSummarised
        onUnreadable
    _ -> \_ -> perror

-- | @output_summaries.step(state, bytes, witness)@.
poutputSummariesStep :: Term s PData -> Term s PByteString -> Term s PData -> Term s PData
poutputSummariesStep stateD bytes witnessD =
  pats [11, 15, 20] (pconstrFields stateD) $ \case
    [scanCborD, valSumOptD, datumWalkOptD] ->
      pwithScanControl (pdecodeWrittenControl # (pasByteStr # scanCborD)) $ \cf ->
        let finishWith datumOptD =
              pconstr valSumOptD $ \vTag vFs ->
                pguard (vTag #== 0) $
                  pupdateYieldState
                    stateD
                    [ (1, pconstant (I 3))
                    , (10, pconstrOf 0 [pforgetData (pdata (pconsBuiltin # psummaryOf cf bytes (pat 0 vFs) datumOptD # pcon PNil))])
                    , (20, pconstant (Constr 1 []))
                    ]
         in plet (pasInt # cf.datumOffset) $ \dOff ->
              pif
                (dOff #== -1)
                (finishWith (pconstant (Constr 1 [])))
                ( let withCheckpoint k =
                        pconstr datumWalkOptD $ \dwTag dwFs ->
                          pcaseInt
                            dwTag
                            [ -- 0: Some(Walk { offset, frame, stack_root })
                              pfieldsN 3 (pconstrFields (pat 0 dwFs)) $ \case
                                [offD, frameD, srD] -> \_ -> k (pasInt # offD) frameD (pasByteStr # srD)
                                _ -> \_ -> perror
                            , -- 1: None -> walk.start(facts.datum_offset)
                              k dOff rootFrame (pconstant emptyStackRoot)
                            ]
                   in withCheckpoint $ \off frame sr ->
                        presumeDatum
                          cf
                          bytes
                          off
                          frame
                          sr
                          witnessD
                          (\nOff nFrame nSr -> pupdateYieldState stateD [(20, pconstrOf 0 [pconstrOf 0 [pI nOff, nFrame, pB nSr]])])
                          (\dSum -> finishWith (pconstrOf 0 [dSum]))
                          perror
                )
    _ -> perror

-- =============================================================================
-- 1. output_step.descriptor (_dispatcher)

transitionTraceOutputStepDescriptor :: Term s (PData :--> PData :--> PUnit)
transitionTraceOutputStepDescriptor = plam $ \_dispatcher ctx ->
  pwithdrawOnly ctx $ \_ claimD ->
    pfieldsN 5 (pconstrFields claimD) $ \case
      [idxD, bytesD, descD, factsD, summaryD] -> \_ ->
        plet (pasByteStr # bytesD) $ \bytes ->
          pscanWhole bytes $ \factsCtrl valStart ->
            pfieldsN 3 (pasList # summaryD) $ \case
              [s1, s2, s3] -> \sRest ->
                pnoMore sRest $
                  pcheck $
                    ptoControlData factsCtrl #== factsD
                      #&& pasByteStr # descD #== pwithScanControl factsCtrl (\cf -> pdescriptorCbor (pasInt # idxD) bytes cf valStart s1 s2 s3)
              _ -> \_ -> perror
      _ -> \_ -> perror

-- =============================================================================
-- 2. output_step.summary (_dispatcher)

transitionTraceOutputStepSummary :: Term s (PData :--> PData :--> PUnit)
transitionTraceOutputStepSummary = plam $ \_dispatcher ctx ->
  pwithdrawOnly ctx $ \_ claimD ->
    pfieldsN 5 (pconstrFields claimD) $ \case
      [bytesD, factsD, summaryD, witnessesD, datumWitnessD] -> \_ ->
        plet (pasByteStr # bytesD) $ \bytes ->
          pwithScanControl (pfromControlData factsD) $ \cf ->
            plet (Val.pfinalize # pvalueBatch (Val.pinitialControl # (pasInt # cf.assetCount)) cf (pasList # witnessesD)) $ \valSumOptD ->
              pconstr valSumOptD $ \vTag vFs ->
                pguard (vTag #== 0) $
                  let withDatumSum k =
                        plet (pasInt # cf.datumOffset) $ \dOff ->
                          pif
                            (dOff #== -1)
                            (k (pconstant (Constr 1 [])))
                            ( presumeDatum
                                cf
                                bytes
                                dOff
                                rootFrame
                                (pconstant emptyStackRoot)
                                datumWitnessD
                                (\_ _ _ -> perror)
                                (\dSum -> k (pconstrOf 0 [dSum]))
                                perror
                            )
                   in withDatumSum $ \datumOptD ->
                        pcheck (psummaryOf cf bytes (pat 0 vFs) datumOptD #== summaryD)
      _ -> \_ -> perror

-- =============================================================================
-- 3. output_scan.scan_output (dispatcher)

transitionTraceOutputScan :: Term s (PData :--> PData :--> PUnit)
transitionTraceOutputScan = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx _ ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [1, 7, 11, 13, 14] (pconstrFields stateD) $ \case
                  [phaseD, outHashD, scanCborD, vStartD, vEndD] ->
                    pguard (pasInt # phaseD #== 2) $
                      pats [1, 6] (pconstrFields argsD) $ \case
                        [outIdxD, outRefIdxsD] ->
                          plet (poutputBytes (pasByteStr # outHashD) (pasList # outRefIdxsD) (pasList # refsD)) $ \bytes ->
                            plet (pasByteStr # scanCborD) $ \scanCbor ->
                              plet (pif (scanCbor #== pconstant "") pinitialControl (pdecodeWrittenControl # scanCbor)) $ \ctrl ->
                                pscanBatch ctrl bytes (pasInt # vStartD) (pasInt # vEndD) 4 $ \nextCtrl nStart nEnd ->
                                  plet
                                    ( pupdateYieldState
                                        stateD
                                        [ (1, pif (pterminalIsExactWellFormed # nextCtrl # (plengthBS # bytes)) (pconstant (I 7)) (pconstant (I 2)))
                                        , (11, pB (pencodeControl # nextCtrl))
                                        , (13, pI nStart)
                                        , (14, pI nEnd)
                                        ]
                                    )
                                    $ \nextStateD ->
                                      pcheck (padvanceYield proverD (pasInt # outIdxD) (pasList # outputsD) nextStateD)
                        _ -> perror
                  _ -> perror
      _ -> perror

-- =============================================================================
-- 4. output_value.value_output (dispatcher)

transitionTraceOutputValue :: Term s (PData :--> PData :--> PUnit)
transitionTraceOutputValue = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx witnessesD ->
    pats [txInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [1, 11, 12] (pconstrFields stateD) $ \case
                  [phaseD, scanCborD, valCborD] ->
                    pguard (pasInt # phaseD #== 7) $
                      plet (pasList # witnessesD) $ \ws ->
                        plet (plength # ws) $ \wLen ->
                          pguard (0 #< wLen #&& wLen #<= 8) $
                            pwithScanControl (pdecodeWrittenControl # (pasByteStr # scanCborD)) $ \cf ->
                              plet (pasByteStr # valCborD) $ \valCbor ->
                                plet
                                  ( pif
                                      (valCbor #== pconstant "")
                                      (Val.pinitialControl # (pasInt # cf.assetCount))
                                      (Val.pdecodeWrittenControl # valCbor)
                                  )
                                  $ \ctrl ->
                                    plet (pvalueBatch ctrl cf ws) $ \nextCtrl ->
                                      pmatch nextCtrl $ \nc ->
                                        plet
                                          ( pupdateYieldState
                                              stateD
                                              [ (1, pif (pasInt # nc.stage #== pconstant Val.stageTerminal) (pconstant (I 8)) (pconstant (I 7)))
                                              , (12, pB (Val.pencodeControl # nextCtrl))
                                              , (15, Val.pfinalize # nextCtrl)
                                              ]
                                          )
                                          $ \nextStateD ->
                                            pcheck (padvanceYield proverD (pasInt # pat 1 (pconstrFields argsD)) (pasList # outputsD) nextStateD)
                  _ -> perror
      _ -> perror

-- =============================================================================
-- 5. output_summaries.summaries (dispatcher)

transitionTraceOutputSummaries :: Term s (PData :--> PData :--> PUnit)
transitionTraceOutputSummaries = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx witnessD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [1, 7] (pconstrFields stateD) $ \case
                  [phaseD, outHashD] ->
                    pguard (pasInt # phaseD #== 8) $
                      pats [1, 6] (pconstrFields argsD) $ \case
                        [outIdxD, outRefIdxsD] ->
                          plet (poutputBytes (pasByteStr # outHashD) (pasList # outRefIdxsD) (pasList # refsD)) $ \bytes ->
                            pcheck (padvanceYield proverD (pasInt # outIdxD) (pasList # outputsD) (poutputSummariesStep stateD bytes witnessD))
                        _ -> perror
                  _ -> perror
      _ -> perror

-- =============================================================================
-- 6. output_assembly.assembly (dispatcher)

transitionTraceOutputAssembly :: Term s (PData :--> PData :--> PUnit)
transitionTraceOutputAssembly = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx _ ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 7, 8, 10, 11, 13, 17] (pconstrFields stateD) $ \case
                  [kindD, phaseD, outHashD, outIdxFieldD, summariesD, scanCborD, vStartD, depIdxD] ->
                    pguard (pasInt # phaseD #== 3) $
                      plet (pasInt # kindD) $ \kind ->
                        plet (pif (kind #== 1) (pasInt # depIdxD) (pasInt # outIdxFieldD)) $ \idx ->
                          pats [1, 6] (pconstrFields argsD) $ \case
                            [outIdxD, outRefIdxsD] ->
                              plet (poutputBytes (pasByteStr # outHashD) (pasList # outRefIdxsD) (pasList # refsD)) $ \bytes ->
                                pnonEmpty (pasList # pat 0 (pconstrFields summariesD)) $ \tripleD tRest ->
                                  pnoMore tRest $
                                    pfieldsN 3 (pasList # tripleD) $ \case
                                      [s1, s2, s3] -> \sRest ->
                                        pnoMore sRest $
                                          pwithScanControl (pdecodeWrittenControl # (pasByteStr # scanCborD)) $ \cf ->
                                            plet (pdescriptorCbor idx bytes cf (pasInt # vStartD) s1 s2 s3) $ \descCbor ->
                                              plet
                                                ( pupdateYieldState
                                                    stateD
                                                    [ (1, pif (kind #== 1) (pconstant (I 9)) (pconstant (I 4)))
                                                    , (16, pB descCbor)
                                                    ]
                                                )
                                                $ \nextStateD ->
                                                  pcheck (padvanceYield proverD (pasInt # outIdxD) (pasList # outputsD) nextStateD)
                                      _ -> \_ -> perror
                            _ -> perror
                  _ -> perror
      _ -> perror

-- =============================================================================
-- 7. deposit_summaries.summaries (dispatcher)

transitionTraceDepositSummaries :: Term s (PData :--> PData :--> PUnit)
transitionTraceDepositSummaries = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx witnessD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 7] (pconstrFields stateD) $ \case
                  [kindD, phaseD, outHashD] ->
                    pguard (pasInt # kindD #== 1 #&& pasInt # phaseD #== 8) $
                      pats [1, 6] (pconstrFields argsD) $ \case
                        [outIdxD, outRefIdxsD] ->
                          plet (poutputBytes (pasByteStr # outHashD) (pasList # outRefIdxsD) (pasList # refsD)) $ \bytes ->
                            pcheck (padvanceYield proverD (pasInt # outIdxD) (pasList # outputsD) (poutputSummariesStep stateD bytes witnessD))
                        _ -> perror
                  _ -> perror
      _ -> perror

-- =============================================================================
-- Shared deposit_source.open helper (deposit-source.ak)

-- | @deposit_source.open(state, args)@ passing @(commitmentD, depositEventD, valueD)@ to @k@.
pdepositSourceOpen ::
  Term s PData ->
  Term s PData ->
  (Term s PData -> Term s PData -> Term s PData -> Term s r) ->
  Term s r
pdepositSourceOpen stateD argsD k =
  plet (pdecode # pconstant dataBound # (pasByteStr # pat 18 (pconstrFields stateD))) $ \commitD ->
    pguard (pconstr (pat 1 (pconstrFields commitD)) (\kTag _ -> kTag #== 0)) $
      pconstr (pat 9 (pconstrFields argsD)) $ \oTag oFs ->
        pguard (oTag #== 0) $
          pfieldsN 2 (pconstrFields (pat 0 oFs)) $ \case
            [payloadD, origAssetsD] -> \_ ->
              pguard (popens # commitD # payloadD # origAssetsD) $
                pconstr payloadD $ \pTag pFs ->
                  pguard (pTag #== 0) (k commitD (pat 0 pFs) origAssetsD)
            _ -> \_ -> perror

-- =============================================================================
-- 8. deposit_value.value_output (dispatcher)

psourceLovelace :: Term s (PData :--> PInteger)
psourceLovelace = phoistAcyclic $ plam $ \srcValD ->
  let go = pfix $ \self -> plam $ \xs ->
        pcaseList xs 0 $ \entry rest ->
          punpair entry $ \polD toksD ->
            pif
              (pasByteStr # polD #== pconstant "")
              ( pcaseList (pasMap # toksD) 0 $ \tok more ->
                  pnoMore more $
                    punpair tok $ \nmD qtyD ->
                      pguard (pasByteStr # nmD #== pconstant "") (pasInt # qtyD)
              )
              (self # rest)
   in go # (pasMap # srcValD)

pfindBridgedPolicy ::
  Term s (PBuiltinList (PBuiltinPair PData PData) :--> PByteString :--> PMaybe (PPair PByteString (PBuiltinList (PBuiltinPair PData PData))))
pfindBridgedPolicy = phoistAcyclic $ pfix $ \self -> plam $ \entries targetBridged ->
  pcaseList entries (pcon PNothing) $ \entry rest ->
    punpair entry $ \polD toksD ->
      plet (pasByteStr # polD) $ \l1Pol ->
        pif
          (pinvert (l1Pol #== pconstant "") #&& pbridgedL2PolicyId # l1Pol #== targetBridged)
          (pcon (PJust (pcon (PPair l1Pol (pasMap # toksD)))))
          (self # rest # targetBridged)

psourceMatches ::
  Term s PData ->
  Term s PByteString ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
psourceMatches srcValD evPol evAsset requested =
  plet (pasMap # srcValD) $ \srcEntries ->
    let go = pfix $ \self -> plam $ \reqs curPol curL1 nextIdx remToks ->
          pcaseList reqs (pconstant True) $ \itemD rest ->
            pfieldsN 2 (pasList # itemD) $ \case
              [witD, idxD] -> \_ ->
                pfieldsN 3 (pconstrFields witD) $ \case
                  [polD, nmD, qtyD] -> \_ ->
                    plet (pasByteStr # polD) $ \pol ->
                      plet (pasByteStr # nmD) $ \nm ->
                        plet (pasInt # idxD) $ \idx ->
                          let checkResolved l1Pol start toks =
                                pguard (start #<= idx) $
                                  pnonEmpty (pdropList # (idx - start) # toks) $ \actual tailToks ->
                                    punpair actual $ \aNmD aQtyD ->
                                      (pinvert (l1Pol #== evPol) #|| pinvert (nm #== evAsset))
                                        #&& aNmD #== nmD
                                        #&& aQtyD #== qtyD
                                        #&& self # rest # pol # l1Pol # (idx + 1) # tailToks
                           in pif
                                (pol #== curPol)
                                (checkResolved curL1 nextIdx remToks)
                                ( pmatch (pfindBridgedPolicy # srcEntries # pol) $ \case
                                    PNothing -> pconstant False
                                    PJust pair -> pmatch pair $ \(PPair l1Pol toks) -> checkResolved l1Pol 0 toks
                                )
                  _ -> \_ -> perror
              _ -> \_ -> perror
     in go # requested # pconstant "" # pconstant "" # 0 # pnilPairs

-- Insertion sort for at most 4 (witness, idx) pairs by (policy_id, idx) ascending.
psortRequested :: Term s (PBuiltinList PData :--> PBuiltinList PData)
psortRequested = phoistAcyclic $ pfix $ \self -> plam $ \xs ->
  pcaseList xs (pcon PNil) $ \x rest -> pinsertReq # x # (self # rest)
  where
    pinsertReq = pfix $ \self -> plam $ \x ys ->
      pcaseList ys (pconsBuiltin # x # pcon PNil) $ \y rest ->
        pif
          (preqLe x y)
          (pconsBuiltin # x # ys)
          (pconsBuiltin # y # (self # x # rest))
    preqLe a b =
      pfieldsN 2 (pasList # a) $ \case
        [aw, ai] -> \_ ->
          pfieldsN 2 (pasList # b) $ \case
            [bw, bi] -> \_ ->
              plet (pasByteStr # pat 0 (pconstrFields aw)) $ \ap ->
                plet (pasByteStr # pat 0 (pconstrFields bw)) $ \bp ->
                  pif (ap #== bp) (pasInt # ai #<= pasInt # bi) (ap #< bp)
            _ -> \_ -> perror
        _ -> \_ -> perror

transitionTraceDepositValue :: Term s (PData :--> PData :--> PUnit)
transitionTraceDepositValue = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx indexedD ->
    pats [txInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 11, 12, 19] (pconstrFields stateD) $ \case
                  [kindD, phaseD, scanCborD, valCborD, depAssetCntD] ->
                    pguard (pasInt # phaseD #== 7 #&& pasInt # kindD #== 1) $
                      plet (pasList # indexedD) $ \indexed ->
                        plet (plength # indexed) $ \n ->
                          pguard (0 #< n #&& n #<= 4) $
                            pwithScanControl (pdecodeWrittenControl # (pasByteStr # scanCborD)) $ \cf ->
                              pdepositSourceOpen stateD argsD $ \commitD _ srcValD ->
                                pats [0, 2] (pconstrFields commitD) $ \case
                                  [polD, evIdD] ->
                                    pguard
                                      ( pasInt # cf.assetCount #== pasInt # depAssetCntD
                                          #&& pasInt # cf.lovelace #== psourceLovelace # srcValD
                                      )
                                      $ let splitAndCheck = pfix $ \self -> plam $ \xs ->
                                              pcaseList xs (pcon (PPair (pcon PNil) (pcon PNil))) $ \pairD rest ->
                                                pfieldsN 2 (pasList # pairD) $ \case
                                                  [witD, idxD] -> \_ ->
                                                    plet (pasInt # idxD) $ \idx ->
                                                      pconstr witD $ \wTag _ ->
                                                        pmatch (self # rest) $ \(PPair ws reqs) ->
                                                          pif
                                                            (wTag #== 0)
                                                            (pguard (idx #== -1) (pcon (PPair (pconsBuiltin # witD # ws) reqs)))
                                                            (pguard (wTag #== 1 #&& 0 #<= idx) (pcon (PPair (pconsBuiltin # witD # ws) (pconsBuiltin # pairD # reqs))))
                                                  _ -> \_ -> perror
                                         in pmatch (splitAndCheck # indexed) $ \(PPair witnesses requested) ->
                                              pguard
                                                (psourceMatches srcValD (pasByteStr # polD) (pblake2b_256 # (pserialiseData # evIdD)) (psortRequested # requested))
                                                $ plet (pasByteStr # valCborD)
                                                $ \valCbor ->
                                                  plet
                                                    ( pif
                                                        (valCbor #== pconstant "")
                                                        (Val.pinitialControl # (pasInt # cf.assetCount))
                                                        (Val.pdecodeWrittenControl # valCbor)
                                                    )
                                                    $ \ctrl ->
                                                      plet (pvalueBatch ctrl cf witnesses) $ \nextCtrl ->
                                                        pmatch nextCtrl $ \nc ->
                                                          plet
                                                            ( pupdateYieldState
                                                                stateD
                                                                [ (1, pif (pasInt # nc.stage #== pconstant Val.stageTerminal) (pconstant (I 10)) (pconstant (I 7)))
                                                                , (12, pB (Val.pencodeControl # nextCtrl))
                                                                , (15, Val.pfinalize # nextCtrl)
                                                                ]
                                                            )
                                                            $ \nextStateD ->
                                                              pcheck (padvanceYield proverD (pasInt # pat 1 (pconstrFields argsD)) (pasList # outputsD) nextStateD)
                                  _ -> perror
                  _ -> perror
      _ -> perror

-- =============================================================================
-- 9. deposit_yields.projection (dispatcher, hub_oracle, retention_address, inline_limit, max_payload_bytes) [Env]

pprojectedEmptyDepositOutput :: Term s PData -> Term s PByteString
pprojectedEmptyDepositOutput depInfoD =
  pfieldsN 3 (pconstrFields depInfoD) $ \case
    [l2AddrD, l2NetD, l2DatumOptD] -> \_ ->
      pfieldsN 2 (pconstrFields l2AddrD) $ \case
        [payCredD, stakeCredOptD] -> \_ ->
          let convCred cD =
                pconstr cD $ \cTag cFs ->
                  pcaseInt cTag [pconstrOf 0 [pat 0 cFs], pconstrOf 1 [pat 0 cFs]]
              midStakeD =
                pconstr stakeCredOptD $ \oTag oFs ->
                  pcaseInt
                    oTag
                    [ pconstr (pat 0 oFs) $ \scTag scFs ->
                        pguard (scTag #== 0) (pconstrOf 0 [convCred (pat 0 scFs)])
                    , pconstant (Constr 1 [])
                    ]
              midAddrD = pconstrOf 0 [pconstant (Constr 0 []), l2NetD, convCred payCredD, midStakeD]
              datumCborOptD =
                pconstr l2DatumOptD $ \dTag dFs ->
                  pcaseInt
                    dTag
                    [ pconstrOf 0 [pB (pserialiseData # pat 0 dFs)]
                    , pconstant (Constr 1 [])
                    ]
              midOutD = pconstrOf 0 [midAddrD, pconstant (Constr 0 [I 0, Map []]), datumCborOptD, pconstant (Constr 1 [])]
           in pencodeMidgardTxOutput # midOutD
        _ -> \_ -> perror
    _ -> \_ -> perror

pcountNonAdaAssets :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PInteger)
pcountNonAdaAssets = phoistAcyclic $ pfix $ \self -> plam $ \entries ->
  pcaseList entries 0 $ \entry rest ->
    punpair entry $ \polD toksD ->
      pif (pasByteStr # polD #== pconstant "") (self # rest) (plength # (pasMap # toksD) + self # rest)

transitionTraceDepositYieldsProjection ::
  Env ->
  Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceDepositYieldsProjection env = plam $ \dispatcherD hubOracleD retAddrD inlineLimitD maxPayloadD ctx ->
  pwithdrawOnly ctx $ \tx outHashRedD ->
    plet (pasByteStr # outHashRedD) $ \outHashRed ->
      pats [txInputs, txReferenceInputs, txOutputs, txValidRange, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, rangeD, redsD] ->
        plet (pasByteStr # dispatcherD) $ \dispatcher ->
          plet (pasList # inputsD) $ \inputs ->
            plet (pasList # refsD) $ \refs ->
              plet (pasList # outputsD) $ \outputs ->
                plet (pasMap # redsD) $ \reds ->
                  pdispatchYield dispatcher inputs reds $ \proverD stateOptD argsD ->
                    pconstr stateOptD $ \oTag oFs ->
                      pguard (oTag #== 0) $
                        plet (pat 0 oFs) $ \stateD ->
                          pats [0, 1, 7, 13, 14] (pconstrFields stateD) $ \case
                            [kindD, phaseD, outHashD, vStartD, vEndD] ->
                              pguard (pasInt # kindD #== 1) $
                                plet (pasInt # phaseD) $ \phase ->
                                  pcheck $
                                    pif
                                      (phase #== 10)
                                      ( pdepositSourceOpen stateD argsD $ \_ evD _ ->
                                          plet (pprojectedEmptyDepositOutput (pat 1 (pconstrFields evD))) $ \expected ->
                                            pats [1, 6] (pconstrFields argsD) $ \case
                                              [outIdxD, outRefIdxsD] ->
                                                poutputSkeleton (pasInt # vStartD) (pasInt # vEndD) (poutputBytes (pasByteStr # outHashD) (pasList # outRefIdxsD) refs) #== expected
                                                  #&& padvanceYield proverD (pasInt # outIdxD) outputs (pupdateYieldState stateD [(1, pconstant (I 8))])
                                              _ -> perror
                                      )
                                      ( pguard (phase #== 0) $
                                          pdispatchedYield dispatcher inputs reds refs $ \headerD faultD _ ->
                                            pats [1, 2, 7, 8, 9] (pconstrFields argsD) $ \case
                                              [outIdxD, hubIdxD, depEvRefIdxD, depExtRefOptD, depOpenOptD] ->
                                                pguard (pisNone # depOpenOptD) $
                                                  pfieldsN 4 (poneStepWitness faultD 3) $ \case
                                                    [tpD, _, srcD, projD] -> \wRest ->
                                                      pnoMore wRest $
                                                        pats [4, 5] (pconstrFields srcD) $ \case
                                                          [srcKeyD, srcValD] ->
                                                            pats [7, 17] (phubFields (pasByteStr # hubOracleD) refs (pasInt # hubIdxD)) $ \case
                                                              [depPolD, depAddrD] ->
                                                                pclosedBounds env.maxValidityRangeLength rangeD $ \lower upper ->
                                                                  pguard (pcapturedAfterCoverage # (pasInt # pat 17 (pconstrFields headerD)) # lower # upper) $
                                                                    pcaptureOpenWith
                                                                      tx
                                                                      (pasByteStr # depPolD)
                                                                      depAddrD
                                                                      retAddrD
                                                                      (pconstant (Constr 0 []))
                                                                      srcKeyD
                                                                      (pasInt # inlineLimitD)
                                                                      (pasInt # maxPayloadD)
                                                                      (pasInt # depEvRefIdxD)
                                                                      depExtRefOptD
                                                                      $ \commD payloadD origAssetsD ->
                                                                        pconstr payloadD $ \pTag pFs ->
                                                                          pguard (pTag #== 0) $
                                                                            pfieldsN 2 (pconstrFields (pat 0 pFs)) $ \case
                                                                              [evIdD, evInfoD] -> \_ ->
                                                                                evIdD #== srcKeyD
                                                                                  #&& pserialiseData # evInfoD #== pasByteStr # srcValD
                                                                                  #&& pasByteStr # pat 0 (pconstrFields projD) #== pledgerOutrefKey srcKeyD
                                                                                  #&& padvanceYield
                                                                                    proverD
                                                                                    (pasInt # outIdxD)
                                                                                    outputs
                                                                                    ( pupdateYieldState
                                                                                        stateD
                                                                                        [ (1, pconstant (I 2))
                                                                                        , (6, pconstant (I 1))
                                                                                        , (7, pB outHashRed)
                                                                                        , (9, pat 4 (pconstrFields (pat 5 (pconstrFields tpD))))
                                                                                        , (17, pat 1 (pconstrFields srcKeyD))
                                                                                        , (18, pB (pserialiseData # commD))
                                                                                        , (19, pI (pcountNonAdaAssets # (pasMap # origAssetsD)))
                                                                                        ]
                                                                                    )
                                                                              _ -> \_ -> perror
                                                              _ -> perror
                                                          _ -> perror
                                                    _ -> \_ -> perror
                                              _ -> perror
                                      )
                            _ -> perror
      _ -> perror

-- =============================================================================
-- 10..14. accepted_transaction_yields.{l2_open,l2_delete,l2_outputs,l2_output_step,l2_replay}

-- | @accepted_transaction_yields.output_step_is_whole(item)@.
poutputStepIsWhole :: Term s PByteString -> Term s PBool
poutputStepIsWhole item =
  pif
    (pbyteAt item 0 #/= 0xa2 #|| 8 #<= pmod # pbyteAt item 4 # 16)
    (pconstant False)
    ( plet (6 + pbyteAt item 3) $ \coin ->
        plet (pbyteAt item coin) $ \hd ->
          plet (coin + pif (hd #< 24) 1 (pbyteAt (pconstant "\x02\x03\x05\x09") (hd - 24))) $ \assets ->
            pbyteAt item assets #== 0xa0
    )

-- | @accepted_transaction_yields.insert_output(txId, outputIndex, currentRoot, witness, descriptor)@.
pinsertOutput ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s PByteString ->
  Term s PByteString
pinsertOutput txId outIdx curRoot witnessD descriptor =
  pats [0, 1] (pconstrFields witnessD) $ \case
    [keyD, valD] ->
      pguard (pasByteStr # keyD #== pencodeMidgardTxInput txId outIdx #&& pasByteStr # valD #== descriptor) $
        papplyInsertWitness curRoot witnessD
    _ -> perror

-- 10. accepted_transaction_yields.l2_open (dispatcher, field_cert_policy)
transitionTraceL2Open :: Term s (PData :--> PData :--> PData :--> PUnit)
transitionTraceL2Open = plam $ \dispatcherD certPolicyD ctx ->
  pwithdrawOnly ctx $ \tx carriageD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 2] (pconstrFields stateD) $ \case
                  [kindD, phaseD, commitD] ->
                    pguard (pasInt # phaseD #== 0) $
                      plet (pasInt # kindD) $ \kind ->
                        plet (kind #== 2) $ \forced ->
                          pguard (forced #|| kind #== 0) $
                            pats [1, 5] (pconstrFields argsD) $ \case
                              [outIdxD, proofRefIdxsD] ->
                                plet (pasList # refsD) $ \refs ->
                                  pcarriageFields (pcarriageRead commitD proofRefIdxsD refs) $ \_ faultD ->
                                    pfieldsN 3 (poneStepWitness faultD (pif forced 5 4)) $ \case
                                      [tpD, _, srcD] -> \wRest ->
                                        pnoMore wRest $
                                          pats [4, 5] (pconstrFields srcD) $ \case
                                            [smKeyD, smValD] ->
                                              let withAnchored k =
                                                    pif
                                                      forced
                                                      (pacceptedForcedLeaf (pasByteStr # smValD) k)
                                                      (pacceptedL2Leaf (pasByteStr # smKeyD) (pasByteStr # smValD) k)
                                               in withAnchored $ \txId compactCbor ->
                                                    panchoredNativeTx (BodyTxOpening compactCbor) (BodyAnchor txId (pif forced 1 0)) $ \anchored ->
                                                      pguard (forced #|| punanchoredValidityCodeOf anchored #== 0) $
                                                        panchoredFieldWalk anchored (pconstant spendInputsFieldIndex) carriageD refs (pasByteStr # certPolicyD) $ \_ start ->
                                                          pcheck $
                                                            padvanceYield
                                                              proverD
                                                              (pasInt # outIdxD)
                                                              (pasList # outputsD)
                                                              ( pupdateYieldState
                                                                  stateD
                                                                  [ (1, pif (pwalkIsComplete start) (pconstant (I 10)) (pconstant (I 1)))
                                                                  , (3, pB txId)
                                                                  , (4, pB (pfieldWalkCheckpointHash start))
                                                                  , (9, pat 4 (pconstrFields (pat 5 (pconstrFields tpD))))
                                                                  ]
                                                              )
                                            _ -> perror
                                      _ -> \_ -> perror
                              _ -> perror
                  _ -> perror
      _ -> perror

-- 11. accepted_transaction_yields.l2_delete (dispatcher, field_cert_policy)
transitionTraceL2Delete :: Term s (PData :--> PData :--> PData :--> PUnit)
transitionTraceL2Delete = plam $ \dispatcherD certPolicyD ctx ->
  pwithdrawOnly ctx $ \tx stepD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 3, 4, 9] (pconstrFields stateD) $ \case
                  [kindD, phaseD, txIdD, inputsWalkD, curRootD] ->
                    plet (pasInt # kindD) $ \kind ->
                      pguard ((kind #== 0 #|| kind #== 2) #&& pasInt # phaseD #== 1) $
                        pfieldsN 3 (pconstrFields stepD) $ \case
                          [openingD, cpBytesD, witsD] -> \_ ->
                            presumeOpenedFieldWalk
                              openingD
                              (BodyAnchor (pasByteStr # txIdD) (pif (kind #== 2) 1 0))
                              (pconstant spendInputsFieldIndex)
                              (pasByteStr # inputsWalkD)
                              (pasByteStr # cpBytesD)
                              (pasList # refsD)
                              (pasByteStr # certPolicyD)
                              $ \view prior ->
                                pwalkFold
                                  view
                                  prior
                                  1
                                  (pcon (PPair (pasList # witsD) (pasByteStr # curRootD)))
                                  ( \acc _ item ->
                                      pmatch acc $ \(PPair ws root) ->
                                        pnonEmpty ws $ \w rest ->
                                          -- Validate raw 38-byte spend-input CBOR directly (canonical encode(decode(item)) == item).
                                          pguard
                                            ( plengthBS # item #== pconstant midgardTxInputItemBytes
                                                #&& pbytesAre item 0 "\x82\x58\x20"
                                                #&& pbyteAt item 35 #== 25
                                                #&& pasByteStr # pat 0 (pconstrFields w) #== item
                                            )
                                            (pcon (PPair rest (papplyDeleteWitness root w)))
                                  )
                                  $ \res next ->
                                    pmatch res $ \(PPair unused newRoot) ->
                                      pguard (pisEmpty unused) $
                                        pcheck $
                                          padvanceYield
                                            proverD
                                            (pasInt # pat 1 (pconstrFields argsD))
                                            (pasList # outputsD)
                                            ( pupdateYieldState
                                                stateD
                                                [ (1, pif (pwalkIsComplete next) (pconstant (I 10)) (pconstant (I 1)))
                                                , (4, pB (pfieldWalkCheckpointHash next))
                                                , (9, pB newRoot)
                                                ]
                                            )
                          _ -> \_ -> perror
                  _ -> perror
      _ -> perror

-- 12. accepted_transaction_yields.l2_outputs (dispatcher, field_cert_policy)
transitionTraceL2Outputs :: Term s (PData :--> PData :--> PData :--> PUnit)
transitionTraceL2Outputs = plam $ \dispatcherD certPolicyD ctx ->
  pwithdrawOnly ctx $ \tx stepD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 3, 5] (pconstrFields stateD) $ \case
                  [kindD, phaseD, txIdD, outWalkD] ->
                    plet (pasInt # kindD) $ \kind ->
                      pguard ((kind #== 0 #|| kind #== 2) #&& pasInt # phaseD #== 10) $
                        pfieldsN 2 (pconstrFields stepD) $ \case
                          [openingD, cpBytesD] -> \_ ->
                            plet (pasByteStr # txIdD) $ \txId ->
                              plet (pif (kind #== 2) 1 0) $ \srcKind ->
                                plet (pasList # refsD) $ \refs ->
                                  plet (pasByteStr # certPolicyD) $ \certPol ->
                                    plet
                                      ( plam $ \fIdx onOpened ->
                                          pconstr openingD $ \oTag oFs ->
                                            pguard (oTag #== 0) $
                                              pfieldsN 2 oFs $ \case
                                                [compactD, carriageD] -> \_ ->
                                                  pverifyTxCompactCborV1 srcKind txId (pasByteStr # compactD) $ \compactView ->
                                                    pfieldView BodyField Resumable (Verified txId compactView) noWitnessSet fIdx carriageD refs certPol $ \comm view ->
                                                      onOpened # comm # view.fvStride # view.fvDeclared # view.fvHeaderLen # view.fvTotal # view.fvProvisional # view.fvRead # view.fvByteAt
                                                _ -> \_ -> perror
                                      )
                                      $ \openBodyResumable ->
                                        plet
                                          ( plam $ \stride headerLen readRange byteAt fIdx comm total decl next off ->
                                              let view = FieldView stride decl headerLen total (pconstant True) readRange byteAt
                                                  prior = FieldGrammarCheckpoint txId fIdx comm total decl next off
                                               in pcertifyFieldGrammarBudget view prior 32 $ \nextGc ->
                                                    let nextStateD =
                                                          pif
                                                            (pfieldGrammarIsComplete nextGc)
                                                            ( let start = pwalkAtStartWithCount txId fIdx view decl
                                                                  cnt = pwalkRemaining start
                                                               in pupdateYieldState
                                                                    stateD
                                                                    [ (1, pif (cnt #== 0) (pconstant (I 5)) (pconstant (I 11)))
                                                                    , (5, pB (pfieldWalkCheckpointHash start))
                                                                    , (6, pI cnt)
                                                                    ]
                                                            )
                                                            (pupdateYieldState stateD [(5, pB (pfieldGrammarCheckpointHash nextGc))])
                                                     in pcheck (padvanceYield proverD (pasInt # pat 1 (pconstrFields argsD)) (pasList # outputsD) nextStateD)
                                          )
                                          $ \finishWith ->
                                            plet (pasByteStr # outWalkD) $ \outWalk ->
                                              pif
                                                (outWalk #== pconstant "")
                                                ( pguard (pasByteStr # cpBytesD #== pconstant "") $
                                                    openBodyResumable
                                                      # pconstant outputsFieldIndex
                                                      # plam
                                                        ( \comm stride declared headerLen total provisional readRange byteAt ->
                                                            let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                             in plet (pprovisionalFieldItemCount view) $ \decl ->
                                                                  finishWith # stride # headerLen # readRange # byteAt # pconstant outputsFieldIndex # comm # total # decl # 0 # headerLen
                                                        )
                                                )
                                                ( plet (pasByteStr # cpBytesD) $ \cpBytes ->
                                                    pdecodeFieldGrammarCheckpoint cpBytes $ \gc ->
                                                      pguard
                                                        ( pblake2b_256 # (pconstant grammarCheckpointDomain <> cpBytes) #== outWalk
                                                            #&& gc.gcTxId #== txId
                                                        )
                                                        $ openBodyResumable
                                                          # gc.gcFieldIndex
                                                          # plam
                                                            ( \comm stride declared headerLen total provisional readRange byteAt ->
                                                                let view = FieldView stride declared headerLen total provisional readRange byteAt
                                                                 in pguard
                                                                      ( pprovisionalFieldItemCount view #== gc.gcDeclared
                                                                          #&& gc.gcCommitment #== comm
                                                                          #&& gc.gcTotal #== total
                                                                          #&& headerLen #<= gc.gcOffset
                                                                          #&& pif
                                                                            (gc.gcNext #== gc.gcDeclared)
                                                                            (gc.gcOffset #== gc.gcTotal)
                                                                            (pfieldItemHeaderAt view gc.gcOffset $ \payload len -> payload + len #<= gc.gcTotal)
                                                                      )
                                                                      (finishWith # stride # headerLen # readRange # byteAt # gc.gcFieldIndex # comm # total # gc.gcDeclared # gc.gcNext # gc.gcOffset)
                                                            )
                                                )
                          _ -> \_ -> perror
                  _ -> perror
      _ -> perror

-- 13. accepted_transaction_yields.l2_output_step (dispatcher, field_cert_policy, descriptor_verifier, summary_verifier)
transitionTraceL2OutputStep :: Term s (PData :--> PData :--> PData :--> PData :--> PData :--> PUnit)
transitionTraceL2OutputStep = plam $ \dispatcherD certPolicyD descVerD sumVerD ctx ->
  pwithdrawOnly ctx $ \tx stepD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        plet (pasMap # redsD) $ \reds ->
          pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) reds $ \proverD stateOptD argsD ->
            pconstr stateOptD $ \oTag oFs ->
              pguard (oTag #== 0) $
                plet (pat 0 oFs) $ \stateD ->
                  pats [0, 1, 3, 5, 6, 8, 9] (pconstrFields stateD) $ \case
                    [kindD, phaseD, txIdD, outWalkD, outCntD, outIdxFieldD, curRootD] ->
                      plet (pasInt # kindD) $ \kind ->
                        pguard ((kind #== 0 #|| kind #== 2) #&& pasInt # phaseD #== 11) $
                          pfieldsN 2 (pconstrFields stepD) $ \case
                            [walkStepD, insertWitD] -> \_ ->
                              pfieldsN 2 (pconstrFields walkStepD) $ \case
                                [openingD, cpBytesD] -> \_ ->
                                  plet (pasByteStr # txIdD) $ \txId ->
                                    presumeOpenedFieldWalk
                                      openingD
                                      (BodyAnchor txId (pif (kind #== 2) 1 0))
                                      (pconstant outputsFieldIndex)
                                      (pasByteStr # outWalkD)
                                      (pasByteStr # cpBytesD)
                                      (pasList # refsD)
                                      (pasByteStr # certPolicyD)
                                      $ \view prior ->
                                        pwalkNext view prior $ \item next ->
                                          plet (pfieldWalkCheckpointHash next) $ \nextOutWalk ->
                                            let nextStateD =
                                                  pif
                                                    (poutputStepIsWhole item)
                                                    ( plet (pasInt # outIdxFieldD) $ \outIdx ->
                                                        -- L10 + L17: a Rewarding redeemer is unique and only exists when the verifier is in tx.withdrawals.
                                                        pfieldsN 5 (pconstrFields (prewardingRedeemer # (pasByteStr # descVerD) # reds)) $ \case
                                                          [cIdxD, cBytesD, cDescD, cFactsD, cSumD] -> \dRest ->
                                                            pnoMore dRest $
                                                              pfieldsN 5 (pconstrFields (prewardingRedeemer # (pasByteStr # sumVerD) # reds)) $ \case
                                                                [sBytesD, sFactsD, sSumD, _, _] -> \sRest ->
                                                                  pnoMore sRest $
                                                                    pguard
                                                                      ( pasInt # cIdxD #== outIdx
                                                                          #&& pasByteStr # cBytesD #== item
                                                                          #&& sBytesD #== cBytesD
                                                                          #&& sFactsD #== cFactsD
                                                                          #&& sSumD #== cSumD
                                                                      )
                                                                      $ plet (outIdx + 1)
                                                                      $ \nextIdx ->
                                                                        pupdateYieldState
                                                                          stateD
                                                                          [ (1, pif (nextIdx #== pasInt # outCntD) (pconstant (I 5)) (pconstant (I 11)))
                                                                          , (5, pB nextOutWalk)
                                                                          , (8, pI nextIdx)
                                                                          , (9, pB (pinsertOutput txId outIdx (pasByteStr # curRootD) insertWitD (pasByteStr # cDescD)))
                                                                          ]
                                                                _ -> \_ -> perror
                                                          _ -> \_ -> perror
                                                    )
                                                    ( pupdateYieldState
                                                        stateD
                                                        [ (1, pconstant (I 2))
                                                        , (5, pB nextOutWalk)
                                                        , (7, pB (pblake2b_256 # item))
                                                        ]
                                                    )
                                             in pcheck (padvanceYield proverD (pasInt # pat 1 (pconstrFields argsD)) (pasList # outputsD) nextStateD)
                                _ -> \_ -> perror
                            _ -> \_ -> perror
                    _ -> perror
      _ -> perror

-- 14. accepted_transaction_yields.l2_replay (dispatcher)
transitionTraceL2Replay :: forall s. Term s (PData :--> PData :--> PUnit)
transitionTraceL2Replay = plam $ \dispatcherD ctx ->
  pwithdrawOnly ctx $ \tx redD ->
    pats [txInputs, txReferenceInputs, txOutputs, txRedeemers] tx $ \case
      [inputsD, refsD, outputsD, redsD] ->
        pdispatchYield (pasByteStr # dispatcherD) (pasList # inputsD) (pasMap # redsD) $ \proverD stateOptD argsD ->
          pconstr stateOptD $ \oTag oFs ->
            pguard (oTag #== 0) $
              plet (pat 0 oFs) $ \stateD ->
                pats [0, 1, 2, 3, 6, 8, 9, 16] (pconstrFields stateD) $ \case
                  [kindD, phaseD, commitD, txIdD, outCntD, outIdxFieldD, curRootD, descCborD] ->
                    plet (pasInt # kindD) $ \kind ->
                      plet (pasInt # phaseD) $ \phase ->
                        let withCommittedFault :: forall r. (Term s PData -> Term s r) -> Term s r
                            withCommittedFault k =
                              pcarriageFields
                                (pcarriageRead commitD (pat 5 (pconstrFields argsD)) (pasList # refsD))
                                (\_ faultD -> k faultD)
                         in pcheck $
                              pif
                                (phase #== 5)
                                ( withCommittedFault $ \faultD ->
                                    plet
                                      ( pif
                                          (kind #== 0)
                                          4
                                          (pif (kind #== 2) 5 (pguard (kind #== 1) 3))
                                      )
                                      $ \wTag ->
                                        pnonEmpty (poneStepWitness faultD wTag) $ \tpD _ ->
                                          pinvert (pasByteStr # curRootD #== pasByteStr # pat 5 (pconstrFields (pat 5 (pconstrFields tpD))))
                                )
                                $ pif
                                  (phase #== 9)
                                  ( pguard (kind #== 1) $
                                      withCommittedFault $ \faultD ->
                                        pfieldsN 4 (poneStepWitness faultD 3) $ \case
                                          [_, _, srcD, projD] -> \wRest ->
                                            pnoMore wRest $
                                              pats [0, 1] (pconstrFields projD) $ \case
                                                [pKeyD, pValD] ->
                                                  pasByteStr # pKeyD #== pledgerOutrefKey (pat 4 (pconstrFields srcD))
                                                    #&& pasByteStr # pValD #== pasByteStr # descCborD
                                                    #&& padvanceYield
                                                      proverD
                                                      (pasInt # pat 1 (pconstrFields argsD))
                                                      (pasList # outputsD)
                                                      (pupdateYieldState stateD [(1, pconstant (I 4))])
                                                _ -> perror
                                          _ -> \_ -> perror
                                  )
                                $ pguard (phase #== 4)
                                $ plet
                                  ( pif
                                      (kind #== 0 #|| kind #== 2)
                                      (pinsertOutput (pasByteStr # txIdD) (pasInt # outIdxFieldD) (pasByteStr # curRootD) redD (pasByteStr # descCborD))
                                      ( pguard (kind #== 1) $
                                          withCommittedFault $ \faultD ->
                                            pfieldsN 4 (poneStepWitness faultD 3) $ \case
                                              [_, _, _, projD] -> \wRest ->
                                                pnoMore wRest $ papplyInsertWitness (pasByteStr # curRootD) projD
                                              _ -> \_ -> perror
                                      )
                                  )
                                $ \newRoot ->
                                  plet (pasInt # outIdxFieldD + 1) $ \nextIdx ->
                                    padvanceYield
                                      proverD
                                      (pasInt # pat 1 (pconstrFields argsD))
                                      (pasList # outputsD)
                                      ( pupdateYieldState
                                          stateD
                                          [ (1, pif (nextIdx #== pasInt # outCntD) (pconstant (I 5)) (pconstant (I 11)))
                                          , (7, pconstant (B ""))
                                          , (8, pI nextIdx)
                                          , (9, pB newRoot)
                                          , (10, pconstant (Constr 0 [List []]))
                                          , (11, pconstant (B ""))
                                          , (12, pconstant (B ""))
                                          , (13, pconstant (I 0))
                                          , (14, pconstant (I 0))
                                          , (15, pconstant (Constr 1 []))
                                          , (16, pconstant (B ""))
                                          ]
                                      )
                  _ -> perror
      _ -> perror
