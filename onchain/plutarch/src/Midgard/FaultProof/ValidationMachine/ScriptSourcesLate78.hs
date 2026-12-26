{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-machine @ScriptSources@ late stages (Part 1: stages 7 & 8 +
shared discovery frame / successor splice helpers), porting lines 1–1108 of
@onchain/aiken/lib/midgard/validation-machine/script-sources-late-stages.ak@:

* Stage 7 (observers + receive-purpose sort):
  'pscriptSourcesStageSevenWithObserverCommitment',
  'pscriptSourcesStageSeven',
  'pverifyScriptSourcesStageSevenObserverSemanticsV1',
  'pverifyScriptSourcesStageSevenObserverItemFactsV1',
  'pverifyScriptSourcesStageSevenObserverBoundSemanticsV1',
  'pverifyScriptSourcesStageSevenReceiveSemanticsV1',
  'pverifyScriptSourcesStageSevenFinishSemanticsV1';
* Shared discovery frame & splice helpers (reused by stages 8–12):
  'withDiscoveryFrame',
  'pscriptDiscoveryFrameIsExact',
  'pscriptDiscoverySuccessorIsExact',
  'pdiscoveryCommonBound';
* Stage 8 (purpose selection):
  'pscriptSourcesStageEight',
  'pverifyScriptSourcesStageEightFinishSemanticsV1',
  'pverifyScriptSourcesStageEightPurposeSemanticsV1'.

Optimization notes:

* 'withDiscoveryFrame' computes @prefix = script_sources_stage_zero_prefix_before_stage(control, 29)@
  and @encoded_discovery@ ONCE per step and reuses the authenticated prefix and
  middle slice when assembling the successor control (eliminating Aiken's
  duplicate prefix/discovery encoding and double slicing across
  @*_control_is_bound@ and @script_discovery_successor_is_exact@).
* Stage-7 observer opening uses 'Doors.pmaterialisedFieldView' with
  'Doors.EnvelopeFixed' and 'Doors.Commitment' directly on field 3
  (@required_observers@, fixed 30-byte stride), avoiding variable-width CBOR
  walker linkage and redundant witness-set re-boxing.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSourcesLate78 (
  -- * Rejection reason & auxiliary witness tags
  reasonObserverOrderInvalid,
  reasonScriptSourceMissing,
  reasonRedeemerMissing,
  reasonUnusedScriptWitness,
  reasonUnusedRedeemer,
  auxScriptPurposeScanWitness,
  auxScriptSourceScanWitness,
  auxRedeemerScanBeginWitness,

  -- * Shared discovery frame & binding helpers (stages 8–12)
  DiscoveryFrame (..),
  withDiscoveryFrame,
  pscriptDiscoverySuccessorIsExact,
  pdiscoveryCommonBound,

  -- * Stage 7 verifiers
  pscriptSourcesStageSevenWithObserverCommitment,
  pscriptSourcesStageSeven,
  pverifyScriptSourcesStageSevenObserverSemanticsV1,
  pverifyScriptSourcesStageSevenObserverItemFactsV1,
  pverifyScriptSourcesStageSevenObserverBoundSemanticsV1,
  pverifyScriptSourcesStageSevenReceiveSemanticsV1,
  pverifyScriptSourcesStageSevenFinishSemanticsV1,

  -- * Stage 8 verifiers
  pscriptSourcesStageEight,
  pverifyScriptSourcesStageEightFinishSemanticsV1,
  pverifyScriptSourcesStageEightPurposeSemanticsV1,
) where

import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  auxNoAuxiliaryWitness,
  auxTransactionFieldChunkWitness,
  pscriptSourcesControlSuccessorIsExact,
  pscriptSourcesStageZeroPrefixBeforeStage,
  pscriptSourcesStageZeroSuccessorWorkIsExact,
 )
import Midgard.FaultProof.ValidationMachine.Shared (
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
  pscriptDiscoveryBit,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (maxDistinctAssetCount)
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  pemptyObserverPurposeScanControlData,
  pemptyScriptDiscoveryControlData,
  pencodeScriptDiscoveryControlData,
  pencodeScriptSourcesDiscoveryWitness,
  pencodeScriptSourcesWitness,
  pmintFoldActiveStateIsEmptyData,
  presetScriptDiscoveryCurrentData,
  pscriptSourcesStageEightControlFromWitness,
  pscriptSourcesStageSevenControlFromWitness,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phashValidationContext)
import Midgard.Lib.Data (
  pat,
  pats,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (
  pdecodeTxCompactViewV1,
  ptxProofCommitmentV1,
  pverifyTxProofSourceV1,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (
  Envelope (EnvelopeFixed),
  Source (Commitment),
  emptyFieldCommitment,
  pmaterialisedFieldView,
 )
import Midgard.Lib.NativeTx.FieldAccess.Views (
  FieldView (..),
  pfieldItemCount,
  pfieldItemExtent,
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (ppurposeLeafHash)
import Midgard.Lib.ValidationMerkle (
  pappendLeaf,
  pfrontierIsWellFormed,
  pverifyMembership,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants --------------------------------------------------------------------

reasonObserverOrderInvalid
  , reasonScriptSourceMissing
  , reasonRedeemerMissing
  , reasonUnusedScriptWitness
  , reasonUnusedRedeemer ::
    Integer
reasonObserverOrderInvalid = 16
reasonScriptSourceMissing = 31
reasonRedeemerMissing = 32
reasonUnusedScriptWitness = 33
reasonUnusedRedeemer = 34

auxScriptPurposeScanWitness
  , auxScriptSourceScanWitness
  , auxRedeemerScanBeginWitness ::
    Integer
auxScriptPurposeScanWitness = 8
auxScriptSourceScanWitness = 9
auxRedeemerScanBeginWitness = 10

-- Internal helpers -------------------------------------------------------------

-- | Replace fields in a 31-field @ScriptSourcesControlV1@ @Data@ via a function over its fields.
withSs31 ::
  Term s PData ->
  ([Term s PData] -> Term s r) ->
  Term s r
withSs31 ctrlD k = pfieldsN 31 (pconstrFields ctrlD) $ \fs _ -> k fs

-- | Construct a 31-field @ScriptSourcesControlV1@ @Data@.
mkSs31 :: [Term s PData] -> Term s PData
mkSs31 = pconstrOf 0

-- | Replace field @idx@ (0-based) in a fixed-length Haskell list.
setAt :: Int -> a -> [a] -> [a]
setAt idx v xs = take idx xs <> [v] <> drop (idx + 1) xs

-- | Open field 3 (@required_observers@, fixed 30-byte stride) directly by commitment.
popenObserverFieldItem ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  (Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
popenObserverFieldItem door txId observerCommitment seen carriage k =
  pmaterialisedFieldView
    EnvelopeFixed
    (Commitment txId observerCommitment)
    3
    carriage
    door.mfdReferenceInputs
    door.mfdCertificatePolicyId
    $ \_ view ->
      pfieldItemExtent view seen $ \itemOffset itemLength ->
        k (pfieldItemCount view) (view.fvRead # itemOffset # itemLength) itemLength

-- Stage 7 core helpers ---------------------------------------------------------

-- | @next_receive_candidate(scan, script_hash)@.
pnextReceiveCandidate :: Term s PData -> Term s PByteString -> Term s PByteString
pnextReceiveCandidate scanD scriptHash =
  pats [3, 4] (pconstrFields scanD) $ \case
    [prevD, candD] ->
      plet (pasByteStr # prevD) $ \prev ->
        plet (pasByteStr # candD) $ \cand ->
          pif
            ( (prev #== pconstant "" #|| prev #< scriptHash)
                #&& (cand #== pconstant "" #|| scriptHash #< cand)
            )
            scriptHash
            cand
    _ -> perror

-- | @script_sources_stage_seven_exact_control(control)@.
pscriptSourcesStageSevenExactControl :: Term s (PData :--> PByteString)
pscriptSourcesStageSevenExactControl = phoistAcyclic $ plam $ \ctrlD ->
  withSs31 ctrlD $ \case
    [ compactD
      , wsD
      , lengthsD
      , ctxD
      , resInCntD
      , sigCntD
      , sigCommD
      , resPeaksD
      , stageD
      , srcCntD
      , srcPeaksD
      , redCntD
      , redPeaksD
      , replayCurD
      , replayRemD
      , spendIdxD
      , purpCntD
      , purpPeaksD
      , outCurD
      , outCntD
      , outPeaksD
      , outTotD
      , recvScanD
      , inlCntD
      , redTotD
      , obsScanD
      , discD
      , outProofD
      , pendD
      , mintFoldD
      , resSchedD
      ] ->
        pguard (pasByteStr # pendD #== pconstant "" #&& pisNone # outProofD) $
          plet (pasInt # stageD) $ \st ->
            pif
              (st #< 8)
              ( pencodeScriptSourcesWitness
                  # (pasByteStr # compactD)
                  # (pasByteStr # wsD)
                  # (pasByteStr # lengthsD)
                  # (pasByteStr # ctxD)
                  # (pasInt # resInCntD)
                  # (pasInt # sigCntD)
                  # (pasByteStr # sigCommD)
                  # (pasList # resPeaksD)
                  # st
                  # (pasInt # srcCntD)
                  # (pasList # srcPeaksD)
                  # (pasInt # redCntD)
                  # (pasList # redPeaksD)
                  # (pasInt # replayCurD)
                  # (pasByteStr # replayRemD)
                  # (pasInt # spendIdxD)
                  # (pasInt # purpCntD)
                  # (pasList # purpPeaksD)
                  # (pasInt # outCurD)
                  # (pasInt # outCntD)
                  # (pasList # outPeaksD)
                  # (pasInt # outTotD)
                  # recvScanD
                  # (pasInt # inlCntD)
                  # (pasInt # redTotD)
                  # obsScanD
                  # mintFoldD
                  # (pasByteStr # resSchedD)
              )
              (pencodeScriptSourcesDiscoveryWitness # ctrlD # st # discD)
    _ -> perror

pscriptSourcesStageSevenSuccessorIsExact :: Term s (PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageSevenSuccessorIsExact = phoistAcyclic $ plam $ \pre witness nextCtrlD ->
  pscriptSourcesStageZeroSuccessorWorkIsExact # pre # witness # (pscriptSourcesStageSevenExactControl # nextCtrlD)

-- | @script_sources_stage_seven_observer_scan_is_complete(control, observer_commitment)@.
pobserverScanIsComplete :: Term s PData -> Term s PByteString -> Term s PBool
pobserverScanIsComplete obsScanD obsComm =
  pif
    (obsComm #== pconstant emptyFieldCommitment)
    (obsScanD #== pemptyObserverPurposeScanControlData)
    ( pfieldsN 3 (pconstrFields obsScanD) $ \case
        [totD, seenD, _] -> \_ ->
          plet (pasInt # totD) $ \tot ->
            0 #< tot #&& pasInt # seenD #== tot
        _ -> \_ -> perror
    )

-- | @script_sources_stage_seven_control_is_bound(pre, witness, control)@.
pscriptSourcesStageSevenControlIsBound :: Term s (PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageSevenControlIsBound = phoistAcyclic $ plam $ \pre witness ctrlD ->
  pats [3, 4, 5] (pconstrFields pre) $ \case
    [preTxCommD, preCtxHashD, preSrcKindD] ->
      withSs31 ctrlD $ \case
        [ compactD
          , wsD
          , lengthsD
          , ctxD
          , _
          , _
          , _
          , _
          , stageD
          , srcCntD
          , srcPeaksD
          , redCntD
          , redPeaksD
          , _
          , _
          , _
          , purpCntD
          , purpPeaksD
          , outCurD
          , outCntD
          , outPeaksD
          , outTotD
          , recvScanD
          , _
          , redTotD
          , obsScanD
          , _
          , _
          , _
          , mintFoldD
          , _
          ] ->
            plet (pasInt # redCntD) $ \redCnt ->
              plet (pasInt # outCntD) $ \outCnt ->
                plet (pasInt # outCurD) $ \outCur ->
                  pscriptSourcesStageSevenExactControl # ctrlD #== pasByteStr # pat 0 (pconstrFields witness)
                    #&& pasInt # stageD #== 7
                    #&& ptxProofCommitmentV1 (pconstrTag preSrcKindD) (pasByteStr # compactD) (pasByteStr # wsD) (pasByteStr # lengthsD)
                      #== pasByteStr # preTxCommD
                    #&& phashValidationContext (pasByteStr # ctxD) #== pasByteStr # preCtxHashD
                    #&& pfrontierIsWellFormed # (pasInt # srcCntD) # (pasList # srcPeaksD)
                    #&& pasInt # redTotD #== redCnt
                    #&& pfrontierIsWellFormed # redCnt # (pasList # redPeaksD)
                    #&& pfrontierIsWellFormed # (pasInt # purpCntD) # (pasList # purpPeaksD)
                    #&& pasInt # outTotD #== outCnt
                    #&& outCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                    #&& 0 #<= outCur
                    #&& pfrontierIsWellFormed # outCnt # (pasList # outPeaksD)
                    #&& pfieldsN
                      6
                      (pconstrFields recvScanD)
                      ( \case
                          [rSrcCntD, rSrcPeaksD, rCntD, rPrevD, rCandD, rDescPeaksD] -> \_ ->
                            plet (pasInt # rSrcCntD) $ \rSrcCnt ->
                              plet (pasInt # rCntD) $ \rCnt ->
                                plet (pasByteStr # rPrevD) $ \rPrev ->
                                  plet (pasByteStr # rCandD) $ \rCand ->
                                    outCur #<= rSrcCnt
                                      #&& 0 #<= rSrcCnt
                                      #&& rSrcCnt #<= outCnt
                                      #&& pfrontierIsWellFormed # rSrcCnt # (pasList # rSrcPeaksD)
                                      #&& pfrontierIsWellFormed # outCnt # (pasList # rDescPeaksD)
                                      #&& 0 #<= rCnt
                                      #&& rCnt #<= rSrcCnt
                                      #&& pif (rCnt #== 0) (rPrev #== pconstant "") (plengthBS # rPrev #== 28)
                                      #&& ( rCand #== pconstant ""
                                              #|| ( plengthBS # rCand #== 28
                                                      #&& (rPrev #== pconstant "" #|| rPrev #< rCand)
                                                  )
                                          )
                          _ -> \_ -> perror
                      )
                    #&& pfieldsN
                      3
                      (pconstrFields obsScanD)
                      ( \case
                          [oTotD, oSeenD, oPrevD] -> \_ ->
                            plet (pasInt # oTotD) $ \oTot ->
                              plet (pasInt # oSeenD) $ \oSeen ->
                                plet (pasByteStr # oPrevD) $ \oPrev ->
                                  0 #<= oTot
                                    #&& oTot #<= pconstant maxTxSizeDerivedCollectionItemCount
                                    #&& 0 #<= oSeen
                                    #&& oSeen #<= oTot
                                    #&& pif (oSeen #== 0) (oPrev #== pconstant "") (plengthBS # oPrev #== 28)
                          _ -> \_ -> perror
                      )
                    #&& pats
                      [0, 1, 2, 10, 11]
                      (pconstrFields mintFoldD)
                      ( \case
                          [mPolCntD, mPolCurD, mPrevPolD, mAssetCntD, mAssetPeaksD] ->
                            plet (pasInt # mPolCntD) $ \mPolCnt ->
                              plet (pasInt # mPolCurD) $ \mPolCur ->
                                plet (pasInt # mAssetCntD) $ \mAssetCnt ->
                                  0 #<= mPolCnt
                                    #&& mPolCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                                    #&& mPolCur #== mPolCnt
                                    #&& pmintFoldActiveStateIsEmptyData # mintFoldD
                                    #&& 0 #<= mAssetCnt
                                    #&& mAssetCnt #<= pconstant maxDistinctAssetCount
                                    #&& pfrontierIsWellFormed # mAssetCnt # (pasList # mAssetPeaksD)
                                    #&& pif (mPolCur #== 0) (pasByteStr # mPrevPolD #== pconstant "") (plengthBS # (pasByteStr # mPrevPolD) #== 28)
                          _ -> perror
                      )
        _ -> perror
    _ -> perror

-- | Build successor @ScriptSourcesControlV1@ for stage 7 observer append.
pstage7ObserverNextCtrl :: Term s PData -> Term s PByteString -> Term s PInteger -> Term s PData
pstage7ObserverNextCtrl ctrlD observerHash activeCount =
  withSs31 ctrlD $ \fs ->
    let purpCnt = pasInt # (fs !! 16)
        purpPeaks = pasList # (fs !! 17)
        obsSeen = pasInt # pat 1 (pconstrFields (fs !! 25))
        leaf = ppurposeLeafHash 2 obsSeen observerHash observerHash
        nextObs = pconstrOf 0 [pI activeCount, pI (obsSeen + 1), pB observerHash]
     in mkSs31 $
          setAt 16 (pI (purpCnt + 1)) $
            setAt 17 (plistData # (pappendLeaf # purpCnt # purpPeaks # leaf)) $
              setAt 25 nextObs fs

-- | Build successor @ScriptSourcesControlV1@ for stage 7 receive-item step.
pstage7ReceiveNextCtrl :: Term s PData -> Term s PByteString -> Term s PData
pstage7ReceiveNextCtrl ctrlD candHash =
  withSs31 ctrlD $ \fs ->
    let outCur = pasInt # (fs !! 18)
        nextRecv = pfieldsN 6 (pconstrFields (fs !! 22)) $ \rfs _ ->
          pconstrOf 0 (setAt 4 (pB candHash) rfs)
     in mkSs31 $
          setAt 18 (pI (outCur + 1)) $
            setAt 22 nextRecv fs

-- | Build successor @ScriptSourcesControlV1@ for stage 7 receive-finish step.
pstage7FinishNextCtrl :: Term s PData -> Term s PData
pstage7FinishNextCtrl ctrlD =
  withSs31 ctrlD $ \fs ->
    pfieldsN 6 (pconstrFields (fs !! 22)) $ \case
      [rSrcCntD, rSrcPeaksD, rCntD, _, rCandD, rDescPeaksD] -> \_ ->
        plet (pasByteStr # rCandD) $ \cand ->
          pif
            (cand #== pconstant "")
            ( let emptyRecvKeepDesc =
                    pconstrOf
                      0
                      [ pconstant (PD.I 0)
                      , pconstant (PD.List [])
                      , pconstant (PD.I 0)
                      , pconstant (PD.B "")
                      , pconstant (PD.B "")
                      , rDescPeaksD
                      ]
               in mkSs31 $
                    setAt 8 (pconstant (PD.I 8)) $
                      setAt 18 (fs !! 19) $
                        setAt 22 emptyRecvKeepDesc $
                          setAt 25 pemptyObserverPurposeScanControlData $
                            setAt 26 pemptyScriptDiscoveryControlData fs
            )
            ( plet (pasInt # (fs !! 16)) $ \purpCnt ->
                plet (pasInt # rCntD) $ \rCnt ->
                  let leaf = ppurposeLeafHash 3 rCnt cand cand
                      nextRecv =
                        pconstrOf
                          0
                          [ rSrcCntD
                          , rSrcPeaksD
                          , pI (rCnt + 1)
                          , pB cand
                          , pconstant (PD.B "")
                          , rDescPeaksD
                          ]
                   in mkSs31 $
                        setAt 16 (pI (purpCnt + 1)) $
                          setAt 17 (plistData # (pappendLeaf # purpCnt # (pasList # (fs !! 17)) # leaf)) $
                            setAt 18 (pconstant (PD.I 0)) $
                              setAt 22 nextRecv fs
            )
      _ -> \_ -> perror

-- Stage 7 monolithic & split verifiers -----------------------------------------

pstage7ReceiveScanItem :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pstage7ReceiveScanItem pre witness auxiliary ctrlD =
  pconstr auxiliary $ \aTag aFs ->
    pguard (aTag #== pconstant auxScriptPurposeScanWitness) $
      pfieldsN 5 aFs $ \case
        [pkD, piD, shD, subD, sibsD] -> \_ ->
          plet (pasInt # pkD) $ \pk ->
            plet (pasInt # piD) $ \pi' ->
              plet (pasByteStr # shD) $ \sh ->
                plet (pasByteStr # subD) $ \sub ->
                  pats [18, 22] (pconstrFields ctrlD) $ \case
                    [outCurD, recvScanD] ->
                      pats [0, 1] (pconstrFields recvScanD) $ \case
                        [rSrcCntD, rSrcPeaksD] ->
                          pk #== 3
                            #&& pi' #== pasInt # outCurD
                            #&& plengthBS # sh #== 28
                            #&& sub #== sh
                            #&& pverifyMembership
                              # (pasInt # rSrcCntD)
                              # (pasList # rSrcPeaksD)
                              # pi'
                              # ppurposeLeafHash pk pi' sh sub
                              # (pasList # sibsD)
                            #&& pscriptSourcesControlSuccessorIsExact
                              # pre
                              # witness
                              # pstage7ReceiveNextCtrl ctrlD (pnextReceiveCandidate recvScanD sh)
                        _ -> perror
                    _ -> perror
        _ -> \_ -> perror

pstage7ReceiveScanFinish :: Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool
pstage7ReceiveScanFinish pre witness auxiliary ctrlD =
  auxiliary #== pconstant (PD.Constr auxNoAuxiliaryWitness [])
    #&& pscriptSourcesControlSuccessorIsExact # pre # witness # pstage7FinishNextCtrl ctrlD

-- | @script_sources_stage_seven_with_observer_commitment@.
pscriptSourcesStageSevenWithObserverCommitment ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pscriptSourcesStageSevenWithObserverCommitment door txId obsComm pre witness auxiliary ctrlD =
  pats [18, 22, 25] (pconstrFields ctrlD) $ \case
    [outCurD, recvScanD, obsScanD] ->
      pif
        (pobserverScanIsComplete obsScanD obsComm)
        ( pif
            (pasInt # outCurD #== pasInt # pat 0 (pconstrFields recvScanD))
            (pstage7ReceiveScanFinish pre witness auxiliary ctrlD)
            (pstage7ReceiveScanItem pre witness auxiliary ctrlD)
        )
        ( pconstr auxiliary $ \aTag aFs ->
            pguard (aTag #== pconstant auxTransactionFieldChunkWitness) $
              pfieldsN 3 aFs $ \case
                [fiD, iiD, carriage] -> \_ ->
                  pfieldsN 3 (pconstrFields obsScanD) $ \case
                    [oTotD, oSeenD, oPrevD] -> \_ ->
                      plet (pasInt # oTotD) $ \oTot ->
                        plet (pasInt # oSeenD) $ \oSeen ->
                          popenObserverFieldItem door txId obsComm oSeen carriage $ \itemCount observerHash itemLen ->
                            plet (pif (oTot #== 0) itemCount oTot) $ \activeCount ->
                              pats [2, 3, 4] (pconstrFields recvScanD) $ \case
                                [rCntD, rPrevD, rCandD] ->
                                  pasInt # outCurD #== 0
                                    #&& pasInt # rCntD #== 0
                                    #&& pasByteStr # rPrevD #== pconstant ""
                                    #&& pasByteStr # rCandD #== pconstant ""
                                    #&& 0 #< activeCount
                                    #&& activeCount #<= pconstant maxTxSizeDerivedCollectionItemCount
                                    #&& pasInt # fiD #== 3
                                    #&& pasInt # iiD #== oSeen
                                    #&& itemCount #== activeCount
                                    #&& itemLen #== 28
                                    #&& pif
                                      (0 #< oSeen #&& pinvert (pasByteStr # oPrevD #< observerHash))
                                      ( prejectedSuccessorIsExact
                                          # pre
                                          # pat 1 (pconstrFields witness)
                                          # pconstrOf reasonObserverOrderInvalid [pI oSeen]
                                      )
                                      ( pscriptSourcesControlSuccessorIsExact
                                          # pre
                                          # witness
                                          # pstage7ObserverNextCtrl ctrlD observerHash activeCount
                                      )
                                _ -> perror
                    _ -> \_ -> perror
                _ -> \_ -> perror
        )
    _ -> perror

-- | @script_sources_stage_seven@.
pscriptSourcesStageSeven ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pscriptSourcesStageSeven door pre witness auxiliary ctrlD =
  pats [2, 5] (pconstrFields pre) $ \case
    [txIdD, srcKindD] ->
      pats [0, 1, 2] (pconstrFields ctrlD) $ \case
        [compactD, wsD, lengthsD] ->
          plet (pasByteStr # txIdD) $ \txId ->
            pverifyTxProofSourceV1
              (pconstrTag srcKindD)
              txId
              (pasByteStr # compactD)
              (pasByteStr # wsD)
              (pasByteStr # lengthsD)
              $ \view _ ->
                plet view.body.requiredObserversHash $ \obsComm ->
                  pscriptSourcesStageSevenWithObserverCommitment door txId obsComm pre witness auxiliary ctrlD
        _ -> perror
    _ -> perror

-- | @verify_script_sources_stage_seven_observer_semantics_v1@.
pverifyScriptSourcesStageSevenObserverSemanticsV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PBool
pverifyScriptSourcesStageSevenObserverSemanticsV1 door pre witness fi ii carriage =
  plet (pscriptSourcesStageSevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    pats [2, 5] (pconstrFields pre) $ \case
      [txIdD, srcKindD] ->
        pats [0, 1, 2, 18, 22, 25] (pconstrFields ctrlD) $ \case
          [compactD, wsD, lengthsD, outCurD, recvScanD, obsScanD] ->
            plet (pasByteStr # txIdD) $ \txId ->
              pverifyTxProofSourceV1
                (pconstrTag srcKindD)
                txId
                (pasByteStr # compactD)
                (pasByteStr # wsD)
                (pasByteStr # lengthsD)
                $ \view _ ->
                  plet view.body.requiredObserversHash $ \obsComm ->
                    pfieldsN 3 (pconstrFields obsScanD) $ \case
                      [oTotD, oSeenD, oPrevD] -> \_ ->
                        plet (pasInt # oTotD) $ \oTot ->
                          plet (pasInt # oSeenD) $ \oSeen ->
                            popenObserverFieldItem door txId obsComm oSeen carriage $ \itemCount observerHash itemLen ->
                              plet (pif (oTot #== 0) itemCount oTot) $ \activeCount ->
                                plet
                                  ( pats [2, 3, 4] (pconstrFields recvScanD) $ \case
                                      [rCntD, rPrevD, rCandD] ->
                                        pscriptSourcesStageSevenControlIsBound # pre # witness # ctrlD
                                          #&& pinvert (obsComm #== pconstant emptyFieldCommitment)
                                          #&& pinvert (pobserverScanIsComplete obsScanD obsComm)
                                          #&& pasInt # outCurD #== 0
                                          #&& pasInt # rCntD #== 0
                                          #&& pasByteStr # rPrevD #== pconstant ""
                                          #&& pasByteStr # rCandD #== pconstant ""
                                          #&& 0 #< activeCount
                                          #&& activeCount #<= pconstant maxTxSizeDerivedCollectionItemCount
                                          #&& fi #== 3
                                          #&& ii #== oSeen
                                          #&& itemCount #== activeCount
                                          #&& itemLen #== 28
                                          #&& plengthBS # observerHash #== 28
                                      _ -> perror
                                  )
                                  $ \commonValid ->
                                    pif
                                      (commonValid #&& 0 #< oSeen #&& pinvert (pasByteStr # oPrevD #< observerHash))
                                      ( prejectedSuccessorIsExact
                                          # pre
                                          # pat 1 (pconstrFields witness)
                                          # pconstrOf reasonObserverOrderInvalid [pI oSeen]
                                      )
                                      ( commonValid
                                          #&& pscriptSourcesStageSevenSuccessorIsExact
                                            # pre
                                            # witness
                                            # pstage7ObserverNextCtrl ctrlD observerHash activeCount
                                      )
                      _ -> \_ -> perror
          _ -> perror
      _ -> perror

-- | @verify_script_sources_stage_seven_observer_item_facts_v1@.
pverifyScriptSourcesStageSevenObserverItemFactsV1 ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PBool
pverifyScriptSourcesStageSevenObserverItemFactsV1 door pre witness fi ii carriage claimedHash claimedCount =
  plet (pscriptSourcesStageSevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    pats [2, 5] (pconstrFields pre) $ \case
      [txIdD, srcKindD] ->
        pats [0, 1, 2, 25] (pconstrFields ctrlD) $ \case
          [compactD, wsD, lengthsD, obsScanD] ->
            plet (pasByteStr # txIdD) $ \txId ->
              pverifyTxProofSourceV1
                (pconstrTag srcKindD)
                txId
                (pasByteStr # compactD)
                (pasByteStr # wsD)
                (pasByteStr # lengthsD)
                $ \view _ ->
                  plet view.body.requiredObserversHash $ \obsComm ->
                    pfieldsN 3 (pconstrFields obsScanD) $ \case
                      [oTotD, oSeenD, _] -> \_ ->
                        plet (pasInt # oTotD) $ \oTot ->
                          plet (pasInt # oSeenD) $ \oSeen ->
                            popenObserverFieldItem door txId obsComm oSeen carriage $ \itemCount observerHash itemLen ->
                              plet (pif (oTot #== 0) itemCount oTot) $ \activeCount ->
                                pinvert (obsComm #== pconstant emptyFieldCommitment)
                                  #&& pinvert (pobserverScanIsComplete obsScanD obsComm)
                                  #&& 0 #< activeCount
                                  #&& activeCount #<= pconstant maxTxSizeDerivedCollectionItemCount
                                  #&& fi #== 3
                                  #&& ii #== oSeen
                                  #&& itemCount #== activeCount
                                  #&& itemLen #== 28
                                  #&& claimedHash #== observerHash
                                  #&& claimedCount #== activeCount
                      _ -> \_ -> perror
          _ -> perror
      _ -> perror

-- | @verify_script_sources_stage_seven_observer_bound_semantics_v1@.
pverifyScriptSourcesStageSevenObserverBoundSemanticsV1 ::
  Term s (PData :--> PData :--> PByteString :--> PInteger :--> PBool)
pverifyScriptSourcesStageSevenObserverBoundSemanticsV1 = phoistAcyclic $ plam $ \pre witness observerHash activeCount ->
  plet (pscriptSourcesStageSevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    pats [18, 22, 25] (pconstrFields ctrlD) $ \case
      [outCurD, recvScanD, obsScanD] ->
        pats [1, 2] (pconstrFields obsScanD) $ \case
          [oSeenD, oPrevD] ->
            plet (pasInt # oSeenD) $ \oSeen ->
              plet
                ( pats [2, 3, 4] (pconstrFields recvScanD) $ \case
                    [rCntD, rPrevD, rCandD] ->
                      pscriptSourcesStageSevenControlIsBound # pre # witness # ctrlD
                        #&& pasInt # outCurD #== 0
                        #&& pasInt # rCntD #== 0
                        #&& pasByteStr # rPrevD #== pconstant ""
                        #&& pasByteStr # rCandD #== pconstant ""
                        #&& plengthBS # observerHash #== 28
                        #&& 0 #< activeCount
                        #&& oSeen #< activeCount
                    _ -> perror
                )
                $ \commonValid ->
                  pif
                    (commonValid #&& 0 #< oSeen #&& pinvert (pasByteStr # oPrevD #< observerHash))
                    ( prejectedSuccessorIsExact
                        # pre
                        # pat 1 (pconstrFields witness)
                        # pconstrOf reasonObserverOrderInvalid [pI oSeen]
                    )
                    ( commonValid
                        #&& pscriptSourcesStageSevenSuccessorIsExact
                          # pre
                          # witness
                          # pstage7ObserverNextCtrl ctrlD observerHash activeCount
                    )
          _ -> perror
      _ -> perror

-- | @verify_script_sources_stage_seven_receive_semantics_v1@.
pverifyScriptSourcesStageSevenReceiveSemanticsV1 ::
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
pverifyScriptSourcesStageSevenReceiveSemanticsV1 = phoistAcyclic $ plam $ \pre witness pk pi' sh sub sibs ->
  plet (pscriptSourcesStageSevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    pats [0, 18, 22, 25] (pconstrFields ctrlD) $ \case
      [compactD, outCurD, recvScanD, obsScanD] ->
        pdecodeTxCompactViewV1 (pconstrTag (pat 5 (pconstrFields pre))) (pasByteStr # compactD) $ \view ->
          plet view.body.requiredObserversHash $ \obsComm ->
            plet (ppurposeLeafHash pk pi' sh sub) $ \purposeLeaf ->
              pats [0, 1] (pconstrFields recvScanD) $ \case
                [rSrcCntD, rSrcPeaksD] ->
                  plet (pasInt # rSrcCntD) $ \rSrcCnt ->
                    plet (pasInt # outCurD) $ \outCur ->
                      pscriptSourcesStageSevenControlIsBound # pre # witness # ctrlD
                        #&& pobserverScanIsComplete obsScanD obsComm
                        #&& outCur #< rSrcCnt
                        #&& pk #== 3
                        #&& pi' #== outCur
                        #&& plengthBS # sh #== 28
                        #&& sub #== sh
                        #&& pverifyMembership # rSrcCnt # (pasList # rSrcPeaksD) # pi' # purposeLeaf # sibs
                        #&& pscriptSourcesStageSevenSuccessorIsExact
                          # pre
                          # witness
                          # pstage7ReceiveNextCtrl ctrlD (pnextReceiveCandidate recvScanD sh)
                _ -> perror
      _ -> perror

-- | @verify_script_sources_stage_seven_finish_semantics_v1@.
pverifyScriptSourcesStageSevenFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageSevenFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  plet (pscriptSourcesStageSevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    pats [0, 18, 22, 25] (pconstrFields ctrlD) $ \case
      [compactD, outCurD, recvScanD, obsScanD] ->
        pdecodeTxCompactViewV1 (pconstrTag (pat 5 (pconstrFields pre))) (pasByteStr # compactD) $ \view ->
          plet view.body.requiredObserversHash $ \obsComm ->
            pscriptSourcesStageSevenControlIsBound # pre # witness # ctrlD
              #&& pobserverScanIsComplete obsScanD obsComm
              #&& pasInt # outCurD #== pasInt # pat 0 (pconstrFields recvScanD)
              #&& pscriptSourcesStageSevenSuccessorIsExact # pre # witness # pstage7FinishNextCtrl ctrlD
      _ -> perror

-- Shared discovery frame & splice helpers (stages 8–12) ------------------------

-- | Pre-verified parts of a 29-item discovery witness frame (stage 8..12).
data DiscoveryFrame s = DiscoveryFrame
  { dfFrameExact :: Term s PBool
  , dfSuccessor :: Term s PData -> Term s PData -> Term s PInteger -> Term s PData -> Term s PBool
  -- ^ @dfSuccessor pre witness nextStage nextDiscoveryD@
  }

{- | Compute @prefix@ and @encoded_discovery@ ONCE for a discovery-stage control
(stages 8–12), yielding both the frame-exactness predicate and a fused
successor checker that splices @prefix || nextStage || middle || nextDiscovery@.
-}
withDiscoveryFrame ::
  Term s PData ->
  Term s PData ->
  (DiscoveryFrame s -> Term s r) ->
  Term s r
withDiscoveryFrame witness ctrlD k =
  pats [8, 26, 27, 28] (pconstrFields ctrlD) $ \case
    [stageD, discD, outProofD, pendD] ->
      plet (pasByteStr # pat 0 (pconstrFields witness)) $ \workCbor ->
        plet (pasInt # stageD) $ \oldStage ->
          plet (pscriptSourcesStageZeroPrefixBeforeStage # ctrlD # 29) $ \prefix ->
            plet (plengthBS # prefix) $ \stageOff ->
              plet (pdefiniteBytes # (pencodeScriptDiscoveryControlData # discD)) $ \oldDisc ->
                plet (plengthBS # oldDisc) $ \oldDiscLen ->
                  plet (plengthBS # workCbor - oldDiscLen) $ \discOff ->
                    let frameExact =
                          pasByteStr # pendD #== pconstant ""
                            #&& pisNone # outProofD
                            #&& stageOff + 1 #<= discOff
                            #&& psliceBS # 0 # stageOff # workCbor #== prefix
                            #&& pbyteAt workCbor stageOff #== oldStage
                            #&& psliceBS # discOff # oldDiscLen # workCbor #== oldDisc
                        succCheck pre wit nextStage nextDiscD =
                          plet
                            ( prefix
                                <> ( pconsByte
                                       # nextStage
                                       # ( psliceBS # (stageOff + 1) # (discOff - stageOff - 1) # workCbor
                                             <> pdefiniteBytes # (pencodeScriptDiscoveryControlData # nextDiscD)
                                         )
                                   )
                            )
                            $ \nextCtrl ->
                              pscriptSourcesStageZeroSuccessorWorkIsExact # pre # wit # nextCtrl
                     in k (DiscoveryFrame frameExact succCheck)
    _ -> perror

-- | @script_discovery_successor_is_exact(pre, witness, control, stage, discovery)@.
pscriptDiscoverySuccessorIsExact :: Term s (PData :--> PData :--> PData :--> PInteger :--> PData :--> PBool)
pscriptDiscoverySuccessorIsExact = phoistAcyclic $ plam $ \pre witness ctrlD nextStage nextDiscD ->
  withDiscoveryFrame witness ctrlD $ \df ->
    pguard df.dfFrameExact $ df.dfSuccessor pre witness nextStage nextDiscD

{- | Common commitment, validation context, and source/redeemer/purpose frontier
checks shared by all five discovery-stage @_control_is_bound@ predicates.
-}
pdiscoveryCommonBound ::
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  ( Term s PInteger ->
    Term s PInteger ->
    Term s PInteger ->
    Term s PData ->
    Term s PBool
  ) ->
  Term s PBool
pdiscoveryCommonBound pre ctrlD expectedStage extraCheck =
  pats [3, 4, 5] (pconstrFields pre) $ \case
    [preTxCommD, preCtxHashD, preSrcKindD] ->
      pats [0, 1, 2, 3, 8, 9, 10, 11, 12, 16, 17, 24, 26] (pconstrFields ctrlD) $ \case
        [compactD, wsD, lengthsD, ctxD, stageD, srcCntD, srcPeaksD, redCntD, redPeaksD, purpCntD, purpPeaksD, redTotD, discD] ->
          plet (pasInt # srcCntD) $ \srcCnt ->
            plet (pasInt # redCntD) $ \redCnt ->
              plet (pasInt # purpCntD) $ \purpCnt ->
                pasInt # stageD #== expectedStage
                  #&& ptxProofCommitmentV1 (pconstrTag preSrcKindD) (pasByteStr # compactD) (pasByteStr # wsD) (pasByteStr # lengthsD)
                    #== pasByteStr # preTxCommD
                  #&& phashValidationContext (pasByteStr # ctxD) #== pasByteStr # preCtxHashD
                  #&& pfrontierIsWellFormed # srcCnt # (pasList # srcPeaksD)
                  #&& pasInt # redTotD #== redCnt
                  #&& pfrontierIsWellFormed # redCnt # (pasList # redPeaksD)
                  #&& pfrontierIsWellFormed # purpCnt # (pasList # purpPeaksD)
                  #&& extraCheck srcCnt redCnt purpCnt discD
        _ -> perror
    _ -> perror

-- Stage 8 verifiers ------------------------------------------------------------

pstage8ControlBound :: Term s PData -> Term s PData -> Term s PBool -> Term s PBool
pstage8ControlBound pre ctrlD frameExact =
  frameExact
    #&& pdiscoveryCommonBound
      pre
      ctrlD
      8
      ( \srcCnt redCnt purpCnt discD ->
          pfieldsN 15 (pconstrFields discD) $ \case
            [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, _, eCntD, ePeaksD] -> \_ ->
              plet (pasInt # pCurD) $ \pCur ->
                plet (pasInt # inlBmpD) $ \inlBmp ->
                  plet (pasInt # redBmpD) $ \redBmp ->
                    0 #<= pCur
                      #&& pCur #<= purpCnt
                      #&& pasInt # sCurD #== 0
                      #&& pasInt # rCurD #== 0
                      #&& pasInt # eCntD #== pCur
                      #&& pfrontierIsWellFormed # pCur # (pasList # ePeaksD)
                      #&& pasInt # cpKindD #== (-1)
                      #&& pasInt # cpIdxD #== (-1)
                      #&& pasByteStr # cShD #== pconstant ""
                      #&& pasByteStr # cSubD #== pconstant ""
                      #&& pasInt # mSrcD #== (-1)
                      #&& pasInt # mLangD #== (-1)
                      #&& pasByteStr # mLeafD #== pconstant ""
                      #&& 0 #<= inlBmp
                      #&& inlBmp #< pscriptDiscoveryBit # srcCnt
                      #&& 0 #<= redBmp
                      #&& redBmp #< pscriptDiscoveryBit # redCnt
            _ -> \_ -> perror
      )

pstage8PurposeNextDisc ::
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PData
pstage8PurposeNextDisc discD pk pi' sh sub =
  pfieldsN 15 (pconstrFields discD) $ \case
    [pCurD, _, _, _, _, _, _, _, _, _, inlBmpD, redBmpD, redHashD, eCntD, ePeaksD] -> \_ ->
      pconstrOf
        0
        [ pCurD
        , pconstant (PD.I 0)
        , pconstant (PD.I 0)
        , pI pk
        , pI pi'
        , pB sh
        , pB sub
        , pconstant (PD.I (-1))
        , pconstant (PD.I (-1))
        , pconstant (PD.B "")
        , inlBmpD
        , redBmpD
        , redHashD
        , eCntD
        , ePeaksD
        ]
    _ -> \_ -> perror

-- | @script_sources_stage_eight@.
pscriptSourcesStageEight :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageEight = phoistAcyclic $ plam $ \pre witness auxiliary ctrlD ->
  pats [16, 17, 26] (pconstrFields ctrlD) $ \case
    [purpCntD, purpPeaksD, discD] ->
      plet (pasInt # purpCntD) $ \purpCnt ->
        plet (pasInt # pat 0 (pconstrFields discD)) $ \pCur ->
          pif
            (pCur #== purpCnt)
            ( auxiliary #== pconstant (PD.Constr auxNoAuxiliaryWitness [])
                #&& pscriptDiscoverySuccessorIsExact # pre # witness # ctrlD # 11 # (presetScriptDiscoveryCurrentData # discD)
            )
            ( pconstr auxiliary $ \aTag aFs ->
                pguard (aTag #== pconstant auxScriptPurposeScanWitness) $
                  pfieldsN 5 aFs $ \case
                    [pkD, piD, shD, subD, sibsD] -> \_ ->
                      plet (pasInt # pkD) $ \pk ->
                        plet (pasInt # piD) $ \pi' ->
                          plet (pasByteStr # shD) $ \sh ->
                            plet (pasByteStr # subD) $ \sub ->
                              pCur #< purpCnt
                                #&& pverifyMembership # purpCnt # (pasList # purpPeaksD) # pCur # ppurposeLeafHash pk pi' sh sub # (pasList # sibsD)
                                #&& pscriptDiscoverySuccessorIsExact # pre # witness # ctrlD # 9 # pstage8PurposeNextDisc discD pk pi' sh sub
                    _ -> \_ -> perror
            )
    _ -> perror

-- | @verify_script_sources_stage_eight_finish_semantics_v1@.
pverifyScriptSourcesStageEightFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageEightFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  plet (pscriptSourcesStageEightControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [16, 26] (pconstrFields ctrlD) $ \case
        [purpCntD, discD] ->
          pstage8ControlBound pre ctrlD df.dfFrameExact
            #&& pasInt # pat 0 (pconstrFields discD) #== pasInt # purpCntD
            #&& df.dfSuccessor pre witness 11 (presetScriptDiscoveryCurrentData # discD)
        _ -> perror

-- | @verify_script_sources_stage_eight_purpose_semantics_v1@.
pverifyScriptSourcesStageEightPurposeSemanticsV1 ::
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
pverifyScriptSourcesStageEightPurposeSemanticsV1 = phoistAcyclic $ plam $ \pre witness pk pi' sh sub sibs ->
  plet (pscriptSourcesStageEightControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [16, 17, 26] (pconstrFields ctrlD) $ \case
        [purpCntD, purpPeaksD, discD] ->
          plet (pasInt # purpCntD) $ \purpCnt ->
            plet (pasInt # pat 0 (pconstrFields discD)) $ \pCur ->
              plet (ppurposeLeafHash pk pi' sh sub) $ \purposeLeaf ->
                pstage8ControlBound pre ctrlD df.dfFrameExact
                  #&& pCur #< purpCnt
                  #&& 0 #<= pk
                  #&& pk #<= 3
                  #&& 0 #<= pi'
                  #&& plengthBS # sh #== 28
                  #&& pinvert (sub #== pconstant "")
                  #&& pverifyMembership # purpCnt # (pasList # purpPeaksD) # pCur # purposeLeaf # sibs
                  #&& df.dfSuccessor pre witness 9 (pstage8PurposeNextDisc discD pk pi' sh sub)
        _ -> perror
