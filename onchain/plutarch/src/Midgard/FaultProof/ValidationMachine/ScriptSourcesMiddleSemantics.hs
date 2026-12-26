{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Narrow middle-stage predicates over authenticated canonical frames:
ports 100% of
@onchain/aiken/lib/midgard/validation-machine/script-sources-middle-semantics.ak@
(290/290 lines) plus the live stage-5 @output_proof_{begin,finish}@ semantic
verifiers from
@onchain/aiken/lib/midgard/validation-machine/script-sources.ak@ (lines 114–166):

* Stage 2–4 & 6 yield predicates:
  'pstageTwoAdvance', 'pstageThreeReplay', 'pstageThreeFinish',
  'pstageFourBegin', 'pstageFourFinish', 'pstageSixBegin', 'pstageSixAsset',
  'pstageSixFinish';
* Stage 5 @output_proof_{finish,begin}@ semantic verifiers:
  'pverifyScriptSourcesStageFiveFinishSemanticsV1',
  'pverifyScriptSourcesOutputProofBeginSemanticsV1';
* Shared single-pass frame-span helpers for fused multi-item splicing:
  'pitemRangeFromStage8', 'pdropN'.

Optimization notes:

* 'pstageFourBegin', 'pstageFourFinish', 'pstageSixBegin', 'pstageSixAsset',
  and 'pstageSixFinish' unpack only the frame items they actually read instead
  of building a 31-field @ScriptSourcesControlV1@ via @base_control(frame)@
  (eliminating unused @observer_scan@, @receive_scan@, @discovery@, and
  unused frontier decoders).
* 'pstageSixBegin' opens field 5 directly through
  'FieldDoor.popenMachineCertifiedFieldPayloadByCommitment' against
  @verified.body.mintHash@, skipping the 9-field commitment dispatch table and
  @pwalkedFieldView@, and splices items 16..17 and item 26 in one walk from
  @frame.prefix_length@ (keeping @stage_six_begin_policy@ far under Aiken's
  15,046 B).
* 'pstageTwoAdvance', 'pstageFourBegin', 'pstageSixBegin', 'pstageSixAsset',
  and 'pstageSixFinish' compute item byte spans starting at
  @frame.prefix_length@ (skipping items 0..7 already verified by
  'RawFrame.popenFrameV1') and build successors in a single balanced concat.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleSemantics (
  -- * Frame span helpers (reused by output-proof finalize)
  pdropN,
  pitemRangeFromStage8,

  -- * Middle-stage semantic yield predicates (@script-sources-middle-semantics.ak@ 100%)
  pstageTwoAdvance,
  pstageThreeReplay,
  pstageThreeFinish,
  pstageFourBegin,
  pstageFourFinish,
  pstageSixBegin,
  pstageSixAsset,
  pstageSixFinish,

  -- * Stage-5 output-proof begin & finish (@script-sources.ak:114-166@)
  pverifyScriptSourcesStageFiveFinishSemanticsV1,
  pverifyScriptSourcesOutputProofBeginSemanticsV1,
) where

import Midgard.FaultProof.ValidationMachine.FieldDoor (
  MachineFieldDoor (..),
  pmachineFieldItemCommitment,
  pmachineFieldItemCount,
  pmachineFieldItemLength,
  popenMachineCertifiedFieldPayloadByCommitment,
  popenMachineVariableFieldItemByCommitment,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame qualified as RawFrame
import Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleStages (
  pscriptSourcesBeginMintPolicyFromPayload,
  pscriptSourcesFoldMintAssetFromFold,
  pscriptSourcesReplayItemFromFields,
 )
import Midgard.FaultProof.ValidationMachine.Shared (
  emptyResolutionScheduleHash,
  pdefiniteBytes,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (pdecodeFrontierPeaks)
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  pencodeMintFoldControlData,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag)
import Midgard.Lib.Cbor.BoundedItem qualified as BoundedItem
import Midgard.Lib.Cbor.FixedItemLegality (maxSerializedOutputPreimageBytes)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Proof.Control qualified as LopControl
import Midgard.Lib.NativeTx.Codec (pbytesAre)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.Compact.Source (pdecodeTxCompactViewV1)
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (poutputItemLeafHash)
import Midgard.Lib.ValidationMerkle (
  pappendLeaf,
  pencodeFrontier,
  pverifyMembership,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Helpers ---------------------------------------------------------------------

emptyListD :: Term s PData
emptyListD = pconstant (PD.List [])

pemptyReceiveRawData :: Term s PData
pemptyReceiveRawData =
  pconstant (PD.List [PD.I 0, PD.List [], PD.I 0, PD.B "", PD.B "", PD.List []])

catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- | Drop @n@ elements from a @PBuiltinList PData@ (failing if fewer than @n@).
pdropN :: Int -> Term s (PBuiltinList PData) -> (Term s (PBuiltinList PData) -> Term s r) -> Term s r
pdropN 0 xs k = k xs
pdropN n xs k = pnonEmpty xs $ \_ rest -> pdropN (n - 1) rest k

{- | Compute @(start, end)@ byte span for @[firstIdx .. firstIdx + count)@
where @firstIdx >= 8@, walking from @itemsFrom8@ at @acc = prefixLen@ so
items 0..7 already verified by 'RawFrame.popenFrameV1' are never re-measured.
-}
pitemRangeFromStage8 ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Integer ->
  Integer ->
  (Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pitemRangeFromStage8 itemsFrom8 prefixLen firstIdx count k =
  pmatch
    ( ( pfix $ \skip -> plam $ \(remIdx :: Term s PInteger) acc ys ->
          pif
            (remIdx #== 0)
            ( ( pfix $ \spanWalk -> plam $ \(remSpan :: Term s PInteger) spanAcc zs ->
                  pif
                    (remSpan #== 0)
                    (pcon (PPair acc spanAcc))
                    (pcaseList zs (pcon (PPair acc spanAcc)) (\v rest -> spanWalk # (remSpan - 1) # (spanAcc + RawFrame.pencodedItemLengthV1 # v) # rest))
              )
                # pconstant count
                # acc
                # ys
            )
            (pcaseList ys (pcon (PPair acc acc)) (\v rest -> skip # (remIdx - 1) # (acc + RawFrame.pencodedItemLengthV1 # v) # rest))
      )
        # pconstant (firstIdx - 8)
        # prefixLen
        # itemsFrom8
    )
    $ \(PPair start end) -> k start end

-- | Decode raw 12-item CBOR @mint_fold@ @ListData@ into @MintFoldControlV1@ @Constr 0 [...]@.
pmintFoldFromRawData :: Term s (PData :--> PData)
pmintFoldFromRawData = phoistAcyclic $ plam $ \mfD ->
  pfieldsN 12 (pasList # mfD) $ \case
    [polCntD, polCurD, prevPolD, actPolD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \more ->
      pnoMore more $
        pconstrOf
          0
          [ pI (pasInt # polCntD)
          , pI (pasInt # polCurD)
          , pB (pasByteStr # prevPolD)
          , pB (pasByteStr # actPolD)
          , pI (pasInt # iLenD)
          , pB (pasByteStr # iCommD)
          , pI (pasInt # iCurD)
          , pI (pasInt # aRemD)
          , pI (pasInt # paCurD)
          , pB (pasByteStr # prevAD)
          , pI (pasInt # aCntD)
          , plistData # (pdecodeFrontierPeaks # aPeaksD)
          ]
    _ -> \_ -> perror

-- 1. stage_two_advance --------------------------------------------------------

-- | @script_sources_middle_semantics.stage_two_advance@.
pstageTwoAdvance :: Term s (PData :--> PData :--> PBool)
pstageTwoAdvance = phoistAcyclic $ plam $ \preD witnessD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 2) $ \frameD ->
    pats [0, 3] (pconstrFields frameD) $ \case
      [itemsD, prefixLenD] ->
        plet (pasList # itemsD) $ \items ->
          pdropN 4 items $ \from4 ->
            pfieldsN 4 from4 $ \case
              [resInCntD, _sigCntD, _sigCommD, resPeaksD] -> \from8 ->
                pfieldsN 20 from8 $ \case
                  [ _stageD, _srcCntD, _srcPeaksD, _redCntD, _redPeaksD, replayCurD, replayRemD, spendIdxD, purpCntD, purpPeaksD, _f18, _f19, _f20, _f21, _f22, _f23, _f24, _f25, _f26, resSchedD ] -> \_ ->
                    plet (pasByteStr # resSchedD) $ \resSched ->
                      0 #< pasInt # resInCntD
                        #&& pasInt # replayCurD #== 0
                        #&& resPeaksD #== emptyListD
                        #&& pasByteStr # replayRemD #== pconstant emptyResolutionScheduleHash
                        #&& pasInt # spendIdxD #== 0
                        #&& pasInt # purpCntD #== 0
                        #&& purpPeaksD #== emptyListD
                        #&& pinvert (resSched #== pconstant emptyResolutionScheduleHash)
                        #&& ( plet (pasInt # prefixLenD) $ \prefLen ->
                                pitemRangeFromStage8 from8 prefLen 14 1 $ \s14 e14 ->
                                  plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                    plet (plengthBS # workCbor) $ \totalLen ->
                                      pguard (e14 #<= totalLen #&& pbytesAre workCbor prefLen "\x02") $
                                        plet
                                          ( catBS
                                              [ psliceBS # 0 # prefLen # workCbor
                                              , pconstant "\x03"
                                              , psliceBS # (prefLen + 1) # (s14 - prefLen - 1) # workCbor
                                              , pdefiniteBytes # resSched
                                              , psliceBS # e14 # (totalLen - e14) # workCbor
                                              ]
                                          )
                                          $ \nextCbor ->
                                            RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                            )
                  _ -> \_ -> perror
              _ -> \_ -> perror
      _ -> perror

-- 2. stage_three_replay -------------------------------------------------------

-- | @script_sources_middle_semantics.stage_three_replay@.
pstageThreeReplay ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pstageThreeReplay = phoistAcyclic $ plam $ \preD witnessD srcKind itemIdx key nextSched val proof ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 3) $ \frameD ->
    pats [0, 3] (pconstrFields frameD) $ \case
      [itemsD, prefixLenD] ->
        pdropN 7 (pasList # itemsD) $ \from7 ->
          pnonEmpty from7 $ \resPeaksRawD from8 ->
            pfieldsN 10 from8 $ \case
              [_stageD, srcCntD, srcPeaksRawD, redCntD, redPeaksRawD, replayCurD, replayRemD, spendIdxD, purpCntD, purpPeaksRawD] -> \from18 ->
                pguard (plengthBS # (pasByteStr # pat 9 from18) #== 32) $
                  plet (pasByteStr # replayRemD) $ \replayRem ->
                    pinvert (replayRem #== pconstant emptyResolutionScheduleHash)
                      #&& ( plet (pasInt # replayCurD) $ \replayCur ->
                              pscriptSourcesReplayItemFromFields
                                (pasByteStr # pat 6 (pconstrFields preD))
                                (pdecodeFrontierPeaks # resPeaksRawD)
                                (pasInt # srcCntD)
                                (pdecodeFrontierPeaks # srcPeaksRawD)
                                replayCur
                                replayRem
                                (pasInt # spendIdxD)
                                (pasInt # purpCntD)
                                (pdecodeFrontierPeaks # purpPeaksRawD)
                                srcKind
                                itemIdx
                                key
                                nextSched
                                val
                                proof
                                $ \nextResPeaks nextSrcCnt nextSrcPeaks nextSpendIdx nextPurpCnt nextPurpPeaks ->
                                  plet (pasInt # prefixLenD) $ \prefLen ->
                                    plet (prefLen - RawFrame.pencodedItemLengthV1 # resPeaksRawD) $ \s7 ->
                                      plet (prefLen + 1) $ \s9 ->
                                        plet (s9 + RawFrame.pencodedItemLengthV1 # srcCntD + RawFrame.pencodedItemLengthV1 # srcPeaksRawD) $ \e11 ->
                                          plet (e11 + RawFrame.pencodedItemLengthV1 # redCntD + RawFrame.pencodedItemLengthV1 # redPeaksRawD) $ \s13 ->
                                            plet
                                              ( s13
                                                  + RawFrame.pencodedItemLengthV1 # replayCurD
                                                  + RawFrame.pencodedItemLengthV1 # replayRemD
                                                  + RawFrame.pencodedItemLengthV1 # spendIdxD
                                                  + RawFrame.pencodedItemLengthV1 # purpCntD
                                                  + RawFrame.pencodedItemLengthV1 # purpPeaksRawD
                                              )
                                              $ \e18 ->
                                                plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                                  plet (plengthBS # workCbor) $ \totalLen ->
                                                    pguard (0 #<= s7 #&& e18 #<= totalLen #&& pbytesAre workCbor prefLen "\x03") $
                                                      plet
                                                        ( catBS
                                                            [ psliceBS # 0 # s7 # workCbor
                                                            , pencodeFrontier # nextResPeaks
                                                            , pconstant "\x03"
                                                            , pserialiseData # pI nextSrcCnt
                                                            , pencodeFrontier # nextSrcPeaks
                                                            , psliceBS # e11 # (s13 - e11) # workCbor
                                                            , pserialiseData # pI (replayCur + 1)
                                                            , pdefiniteBytes # nextSched
                                                            , pserialiseData # pI nextSpendIdx
                                                            , pserialiseData # pI nextPurpCnt
                                                            , pencodeFrontier # nextPurpPeaks
                                                            , psliceBS # e18 # (totalLen - e18) # workCbor
                                                            ]
                                                        )
                                                        $ \nextCbor ->
                                                          RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                          )
              _ -> \_ -> perror
      _ -> perror

-- 3. stage_three_finish -------------------------------------------------------

-- | @script_sources_middle_semantics.stage_three_finish@.
pstageThreeFinish :: Term s (PData :--> PData :--> PBool)
pstageThreeFinish = phoistAcyclic $ plam $ \preD witnessD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 3) $ \frameD ->
    pats [0, 3] (pconstrFields frameD) $ \case
      [itemsD, stageOffD] ->
        pasByteStr # pat 14 (pasList # itemsD) #== pconstant emptyResolutionScheduleHash
          #&& RawFrame.psuccessorIsExactV1
            # preD
            # witnessD
            # ( RawFrame.pspliceV1
                  # (pasByteStr # pat 0 (pconstrFields witnessD))
                  # (pasInt # stageOffD)
                  # pconstant "\x03"
                  # pconstant "\x04"
              )
      _ -> perror

-- 4. stage_four_begin ---------------------------------------------------------

-- | @script_sources_middle_semantics.stage_four_begin@.
pstageFourBegin ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pstageFourBegin door grammarPolicy route carriage preD witnessD =
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 4) $ \frameD ->
    pats [0, 3, 4] (pconstrFields frameD) $ \case
      [itemsD, prefixLenD, compactCborD] ->
        pdropN 8 (pasList # itemsD) $ \from8 ->
          pdropN 10 from8 $ \from18 ->
            pfieldsN 10 from18 $ \case
              [outCurD, outCntD, outPeaksD, outTotD, recvScanD, _f23, _f24, _f25, _f26, resSchedD] -> \_ ->
                pguard (plengthBS # (pasByteStr # resSchedD) #== 32) $
                  pats [2, 5] (pconstrFields preD) $ \case
                    [txIdD, srcKindD] ->
                      plet (pasByteStr # txIdD) $ \txId ->
                        pdecodeTxCompactViewV1 (pconstrTag srcKindD) (pasByteStr # compactCborD) $ \view ->
                            plet view.body.outputsHash $ \outComm ->
                              plet (pasInt # outCntD) $ \outCnt ->
                                plet (pasInt # outTotD) $ \outTot ->
                                  pif
                                    (outComm #== pconstant emptyFieldCommitment #|| (0 #< outTot #&& outCnt #== outTot))
                                    (pconstant False)
                                    $ popenMachineVariableFieldItemByCommitment door grammarPolicy route txId outComm 2 outCnt carriage
                                    $ \item ->
                                      plet (pmachineFieldItemCount item) $ \itemCnt ->
                                        plet (pmachineFieldItemLength item) $ \itemLen ->
                                          plet (pif (outTot #== 0) itemCnt outTot) $ \activeTotal ->
                                            pasInt # outCurD #== 0
                                              #&& recvScanD #== pemptyReceiveRawData
                                              #&& 0 #< activeTotal
                                              #&& activeTotal #<= pconstant maxTxSizeDerivedCollectionItemCount
                                              #&& itemCnt #== activeTotal
                                              #&& itemLen #<= pconstant maxSerializedOutputPreimageBytes
                                              #&& ( plet (pappendLeaf # outCnt # (pdecodeFrontierPeaks # outPeaksD) # poutputItemLeafHash outCnt itemLen (pmachineFieldItemCommitment item)) $ \nextPeaks ->
                                                      pitemRangeFromStage8 from8 (pasInt # prefixLenD) 19 3 $ \s19 e22 ->
                                                        plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                                          plet (plengthBS # workCbor) $ \totalLen ->
                                                            pguard (e22 #<= totalLen) $
                                                              plet
                                                                ( catBS
                                                                    [ psliceBS # 0 # s19 # workCbor
                                                                    , pserialiseData # pI (outCnt + 1)
                                                                    , pencodeFrontier # nextPeaks
                                                                    , pserialiseData # pI activeTotal
                                                                    , psliceBS # e22 # (totalLen - e22) # workCbor
                                                                    ]
                                                                )
                                                                $ \nextCbor ->
                                                                  RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                                                  )
                    _ -> perror
              _ -> \_ -> perror
      _ -> perror

-- 5. stage_four_finish --------------------------------------------------------

-- | @script_sources_middle_semantics.stage_four_finish@.
pstageFourFinish :: Term s (PData :--> PData :--> PBool)
pstageFourFinish = phoistAcyclic $ plam $ \preD witnessD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 4) $ \frameD ->
    pats [0, 3, 4] (pconstrFields frameD) $ \case
      [itemsD, stageOffD, compactCborD] ->
        pdropN 18 (pasList # itemsD) $ \from18 ->
          pfieldsN 10 from18 $ \case
            [outCurD, outCntD, outPeaksD, outTotD, recvScanD, _f23, _f24, _f25, _f26, resSchedD] -> \_ ->
              pguard (plengthBS # (pasByteStr # resSchedD) #== 32) $
                pdecodeTxCompactViewV1 (pconstrTag (pat 5 (pconstrFields preD))) (pasByteStr # compactCborD) $ \view ->
                  plet (pasInt # outCurD) $ \outCur ->
                    plet (pasInt # outCntD) $ \outCnt ->
                      plet (pasInt # outTotD) $ \outTot ->
                        let scanDone =
                              pif
                                (view.body.outputsHash #== pconstant emptyFieldCommitment)
                                (outCur #== 0 #&& outCnt #== 0 #&& outTot #== 0 #&& outPeaksD #== emptyListD)
                                (0 #< outTot #&& outCnt #== outTot)
                         in scanDone
                              #&& outCur #== 0
                              #&& recvScanD #== pemptyReceiveRawData
                              #&& RawFrame.psuccessorIsExactV1
                                # preD
                                # witnessD
                                # ( RawFrame.pspliceV1
                                      # (pasByteStr # pat 0 (pconstrFields witnessD))
                                      # (pasInt # stageOffD)
                                      # pconstant "\x04"
                                      # pconstant "\x05"
                                  )
            _ -> \_ -> perror
      _ -> perror

-- 6. stage_six_begin ----------------------------------------------------------

-- | @script_sources_middle_semantics.stage_six_begin@.
pstageSixBegin ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pstageSixBegin door grammarPolicy route fieldIdx itemIdxTerm carriage preD witnessD =
  plet itemIdxTerm $ \itemIdx ->
    plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 6) $ \frameD ->
      pats [0, 3, 4] (pconstrFields frameD) $ \case
        [itemsD, prefixLenD, compactCborD] ->
          pdropN 8 (pasList # itemsD) $ \from8 ->
            pdropN 8 from8 $ \from16 ->
              pfieldsN 12 from16 $ \case
                [purpCntD, purpPeaksD, _f18, _f19, _f20, _f21, _f22, _f23, _f24, _f25, mintFoldRawD, resSchedD] -> \_ ->
                  pguard (plengthBS # (pasByteStr # resSchedD) #== 32) $
                    pats [2, 5] (pconstrFields preD) $ \case
                      [txIdD, srcKindD] ->
                        plet (pasByteStr # txIdD) $ \txId ->
                          pdecodeTxCompactViewV1 (pconstrTag srcKindD) (pasByteStr # compactCborD) $ \view ->
                              pconstr route $ \rTag rFs ->
                                pguard (rTag #== 1) $
                                  pnonEmpty rFs $ \certRefIdxD _ ->
                                    popenMachineCertifiedFieldPayloadByCommitment
                                      door
                                      grammarPolicy
                                      (pasInt # certRefIdxD)
                                      txId
                                      view.body.mintHash
                                      5
                                      itemIdx
                                      carriage
                                      $ \polItemCnt itemBytes ->
                                        plet (pmintFoldFromRawData # mintFoldRawD) $ \mintFoldD ->
                                          pscriptSourcesBeginMintPolicyFromPayload
                                            preD
                                            witnessD
                                            (pasInt # purpCntD)
                                            (pdecodeFrontierPeaks # purpPeaksD)
                                            mintFoldD
                                            polItemCnt
                                            (plengthBS # itemBytes)
                                            (psliceBS # 0 # pconstant BoundedItem.chunkBytes # itemBytes)
                                            (BoundedItem.pfromBytes # 5 # itemIdx # itemBytes)
                                            fieldIdx
                                            itemIdx
                                            $ \nextPurpCnt nextPurpPeaks nextFoldD ->
                                              plet (pasInt # prefixLenD) $ \prefLen ->
                                                pitemRangeFromStage8 from8 prefLen 16 2 $ \s16 e18 ->
                                                  -- Measure item 26 span directly from from16 starting at s16 (skipping 10 items: 16..25)
                                                  pmatch
                                                    ( ( pfix $ \skip -> plam $ \(remIdx :: Term s PInteger) acc ys ->
                                                          pif
                                                            (remIdx #== 0)
                                                            ( pcaseList
                                                                ys
                                                                (pcon (PPair acc acc))
                                                                (\v _ -> pcon (PPair acc (acc + RawFrame.pencodedItemLengthV1 # v)))
                                                            )
                                                            (pcaseList ys (pcon (PPair acc acc)) (\v rest -> skip # (remIdx - 1) # (acc + RawFrame.pencodedItemLengthV1 # v) # rest))
                                                      )
                                                        # 10
                                                        # s16
                                                        # from16
                                                    )
                                                    $ \(PPair s26 e27) ->
                                                        plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                                          plet (plengthBS # workCbor) $ \totalLen ->
                                                            pguard (e27 #<= totalLen) $
                                                              plet
                                                                ( catBS
                                                                    [ psliceBS # 0 # s16 # workCbor
                                                                    , pserialiseData # pI nextPurpCnt
                                                                    , pencodeFrontier # nextPurpPeaks
                                                                    , psliceBS # e18 # (s26 - e18) # workCbor
                                                                    , pencodeMintFoldControlData # nextFoldD
                                                                    , psliceBS # e27 # (totalLen - e27) # workCbor
                                                                    ]
                                                                )
                                                                $ \nextCbor ->
                                                                  RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                      _ -> perror
                _ -> \_ -> perror
        _ -> perror

-- 7. stage_six_asset ----------------------------------------------------------

-- | @script_sources_middle_semantics.stage_six_asset@.
pstageSixAsset :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pstageSixAsset = phoistAcyclic $ plam $ \preD witnessD chunkProofD nextChunkProofD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 6) $ \frameD ->
    pats [0, 3] (pconstrFields frameD) $ \case
      [itemsD, prefixLenD] ->
        pdropN 8 (pasList # itemsD) $ \from8 ->
          pdropN 18 from8 $ \from26 ->
            pfieldsN 2 from26 $ \case
              [mintFoldRawD, resSchedD] -> \_ ->
                pguard (plengthBS # (pasByteStr # resSchedD) #== 32) $
                  plet (pmintFoldFromRawData # mintFoldRawD) $ \mintFoldD ->
                    pscriptSourcesFoldMintAssetFromFold mintFoldD chunkProofD nextChunkProofD $ \nextFoldD ->
                      pitemRangeFromStage8 from8 (pasInt # prefixLenD) 26 1 $ \s26 e27 ->
                              plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                plet (plengthBS # workCbor) $ \totalLen ->
                                  pguard (e27 #<= totalLen) $
                                    plet
                                      ( catBS
                                          [ psliceBS # 0 # s26 # workCbor
                                          , pencodeMintFoldControlData # nextFoldD
                                          , psliceBS # e27 # (totalLen - e27) # workCbor
                                          ]
                                      )
                                      $ \nextCbor ->
                                        RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
              _ -> \_ -> perror
      _ -> perror

-- 8. stage_six_finish ---------------------------------------------------------

-- | @script_sources_middle_semantics.stage_six_finish@.
pstageSixFinish :: Term s (PData :--> PData :--> PBool)
pstageSixFinish = phoistAcyclic $ plam $ \preD witnessD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 6) $ \frameD ->
    pats [0, 3, 4] (pconstrFields frameD) $ \case
      [itemsD, prefixLenD, compactCborD] ->
        pdropN 8 (pasList # itemsD) $ \from8 ->
          pdropN 18 from8 $ \from26 ->
            pfieldsN 2 from26 $ \case
              [mintFoldRawD, resSchedD] -> \_ ->
                pguard (plengthBS # (pasByteStr # resSchedD) #== 32) $
                  plet (pmintFoldFromRawData # mintFoldRawD) $ \foldD ->
                    pfieldsN 12 (pconstrFields foldD) $ \case
                      [polCntD, polCurD, prevPolD, actPolD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \_ ->
                        pdecodeTxCompactViewV1 (pconstrTag (pat 5 (pconstrFields preD))) (pasByteStr # compactCborD) $ \view ->
                          plet (pasInt # polCntD) $ \polCnt ->
                            plet (polCnt #== -1 #&& view.body.mintHash #== pconstant emptyFieldCommitment) $ \isEmptyMint ->
                              ( isEmptyMint
                                  #|| (0 #<= polCnt #&& pasInt # polCurD #== polCnt #&& pasByteStr # actPolD #== pconstant "")
                              )
                                #&& ( plet
                                        ( pif
                                            isEmptyMint
                                            (pconstrOf 0 [pconstant (PD.I 0), polCurD, prevPolD, actPolD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD])
                                            foldD
                                        )
                                        $ \nextFoldD ->
                                          plet (pasInt # prefixLenD) $ \prefLen ->
                                            pitemRangeFromStage8 from8 prefLen 18 1 $ \s18 e19 ->
                                              pdropN 10 from8 $ \from18 ->
                                                pmatch
                                                  ( ( pfix $ \skip -> plam $ \(remIdx :: Term s PInteger) acc ys ->
                                                        pif
                                                          (remIdx #== 0)
                                                          ( pcaseList
                                                              ys
                                                              (pcon (PPair acc acc))
                                                              (\v _ -> pcon (PPair acc (acc + RawFrame.pencodedItemLengthV1 # v)))
                                                          )
                                                          (pcaseList ys (pcon (PPair acc acc)) (\v rest -> skip # (remIdx - 1) # (acc + RawFrame.pencodedItemLengthV1 # v) # rest))
                                                    )
                                                      # 8
                                                      # s18
                                                      # from18
                                                  )
                                                  $ \(PPair s26 e27) ->
                                                    plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                                      plet (plengthBS # workCbor) $ \totalLen ->
                                                        pguard (e27 #<= totalLen #&& pbytesAre workCbor prefLen "\x06") $
                                                          plet
                                                            ( catBS
                                                                [ psliceBS # 0 # prefLen # workCbor
                                                                , pconstant "\x07"
                                                                , psliceBS # (prefLen + 1) # (s18 - prefLen - 1) # workCbor
                                                                , pconstant "\x00"
                                                                , psliceBS # e19 # (s26 - e19) # workCbor
                                                                , pencodeMintFoldControlData # nextFoldD
                                                                , psliceBS # e27 # (totalLen - e27) # workCbor
                                                                ]
                                                            )
                                                            $ \nextCbor ->
                                                              RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                                    )
                      _ -> \_ -> perror
              _ -> \_ -> perror
      _ -> perror

-- Stage-5 output_proof_{finish,begin} (@script-sources.ak:114-166@) -----------

-- | @script_sources.verify_script_sources_stage_five_finish_semantics_v1@.
pverifyScriptSourcesStageFiveFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageFiveFinishSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 5) $ \frameD ->
    pats [0, 3] (pconstrFields frameD) $ \case
      [itemsD, stageOffD] ->
        pdropN 18 (pasList # itemsD) $ \from18 ->
          pfieldsN 2 from18 $ \case
            [outCurD, outCntD] -> \_ ->
              pasInt # outCurD #== pasInt # outCntD
                #&& RawFrame.psuccessorIsExactV1
                  # preD
                  # witnessD
                  # ( RawFrame.pspliceV1
                        # (pasByteStr # pat 0 (pconstrFields witnessD))
                        # (pasInt # stageOffD)
                        # pconstant "\x05"
                        # pconstant "\x06"
                    )
            _ -> \_ -> perror
      _ -> perror

-- | @script_sources.verify_script_sources_output_proof_begin_semantics_v1@.
pverifyScriptSourcesOutputProofBeginSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyScriptSourcesOutputProofBeginSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD outIdx totLen itemComm sibs ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 5) $ \frameD ->
    pdropN 18 (pasList # pat 0 (pconstrFields frameD)) $ \from18 ->
      pfieldsN 3 from18 $ \case
        [outCurD, outCntD, outPeaksD] -> \_ ->
          plet (pasInt # outCntD) $ \outCnt ->
            outIdx #== pasInt # outCurD
              #&& outIdx #< outCnt
              #&& pverifyMembership
                # outCnt
                # (pdecodeFrontierPeaks # outPeaksD)
                # outIdx
                # poutputItemLeafHash outIdx totLen itemComm
                # sibs
              #&& RawFrame.psuccessorIsExactV1
                # preD
                # witnessD
                # ( RawFrame.pappendExtensionV1
                      # (pasByteStr # pat 0 (pconstrFields witnessD))
                      # (LopControl.pencodeInitialControl # outIdx # totLen # itemComm)
                  )
        _ -> \_ -> perror
