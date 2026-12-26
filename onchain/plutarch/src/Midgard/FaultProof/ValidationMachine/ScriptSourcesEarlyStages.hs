{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-machine @ScriptSources@ early stages (stages 0, 1, and 2):
ports 100% of
@onchain/aiken/lib/midgard/validation-machine/script-sources-early-stages.ak@
(1,235/1,235 lines), including all downstream helpers imported by
@script-sources-middle-stages.ak@, @script-sources-late-stages.ak@, and
@script-sources.ak@:

* Successor & prefix helpers:
  'pscriptSourcesStageZeroPrefixBeforeStage',
  'pscriptSourcesStageZeroSuccessorWorkIsExact',
  'pscriptSourcesControlSuccessorIsExact';
* Inline source block reader:
  'pinlineSourceHashBlockV1';
* Split semantic verifiers for the 7 real blueprint validators:
  'pverifyScriptSourcesStageZeroBeginSemanticsV1',
  'pverifyScriptSourcesStageZeroFinishSemanticsV1',
  'pverifyScriptSourcesStageZeroHashBlockSemanticsV1',
  'pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1',
  'pverifyScriptSourcesStageZeroHashTerminalSemanticsV1',
  'pverifyScriptSourcesStageOneFinishRawSemanticsV1',
  'pverifyScriptSourcesStageOneBeginRawSemantics';
* Monolithic stage verifiers (for @script-sources.ak@):
  'pscriptSourcesStageZero',
  'pscriptSourcesStageOne',
  'pscriptSourcesStageTwo'.

Optimization notes:

* 'pverifyScriptSourcesStageZeroFinishSemanticsV1',
  'pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1', and
  'pverifyScriptSourcesStageZeroHashTerminalSemanticsV1' unpack the 28/29-item
  CBOR list directly without allocating a 31-field @ScriptSourcesControlV1@
  record or linking @pmintFoldFromData@ / @pscriptDiscoveryFromCbor@, compare
  the empty raw @receive_scan@, @observer_scan@, and @mint_fold@ CBOR lists
  directly against compile-time @Data@ constants, decode @pending_source_cbor@
  once instead of twice, and reuse @pdefiniteBytes # pendingCbor@ across the
  canonical-tail check and successor splice.
* 'pinlineSourceHashBlockV1' slices up to 128 bytes across chunk boundaries
  directly (@slice chunk <> slice nextChunk@) instead of concatenating two
  4,095-byte chunks.
* 'pverifyScriptSourcesStageZeroBeginSemanticsV1' unpacks @frame.items@ in one
  @pfieldsN 28@ pass instead of 15 repeated list traversals, shares the
  compile-time constant @0x00 || empty_observer_scan || empty_mint_fold@ tail,
  and fuses the suffix splice with the 28->29 header update and extension append.
* 'pverifyScriptSourcesStageOneBeginRawSemantics' computes item 24's byte span
  from @frame.prefix_length@ (skipping items 0..7 already verified by
  'RawFrame.popenFrameV1') and builds the 29-item successor in one splice +
  concatenation with the fixed @0x58 0x20@ head of the 32-byte @pending_hash@.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  -- * Rejection reason & auxiliary witness tags
  reasonWitnessScriptHeaderMalformed,
  reasonRedeemerMalformed,
  auxNoAuxiliaryWitness,
  auxTransactionFieldChunkWitness,
  auxRedeemerItemStepWitness,
  auxTransactionRedeemerItemBeginWitness,
  auxScriptSourceHashBlockWitness,

  -- * Downstream exports (@middle@, @late@)
  pscriptSourcesStageZeroPrefixBeforeStage,
  pscriptSourcesStageZeroSuccessorWorkIsExact,
  pscriptSourcesControlSuccessorIsExact,
  pinlineSourceHashBlockV1,

  -- * Split stage-0 semantic verifiers
  pverifyScriptSourcesStageZeroFinishSemanticsV1,
  pverifyScriptSourcesStageZeroBeginSemanticsV1,
  pverifyScriptSourcesStageZeroHashBlockSemanticsV1,
  pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1,
  pverifyScriptSourcesStageZeroHashTerminalSemanticsV1,

  -- * Split stage-1 semantic verifiers
  pverifyScriptSourcesStageOneFinishRawSemanticsV1,
  pverifyScriptSourcesStageOneBeginRawSemantics,

  -- * Monolithic stage verifiers (@script-sources.ak@)
  pscriptSourcesStageZero,
  pscriptSourcesStageOne,
  pscriptSourcesStageTwo,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.FieldDoor (
  MachineFieldDoor (..),
  pmachineFieldItemChunk,
  pmachineFieldItemCommitment,
  pmachineFieldItemCount,
  pmachineFieldItemLength,
  popenMachineCertifiedFieldPayloadByCommitment,
  popenMachineFieldItemByCommitment,
  popenMachineVariableFieldItemByCommitment,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame qualified as RawFrame
import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem qualified as RedeemerItem
import Midgard.FaultProof.ValidationMachine.Shared (
  emptyResolutionScheduleHash,
  pdefiniteBytes,
  prejectedSuccessorIsExact,
 )
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxAggregateFieldPreimageBytes,
  maxTxSizeDerivedCollectionItemCount,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (pdecodeFrontierPeaks)
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  pemptyReceivePurposeScanControlData,
  pencodeInlineSourceHashControlV1Data,
  pexactScriptSourcesControl,
  pinlineSourceHashControlFromCbor,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashValidationContext,
 )
import Midgard.Lib.Blake2bTrace qualified as Blake2b
import Midgard.Lib.Cbor.BoundedItem qualified as BoundedItem
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.NativeScript.Scan (
  PVersionedScriptHeaderV1 (..),
  pversionedScriptHeaderV1,
 )
import Midgard.Lib.NativeTx.Codec (pbytesAre, pcborHead)
import Midgard.Lib.NativeTx.Compact (
  NativeTxWitnessSetCompact (..),
  pdecodeNativeTxWitnessSetCompact,
 )
import Midgard.Lib.NativeTx.Compact.Source (
  ptxProofCommitmentV1,
  pverifyTxProofSourceV1,
 )
import Midgard.Lib.NativeTx.FieldAccess.Doors (emptyFieldCommitment)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (pinlineSourceLeafHash, predeemerItemLeafHash)
import Midgard.Lib.ValidationMerkle (
  pappendLeaf,
  pencodeFrontier,
  pfrontierIsWellFormed,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -------------------------------------------------------------------

reasonWitnessScriptHeaderMalformed, reasonRedeemerMalformed :: Integer
reasonWitnessScriptHeaderMalformed = 9
reasonRedeemerMalformed = 24

auxNoAuxiliaryWitness
  , auxTransactionFieldChunkWitness
  , auxRedeemerItemStepWitness
  , auxTransactionRedeemerItemBeginWitness
  , auxScriptSourceHashBlockWitness ::
    Integer
auxNoAuxiliaryWitness = 0
auxTransactionFieldChunkWitness = 1
auxRedeemerItemStepWitness = 18
auxTransactionRedeemerItemBeginWitness = 27
auxScriptSourceHashBlockWitness = 32

-- | Compile-time decoded CBOR @Data@ of @empty_receive_purpose_scan_control()@.
pemptyReceiveRawData :: Term s PData
pemptyReceiveRawData =
  pconstant (PD.List [PD.I 0, PD.List [], PD.I 0, PD.B "", PD.B "", PD.List []])

-- | Compile-time decoded CBOR @Data@ of @empty_observer_purpose_scan_control()@.
pemptyObserverRawData :: Term s PData
pemptyObserverRawData =
  pconstant (PD.List [PD.I 0, PD.B "", PD.I 0])

-- | Compile-time decoded CBOR @Data@ of @empty_mint_fold_control()@.
pemptyMintFoldRawData :: Term s PData
pemptyMintFoldRawData =
  pconstant
    ( PD.List
        [ PD.I (-1)
        , PD.I 0
        , PD.B ""
        , PD.B ""
        , PD.I 0
        , PD.B ""
        , PD.I 0
        , PD.I 0
        , PD.I 0
        , PD.B ""
        , PD.I 0
        , PD.List []
        ]
    )

-- | Compile-time @0x00 || empty_observer_scan_cbor || empty_mint_fold_cbor@.
stageZeroFixedTailCbor :: ByteString
stageZeroFixedTailCbor =
  "\x00" <> RawFrame.emptyObserverScanCbor <> RawFrame.emptyMintFoldCbor

emptyListD :: Term s PData
emptyListD = pconstant (PD.List [])

noneD :: Term s PData
noneD = pconstant (PD.Constr 1 [])

noAuxD :: Term s PData
noAuxD = pconstant (PD.Constr auxNoAuxiliaryWitness [])

-- | Balanced concatenation of byte-string chunks.
catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- | Drop @n@ elements from a @PBuiltinList PData@ (failing if fewer than @n@).
pdropN :: Int -> Term s (PBuiltinList PData) -> (Term s (PBuiltinList PData) -> Term s r) -> Term s r
pdropN 0 xs k = k xs
pdropN n xs k = pnonEmpty xs $ \_ rest -> pdropN (n - 1) rest k

-- | Encode an already-validated @InlineSourceHashControlV1@ with a new @PBlake2bControl@.
pencodeInlineHashWithNextHc ::
  Term s PData ->
  Term s Blake2b.PBlake2bControl ->
  Term s PByteString
pencodeInlineHashWithNextHc pendingD nextHc =
  pfieldsN 8 (pconstrFields pendingD) $ \case
    [_vD, srcIdxD, inlCntD, langD, payOffD, payLenD, itemLenD, itemCommD] -> \_ ->
      catBS
        [ pconstant "\x89\x01"
            <> pserialiseData # srcIdxD
            <> pserialiseData # inlCntD
            <> pserialiseData # langD
        , pserialiseData # payOffD
            <> pserialiseData # payLenD
            <> pserialiseData # itemLenD
        , pconstant "\x58\x20" <> pasByteStr # itemCommD
        , pdefiniteBytes # (Blake2b.pencodeCheckedControl # nextHc)
        ]
    _ -> \_ -> perror

-- Downstream exports (@middle@, @late@) ---------------------------------------

-- | @script_sources_early_stages.script_sources_stage_zero_prefix_before_stage@.
pscriptSourcesStageZeroPrefixBeforeStage :: Term s (PData :--> PInteger :--> PByteString)
pscriptSourcesStageZeroPrefixBeforeStage = phoistAcyclic $ plam $ \ctrlD itemCount ->
  pfieldsN 8 (pconstrFields ctrlD) $ \case
    [compactD, wsD, lengthsD, ctxD, resInCntD, sigCntD, sigCommD, resPeaksD] -> \_ ->
      catBS
        [ pcborHead # 128 # itemCount
        , pdefiniteBytes # (pasByteStr # compactD)
        , pdefiniteBytes # (pasByteStr # wsD)
        , pdefiniteBytes # (pasByteStr # lengthsD)
        , pdefiniteBytes # (pasByteStr # ctxD)
        , pserialiseData # resInCntD <> pserialiseData # sigCntD
        , pdefiniteBytes # (pasByteStr # sigCommD)
        , pencodeFrontier # (pasList # resPeaksD)
        ]
    _ -> \_ -> perror

-- | @script_sources_early_stages.script_sources_stage_zero_successor_work_is_exact@.
pscriptSourcesStageZeroSuccessorWorkIsExact :: Term s (PData :--> PData :--> PByteString :--> PBool)
pscriptSourcesStageZeroSuccessorWorkIsExact = RawFrame.psuccessorIsExactV1

-- | @script_sources_early_stages.script_sources_control_successor_is_exact@.
pscriptSourcesControlSuccessorIsExact :: Term s (PData :--> PData :--> PData :--> PBool)
pscriptSourcesControlSuccessorIsExact = phoistAcyclic $ plam $ \preD witnessD nextCtrlD ->
  pscriptSourcesStageZeroSuccessorWorkIsExact # preD # witnessD # (pexactScriptSourcesControl # nextCtrlD)

-- Inline source hash block reader (@lines 301-391@) ---------------------------

-- | @script_sources_early_stages.inline_source_hash_block_v1@.
pinlineSourceHashBlockV1 :: Term s (PData :--> PData :--> PData :--> PMaybe PByteString)
pinlineSourceHashBlockV1 = phoistAcyclic $ plam $ \pendingD chunkProofD nextChunkProofD ->
  pfieldsN 9 (pconstrFields pendingD) $ \case
    [_vD, srcIdxD, _inlCntD, langD, payOffD, payLenD, itemLenD, itemCommD, hcD] -> \_ ->
      pats [1, 2, 3] (pconstrFields hcD) $ \case
        [hcStageD, hcCurD, hcTotD] ->
          pif
            (pasInt # hcStageD #/= pconstant Blake2b.stageReady)
            (pcon PNothing)
            $ plet (pasInt # hcCurD)
            $ \cursor ->
              plet (pasInt # hcTotD) $ \totalLen ->
                plet (totalLen - cursor) $ \remaining ->
                  plet (pif (remaining #< pconstant Blake2b.blockBytes) remaining (pconstant Blake2b.blockBytes)) $ \blockLen ->
                    plet (cursor #== 0) $ \atStart ->
                      plet (pif atStart (blockLen - 1) blockLen) $ \contentLen ->
                        plet (pasInt # payOffD) $ \payOff ->
                          plet (pif atStart payOff (payOff + cursor - 1)) $ \itemCursor ->
                            plet (pif (contentLen #== 0) 0 (pdiv # itemCursor # pconstant BoundedItem.chunkBytes)) $ \expChunkIdx ->
                              plet (pif (contentLen #== 0) payOff (itemCursor - expChunkIdx * pconstant BoundedItem.chunkBytes)) $ \offset ->
                                plet (pasInt # srcIdxD) $ \srcIdx ->
                                  plet (pasInt # itemLenD) $ \itemLen ->
                                    plet (pasByteStr # itemCommD) $ \itemComm ->
                                      pats [1, 2, 3, 4, 5] (pconstrFields chunkProofD) $ \case
                                        [cpFieldD, cpItemD, cpTotD, cpIdxD, cpChunkD] ->
                                          plet (pasByteStr # cpChunkD) $ \chunk ->
                                            plet (plengthBS # chunk) $ \chunkLen ->
                                              pif
                                                ( totalLen #== pasInt # payLenD + 1
                                                    #&& pasInt # cpFieldD #== 6
                                                    #&& pasInt # cpItemD #== srcIdx
                                                    #&& pasInt # cpTotD #== itemLen
                                                    #&& pasInt # cpIdxD #== expChunkIdx
                                                    #&& BoundedItem.pverifyChunk # itemComm # chunkProofD
                                                    #&& 0 #<= offset
                                                    #&& offset #<= chunkLen
                                                )
                                                ( plet (chunkLen - offset) $ \available ->
                                                    pif
                                                      (available #< contentLen)
                                                      ( pconstr nextChunkProofD $ \nTag nFs ->
                                                          pif
                                                            (nTag #== 0)
                                                            ( plet (pat 0 nFs) $ \nextProofD ->
                                                                pats [1, 2, 3, 4, 5] (pconstrFields nextProofD) $ \case
                                                                  [npFieldD, npItemD, npTotD, npIdxD, npChunkD] ->
                                                                    pif
                                                                      ( pasInt # npFieldD #== 6
                                                                          #&& pasInt # npItemD #== srcIdx
                                                                          #&& pasInt # npTotD #== itemLen
                                                                          #&& pasInt # npIdxD #== expChunkIdx + 1
                                                                          #&& BoundedItem.pverifyChunk # itemComm # nextProofD
                                                                      )
                                                                      ( finalizeBlock
                                                                          atStart
                                                                          (pasInt # langD)
                                                                          blockLen
                                                                          ( (psliceBS # offset # available # chunk)
                                                                              <> (psliceBS # 0 # (contentLen - available) # (pasByteStr # npChunkD))
                                                                          )
                                                                      )
                                                                      (pcon PNothing)
                                                                  _ -> perror
                                                            )
                                                            (pcon PNothing)
                                                      )
                                                      ( pconstr nextChunkProofD $ \nTag nFs ->
                                                          pif
                                                            (nTag #== 1 #&& pisEmpty nFs)
                                                            ( finalizeBlock
                                                                atStart
                                                                (pasInt # langD)
                                                                blockLen
                                                                (psliceBS # offset # contentLen # chunk)
                                                            )
                                                            (pcon PNothing)
                                                      )
                                                )
                                                (pcon PNothing)
                                        _ -> perror
        _ -> perror
    _ -> \_ -> perror
  where
    finalizeBlock atStart langTag blockLen content =
      plet (pif atStart (pconsByte # langTag # content) content) $ \block ->
        pif (plengthBS # block #== blockLen) (pcon (PJust block)) (pcon PNothing)

-- Shared raw stage-0 bound check (used by finish, hash_advance, hash_terminal) -

{- | Raw-items view of a bound stage-0 control (28 or 29 CBOR items) without
allocating @ScriptSourcesControlV1@ or linking @mint_fold@ / @discovery@ codecs.
-}
data StageZeroRaw s = StageZeroRaw
  { szWorkCbor :: Term s PByteString
  , szCompact :: Term s PByteString
  , szWitnessSet :: Term s PByteString
  , szLengths :: Term s PByteString
  , szContext :: Term s PByteString
  , szResInCntD :: Term s PData
  , szSigCntD :: Term s PData
  , szSigComm :: Term s PByteString
  , szSrcCntD :: Term s PData
  , szSrcCnt :: Term s PInteger
  , szSrcPeaks :: Term s (PBuiltinList PData)
  , szInlCnt :: Term s PInteger
  , szBoundOk :: Term s PBool
  }

pwithStageZeroRaw ::
  Bool ->
  Term s PData ->
  Term s PData ->
  (StageZeroRaw s -> Term s PByteString -> Term s PBool) ->
  Term s PBool
pwithStageZeroRaw expectPending preD witnessD k =
  plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
    plet (pasList # (pdecode # pconstant envelopeBound # workCbor)) $ \items ->
      pfieldsN 28 items $ \case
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
          , mintFoldD
          , resSchedD
          ] -> \rest ->
            let run pendingCbor headerBytes =
                  plet (pasByteStr # compactD) $ \compact ->
                    plet (pasByteStr # wsD) $ \ws ->
                      plet (pasByteStr # lengthsD) $ \lengths ->
                        plet (pasByteStr # ctxD) $ \ctx ->
                          plet (pasByteStr # sigCommD) $ \sigComm ->
                            plet (pasInt # srcCntD) $ \srcCnt ->
                              plet (pdecodeFrontierPeaks # srcPeaksD) $ \srcPeaks ->
                                plet (pasInt # inlCntD) $ \inlCnt ->
                                  pats [3, 4, 5] (pconstrFields preD) $ \case
                                    [txCommD, ctxHashD, srcKindD] ->
                                      let boundOk =
                                            pasInt # stageD #== 0
                                              #&& pbytesAre workCbor 0 headerBytes
                                              #&& ptxProofCommitmentV1 (pconstrTag srcKindD) compact ws lengths #== pasByteStr # txCommD
                                              #&& phashValidationContext ctx #== pasByteStr # ctxHashD
                                              #&& 0 #<= pasInt # resInCntD
                                              #&& 0 #<= pasInt # sigCntD
                                              #&& plengthBS # sigComm #== 32
                                              #&& resPeaksD #== emptyListD
                                              #&& pasInt # replayCurD #== 0
                                              #&& plengthBS # (pasByteStr # replayRemD) #== 32
                                              #&& plengthBS # (pasByteStr # resSchedD) #== 32
                                              #&& pasInt # spendIdxD #== 0
                                              #&& pfrontierIsWellFormed # srcCnt # srcPeaks
                                              #&& srcCnt #<= inlCnt
                                              #&& inlCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                                              #&& pasInt # redCntD #== 0
                                              #&& redPeaksD #== emptyListD
                                              #&& pasInt # redTotD #== 0
                                              #&& pasInt # purpCntD #== 0
                                              #&& purpPeaksD #== emptyListD
                                              #&& pasInt # outCurD #== 0
                                              #&& pasInt # outCntD #== 0
                                              #&& outPeaksD #== emptyListD
                                              #&& pasInt # outTotD #== 0
                                              #&& recvScanD #== pemptyReceiveRawData
                                              #&& obsScanD #== pemptyObserverRawData
                                              #&& mintFoldD #== pemptyMintFoldRawData
                                       in k
                                            StageZeroRaw
                                              { szWorkCbor = workCbor
                                              , szCompact = compact
                                              , szWitnessSet = ws
                                              , szLengths = lengths
                                              , szContext = ctx
                                              , szResInCntD = resInCntD
                                              , szSigCntD = sigCntD
                                              , szSigComm = sigComm
                                              , szSrcCntD = srcCntD
                                              , szSrcCnt = srcCnt
                                              , szSrcPeaks = srcPeaks
                                              , szInlCnt = inlCnt
                                              , szBoundOk = boundOk
                                              }
                                            pendingCbor
                                    _ -> perror
             in if expectPending
                  then pcaseList rest (pconstant False) $ \ext more ->
                    pnoMore more $
                      plet (pasByteStr # ext) $ \pendingCbor ->
                        pguard (pinvert (pendingCbor #== pconstant "")) $
                          run pendingCbor "\x98\x1d"
                  else pcaseList rest (run (pconstant "") "\x98\x1c") $ \_ _ ->
                    pconstant False
        _ -> \_ -> perror

-- | Canonical CBOR body of items 0..7 when @resolved_item_peaks == []@ and @len(sigComm) == 32@.
pstageZeroPrefixBody :: StageZeroRaw s -> Term s PByteString
pstageZeroPrefixBody sz =
  catBS
    [ pdefiniteBytes # sz.szCompact
    , pdefiniteBytes # sz.szWitnessSet
    , pdefiniteBytes # sz.szLengths
    , pdefiniteBytes # sz.szContext
    , pserialiseData # sz.szResInCntD <> pserialiseData # sz.szSigCntD
    , pconstant "\x58\x20" <> sz.szSigComm <> pconstant "\x80"
    ]

-- Split stage-0 semantic verifiers --------------------------------------------

-- | @script_sources_early_stages.verify_script_sources_stage_zero_finish_semantics_v1@.
pverifyScriptSourcesStageZeroFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageZeroFinishSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  pwithStageZeroRaw False preD witnessD $ \sz _ ->
    pdecodeNativeTxWitnessSetCompact sz.szWitnessSet $ \ws ->
      let scanComplete =
            pif
              (ws.scriptTxWitsHash #== pconstant emptyFieldCommitment)
              (sz.szSrcCnt #== 0 #&& sz.szInlCnt #== 0 #&& pisEmpty sz.szSrcPeaks)
              (0 #< sz.szInlCnt #&& sz.szSrcCnt #== sz.szInlCnt)
       in sz.szBoundOk
            #&& scanComplete
            #&& ( plet (pconstant "\x98\x1c" <> pstageZeroPrefixBody sz) $ \prefix ->
                    plet (plengthBS # prefix) $ \stageOff ->
                      plet (plengthBS # sz.szWorkCbor) $ \workLen ->
                        pguard (psliceBS # 0 # stageOff # sz.szWorkCbor #== prefix) $
                          pguard (pbytesAre sz.szWorkCbor stageOff "\x00") $
                            plet
                              ( prefix
                                  <> pconstant "\x01"
                                  <> (psliceBS # (stageOff + 1) # (workLen - stageOff - 1) # sz.szWorkCbor)
                              )
                              $ \nextCbor ->
                                pscriptSourcesStageZeroSuccessorWorkIsExact # preD # witnessD # nextCbor
                )

-- | @script_sources_early_stages.verify_script_sources_stage_zero_begin_semantics_v1@.
pverifyScriptSourcesStageZeroBeginSemanticsV1 ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyScriptSourcesStageZeroBeginSemanticsV1 door grammarPolicy route fieldIdx itemIdxTerm carriage preD witnessD =
  plet itemIdxTerm $ \itemIdx ->
    plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 0) $ \frameD ->
    pats [0, 5] (pconstrFields frameD) $ \case
      [itemsD, wsCborD] ->
        pfieldsN 28 (pasList # itemsD) $ \case
          [ _compactD
            , _wsD
            , _lengthsD
            , _ctxD
            , _resInCntD
            , _sigCntD
            , _sigCommD
            , resPeaksD
            , _stageD
            , srcCntD
            , _srcPeaksD
            , redCntD
            , redPeaksD
            , _replayCurD
            , _replayRemD
            , _spendIdxD
            , purpCntD
            , purpPeaksD
            , outCurD
            , outCntD
            , outPeaksD
            , outTotD
            , recvScanD
            , inlCntD
            , redTotD
            , _obsScanD
            , _mintFoldD
            , resSchedD
            ] -> \_ ->
              pguard (recvScanD #== pemptyReceiveRawData) $
                plet (pasInt # srcCntD) $ \srcCnt ->
                  plet (pasInt # inlCntD) $ \inlCnt ->
                    pdecodeNativeTxWitnessSetCompact (pasByteStr # wsCborD) $ \ws ->
                      popenMachineVariableFieldItemByCommitment
                        door
                        grammarPolicy
                        route
                        (pasByteStr # pat 2 (pconstrFields preD))
                        ws.scriptTxWitsHash
                        6
                        srcCnt
                        carriage
                        $ \item ->
                          plet (pmachineFieldItemCount item) $ \itemCnt ->
                            plet (pmachineFieldItemLength item) $ \itemLen ->
                              plet (pif (inlCnt #== 0) itemCnt inlCnt) $ \activeTotal ->
                                plet (pversionedScriptHeaderV1 # pmachineFieldItemChunk item 0 # itemLen) $ \header ->
                                  resPeaksD #== emptyListD
                                    #&& pasInt # redCntD #== 0
                                    #&& redPeaksD #== emptyListD
                                    #&& pasInt # redTotD #== 0
                                    #&& pasInt # purpCntD #== 0
                                    #&& purpPeaksD #== emptyListD
                                    #&& pasInt # outCurD #== 0
                                    #&& pasInt # outCntD #== 0
                                    #&& outPeaksD #== emptyListD
                                    #&& pasInt # outTotD #== 0
                                    #&& 0 #< activeTotal
                                    #&& activeTotal #<= pconstant maxTxSizeDerivedCollectionItemCount
                                    #&& 0 #< itemLen
                                    #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
                                    #&& fieldIdx #== 6
                                    #&& itemIdx #== srcCnt
                                    #&& itemCnt #== activeTotal
                                    #&& pmatch
                                      header
                                      ( \case
                                          PNothing ->
                                            prejectedSuccessorIsExact
                                              # preD
                                              # pat 1 (pconstrFields witnessD)
                                              # pconstrOf reasonWitnessScriptHeaderMalformed [pI itemIdx]
                                          PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 langTag payOff payLen) ->
                                            plet (pmachineFieldItemCommitment item) $ \itemComm ->
                                              plet
                                                ( pencodeInlineSourceHashControlV1Data
                                                    # pconstrOf
                                                      0
                                                      [ pconstant (PD.I 1)
                                                      , pI srcCnt
                                                      , pI activeTotal
                                                      , pI langTag
                                                      , pI payOff
                                                      , pI payLen
                                                      , pI itemLen
                                                      , pB itemComm
                                                      , Blake2b.ptoControlData (Blake2b.p224InitialControl # (payLen + 1))
                                                      ]
                                                )
                                                $ \pendingCbor ->
                                                  plet (pconstant stageZeroFixedTailCbor <> (pdefiniteBytes # (pasByteStr # resSchedD))) $ \sharedTail ->
                                                    plet (pserialiseData # inlCntD <> sharedTail) $ \oldSuffix ->
                                                      plet (plengthBS # oldSuffix) $ \oldSuffixLen ->
                                                        plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                                          plet (plengthBS # workCbor - oldSuffixLen) $ \suffixOff ->
                                                            pguard
                                                              ( 2 #<= suffixOff
                                                                  #&& psliceBS # suffixOff # oldSuffixLen # workCbor #== oldSuffix
                                                              )
                                                              $ plet
                                                                ( catBS
                                                                    [ pconstant "\x98\x1d"
                                                                    , psliceBS # 2 # (suffixOff - 2) # workCbor
                                                                    , pserialiseData # pI activeTotal <> sharedTail
                                                                    , pdefiniteBytes # pendingCbor
                                                                    ]
                                                                )
                                                                $ \nextCbor ->
                                                                  RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                                      )
          _ -> \_ -> perror
      _ -> perror

-- | @script_sources_early_stages.verify_script_sources_stage_zero_hash_block_semantics_v1@.
pverifyScriptSourcesStageZeroHashBlockSemanticsV1 ::
  Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pverifyScriptSourcesStageZeroHashBlockSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD chunkProofD nextChunkProofD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 29 # 0) $ \frameD ->
    pats [9, 23, 28] (pasList # pat 0 (pconstrFields frameD)) $ \case
      [srcCntD, inlCntD, pendingCborD] ->
        plet (pasByteStr # pendingCborD) $ \pendingCbor ->
          plet (pinlineSourceHashControlFromCbor # pendingCbor) $ \pendingD ->
            pats [1, 2, 8] (pconstrFields pendingD) $ \case
              [pSrcIdxD, pInlCntD, pHcD] ->
                pguard (pasInt # pSrcIdxD #== pasInt # srcCntD #&& pasInt # pInlCntD #== pasInt # inlCntD) $
                  pmatch (pinlineSourceHashBlockV1 # pendingD # chunkProofD # nextChunkProofD) $ \case
                    PNothing -> pconstant False
                    PJust block ->
                      pmatch (Blake2b.p224LoadBlock # Blake2b.pfromControlData pHcD # block) $ \case
                        PNothing -> perror
                        PJust nextHc ->
                          plet (pencodeInlineHashWithNextHc pendingD nextHc) $ \nextPendingCbor ->
                            RawFrame.psuccessorIsExactV1
                              # preD
                              # witnessD
                              # (RawFrame.preplaceExtensionV1 # (pasByteStr # pat 0 (pconstrFields witnessD)) # pendingCbor # nextPendingCbor)
              _ -> perror
      _ -> perror

-- | @script_sources_early_stages.verify_script_sources_stage_zero_hash_advance_semantics_v1@.
pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageZeroHashAdvanceSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  pwithStageZeroRaw True preD witnessD $ \sz pendingCbor ->
    plet (pinlineSourceHashControlFromCbor # pendingCbor) $ \pendingD ->
      pats [1, 2, 8] (pconstrFields pendingD) $ \case
        [pSrcIdxD, pInlCntD, pHcD] ->
          plet (pasInt # pat 1 (pconstrFields pHcD)) $ \hcStage ->
            pguard
              ( hcStage #/= pconstant Blake2b.stageReady
                  #&& hcStage #/= pconstant Blake2b.stageTerminal
              )
              $ pmatch (Blake2b.p224Step # Blake2b.pfromControlData pHcD # noneD)
              $ \case
                PNothing -> perror
                PJust nextHc ->
                  plet (pdefiniteBytes # pendingCbor) $ \oldPending ->
                    plet (plengthBS # oldPending) $ \oldPendLen ->
                      plet (plengthBS # sz.szWorkCbor - oldPendLen) $ \pendOff ->
                        sz.szBoundOk
                          #&& pasInt # pSrcIdxD #== sz.szSrcCnt
                          #&& pasInt # pInlCntD #== sz.szInlCnt
                          #&& 2 #<= pendOff
                          #&& psliceBS # pendOff # oldPendLen # sz.szWorkCbor #== oldPending
                          #&& ( plet (pencodeInlineHashWithNextHc pendingD nextHc) $ \nextPendingCbor ->
                                  plet
                                    ( (psliceBS # 0 # pendOff # sz.szWorkCbor)
                                        <> (pdefiniteBytes # nextPendingCbor)
                                    )
                                    $ \nextCbor ->
                                      pscriptSourcesStageZeroSuccessorWorkIsExact # preD # witnessD # nextCbor
                              )
        _ -> perror

-- | @script_sources_early_stages.verify_script_sources_stage_zero_hash_terminal_semantics_v1@.
pverifyScriptSourcesStageZeroHashTerminalSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageZeroHashTerminalSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  pwithStageZeroRaw True preD witnessD $ \sz pendingCbor ->
    plet (pinlineSourceHashControlFromCbor # pendingCbor) $ \pendingD ->
      pfieldsN 9 (pconstrFields pendingD) $ \case
        [_vD, pSrcIdxD, pInlCntD, pLangD, _payOffD, _payLenD, pItemLenD, pItemCommD, pHcD] -> \_ ->
          pmatch (Blake2b.p224Digest # Blake2b.pfromControlData pHcD) $ \case
            PNothing -> perror
            PJust scriptHash ->
              plet (pdefiniteBytes # pendingCbor) $ \oldPending ->
                plet (plengthBS # oldPending) $ \oldPendLen ->
                  plet (plengthBS # sz.szWorkCbor - oldPendLen) $ \pendOff ->
                    sz.szBoundOk
                      #&& pasInt # pSrcIdxD #== sz.szSrcCnt
                      #&& pasInt # pInlCntD #== sz.szInlCnt
                      #&& 2 #<= pendOff
                      #&& psliceBS # pendOff # oldPendLen # sz.szWorkCbor #== oldPending
                      #&& ( plet (pstageZeroPrefixBody sz <> pconstant "\x00") $ \bodyToStage ->
                              plet (pconstant "\x98\x1d" <> bodyToStage) $ \prefix ->
                                plet (plengthBS # prefix) $ \sourceOff ->
                                  plet ((pserialiseData # sz.szSrcCntD) <> (pencodeFrontier # sz.szSrcPeaks)) $ \oldSrcFields ->
                                    plet (plengthBS # oldSrcFields) $ \oldSrcLen ->
                                      plet (sourceOff + oldSrcLen) $ \afterSrcOff ->
                                        pguard
                                          ( afterSrcOff #<= pendOff
                                              #&& psliceBS # 0 # sourceOff # sz.szWorkCbor #== prefix
                                              #&& psliceBS # sourceOff # oldSrcLen # sz.szWorkCbor #== oldSrcFields
                                          )
                                          $ plet (sz.szSrcCnt + 1)
                                          $ \nextSrcCnt ->
                                            plet
                                              ( pappendLeaf
                                                  # sz.szSrcCnt
                                                  # sz.szSrcPeaks
                                                  # pinlineSourceLeafHash
                                                    sz.szSrcCnt
                                                    (pasInt # pLangD)
                                                    scriptHash
                                                    (pasInt # pItemLenD)
                                                    (pasByteStr # pItemCommD)
                                              )
                                              $ \nextSrcPeaks ->
                                                plet
                                                  ( catBS
                                                      [ pconstant "\x98\x1c" <> bodyToStage
                                                      , pserialiseData # pI nextSrcCnt
                                                      , pencodeFrontier # nextSrcPeaks
                                                      , psliceBS # afterSrcOff # (pendOff - afterSrcOff) # sz.szWorkCbor
                                                      ]
                                                  )
                                                  $ \nextCbor ->
                                                    pscriptSourcesStageZeroSuccessorWorkIsExact # preD # witnessD # nextCbor
                          )
        _ -> \_ -> perror

-- Split stage-1 semantic verifiers --------------------------------------------

-- | @script_sources_early_stages.script_sources_stage_one_raw_common_control_is_initial@.
pstageOneRawCommonInitial ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pstageOneRawCommonInitial resPeaksD srcCntD replayCurD spendIdxD purpCntD outCurD outCntD recvScanD inlCntD =
  pasInt # inlCntD #== pasInt # srcCntD
    #&& resPeaksD #== emptyListD
    #&& pasInt # replayCurD #== 0
    #&& pasInt # spendIdxD #== 0
    #&& pasInt # purpCntD #== 0
    #&& pasInt # outCurD #== 0
    #&& pasInt # outCntD #== 0
    #&& recvScanD #== pemptyReceiveRawData

-- | @script_sources_early_stages.verify_script_sources_stage_one_finish_raw_semantics_v1@.
pverifyScriptSourcesStageOneFinishRawSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageOneFinishRawSemanticsV1 = phoistAcyclic $ plam $ \preD witnessD ->
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 1) $ \frameD ->
    pats [0, 3, 5] (pconstrFields frameD) $ \case
      [itemsD, stageOffD, wsCborD] ->
        pfieldsN 28 (pasList # itemsD) $ \case
          [ _compactD
            , _wsD
            , _lengthsD
            , _ctxD
            , _resInCntD
            , _sigCntD
            , _sigCommD
            , resPeaksD
            , _stageD
            , srcCntD
            , _srcPeaksD
            , redCntD
            , redPeaksD
            , replayCurD
            , _replayRemD
            , spendIdxD
            , purpCntD
            , _purpPeaksD
            , outCurD
            , outCntD
            , _outPeaksD
            , _outTotD
            , recvScanD
            , inlCntD
            , redTotD
            , _obsScanD
            , _mintFoldD
            , resSchedD
            ] -> \_ ->
              pdecodeNativeTxWitnessSetCompact (pasByteStr # wsCborD) $ \ws ->
                plet (pasInt # redCntD) $ \redCnt ->
                  plet (pdecodeFrontierPeaks # redPeaksD) $ \redPeaks ->
                    plet (pasInt # redTotD) $ \redTot ->
                      let scanComplete =
                            pif
                              (ws.redeemerTxWitsHash #== pconstant emptyFieldCommitment)
                              (redCnt #== 0 #&& redTot #== 0 #&& pisEmpty redPeaks)
                              (0 #< redTot #&& redCnt #== redTot #&& pfrontierIsWellFormed # redCnt # redPeaks)
                       in pstageOneRawCommonInitial resPeaksD srcCntD replayCurD spendIdxD purpCntD outCurD outCntD recvScanD inlCntD
                            #&& plengthBS # (pasByteStr # resSchedD) #== 32
                            #&& redTot #<= pconstant maxTxSizeDerivedCollectionItemCount
                            #&& scanComplete
                            #&& RawFrame.psuccessorIsExactV1
                              # preD
                              # witnessD
                              # ( RawFrame.pspliceV1
                                    # (pasByteStr # pat 0 (pconstrFields witnessD))
                                    # (pasInt # stageOffD)
                                    # pconstant "\x01"
                                    # pconstant "\x02"
                                )
          _ -> \_ -> perror
      _ -> perror

{- | Walk @count@ items starting from @itemsFrom8@ at @acc = prefixLen@ to find
the byte span @(start, end)@ of item 24 without re-measuring items 0..7.
-}
pitem24SpanFromStage8 ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  (Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pitem24SpanFromStage8 itemsFrom8 prefixLen k =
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
        # 16
        # prefixLen
        # itemsFrom8
    )
    $ \(PPair start end) -> k start end

-- | @script_sources_early_stages.verify_script_sources_stage_one_begin_raw_semantics@.
pverifyScriptSourcesStageOneBeginRawSemantics ::
  MachineFieldDoor s ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pverifyScriptSourcesStageOneBeginRawSemantics door grammarPolicy certRefIdx carriage preD witnessD =
  plet (RawFrame.popenFrameV1 # preD # witnessD # 28 # 1) $ \frameD ->
    pats [0, 3, 5] (pconstrFields frameD) $ \case
      [itemsD, prefixLenD, wsCborD] ->
        plet (pasList # itemsD) $ \items ->
          pdropN 7 items $ \from7 ->
            pnonEmpty from7 $ \resPeaksD from8 ->
              pfieldsN 20 from8 $ \case
                [ _stageD
                  , srcCntD
                  , _srcPeaksD
                  , redCntD
                  , _redPeaksD
                  , replayCurD
                  , _replayRemD
                  , spendIdxD
                  , purpCntD
                  , _purpPeaksD
                  , outCurD
                  , outCntD
                  , _outPeaksD
                  , _outTotD
                  , recvScanD
                  , inlCntD
                  , redTotD
                  , _obsScanD
                  , _mintFoldD
                  , resSchedD
                  ] -> \_ ->
                    pguard
                      ( pstageOneRawCommonInitial resPeaksD srcCntD replayCurD spendIdxD purpCntD outCurD outCntD recvScanD inlCntD
                          #&& plengthBS # (pasByteStr # resSchedD) #== 32
                      )
                      $ plet (pasByteStr # pat 2 (pconstrFields preD))
                      $ \txId ->
                        pdecodeNativeTxWitnessSetCompact (pasByteStr # wsCborD) $ \ws ->
                                plet (pasInt # redCntD) $ \count ->
                                  plet (pasInt # redTotD) $ \total ->
                                    popenMachineCertifiedFieldPayloadByCommitment
                                      door
                                      grammarPolicy
                                      certRefIdx
                                      txId
                                      ws.redeemerTxWitsHash
                                      8
                                      count
                                      carriage
                                      $ \itemCount item ->
                                        pguard
                                          ( (total #== 0 #|| total #== itemCount)
                                              #&& 0 #< itemCount
                                              #&& itemCount #<= pconstant maxTxSizeDerivedCollectionItemCount
                                          )
                                          $ plet
                                            ( RedeemerItem.pinitialControlHash
                                                # pconstant RedeemerItem.modeData
                                                # count
                                                # itemCount
                                                # (plengthBS # item)
                                                # (BoundedItem.pfromBytes # 8 # count # item)
                                                # (-1)
                                                # (-1)
                                            )
                                            $ \pendingHash ->
                                              pitem24SpanFromStage8 from8 (pasInt # prefixLenD) $ \start end ->
                                                plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workCbor ->
                                                  plet (plengthBS # workCbor) $ \totalLen ->
                                                    pguard (end #<= totalLen) $
                                                      plet
                                                        ( catBS
                                                            [ pconstant "\x98\x1d"
                                                            , psliceBS # 2 # (start - 2) # workCbor
                                                            , pserialiseData # pI itemCount
                                                            , psliceBS # end # (totalLen - end) # workCbor
                                                            , pconstant "\x58\x20" <> pendingHash
                                                            ]
                                                        )
                                                        $ \nextCbor ->
                                                          RawFrame.psuccessorIsExactV1 # preD # witnessD # nextCbor
                _ -> \_ -> perror
      _ -> perror

-- Monolithic stage verifiers (@script-sources.ak@) ----------------------------

-- | Update selected fields of a 31-field @ScriptSourcesControlV1@ @Data@.
pwithCtrl ::
  Term s PData ->
  ( [Term s PData] ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s PData ->
    Term s r
  ) ->
  Term s r
pwithCtrl ctrlD k =
  pfieldsN 31 (pconstrFields ctrlD) $ \fs _ -> case fs of
    [ _0, _1, _2, _3, _4, _5, _6, _7, stageD, srcCntD, srcPeaksD, redCntD, redPeaksD, _13, replayRemD, _15, _16, _17, _18, _19, _20, _21, _22, inlCntD, redTotD, _25, _26, _27, pendD, _29, _30 ] ->
      k fs stageD srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD _30
    _ -> perror

prebuildCtrl ::
  [Term s PData] ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData
prebuildCtrl fs stageD srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD =
  case fs of
    [f0, f1, f2, f3, f4, f5, f6, f7, _, _, _, _, _, f13, _, f15, f16, f17, f18, f19, f20, f21, f22, _, _, f25, f26, f27, _, f29, f30] ->
      pconstrOf
        0
        [ f0
        , f1
        , f2
        , f3
        , f4
        , f5
        , f6
        , f7
        , stageD
        , srcCntD
        , srcPeaksD
        , redCntD
        , redPeaksD
        , f13
        , replayRemD
        , f15
        , f16
        , f17
        , f18
        , f19
        , f20
        , f21
        , f22
        , inlCntD
        , redTotD
        , f25
        , f26
        , f27
        , pendD
        , f29
        , f30
        ]
    _ -> perror

-- | @script_sources_early_stages.script_sources_stage_zero@ (@lines 648-851@).
pscriptSourcesStageZero ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pscriptSourcesStageZero door preD witnessD auxD ctrlD =
  pwithCtrl ctrlD $ \fs stageD srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD _resSchedD ->
    case fs of
      [compactD, wsD, lengthsD, _, _, _, _, resPeaksD, _, _, _, _, _, replayCurD, _, spendIdxD, purpCntD, _, outCurD, outCntD, _, _, recvScanD, _, _, _, _, _, _, _, _] ->
        pats [2, 5] (pconstrFields preD) $ \case
          [txIdD, srcKindD] ->
            plet (pasByteStr # txIdD) $ \txId ->
              pverifyTxProofSourceV1
                (pconstrTag srcKindD)
                txId
                (pasByteStr # compactD)
                (pasByteStr # wsD)
                (pasByteStr # lengthsD)
                $ \_ ws ->
                  plet (pasInt # srcCntD) $ \srcCnt ->
                    plet (pasInt # inlCntD) $ \inlCnt ->
                      plet (pasByteStr # pendD) $ \pendCbor ->
                        let commonInitial =
                              pasInt # redCntD #== 0
                                #&& pasInt # redTotD #== 0
                                #&& pisEmpty (pasList # redPeaksD)
                                #&& pisEmpty (pasList # resPeaksD)
                                #&& pasInt # replayCurD #== 0
                                #&& pasInt # spendIdxD #== 0
                                #&& pasInt # purpCntD #== 0
                                #&& pasInt # outCurD #== 0
                                #&& pasInt # outCntD #== 0
                                #&& recvScanD #== pemptyReceivePurposeScanControlData
                         in pif
                              (pinvert (pendCbor #== pconstant ""))
                              ( plet (pinlineSourceHashControlFromCbor # pendCbor) $ \pendingD ->
                                  pfieldsN 9 (pconstrFields pendingD) $ \case
                                    [_v, _si, _ic, pLangD, _po, _pl, pItemLenD, pItemCommD, pHcD] -> \_ ->
                                      plet (Blake2b.pfromControlData pHcD) $ \hc ->
                                        plet (pasInt # pat 1 (pconstrFields pHcD)) $ \hcStage ->
                                          pif
                                            (hcStage #== pconstant Blake2b.stageReady)
                                            ( pconstr auxD $ \aTag aFs ->
                                                pguard (aTag #== pconstant auxScriptSourceHashBlockWitness) $
                                                  pfieldsN 2 aFs $ \case
                                                    [cpD, ncpD] -> \_ ->
                                                      pmatch (pinlineSourceHashBlockV1 # pendingD # cpD # ncpD) $ \case
                                                        PNothing -> pconstant False
                                                        PJust block ->
                                                          pmatch (Blake2b.p224Step # hc # pconstrOf 0 [pB block]) $ \case
                                                            PNothing -> perror
                                                            PJust nextHc ->
                                                              commonInitial
                                                                #&& pscriptSourcesControlSuccessorIsExact
                                                                  # preD
                                                                  # witnessD
                                                                  # prebuildCtrl
                                                                    fs
                                                                    stageD
                                                                    srcCntD
                                                                    srcPeaksD
                                                                    redCntD
                                                                    redPeaksD
                                                                    replayRemD
                                                                    inlCntD
                                                                    redTotD
                                                                    (pB (pencodeInlineHashWithNextHc pendingD nextHc))
                                                    _ -> \_ -> perror
                                            )
                                            ( pif
                                                (hcStage #== pconstant Blake2b.stageTerminal)
                                                ( pmatch (Blake2b.p224Digest # hc) $ \case
                                                    PNothing -> perror
                                                    PJust scriptHash ->
                                                      commonInitial
                                                        #&& auxD #== noAuxD
                                                        #&& pscriptSourcesControlSuccessorIsExact
                                                          # preD
                                                          # witnessD
                                                          # prebuildCtrl
                                                            fs
                                                            stageD
                                                            (pI (srcCnt + 1))
                                                            ( plistData
                                                                # ( pappendLeaf
                                                                      # srcCnt
                                                                      # (pasList # srcPeaksD)
                                                                      # pinlineSourceLeafHash
                                                                        srcCnt
                                                                        (pasInt # pLangD)
                                                                        scriptHash
                                                                        (pasInt # pItemLenD)
                                                                        (pasByteStr # pItemCommD)
                                                                  )
                                                            )
                                                            redCntD
                                                            redPeaksD
                                                            replayRemD
                                                            inlCntD
                                                            redTotD
                                                            (pconstant (PD.B ""))
                                                )
                                                ( pmatch (Blake2b.p224Step # hc # noneD) $ \case
                                                    PNothing -> perror
                                                    PJust nextHc ->
                                                      commonInitial
                                                        #&& auxD #== noAuxD
                                                        #&& pscriptSourcesControlSuccessorIsExact
                                                          # preD
                                                          # witnessD
                                                          # prebuildCtrl
                                                            fs
                                                            stageD
                                                            srcCntD
                                                            srcPeaksD
                                                            redCntD
                                                            redPeaksD
                                                            replayRemD
                                                            inlCntD
                                                            redTotD
                                                            (pB (pencodeInlineHashWithNextHc pendingD nextHc))
                                                )
                                            )
                                    _ -> \_ -> perror
                              )
                              ( pif
                                  (ws.scriptTxWitsHash #== pconstant emptyFieldCommitment)
                                  ( commonInitial
                                      #&& auxD #== noAuxD
                                      #&& srcCnt #== 0
                                      #&& inlCnt #== 0
                                      #&& pisEmpty (pasList # srcPeaksD)
                                      #&& pscriptSourcesControlSuccessorIsExact
                                        # preD
                                        # witnessD
                                        # prebuildCtrl fs (pconstant (PD.I 1)) srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD
                                  )
                                  ( pif
                                      (0 #< inlCnt #&& srcCnt #== inlCnt)
                                      ( commonInitial
                                          #&& auxD #== noAuxD
                                          #&& pscriptSourcesControlSuccessorIsExact
                                            # preD
                                            # witnessD
                                            # prebuildCtrl fs (pconstant (PD.I 1)) srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD
                                      )
                                      ( pconstr auxD $ \aTag aFs ->
                                          pguard (aTag #== pconstant auxTransactionFieldChunkWitness) $
                                            pfieldsN 3 aFs $ \case
                                              [fiD, iiD, carriage] -> \_ ->
                                                popenMachineFieldItemByCommitment door txId ws.scriptTxWitsHash 6 srcCnt carriage $ \item ->
                                                  plet (pmachineFieldItemCount item) $ \itemCnt ->
                                                    plet (pmachineFieldItemLength item) $ \itemLen ->
                                                      plet (pif (inlCnt #== 0) itemCnt inlCnt) $ \activeTotal ->
                                                        plet (pversionedScriptHeaderV1 # pmachineFieldItemChunk item 0 # itemLen) $ \header ->
                                                          commonInitial
                                                            #&& 0 #< activeTotal
                                                            #&& activeTotal #<= pconstant maxTxSizeDerivedCollectionItemCount
                                                            #&& 0 #< itemLen
                                                            #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
                                                            #&& pasInt # fiD #== 6
                                                            #&& pasInt # iiD #== srcCnt
                                                            #&& itemCnt #== activeTotal
                                                            #&& pmatch
                                                              header
                                                              ( \case
                                                                  PNothing ->
                                                                    prejectedSuccessorIsExact
                                                                      # preD
                                                                      # pat 1 (pconstrFields witnessD)
                                                                      # pconstrOf reasonWitnessScriptHeaderMalformed [iiD]
                                                                  PJust hdr -> pmatch hdr $ \(PVersionedScriptHeaderV1 langTag payOff payLen) ->
                                                                    plet
                                                                      ( pencodeInlineSourceHashControlV1Data
                                                                          # pconstrOf
                                                                            0
                                                                            [ pconstant (PD.I 1)
                                                                            , pI srcCnt
                                                                            , pI activeTotal
                                                                            , pI langTag
                                                                            , pI payOff
                                                                            , pI payLen
                                                                            , pI itemLen
                                                                            , pB (pmachineFieldItemCommitment item)
                                                                            , Blake2b.ptoControlData (Blake2b.p224InitialControl # (payLen + 1))
                                                                            ]
                                                                      )
                                                                      $ \newPendCbor ->
                                                                        pscriptSourcesControlSuccessorIsExact
                                                                          # preD
                                                                          # witnessD
                                                                          # prebuildCtrl
                                                                            fs
                                                                            stageD
                                                                            srcCntD
                                                                            srcPeaksD
                                                                            redCntD
                                                                            redPeaksD
                                                                            replayRemD
                                                                            (pI activeTotal)
                                                                            redTotD
                                                                            (pB newPendCbor)
                                                              )
                                              _ -> \_ -> perror
                                      )
                                  )
                              )
          _ -> perror
      _ -> perror

-- | @script_sources_early_stages.script_sources_stage_one@ (@lines 1044-1207@).
pscriptSourcesStageOne ::
  MachineFieldDoor s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PBool
pscriptSourcesStageOne door preD witnessD auxD ctrlD =
  pwithCtrl ctrlD $ \fs stageD srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD _resSchedD ->
    case fs of
      [compactD, wsD, lengthsD, _, _, _, _, resPeaksD, _, _, _, _, _, replayCurD, _, spendIdxD, purpCntD, _, outCurD, outCntD, _, _, recvScanD, _, _, _, _, _, _, _, _] ->
        pats [2, 5] (pconstrFields preD) $ \case
          [txIdD, srcKindD] ->
            plet (pasByteStr # txIdD) $ \txId ->
              pverifyTxProofSourceV1
                (pconstrTag srcKindD)
                txId
                (pasByteStr # compactD)
                (pasByteStr # wsD)
                (pasByteStr # lengthsD)
                $ \_ ws ->
                  plet (pasInt # redCntD) $ \redCnt ->
                    plet (pasInt # redTotD) $ \redTot ->
                      plet (pasByteStr # pendD) $ \pendCbor ->
                        let commonInitial =
                              pasInt # inlCntD #== pasInt # srcCntD
                                #&& pisEmpty (pasList # resPeaksD)
                                #&& pasInt # replayCurD #== 0
                                #&& pasInt # spendIdxD #== 0
                                #&& pasInt # purpCntD #== 0
                                #&& pasInt # outCurD #== 0
                                #&& pasInt # outCntD #== 0
                                #&& recvScanD #== pemptyReceivePurposeScanControlData
                         in pif
                              (ws.redeemerTxWitsHash #== pconstant emptyFieldCommitment)
                              ( commonInitial
                                  #&& auxD #== noAuxD
                                  #&& pendCbor #== pconstant ""
                                  #&& redCnt #== 0
                                  #&& redTot #== 0
                                  #&& pisEmpty (pasList # redPeaksD)
                                  #&& pscriptSourcesControlSuccessorIsExact
                                    # preD
                                    # witnessD
                                    # prebuildCtrl fs (pconstant (PD.I 2)) srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD
                              )
                              ( pif
                                  (pendCbor #== pconstant "" #&& 0 #< redTot #&& redCnt #== redTot)
                                  ( commonInitial
                                      #&& auxD #== noAuxD
                                      #&& pscriptSourcesControlSuccessorIsExact
                                        # preD
                                        # witnessD
                                        # prebuildCtrl fs (pconstant (PD.I 2)) srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD
                                  )
                                  ( pif
                                      (pendCbor #== pconstant "")
                                      ( pconstr auxD $ \aTag aFs ->
                                          pguard (aTag #== pconstant auxTransactionRedeemerItemBeginWitness) $
                                            pfieldsN 1 aFs $ \case
                                              [carriage] -> \_ ->
                                                popenMachineFieldItemByCommitment door txId ws.redeemerTxWitsHash 8 redCnt carriage $ \item ->
                                                  plet (pmachineFieldItemCount item) $ \itemCnt ->
                                                    plet (pif (redTot #== 0) itemCnt redTot) $ \activeTotal ->
                                                      plet
                                                        ( RedeemerItem.pinitialControlHash
                                                            # pconstant RedeemerItem.modeData
                                                            # redCnt
                                                            # activeTotal
                                                            # pmachineFieldItemLength item
                                                            # pmachineFieldItemCommitment item
                                                            # (-1)
                                                            # (-1)
                                                        )
                                                        $ \pendHash ->
                                                          commonInitial
                                                            #&& 0 #< activeTotal
                                                            #&& activeTotal #<= pconstant maxTxSizeDerivedCollectionItemCount
                                                            #&& itemCnt #== activeTotal
                                                            #&& pscriptSourcesControlSuccessorIsExact
                                                              # preD
                                                              # witnessD
                                                              # prebuildCtrl
                                                                fs
                                                                stageD
                                                                srcCntD
                                                                srcPeaksD
                                                                redCntD
                                                                redPeaksD
                                                                replayRemD
                                                                inlCntD
                                                                (pI activeTotal)
                                                                (pB pendHash)
                                              _ -> \_ -> perror
                                      )
                                      ( pconstr auxD $ \aTag aFs ->
                                          pguard (aTag #== pconstant auxRedeemerItemStepWitness) $
                                            pfieldsN 3 aFs $ \case
                                              [redCtrlOptD, itemCtrlD, itemWitD] -> \_ ->
                                                pguard (pconstrTag redCtrlOptD #== 1) $
                                                  let currentMatches =
                                                        pats [1, 3, 4] (pconstrFields itemCtrlD) $ \case
                                                          [modeD, itemIdxD, itemCntD] ->
                                                            commonInitial
                                                              #&& RedeemerItem.pcontrolIsWellFormed # itemCtrlD
                                                              #&& pasInt # modeD #== pconstant RedeemerItem.modeData
                                                              #&& pasInt # itemIdxD #== redCnt
                                                              #&& pasInt # itemCntD #== redTot
                                                              #&& RedeemerItem.phashControlV1 # itemCtrlD #== pendCbor
                                                          _ -> perror
                                                   in pmatch (RedeemerItem.pstepV1 # itemCtrlD # itemWitD) $ \case
                                                        PNothing -> pconstant False
                                                        PJust stepResD ->
                                                          pconstr stepResD $ \rTag rFs ->
                                                            pif
                                                              (rTag #== 1)
                                                              ( currentMatches
                                                                  #&& prejectedSuccessorIsExact
                                                                    # preD
                                                                    # pat 1 (pconstrFields witnessD)
                                                                    # pconstrOf reasonRedeemerMalformed [redCntD]
                                                              )
                                                              ( plet (pat 0 rFs) $ \nextItemCtrlD ->
                                                                  pats [2, 5, 6] (pconstrFields nextItemCtrlD) $ \case
                                                                    [nStageD, nTotLenD, nCommD] ->
                                                                      pif
                                                                        (pasInt # nStageD #== pconstant RedeemerItem.stageTerminal)
                                                                        ( currentMatches
                                                                            #&& pmatch (RedeemerItem.pfinalizeV1 # nextItemCtrlD) (\case PNothing -> pconstant False; PJust _ -> pconstant True)
                                                                            #&& pscriptSourcesControlSuccessorIsExact
                                                                              # preD
                                                                              # witnessD
                                                                              # prebuildCtrl
                                                                                fs
                                                                                stageD
                                                                                srcCntD
                                                                                srcPeaksD
                                                                                (pI (redCnt + 1))
                                                                                ( plistData
                                                                                    # ( pappendLeaf
                                                                                          # redCnt
                                                                                          # (pasList # redPeaksD)
                                                                                          # predeemerItemLeafHash
                                                                                            redCnt
                                                                                            (pasInt # nTotLenD)
                                                                                            (pasByteStr # nCommD)
                                                                                      )
                                                                                )
                                                                                replayRemD
                                                                                inlCntD
                                                                                redTotD
                                                                                (pconstant (PD.B ""))
                                                                        )
                                                                        ( currentMatches
                                                                            #&& pscriptSourcesControlSuccessorIsExact
                                                                              # preD
                                                                              # witnessD
                                                                              # prebuildCtrl
                                                                                fs
                                                                                stageD
                                                                                srcCntD
                                                                                srcPeaksD
                                                                                redCntD
                                                                                redPeaksD
                                                                                replayRemD
                                                                                inlCntD
                                                                                redTotD
                                                                                (pB (RedeemerItem.phashControlV1 # nextItemCtrlD))
                                                                        )
                                                                    _ -> perror
                                                              )
                                              _ -> \_ -> perror
                                      )
                                  )
                              )
          _ -> perror
      _ -> perror

-- | @script_sources_early_stages.script_sources_stage_two@ (@lines 1209-1235@).
pscriptSourcesStageTwo :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageTwo = phoistAcyclic $ plam $ \preD witnessD auxD ctrlD ->
  pwithCtrl ctrlD $ \fs _stageD srcCntD srcPeaksD redCntD redPeaksD replayRemD inlCntD redTotD pendD resSchedD ->
    case fs of
      [_, _, _, _, resInCntD, _, _, resPeaksD, _, _, _, _, _, replayCurD, _, spendIdxD, purpCntD, purpPeaksD, _, _, _, _, _, _, _, _, _, _, _, _, _] ->
        plet (pasByteStr # resSchedD) $ \resSched ->
          auxD #== noAuxD
            #&& 0 #< pasInt # resInCntD
            #&& pasInt # replayCurD #== 0
            #&& pisEmpty (pasList # resPeaksD)
            #&& pasByteStr # replayRemD #== pconstant emptyResolutionScheduleHash
            #&& pasInt # spendIdxD #== 0
            #&& pasInt # purpCntD #== 0
            #&& pisEmpty (pasList # purpPeaksD)
            #&& pinvert (resSched #== pconstant emptyResolutionScheduleHash)
            #&& pscriptSourcesControlSuccessorIsExact
              # preD
              # witnessD
              # prebuildCtrl fs (pconstant (PD.I 3)) srcCntD srcPeaksD redCntD redPeaksD resSchedD inlCntD redTotD pendD
      _ -> perror
