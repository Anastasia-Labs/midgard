{- | Validation-machine post-resolve witness codecs (K089-vm-witness, Part 1b of
@validation-machine/witness.ak@):

* Native scripts handoff (@witness.ak:2465-2523@): 'pencodeNativeScriptsWitnessV1';
* Value & mint (@witness.ak:3628-3750@): 'ValueAccumulator',
  'ValueAndMintControl', 'pencodeValueAccumulatorV1',
  'pvalueAccumulatorFromCbor', 'pencodeValueAndMintControlV1',
  'pvalueAndMintControlFromWitness', 'pinitialValueAccumulator',
  'pencodeValueAndMintWitnessV1';
* CEK witness control (@witness.ak:3751-3863@): 'CekWitnessControl',
  'pcekWitnessControlV1', 'pcekWitnessIsWellFormedV1',
  'pcekControlIsFinishV1', 'pcekControlIsExecutionSelectionV1',
  'pcekControlIsContextStepV1', 'pcekControlIsCoreStepV1' (plus Data-level
  selective-field fast paths).

Optimization notes:
* 'pencodeNativeScriptsWitnessV1' extracts only the 21 used fields of
  @ScriptSourcesControlV1@ (skipping @output_proof@ and all unrelated cursors)
  and delegates directly to 'pencodeNativeScriptsControlV1'.
* 'pencodeValueAndMintWitnessV1' concatenates a single compile-time constant
  tail (holding @stage=0@, both @empty_resolution_schedule_hash@ copies,
  @replay_value_hash=0^32@, the 5 zero cursors, and the encoded initial
  'ValueAccumulator') after @pencodeNativeScriptsControlV1@.
* The four @cek_control_is_*_v1@ Data-level predicates read only fields
  @[0,1,2,5]@ (and control field @[20]@) without unpacking 25 control fields.
-}
module Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  -- * Native scripts witness (@witness.ak:2465-2523@)
  pencodeNativeScriptsWitnessV1,

  -- * Value & mint (@witness.ak:3628-3750@)
  ValueAccumulator (..),
  ValueAndMintControl (..),
  pencodeValueAccumulatorV1,
  pencodeValueAccumulatorData,
  pvalueAccumulatorFromCbor,
  pvalueAccumulatorFromData,
  pvalueAccumulatorToData,
  pencodeValueAndMintControlV1,
  pvalueAndMintControlFromWitness,
  pvalueAndMintControlFromData,
  pvalueAndMintControlToData,
  pinitialValueAccumulatorData,
  initialValueAndMintTail,
  pencodeValueAndMintWitnessV1,

  -- * CEK witness control (@witness.ak:3751-3863@)
  CekWitnessControl (..),
  pcekWitnessControlV1,
  pcekWitnessControlFromData,
  pcekWitnessControlToData,
  pcekWitnessIsWellFormedV1,
  pcekWitnessIsWellFormedV1Fast,
  pcekControlIsFinishV1,
  pcekControlIsExecutionSelectionV1,
  pcekControlIsContextStepV1,
  pcekControlIsCoreStepV1,
  pcekControlDataIsFinishV1,
  pcekControlDataIsExecutionSelectionV1,
  pcekControlDataIsContextStepV1,
  pcekControlDataIsCoreStepV1,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  NativeScriptsControl (..),
  maxDistinctAssetCount,
  pencodeCekWitnessV1,
  pencodeNativeScriptsControlV1,
  pnativeScriptsControlFromData,
  pnativeScriptsControlFromWitness,
  pnativeScriptsControlIsWellFormed,
  pnativeScriptsControlToData,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (
  emptyResolutionScheduleHash,
  pserInt,
  pserInts,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  pconstrTag,
  phashValidationContext,
 )
import Midgard.Lib.Cbor.Deserialise (pdecode)
import Midgard.Lib.Data (
  pat,
  pats,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pnoMore,
  (#&&),
  (#/=),
 )
import Midgard.Lib.NativeTx.Compact.Source (
  ptxProofCommitmentV1,
  pverifyTxProofSourceV1,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

-- 6. Native scripts witness (@witness.ak:2465-2523@) --------------------------

-- | @validation_machine/witness.encode_native_scripts_witness_v1@.
-- Takes @ScriptSourcesControlV1@ as @Data@, @execution_cursor@, and @language_bitmap@.
pencodeNativeScriptsWitnessV1 ::
  Term s (PData :--> PInteger :--> PInteger :--> PByteString)
pencodeNativeScriptsWitnessV1 = phoistAcyclic $ plam $ \ssCtrlD execCur langBmp ->
  pats [0, 1, 2, 3, 4, 5, 6, 7, 9, 10, 11, 12, 15, 16, 17, 19, 20, 22, 26, 29, 30] (pconstrFields ssCtrlD) $ \case
    [ compactD
      , wsD
      , lengthsD
      , ctxD
      , resInCntD
      , sigCntD
      , sigCommD
      , resPeaksD
      , srcCntD
      , srcPeaksD
      , redCntD
      , redPeaksD
      , spendIdxD
      , purpCntD
      , purpPeaksD
      , outCntD
      , outPeaksD
      , recvScanD
      , discoveryD
      , mintFoldD
      , resSchedD
      ] ->
        pats [13, 14] (pconstrFields discoveryD) $ \case
          [execCntD, execPeaksD] ->
            plet (pasInt # execCntD) $ \execCnt ->
              pguard (0 #<= execCur #&& execCur #<= execCnt #&& 0 #<= langBmp #&& langBmp #<= 3) $
                pats [10, 11] (pconstrFields mintFoldD) $ \case
                  [mintCntD, mintPeaksD] ->
                    pencodeNativeScriptsControlV1
                      NativeScriptsControl
                        { nscCompactCbor = pasByteStr # compactD
                        , nscWitnessSetCompactCbor = pasByteStr # wsD
                        , nscFieldPreimageLengthsCbor = pasByteStr # lengthsD
                        , nscContextCbor = pasByteStr # ctxD
                        , nscResolvedInputCount = pasInt # resInCntD
                        , nscSpendInputCount = pasInt # spendIdxD
                        , nscResolvedItemPeaks = pasList # resPeaksD
                        , nscSignerCount = pasInt # sigCntD
                        , nscSignerFrontierCommitment = pasByteStr # sigCommD
                        , nscSourceCount = pasInt # srcCntD
                        , nscSourcePeaks = pasList # srcPeaksD
                        , nscRedeemerCount = pasInt # redCntD
                        , nscRedeemerPeaks = pasList # redPeaksD
                        , nscPurposeCount = pasInt # purpCntD
                        , nscPurposePeaks = pasList # purpPeaksD
                        , nscOutputCount = pasInt # outCntD
                        , nscOutputPeaks = pasList # outPeaksD
                        , nscOutputDescriptorPeaks = pasList # pat 5 (pconstrFields recvScanD)
                        , nscMintCount = pasInt # mintCntD
                        , nscMintPeaks = pasList # mintPeaksD
                        , nscExecutionCount = execCnt
                        , nscExecutionPeaks = pasList # execPeaksD
                        , nscExecutionCursor = execCur
                        , nscLanguageBitmap = langBmp
                        , nscResolutionScheduleHash = pasByteStr # resSchedD
                        }
                  _ -> perror
          _ -> perror
    _ -> perror

-- 7. Value & mint (@witness.ak:3628-3750@) ------------------------------------

data ValueAccumulator s = ValueAccumulator
  { vaLovelaceDelta :: Term s PInteger
  , vaAssetRoot :: Term s PByteString
  , vaAssetEntryCount :: Term s PInteger
  , vaNonzeroAssetCount :: Term s PInteger
  }

data ValueAndMintControl s = ValueAndMintControl
  { vmcNativeControl :: NativeScriptsControl s
  , vmcStage :: Term s PInteger
  , vmcReplayScheduleHash :: Term s PByteString
  , vmcReplayCursor :: Term s PInteger
  , vmcReplayAssetCursor :: Term s PInteger
  , vmcReplayValueHash :: Term s PByteString
  , vmcReplayRemainingScheduleHash :: Term s PByteString
  , vmcOutputCursor :: Term s PInteger
  , vmcOutputAssetCursor :: Term s PInteger
  , vmcMintCursor :: Term s PInteger
  , vmcValueAccumulator :: ValueAccumulator s
  }

-- | @validation_machine/witness.encode_value_accumulator_v1@.
pencodeValueAccumulatorV1 :: ValueAccumulator s -> Term s PByteString
pencodeValueAccumulatorV1 a =
  plet pserInt $ \si ->
    (pconstant "\x84" <> si # a.vaLovelaceDelta)
      <> (pdefiniteBytes # a.vaAssetRoot <> (si # a.vaAssetEntryCount <> si # a.vaNonzeroAssetCount))

-- | Data-level @encode_value_accumulator_v1@ avoiding @unIData@/@iData@ round-trips.
pencodeValueAccumulatorData :: Term s (PData :--> PByteString)
pencodeValueAccumulatorData = phoistAcyclic $ plam $ \d ->
  pfieldsN 4 (pconstrFields d) $ \case
    [loveD, rootD, entryCntD, nonzeroCntD] -> \_ ->
      (pconstant "\x84" <> pserialiseData # loveD)
        <> (pdefiniteBytes # (pasByteStr # rootD) <> (pserialiseData # entryCntD <> pserialiseData # nonzeroCntD))
    _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @validation_machine/witness.value_accumulator_from_cbor@.
pvalueAccumulatorFromCbor ::
  Term s PByteString ->
  (ValueAccumulator s -> Term s r) ->
  Term s r
pvalueAccumulatorFromCbor accCborTerm k =
  plet accCborTerm $ \accCbor ->
    plet (pdecode # (plengthBS # accCbor) # accCbor) $ \decoded ->
      pfieldsN 4 (pasList # decoded) $ \case
        [loveD, rootD, entryCntD, nonzeroCntD] -> \more ->
          pnoMore more $
            plet (pasInt # loveD) $ \love ->
              plet (pasByteStr # rootD) $ \root ->
                plet (pasInt # entryCntD) $ \entryCnt ->
                  plet (pasInt # nonzeroCntD) $ \nonzeroCnt ->
                    let acc =
                          ValueAccumulator
                            { vaLovelaceDelta = love
                            , vaAssetRoot = root
                            , vaAssetEntryCount = entryCnt
                            , vaNonzeroAssetCount = nonzeroCnt
                            }
                     in pguard
                          ( plengthBS # root #== 32
                              #&& 0 #<= entryCnt
                              #&& entryCnt #<= pconstant maxDistinctAssetCount
                              #&& 0 #<= nonzeroCnt
                              #&& nonzeroCnt #<= entryCnt
                              #&& pencodeValueAccumulatorV1 acc #== accCbor
                          )
                          (k acc)
        _ -> \_ -> error "pfieldsN 4 binds four fields"

pvalueAccumulatorFromData :: Term s PData -> (ValueAccumulator s -> Term s r) -> Term s r
pvalueAccumulatorFromData d k =
  pfieldsN 4 (pconstrFields d) $ \case
    [loveD, rootD, entryCntD, nonzeroCntD] -> \_ ->
      plet (pasInt # loveD) $ \love ->
        plet (pasByteStr # rootD) $ \root ->
          plet (pasInt # entryCntD) $ \entryCnt ->
            plet (pasInt # nonzeroCntD) $ \nonzeroCnt ->
              k
                ValueAccumulator
                  { vaLovelaceDelta = love
                  , vaAssetRoot = root
                  , vaAssetEntryCount = entryCnt
                  , vaNonzeroAssetCount = nonzeroCnt
                  }
    _ -> \_ -> error "pfieldsN 4 binds four fields"

pvalueAccumulatorToData :: ValueAccumulator s -> Term s PData
pvalueAccumulatorToData a =
  pconstrOf
    0
    [ pforgetData (pdata a.vaLovelaceDelta)
    , pforgetData (pdata a.vaAssetRoot)
    , pforgetData (pdata a.vaAssetEntryCount)
    , pforgetData (pdata a.vaNonzeroAssetCount)
    ]

-- | @validation_machine/witness.encode_value_and_mint_control_v1@.
pencodeValueAndMintControlV1 :: ValueAndMintControl s -> Term s PByteString
pencodeValueAndMintControlV1 c =
  plet pdefiniteBytes $ \db ->
    ( (pconstant "\x8b" <> db # pencodeNativeScriptsControlV1 c.vmcNativeControl)
        <> (pserInt # c.vmcStage <> db # c.vmcReplayScheduleHash)
    )
      <> ( (pserInts [c.vmcReplayCursor, c.vmcReplayAssetCursor] <> db # c.vmcReplayValueHash <> db # c.vmcReplayRemainingScheduleHash)
             <> (pserInts [c.vmcOutputCursor, c.vmcOutputAssetCursor, c.vmcMintCursor] <> db # pencodeValueAccumulatorV1 c.vmcValueAccumulator)
         )

-- | @validation_machine/witness.value_and_mint_control_from_witness@.
pvalueAndMintControlFromWitness ::
  Term s PByteString ->
  (ValueAndMintControl s -> Term s r) ->
  Term s r
pvalueAndMintControlFromWitness witnessCborTerm k =
  plet witnessCborTerm $ \witnessCbor ->
    plet (pdecode # (plengthBS # witnessCbor) # witnessCbor) $ \decoded ->
      pfieldsN 11 (pasList # decoded) $ \case
        [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10] -> \more ->
          pnoMore more $
            pnativeScriptsControlFromWitness (pasByteStr # f0) $ \natCtrl ->
              pvalueAccumulatorFromCbor (pasByteStr # f10) $ \acc ->
                plet pasByteStr $ \unB ->
                  plet pasInt $ \unI ->
                    plet (unI # f1) $ \stage ->
                      plet (unB # f2) $ \replaySched ->
                        plet (unI # f3) $ \replayCur ->
                          plet (unI # f4) $ \replayAssetCur ->
                            plet (unB # f5) $ \replayValHash ->
                              plet (unB # f6) $ \replayRemSched ->
                                plet (unI # f7) $ \outCur ->
                                  plet (unI # f8) $ \outAssetCur ->
                                    plet (unI # f9) $ \mintCur ->
                                      k
                                        ValueAndMintControl
                                          { vmcNativeControl = natCtrl
                                          , vmcStage = stage
                                          , vmcReplayScheduleHash = replaySched
                                          , vmcReplayCursor = replayCur
                                          , vmcReplayAssetCursor = replayAssetCur
                                          , vmcReplayValueHash = replayValHash
                                          , vmcReplayRemainingScheduleHash = replayRemSched
                                          , vmcOutputCursor = outCur
                                          , vmcOutputAssetCursor = outAssetCur
                                          , vmcMintCursor = mintCur
                                          , vmcValueAccumulator = acc
                                          }
        _ -> \_ -> error "pfieldsN 11 binds eleven fields"

pvalueAndMintControlFromData :: Term s PData -> (ValueAndMintControl s -> Term s r) -> Term s r
pvalueAndMintControlFromData d k =
  pfieldsN 11 (pconstrFields d) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10] -> \_ ->
      pnativeScriptsControlFromData f0 $ \natCtrl ->
        pvalueAccumulatorFromData f10 $ \acc ->
          plet pasByteStr $ \unB ->
            plet pasInt $ \unI ->
              plet (unI # f1) $ \stage ->
                plet (unB # f2) $ \replaySched ->
                  plet (unI # f3) $ \replayCur ->
                    plet (unI # f4) $ \replayAssetCur ->
                      plet (unB # f5) $ \replayValHash ->
                        plet (unB # f6) $ \replayRemSched ->
                          plet (unI # f7) $ \outCur ->
                            plet (unI # f8) $ \outAssetCur ->
                              plet (unI # f9) $ \mintCur ->
                                k
                                  ValueAndMintControl
                                    { vmcNativeControl = natCtrl
                                    , vmcStage = stage
                                    , vmcReplayScheduleHash = replaySched
                                    , vmcReplayCursor = replayCur
                                    , vmcReplayAssetCursor = replayAssetCur
                                    , vmcReplayValueHash = replayValHash
                                    , vmcReplayRemainingScheduleHash = replayRemSched
                                    , vmcOutputCursor = outCur
                                    , vmcOutputAssetCursor = outAssetCur
                                    , vmcMintCursor = mintCur
                                    , vmcValueAccumulator = acc
                                    }
    _ -> \_ -> error "pfieldsN 11 binds eleven fields"

pvalueAndMintControlToData :: ValueAndMintControl s -> Term s PData
pvalueAndMintControlToData c =
  pconstrOf
    0
    [ pnativeScriptsControlToData c.vmcNativeControl
    , pforgetData (pdata c.vmcStage)
    , pforgetData (pdata c.vmcReplayScheduleHash)
    , pforgetData (pdata c.vmcReplayCursor)
    , pforgetData (pdata c.vmcReplayAssetCursor)
    , pforgetData (pdata c.vmcReplayValueHash)
    , pforgetData (pdata c.vmcReplayRemainingScheduleHash)
    , pforgetData (pdata c.vmcOutputCursor)
    , pforgetData (pdata c.vmcOutputAssetCursor)
    , pforgetData (pdata c.vmcMintCursor)
    , pvalueAccumulatorToData c.vmcValueAccumulator
    ]

pinitialValueAccumulatorData :: Term s PData
pinitialValueAccumulatorData =
  pconstant (Constr 0 [I 0, B noRejectionCodeHash, I 0, I 0])

-- | Compile-time constant tail of @encode_value_and_mint_witness_v1@ after @native_control@.
initialValueAndMintTail :: ByteString
initialValueAndMintTail =
  let initAccCbor = "\x84\x00\x58\x20" <> noRejectionCodeHash <> "\x00\x00" -- 38 bytes
   in "\x00"
        <> "\x58\x20"
        <> emptyResolutionScheduleHash
        <> "\x00\x00"
        <> "\x58\x20"
        <> noRejectionCodeHash
        <> "\x58\x20"
        <> emptyResolutionScheduleHash
        <> "\x00\x00\x00"
        <> BS.pack [0x58, fromIntegral (BS.length initAccCbor)]
        <> initAccCbor

-- | @validation_machine/witness.encode_value_and_mint_witness_v1@.
pencodeValueAndMintWitnessV1 :: NativeScriptsControl s -> Term s PByteString
pencodeValueAndMintWitnessV1 natCtrl =
  pconstant "\x8b" <> pdefiniteBytes # pencodeNativeScriptsControlV1 natCtrl <> pconstant initialValueAndMintTail

-- 8. CEK witness control (@witness.ak:3751-3863@) -----------------------------

data CekWitnessControl s = CekWitnessControl
  { cwcControl :: NativeScriptsControl s
  , cwcContextControlCbor :: Term s PByteString
  , cwcExecutionCursor :: Term s PInteger
  , cwcCompletedCpu :: Term s PInteger
  , cwcCompletedMemory :: Term s PInteger
  , cwcActiveStateHash :: Term s PByteString
  , cwcProgramScriptHash :: Term s PByteString
  , cwcExecutionCpuLimit :: Term s PInteger
  , cwcExecutionMemoryLimit :: Term s PInteger
  , cwcPurposeKind :: Term s PInteger
  , cwcPurposeIndex :: Term s PInteger
  }

-- | @validation_machine/witness.cek_witness_control_v1@.
pcekWitnessControlV1 ::
  Term s PData ->
  (CekWitnessControl s -> Term s r) ->
  Term s r
pcekWitnessControlV1 witness k =
  pats [0] (pconstrFields witness) $ \case
    [workWitnessD] ->
      plet (pasByteStr # workWitnessD) $ \workWitness ->
        plet (pdecode # (plengthBS # workWitness) # workWitness) $ \decoded ->
          pfieldsN 11 (pasList # decoded) $ \case
            [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10] -> \more ->
              pnoMore more $
                pnativeScriptsControlFromWitness (pasByteStr # f0) $ \natCtrl ->
                  plet pasByteStr $ \unB ->
                    plet pasInt $ \unI ->
                      plet (unB # f1) $ \ctxCtrl ->
                        plet (unI # f2) $ \execCur ->
                          plet (unI # f3) $ \compCpu ->
                            plet (unI # f4) $ \compMem ->
                              plet (unB # f5) $ \activeHash ->
                                plet (unB # f6) $ \progHash ->
                                  plet (unI # f7) $ \cpuLim ->
                                    plet (unI # f8) $ \memLim ->
                                      plet (unI # f9) $ \purpKind ->
                                        plet (unI # f10) $ \purpIdx ->
                                          k
                                            CekWitnessControl
                                              { cwcControl = natCtrl
                                              , cwcContextControlCbor = ctxCtrl
                                              , cwcExecutionCursor = execCur
                                              , cwcCompletedCpu = compCpu
                                              , cwcCompletedMemory = compMem
                                              , cwcActiveStateHash = activeHash
                                              , cwcProgramScriptHash = progHash
                                              , cwcExecutionCpuLimit = cpuLim
                                              , cwcExecutionMemoryLimit = memLim
                                              , cwcPurposeKind = purpKind
                                              , cwcPurposeIndex = purpIdx
                                              }
            _ -> \_ -> error "pfieldsN 11 binds eleven fields"
    _ -> perror

pcekWitnessControlFromData :: Term s PData -> (CekWitnessControl s -> Term s r) -> Term s r
pcekWitnessControlFromData d k =
  pfieldsN 11 (pconstrFields d) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10] -> \_ ->
      pnativeScriptsControlFromData f0 $ \natCtrl ->
        plet pasByteStr $ \unB ->
          plet pasInt $ \unI ->
            plet (unB # f1) $ \ctxCtrl ->
              plet (unI # f2) $ \execCur ->
                plet (unI # f3) $ \compCpu ->
                  plet (unI # f4) $ \compMem ->
                    plet (unB # f5) $ \activeHash ->
                      plet (unB # f6) $ \progHash ->
                        plet (unI # f7) $ \cpuLim ->
                          plet (unI # f8) $ \memLim ->
                            plet (unI # f9) $ \purpKind ->
                              plet (unI # f10) $ \purpIdx ->
                                k
                                  CekWitnessControl
                                    { cwcControl = natCtrl
                                    , cwcContextControlCbor = ctxCtrl
                                    , cwcExecutionCursor = execCur
                                    , cwcCompletedCpu = compCpu
                                    , cwcCompletedMemory = compMem
                                    , cwcActiveStateHash = activeHash
                                    , cwcProgramScriptHash = progHash
                                    , cwcExecutionCpuLimit = cpuLim
                                    , cwcExecutionMemoryLimit = memLim
                                    , cwcPurposeKind = purpKind
                                    , cwcPurposeIndex = purpIdx
                                    }
    _ -> \_ -> error "pfieldsN 11 binds eleven fields"

pcekWitnessControlToData :: CekWitnessControl s -> Term s PData
pcekWitnessControlToData c =
  pconstrOf
    0
    [ pnativeScriptsControlToData c.cwcControl
    , pforgetData (pdata c.cwcContextControlCbor)
    , pforgetData (pdata c.cwcExecutionCursor)
    , pforgetData (pdata c.cwcCompletedCpu)
    , pforgetData (pdata c.cwcCompletedMemory)
    , pforgetData (pdata c.cwcActiveStateHash)
    , pforgetData (pdata c.cwcProgramScriptHash)
    , pforgetData (pdata c.cwcExecutionCpuLimit)
    , pforgetData (pdata c.cwcExecutionMemoryLimit)
    , pforgetData (pdata c.cwcPurposeKind)
    , pforgetData (pdata c.cwcPurposeIndex)
    ]

cekWitnessWellFormedBody ::
  Term s PInteger ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  CekWitnessControl s ->
  Term s PBool
cekWitnessWellFormedBody srcKind preTxCommD preCtxHashD witness cek =
  let c = cek.cwcControl
   in ptxProofCommitmentV1
        srcKind
        c.nscCompactCbor
        c.nscWitnessSetCompactCbor
        c.nscFieldPreimageLengthsCbor
        #== pasByteStr # preTxCommD
        #&& phashValidationContext c.nscContextCbor #== pasByteStr # preCtxHashD
        #&& pnativeScriptsControlIsWellFormed c
        #&& c.nscExecutionCursor #== c.nscExecutionCount
        #&& 0 #<= cek.cwcExecutionCursor
        #&& cek.cwcExecutionCursor #<= c.nscExecutionCount
        #&& 0 #<= cek.cwcCompletedCpu
        #&& 0 #<= cek.cwcCompletedMemory
        #&& pats
          [0]
          (pconstrFields witness)
          ( \case
              [wwD] ->
                pasByteStr # wwD
                  #== pencodeCekWitnessV1
                    c
                    cek.cwcContextControlCbor
                    cek.cwcExecutionCursor
                    cek.cwcCompletedCpu
                    cek.cwcCompletedMemory
                    cek.cwcActiveStateHash
                    cek.cwcExecutionCpuLimit
                    cek.cwcExecutionMemoryLimit
                    cek.cwcProgramScriptHash
                    cek.cwcPurposeKind
                    cek.cwcPurposeIndex
              _ -> perror
          )

-- | @validation_machine/witness.cek_witness_is_well_formed_v1@.
pcekWitnessIsWellFormedV1 ::
  Term s PData ->
  Term s PData ->
  CekWitnessControl s ->
  Term s PBool
pcekWitnessIsWellFormedV1 pre witness cek =
  let c = cek.cwcControl
   in pats [2, 3, 4, 5] (pconstrFields pre) $ \case
        [preTxIdD, preTxCommD, preCtxHashD, preSrcKindD] ->
          plet (pconstrTag preSrcKindD) $ \srcKind ->
            pverifyTxProofSourceV1
              srcKind
              (pasByteStr # preTxIdD)
              c.nscCompactCbor
              c.nscWitnessSetCompactCbor
              c.nscFieldPreimageLengthsCbor
              $ \_ _ ->
                cekWitnessWellFormedBody srcKind preTxCommD preCtxHashD witness cek
        _ -> perror

{- | Validator-internal @cek_witness_is_well_formed_v1@ omitting the dead
'pverifyTxProofSourceV1' check: @pre.tx_proof_commitment@ already pins the
compact transaction, witness set, and lengths verified at @CompactBinding@.
-}
pcekWitnessIsWellFormedV1Fast ::
  Term s PData ->
  Term s PData ->
  CekWitnessControl s ->
  Term s PBool
pcekWitnessIsWellFormedV1Fast pre witness cek =
  pats [3, 4, 5] (pconstrFields pre) $ \case
    [preTxCommD, preCtxHashD, preSrcKindD] ->
      plet (pconstrTag preSrcKindD) $ \srcKind ->
        cekWitnessWellFormedBody srcKind preTxCommD preCtxHashD witness cek
    _ -> perror

-- | @validation_machine/witness.cek_control_is_finish_v1@.
pcekControlIsFinishV1 :: CekWitnessControl s -> Term s PBool
pcekControlIsFinishV1 cek =
  cek.cwcActiveStateHash #== pconstant ""
    #&& cek.cwcContextControlCbor #== pconstant ""
    #&& cek.cwcExecutionCursor #== cek.cwcControl.nscExecutionCount

-- | @validation_machine/witness.cek_control_is_execution_selection_v1@.
pcekControlIsExecutionSelectionV1 :: CekWitnessControl s -> Term s PBool
pcekControlIsExecutionSelectionV1 cek =
  cek.cwcActiveStateHash #== pconstant ""
    #&& cek.cwcContextControlCbor #== pconstant ""
    #&& cek.cwcExecutionCursor #/= cek.cwcControl.nscExecutionCount

-- | @validation_machine/witness.cek_control_is_context_step_v1@.
pcekControlIsContextStepV1 :: CekWitnessControl s -> Term s PBool
pcekControlIsContextStepV1 cek =
  cek.cwcActiveStateHash #== pconstant ""
    #&& pinvert (cek.cwcContextControlCbor #== pconstant "")

-- | @validation_machine/witness.cek_control_is_core_step_v1@.
pcekControlIsCoreStepV1 :: CekWitnessControl s -> Term s PBool
pcekControlIsCoreStepV1 cek = pinvert (cek.cwcActiveStateHash #== pconstant "")

-- | Data-level @cek_control_is_finish_v1@ (reads only fields 0,1,2,5 and control field 20).
pcekControlDataIsFinishV1 :: Term s (PData :--> PBool)
pcekControlDataIsFinishV1 = phoistAcyclic $ plam $ \cekD ->
  pats [0, 1, 2, 5] (pconstrFields cekD) $ \case
    [ctrlD, ctxCtrlD, execCurD, activeHashD] ->
      pasByteStr # activeHashD #== pconstant ""
        #&& pasByteStr # ctxCtrlD #== pconstant ""
        #&& pasInt # execCurD #== pasInt # pat 20 (pconstrFields ctrlD)
    _ -> perror

-- | Data-level @cek_control_is_execution_selection_v1@ (reads only fields 0,1,2,5 and control field 20).
pcekControlDataIsExecutionSelectionV1 :: Term s (PData :--> PBool)
pcekControlDataIsExecutionSelectionV1 = phoistAcyclic $ plam $ \cekD ->
  pats [0, 1, 2, 5] (pconstrFields cekD) $ \case
    [ctrlD, ctxCtrlD, execCurD, activeHashD] ->
      pasByteStr # activeHashD #== pconstant ""
        #&& pasByteStr # ctxCtrlD #== pconstant ""
        #&& pasInt # execCurD #/= pasInt # pat 20 (pconstrFields ctrlD)
    _ -> perror

-- | Data-level @cek_control_is_context_step_v1@ (reads only fields 1,5).
pcekControlDataIsContextStepV1 :: Term s (PData :--> PBool)
pcekControlDataIsContextStepV1 = phoistAcyclic $ plam $ \cekD ->
  pats [1, 5] (pconstrFields cekD) $ \case
    [ctxCtrlD, activeHashD] ->
      pasByteStr # activeHashD #== pconstant ""
        #&& pinvert (pasByteStr # ctxCtrlD #== pconstant "")
    _ -> perror

-- | Data-level @cek_control_is_core_step_v1@ (reads only field 5).
pcekControlDataIsCoreStepV1 :: Term s (PData :--> PBool)
pcekControlDataIsCoreStepV1 = phoistAcyclic $ plam $ \cekD ->
  pinvert (pasByteStr # pat 5 (pconstrFields cekD) #== pconstant "")
