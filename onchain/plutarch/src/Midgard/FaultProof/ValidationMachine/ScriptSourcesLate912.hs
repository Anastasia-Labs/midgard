{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-machine @ScriptSources@ late stages (Part 2: stages 9–12 +
redeemer descriptor yield & step semantics), porting lines 1109–2474 of
@onchain/aiken/lib/midgard/validation-machine/script-sources-late-stages.ak@:

* Stage 9 (source scan):
  'pscriptSourcesStageNine',
  'pverifyScriptSourcesStageNineMismatchSemanticsV1',
  'pverifyScriptSourcesStageNineNativeMatchSemanticsV1',
  'pverifyScriptSourcesStageNineEffectfulMatchSemanticsV1',
  'pverifyScriptSourcesStageNineMissingSemanticsV1';
* Stage 10 (redeemer match/mismatch/missing):
  'predeemerDescriptorMatchesCurrentPurpose',
  'pscriptSourcesStageTen',
  'pverifyScriptSourcesStageTenMissingSemanticsV1';
* Stage 11 (unused inline witness audit):
  'pscriptSourcesStageEleven',
  'pverifyScriptSourcesStageElevenFinishSemanticsV1',
  'pverifyScriptSourcesStageElevenSourceSemanticsV1';
* Stage 12 (unused redeemer audit & @NativeScripts@ handoff):
  'pscriptSourcesStageTwelve',
  'pverifyScriptSourcesStageTwelveFinishSemanticsV1';
* Split redeemer descriptor yield & step verifiers:
  'pverifyDescriptorStepClaim',
  'pverifyDescriptorMatch',
  'pverifyDescriptorMismatch',
  'pverifyDescriptorUsed',
  'pverifyDescriptorBeginTen',
  'pverifyDescriptorBeginTwelve'.

Optimization notes:

* All split validators use 'withDiscoveryFrame' from "ScriptSourcesLate78" so
  the 29-item prefix and discovery CBOR are encoded once per step instead of
  twice.
* Stage-9 native/effectful match verifiers compute @source_descriptor_leaf_hash@
  once instead of twice.
* Stage-10/12 begin verifiers call 'RedeemerItem.pinitialControlHash' directly,
  avoiding constructing an intermediate 16-field @RedeemerItemProofControlV1@
  record and avoiding linking @CekData.Traverse@.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSourcesLate912 (
  -- * Stage 9 verifiers
  pscriptSourcesStageNine,
  pverifyScriptSourcesStageNineMismatchSemanticsV1,
  pverifyScriptSourcesStageNineNativeMatchSemanticsV1,
  pverifyScriptSourcesStageNineEffectfulMatchSemanticsV1,
  pverifyScriptSourcesStageNineMissingSemanticsV1,

  -- * Stage 10 verifiers
  predeemerDescriptorMatchesCurrentPurpose,
  pscriptSourcesStageTen,
  pverifyScriptSourcesStageTenMissingSemanticsV1,

  -- * Stage 11 verifiers
  pscriptSourcesStageEleven,
  pverifyScriptSourcesStageElevenFinishSemanticsV1,
  pverifyScriptSourcesStageElevenSourceSemanticsV1,

  -- * Stage 12 verifiers
  pscriptSourcesStageTwelve,
  pverifyScriptSourcesStageTwelveFinishSemanticsV1,

  -- * Split descriptor yield & step verifiers
  pverifyDescriptorStepClaim,
  pverifyDescriptorMatch,
  pverifyDescriptorMismatch,
  pverifyDescriptorUsed,
  pverifyDescriptorBeginTen,
  pverifyDescriptorBeginTwelve,
) where

import Midgard.FaultProof.ValidationMachine.ScriptSources.RedeemerItem qualified as RedeemerItem
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  auxNoAuxiliaryWitness,
  auxRedeemerItemStepWitness,
 )
import Midgard.FaultProof.ValidationMachine.ScriptSourcesLate78 (
  DiscoveryFrame (..),
  auxRedeemerScanBeginWitness,
  auxScriptSourceScanWitness,
  pdiscoveryCommonBound,
  pscriptDiscoverySuccessorIsExact,
  reasonRedeemerMissing,
  reasonScriptSourceMissing,
  reasonUnusedRedeemer,
  reasonUnusedScriptWitness,
  withDiscoveryFrame,
 )
import Midgard.FaultProof.ValidationMachine.Shared (prejectedSuccessorIsExact)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  pappendScriptExecution,
  pcurrentScriptPurposeLeaf,
  predeemerPointerMatchesPurposeV1,
  pscriptDiscoveryBit,
  pscriptDiscoveryBitmapHas,
  pscriptDiscoveryBitmapInsert,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPostResolve (
  pencodeNativeScriptsWitnessV1,
 )
import Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  presetScriptDiscoveryCurrentData,
  pscriptSourcesRedeemerScanControlFromWitness,
  pscriptSourcesStageElevenControlFromWitness,
  pscriptSourcesStageNineControlFromWitness,
  pscriptSourcesStageTenControlFromWitness,
  pscriptSourcesStageTwelveControlFromWitness,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phashWorkWitness,
  phaseNativeScripts,
 )
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseInt,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pinvert,
  pisNone,
  pnoMore,
  (#&&),
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptProof (predeemerItemLeafHash, psourceDescriptorLeafHash)
import Midgard.Lib.ScriptSourceOrder (pscriptSourcePhysicalIndex)
import Midgard.Lib.ValidationMerkle (pfrontierIsWellFormed, pverifyMembership)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Internal discovery-record update helpers -------------------------------------

-- | Set fields of a 15-field @ScriptDiscoveryControlV1@ via index replacements.
setAt :: Int -> a -> [a] -> [a]
setAt idx v xs = take idx xs <> [v] <> drop (idx + 1) xs

withDisc15 :: Term s PData -> ([Term s PData] -> Term s r) -> Term s r
withDisc15 discD k = pfieldsN 15 (pconstrFields discD) $ \fs _ -> k fs

mkDisc15 :: [Term s PData] -> Term s PData
mkDisc15 = pconstrOf 0

pdeserialiseData :: Term s (PByteString :--> PData)
pdeserialiseData = phoistAcyclic $ plam $ \bs -> pdecode # pconstant dataBound # bs

-- | Compute @source_descriptor_leaf_hash@ and verify source membership once.
pauthSourceLeaf ::
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> Term s PBool -> Term s r) ->
  Term s r
pauthSourceLeaf ctrlD expectedIdx srcIdx originKind srcKey langTag sh totLen comm sibs k =
  pats [9, 10] (pconstrFields ctrlD) $ \case
    [srcCntD, srcPeaksD] ->
      plet (psourceDescriptorLeafHash pdeserialiseData originKind srcKey langTag sh totLen comm) $ \leaf ->
        k
          leaf
          ( srcIdx #== expectedIdx
              #&& pverifyMembership # (pasInt # srcCntD) # (pasList # srcPeaksD) # srcIdx # leaf # sibs
          )
    _ -> perror

-- | Stage-9 reference-first physical source index.
pstage9PhysIdx :: Term s PData -> Term s PInteger
pstage9PhysIdx ctrlD =
  pats [9, 23, 26] (pconstrFields ctrlD) $ \case
    [srcCntD, inlCntD, discD] ->
      pscriptSourcePhysicalIndex (pasInt # inlCntD) (pasInt # srcCntD) (pasInt # pat 1 (pconstrFields discD))
    _ -> perror

-- | Build completed discovery state after a native match (stage 9) or redeemer match (stage 10).
pcompleteExecutionDisc ::
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PData ->
  Term s PData
pcompleteExecutionDisc discD nextInlBmp nextRedBmp builtExecD =
  withDisc15 discD $ \fs ->
    pfieldsN 2 (pconstrFields builtExecD) $ \case
      [execCntD, execPeaksD] -> \_ ->
        presetScriptDiscoveryCurrentData
          # mkDisc15
            ( setAt 0 (pI (pasInt # (fs !! 0) + 1)) $
                setAt 10 (pI nextInlBmp) $
                  setAt 11 (pI nextRedBmp) $
                    setAt 13 execCntD $
                      setAt 14 execPeaksD fs
            )
      _ -> \_ -> perror

-- | Decode a @Bool@ Data (@Constr 0 []@ -> False, @Constr 1 []@ -> True).
pboolFromData :: Term s PData -> Term s PBool
pboolFromData bD = pconstr bD $ \t fs -> pnoMore fs (pcaseInt t [pconstant False, pconstant True])

-- Stage 9 ----------------------------------------------------------------------

pstage9ControlBound :: Term s PData -> Term s PData -> Term s PBool -> Term s PBool
pstage9ControlBound pre ctrlD frameExact =
  pdiscoveryCommonBound
    pre
    ctrlD
    9
    ( \srcCnt redCnt purpCnt discD ->
        pfieldsN 15 (pconstrFields discD) $ \case
          [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, _, _, _, eCntD, ePeaksD] -> \_ ->
            plet (pasInt # pCurD) $ \pCur ->
              plet (pasInt # cpKindD) $ \cpKind ->
                pCur #< purpCnt
                  #&& pasInt # sCurD #<= srcCnt
                  #&& pasInt # rCurD #<= redCnt
                  #&& pasInt # eCntD #== pCur
                  #&& pfrontierIsWellFormed # pCur # (pasList # ePeaksD)
                  #&& 0 #<= cpKind
                  #&& cpKind #<= 3
                  #&& 0 #<= pasInt # cpIdxD
                  #&& plengthBS # (pasByteStr # cShD) #== 28
                  #&& pinvert (pasByteStr # cSubD #== pconstant "")
                  #&& pasInt # mSrcD #== (-1)
                  #&& pasInt # mLangD #== (-1)
                  #&& pasByteStr # mLeafD #== pconstant ""
                  #&& frameExact
          _ -> \_ -> perror
    )

pstage9EffectfulNextDisc ::
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData
pstage9EffectfulNextDisc discD srcIdx langTag srcLeaf nextInlBmp =
  withDisc15 discD $ \fs ->
    mkDisc15 $
      setAt 1 (pI (pasInt # (fs !! 1) + 1)) $
        setAt 2 (pconstant (PD.I 0)) $
          setAt 7 (pI srcIdx) $
            setAt 8 (pI langTag) $
              setAt 9 (pB srcLeaf) $
                setAt 10 (pI nextInlBmp) fs

pstage9MismatchNextDisc :: Term s PData -> Term s PData
pstage9MismatchNextDisc discD =
  withDisc15 discD $ \fs ->
    mkDisc15 $ setAt 1 (pI (pasInt # (fs !! 1) + 1)) fs

-- | @script_sources_stage_nine@.
pscriptSourcesStageNine :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageNine = phoistAcyclic $ plam $ \pre witness auxiliary ctrlD ->
  pats [9, 26] (pconstrFields ctrlD) $ \case
    [srcCntD, discD] ->
      withDisc15 discD $ \dfs ->
        plet (pasInt # (dfs !! 1)) $ \sCur ->
          pif
            (sCur #== pasInt # srcCntD)
            ( auxiliary #== pconstant (PD.Constr auxNoAuxiliaryWitness [])
                #&& prejectedSuccessorIsExact
                  # pre
                  # pat 1 (pconstrFields witness)
                  # pconstrOf reasonScriptSourceMissing [dfs !! 3, dfs !! 4]
            )
            ( pconstr auxiliary $ \aTag aFs ->
                pguard (aTag #== pconstant auxScriptSourceScanWitness) $
                  pfieldsN 8 aFs $ \case
                    [siD, okD, skD, ltD, shD, tlD, icD, sibsD] -> \_ ->
                      plet (pasInt # siD) $ \srcIdx ->
                        plet (pasInt # okD) $ \originKind ->
                          plet (pasInt # ltD) $ \langTag ->
                            plet (pasByteStr # shD) $ \sh ->
                              pauthSourceLeaf ctrlD (pstage9PhysIdx ctrlD) srcIdx originKind (pasByteStr # skD) langTag sh (pasInt # tlD) (pasByteStr # icD) (pasList # sibsD) $ \srcLeaf authOk ->
                                pif
                                  authOk
                                  ( pif
                                      (sh #== pasByteStr # (dfs !! 5))
                                      ( plet (pasInt # (dfs !! 10)) $ \oldInl ->
                                          plet (pif (originKind #== 0) (pscriptDiscoveryBitmapInsert # oldInl # srcIdx) oldInl) $ \nextInl ->
                                            pif
                                              (langTag #== 0)
                                              ( plet (pappendScriptExecution # discD # (pcurrentScriptPurposeLeaf # discD) # srcLeaf # 0 # pconstant "") $ \nextExec ->
                                                  pscriptDiscoverySuccessorIsExact
                                                    # pre
                                                    # witness
                                                    # ctrlD
                                                    # 8
                                                    # pcompleteExecutionDisc discD nextInl (pasInt # (dfs !! 11)) nextExec
                                              )
                                              ( pscriptDiscoverySuccessorIsExact
                                                  # pre
                                                  # witness
                                                  # ctrlD
                                                  # 10
                                                  # pstage9EffectfulNextDisc discD srcIdx langTag srcLeaf nextInl
                                              )
                                      )
                                      ( pscriptDiscoverySuccessorIsExact
                                          # pre
                                          # witness
                                          # ctrlD
                                          # 9
                                          # pstage9MismatchNextDisc discD
                                      )
                                  )
                                  (pconstant False)
                    _ -> \_ -> perror
            )
    _ -> perror

-- | @verify_script_sources_stage_nine_mismatch_semantics_v1@.
pverifyScriptSourcesStageNineMismatchSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyScriptSourcesStageNineMismatchSemanticsV1 = phoistAcyclic $
  plam $ \pre witness srcIdx originKind srcKey langTag sh totLen comm sibs ->
    plet (pscriptSourcesStageNineControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
      withDiscoveryFrame witness ctrlD $ \df ->
        pats [9, 26] (pconstrFields ctrlD) $ \case
          [srcCntD, discD] ->
            pats [1, 5] (pconstrFields discD) $ \case
              [sCurD, curShD] ->
                pstage9ControlBound pre ctrlD df.dfFrameExact
                  #&& pasInt # sCurD #< pasInt # srcCntD
                  #&& pauthSourceLeaf
                    ctrlD
                    (pstage9PhysIdx ctrlD)
                    srcIdx
                    originKind
                    srcKey
                    langTag
                    sh
                    totLen
                    comm
                    sibs
                    ( \_ authOk ->
                        authOk
                          #&& pinvert (sh #== pasByteStr # curShD)
                          #&& df.dfSuccessor pre witness 9 (pstage9MismatchNextDisc discD)
                    )
              _ -> perror
          _ -> perror

-- | @verify_script_sources_stage_nine_native_match_semantics_v1@.
pverifyScriptSourcesStageNineNativeMatchSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyScriptSourcesStageNineNativeMatchSemanticsV1 = phoistAcyclic $
  plam $ \pre witness srcIdx originKind srcKey sh totLen comm sibs ->
    plet (pscriptSourcesStageNineControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
      withDiscoveryFrame witness ctrlD $ \df ->
        pats [9, 26] (pconstrFields ctrlD) $ \case
          [srcCntD, discD] ->
            pats [1, 5, 10, 11] (pconstrFields discD) $ \case
              [sCurD, curShD, inlBmpD, redBmpD] ->
                pauthSourceLeaf ctrlD (pstage9PhysIdx ctrlD) srcIdx originKind srcKey 0 sh totLen comm sibs $ \srcLeaf authOk ->
                  pstage9ControlBound pre ctrlD df.dfFrameExact
                    #&& pasInt # sCurD #< pasInt # srcCntD
                    #&& authOk
                    #&& sh #== pasByteStr # curShD
                    #&& plet (pasInt # inlBmpD)
                      ( \oldInl ->
                          plet (pif (originKind #== 0) (pscriptDiscoveryBitmapInsert # oldInl # srcIdx) oldInl) $ \nextInl ->
                            plet (pappendScriptExecution # discD # (pcurrentScriptPurposeLeaf # discD) # srcLeaf # 0 # pconstant "") $ \nextExec ->
                              df.dfSuccessor pre witness 8 (pcompleteExecutionDisc discD nextInl (pasInt # redBmpD) nextExec)
                      )
              _ -> perror
          _ -> perror

-- | @verify_script_sources_stage_nine_effectful_match_semantics_v1@.
pverifyScriptSourcesStageNineEffectfulMatchSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyScriptSourcesStageNineEffectfulMatchSemanticsV1 = phoistAcyclic $
  plam $ \pre witness srcIdx originKind srcKey langTag sh totLen comm sibs ->
    plet (pscriptSourcesStageNineControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
      withDiscoveryFrame witness ctrlD $ \df ->
        pats [9, 26] (pconstrFields ctrlD) $ \case
          [srcCntD, discD] ->
            pats [1, 5, 10] (pconstrFields discD) $ \case
              [sCurD, curShD, inlBmpD] ->
                (langTag #== 3 #|| langTag #== 128)
                  #&& pstage9ControlBound pre ctrlD df.dfFrameExact
                  #&& pasInt # sCurD #< pasInt # srcCntD
                  #&& pauthSourceLeaf
                    ctrlD
                    (pstage9PhysIdx ctrlD)
                    srcIdx
                    originKind
                    srcKey
                    langTag
                    sh
                    totLen
                    comm
                    sibs
                    ( \srcLeaf authOk ->
                        authOk
                          #&& sh #== pasByteStr # curShD
                          #&& plet (pasInt # inlBmpD)
                            ( \oldInl ->
                                plet (pif (originKind #== 0) (pscriptDiscoveryBitmapInsert # oldInl # srcIdx) oldInl) $ \nextInl ->
                                  df.dfSuccessor pre witness 10 (pstage9EffectfulNextDisc discD srcIdx langTag srcLeaf nextInl)
                            )
                    )
              _ -> perror
          _ -> perror

-- | @verify_script_sources_stage_nine_missing_semantics_v1@.
pverifyScriptSourcesStageNineMissingSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageNineMissingSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  plet (pscriptSourcesStageNineControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [9, 26] (pconstrFields ctrlD) $ \case
        [srcCntD, discD] ->
          pats [1, 3, 4] (pconstrFields discD) $ \case
            [sCurD, cpKindD, cpIdxD] ->
              pstage9ControlBound pre ctrlD df.dfFrameExact
                #&& pasInt # sCurD #== pasInt # srcCntD
                #&& prejectedSuccessorIsExact
                  # pre
                  # pat 1 (pconstrFields witness)
                  # pconstrOf reasonScriptSourceMissing [cpKindD, cpIdxD]
            _ -> perror
        _ -> perror

-- Stage 10 ---------------------------------------------------------------------

-- | @redeemer_descriptor_matches_current_purpose(descriptor, discovery)@.
predeemerDescriptorMatchesCurrentPurpose :: Term s (PData :--> PData :--> PBool)
predeemerDescriptorMatchesCurrentPurpose = phoistAcyclic $ plam $ \descD discD ->
  pats [4, 5] (pconstrFields descD) $ \case
    [purpTagD, ptrIdxD] ->
      pats [3, 4] (pconstrFields discD) $ \case
        [cpKindD, cpIdxD] ->
          predeemerPointerMatchesPurposeV1
            # (pasInt # cpKindD)
            # (pasInt # cpIdxD)
            # (pasInt # purpTagD)
            # (pasInt # ptrIdxD)
        _ -> perror
    _ -> perror

pstage10ControlBound :: Term s PData -> Term s PData -> Term s PBool -> Term s PBool
pstage10ControlBound pre ctrlD frameExact =
  frameExact
    #&& pdiscoveryCommonBound
      pre
      ctrlD
      10
      ( \srcCnt redCnt purpCnt discD ->
          pfieldsN 15 (pconstrFields discD) $ \case
            [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, _, eCntD, ePeaksD] -> \_ ->
              plet (pasInt # pCurD) $ \pCur ->
                plet (pasInt # sCurD) $ \sCur ->
                  plet (pasInt # rCurD) $ \rCur ->
                    plet (pasInt # cpKindD) $ \cpKind ->
                      plet (pasInt # mSrcD) $ \mSrc ->
                        plet (pasInt # mLangD) $ \mLang ->
                          plet (pasInt # inlBmpD) $ \inlBmp ->
                            plet (pasInt # redBmpD) $ \redBmp ->
                              pCur #< purpCnt
                                #&& 0 #<= sCur
                                #&& sCur #<= srcCnt
                                #&& 0 #<= rCur
                                #&& rCur #<= redCnt
                                #&& pasInt # eCntD #== pCur
                                #&& pfrontierIsWellFormed # pCur # (pasList # ePeaksD)
                                #&& 0 #<= cpKind
                                #&& cpKind #<= 3
                                #&& 0 #<= pasInt # cpIdxD
                                #&& plengthBS # (pasByteStr # cShD) #== 28
                                #&& pinvert (pasByteStr # cSubD #== pconstant "")
                                #&& 0 #<= mSrc
                                #&& mSrc #< srcCnt
                                #&& (mLang #== 3 #|| mLang #== 128)
                                #&& plengthBS # (pasByteStr # mLeafD) #== 32
                                #&& 0 #<= inlBmp
                                #&& inlBmp #< pscriptDiscoveryBit # srcCnt
                                #&& 0 #<= redBmp
                                #&& redBmp #< pscriptDiscoveryBit # redCnt
            _ -> \_ -> perror
      )

-- | Update discovery with new @redeemer_item_control_hash@ (same cursor).
psetRedHashDisc :: Term s PData -> Term s PByteString -> Term s PData
psetRedHashDisc discD h = withDisc15 discD $ \fs -> mkDisc15 (setAt 12 (pB h) fs)

-- | Advance @redeemer_cursor = itemIdx + 1@ and clear @redeemer_item_control_hash = ""@.
padvanceRedCursorDisc :: Term s PData -> Term s PInteger -> Term s PData
padvanceRedCursorDisc discD itemIdx =
  withDisc15 discD $ \fs ->
    mkDisc15 $ setAt 2 (pI (itemIdx + 1)) $ setAt 12 (pconstant (PD.B "")) fs

-- | Shared monolithic begin-redeemer step (stages 10 & 12).
pmonolithicRedeemerBegin ::
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PBool
pmonolithicRedeemerBegin pre witness auxiliary ctrlD stageVal =
  pconstr auxiliary $ \aTag aFs ->
    pguard (aTag #== pconstant auxRedeemerScanBeginWitness) $
      pfieldsN 5 aFs $ \case
        [iiD, icD, tlD, commD, sibsD] -> \_ ->
          pats [11, 12, 26] (pconstrFields ctrlD) $ \case
            [redCntD, redPeaksD, discD] ->
              plet (pasInt # iiD) $ \itemIdx ->
                plet (pasInt # icD) $ \itemCnt ->
                  plet (pasInt # tlD) $ \totLen ->
                    plet (pasByteStr # commD) $ \comm ->
                      plet (pasInt # redCntD) $ \redCnt ->
                        plet (RedeemerItem.pinitialControlHash # pconstant RedeemerItem.modeDescriptor # itemIdx # itemCnt # totLen # comm # (-1) # (-1)) $ \initHash ->
                          itemIdx #== pasInt # pat 2 (pconstrFields discD)
                            #&& itemCnt #== redCnt
                            #&& pverifyMembership # redCnt # (pasList # redPeaksD) # itemIdx # predeemerItemLeafHash itemIdx totLen comm # (pasList # sibsD)
                            #&& pscriptDiscoverySuccessorIsExact # pre # witness # ctrlD # stageVal # psetRedHashDisc discD initHash
            _ -> perror
        _ -> \_ -> perror

-- | @script_sources_stage_ten@.
pscriptSourcesStageTen :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageTen = phoistAcyclic $ plam $ \pre witness auxiliary ctrlD ->
  pats [11, 26] (pconstrFields ctrlD) $ \case
    [redCntD, discD] ->
      plet (pasInt # redCntD) $ \redCnt ->
        pats [2, 3, 4, 8, 9, 10, 11, 12] (pconstrFields discD) $ \case
          [rCurD, cpKindD, cpIdxD, mLangD, mLeafD, inlBmpD, redBmpD, redHashD] ->
            plet (pasInt # rCurD) $ \rCur ->
              plet (pasByteStr # redHashD) $ \redHash ->
                pif
                  (rCur #== redCnt)
                  ( redHash #== pconstant ""
                      #&& auxiliary #== pconstant (PD.Constr auxNoAuxiliaryWitness [])
                      #&& prejectedSuccessorIsExact
                        # pre
                        # pat 1 (pconstrFields witness)
                        # pconstrOf reasonRedeemerMissing [cpKindD, cpIdxD]
                  )
                  ( pif
                      (redHash #== pconstant "")
                      (pmonolithicRedeemerBegin pre witness auxiliary ctrlD 10)
                      ( pconstr auxiliary $ \aTag aFs ->
                          pguard (aTag #== pconstant auxRedeemerItemStepWitness) $
                            pfieldsN 3 aFs $ \case
                              [rcOptD, itemCtrlD, itemWitD] -> \_ ->
                                pguard (pisNone # rcOptD) $
                                  pats [1, 3, 4] (pconstrFields itemCtrlD) $ \case
                                    [icModeD, icIdxD, icCntD] ->
                                      plet
                                        ( pasInt # icModeD #== pconstant RedeemerItem.modeDescriptor
                                            #&& pasInt # icIdxD #== rCur
                                            #&& pasInt # icCntD #== redCnt
                                            #&& RedeemerItem.phashControlV1 # itemCtrlD #== redHash
                                        )
                                        $ \curMatches ->
                                          pmatch (RedeemerItem.pstepV1 # itemCtrlD # itemWitD) $ \case
                                            PNothing -> pconstant False
                                            PJust stepRes ->
                                              pconstr stepRes $ \srTag srFs ->
                                                pif
                                                  (srTag #== 0)
                                                  ( plet (pat 0 srFs) $ \nextCtrlD ->
                                                      pif
                                                        (pasInt # pat 2 (pconstrFields nextCtrlD) #== pconstant RedeemerItem.stageTerminal)
                                                        ( pmatch (RedeemerItem.pdescriptorV1 # nextCtrlD) $ \case
                                                            PNothing -> pconstant False
                                                            PJust descD ->
                                                              pats [0, 2, 3] (pconstrFields descD) $ \case
                                                                [dIdxD, dLenD, dCommD] ->
                                                                  plet (pasInt # dIdxD) $ \dIdx ->
                                                                    pif
                                                                      (predeemerDescriptorMatchesCurrentPurpose # descD # discD)
                                                                      ( plet (predeemerItemLeafHash dIdx (pasInt # dLenD) (pasByteStr # dCommD)) $ \rLeaf ->
                                                                          plet (pappendScriptExecution # discD # (pcurrentScriptPurposeLeaf # discD) # (pasByteStr # mLeafD) # (pasInt # mLangD) # rLeaf) $ \nextExec ->
                                                                            plet (pscriptDiscoveryBitmapInsert # (pasInt # redBmpD) # dIdx) $ \nextRedBmp ->
                                                                              curMatches
                                                                                #&& pscriptDiscoverySuccessorIsExact
                                                                                  # pre
                                                                                  # witness
                                                                                  # ctrlD
                                                                                  # 8
                                                                                  # pcompleteExecutionDisc discD (pasInt # inlBmpD) nextRedBmp nextExec
                                                                      )
                                                                      ( curMatches
                                                                          #&& pscriptDiscoverySuccessorIsExact
                                                                            # pre
                                                                            # witness
                                                                            # ctrlD
                                                                            # 10
                                                                            # padvanceRedCursorDisc discD dIdx
                                                                      )
                                                                _ -> perror
                                                        )
                                                        ( curMatches
                                                            #&& pscriptDiscoverySuccessorIsExact
                                                              # pre
                                                              # witness
                                                              # ctrlD
                                                              # 10
                                                              # psetRedHashDisc discD (RedeemerItem.phashControlV1 # nextCtrlD)
                                                        )
                                                  )
                                                  (pconstant False)
                                    _ -> perror
                              _ -> \_ -> perror
                      )
                  )
          _ -> perror
    _ -> perror

-- | @verify_script_sources_stage_ten_missing_semantics_v1@.
pverifyScriptSourcesStageTenMissingSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageTenMissingSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  plet (pscriptSourcesStageTenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [11, 26] (pconstrFields ctrlD) $ \case
        [redCntD, discD] ->
          pats [2, 3, 4] (pconstrFields discD) $ \case
            [rCurD, cpKindD, cpIdxD] ->
              pstage10ControlBound pre ctrlD df.dfFrameExact
                #&& pasInt # rCurD #== pasInt # redCntD
                #&& prejectedSuccessorIsExact
                  # pre
                  # pat 1 (pconstrFields witness)
                  # pconstrOf reasonRedeemerMissing [cpKindD, cpIdxD]
            _ -> perror
        _ -> perror

-- Stage 11 ---------------------------------------------------------------------

pstage11ControlBound :: Term s PData -> Term s PData -> Term s PBool -> Term s PBool
pstage11ControlBound pre ctrlD frameExact =
  frameExact
    #&& pdiscoveryCommonBound
      pre
      ctrlD
      11
      ( \srcCnt redCnt purpCnt discD ->
          pfieldsN 15 (pconstrFields discD) $ \case
            [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, _, eCntD, ePeaksD] -> \_ ->
              plet (pasInt # pCurD) $ \pCur ->
                plet (pasInt # sCurD) $ \sCur ->
                  plet (pasInt # rCurD) $ \rCur ->
                    plet (pasInt # inlBmpD) $ \inlBmp ->
                      plet (pasInt # redBmpD) $ \redBmp ->
                        purpCnt #== pCur
                          #&& 0 #<= sCur
                          #&& sCur #<= srcCnt
                          #&& 0 #<= rCur
                          #&& rCur #<= redCnt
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

pstage11FinishNextDisc :: Term s PData -> Term s PData
pstage11FinishNextDisc discD =
  withDisc15 discD $ \fs -> mkDisc15 (setAt 2 (pconstant (PD.I 0)) fs)

pstage11SourceNextDisc :: Term s PData -> Term s PInteger -> Term s PData
pstage11SourceNextDisc discD srcIdx =
  withDisc15 discD $ \fs -> mkDisc15 (setAt 1 (pI (srcIdx + 1)) fs)

-- | @script_sources_stage_eleven@.
pscriptSourcesStageEleven :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageEleven = phoistAcyclic $ plam $ \pre witness auxiliary ctrlD ->
  pats [9, 26] (pconstrFields ctrlD) $ \case
    [srcCntD, discD] ->
      pats [1, 10] (pconstrFields discD) $ \case
        [sCurD, inlBmpD] ->
          plet (pasInt # sCurD) $ \sCur ->
            pif
              (sCur #== pasInt # srcCntD)
              ( auxiliary #== pconstant (PD.Constr auxNoAuxiliaryWitness [])
                  #&& pscriptDiscoverySuccessorIsExact # pre # witness # ctrlD # 12 # pstage11FinishNextDisc discD
              )
              ( pconstr auxiliary $ \aTag aFs ->
                  pguard (aTag #== pconstant auxScriptSourceScanWitness) $
                    pfieldsN 8 aFs $ \case
                      [siD, okD, skD, ltD, shD, tlD, icD, sibsD] -> \_ ->
                        plet (pasInt # siD) $ \srcIdx ->
                          plet (pasInt # okD) $ \originKind ->
                            pauthSourceLeaf ctrlD sCur srcIdx originKind (pasByteStr # skD) (pasInt # ltD) (pasByteStr # shD) (pasInt # tlD) (pasByteStr # icD) (pasList # sibsD) $ \_ authOk ->
                              pif
                                authOk
                                ( pif
                                    (originKind #== 0 #&& pinvert (pscriptDiscoveryBitmapHas # (pasInt # inlBmpD) # srcIdx))
                                    ( prejectedSuccessorIsExact
                                        # pre
                                        # pat 1 (pconstrFields witness)
                                        # pconstrOf reasonUnusedScriptWitness [pI srcIdx]
                                    )
                                    ( pscriptDiscoverySuccessorIsExact
                                        # pre
                                        # witness
                                        # ctrlD
                                        # 11
                                        # pstage11SourceNextDisc discD srcIdx
                                    )
                                )
                                (pconstant False)
                      _ -> \_ -> perror
              )
        _ -> perror
    _ -> perror

-- | @verify_script_sources_stage_eleven_finish_semantics_v1@.
pverifyScriptSourcesStageElevenFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageElevenFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  plet (pscriptSourcesStageElevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [9, 26] (pconstrFields ctrlD) $ \case
        [srcCntD, discD] ->
          pstage11ControlBound pre ctrlD df.dfFrameExact
            #&& pasInt # pat 1 (pconstrFields discD) #== pasInt # srcCntD
            #&& df.dfSuccessor pre witness 12 (pstage11FinishNextDisc discD)
        _ -> perror

-- | @verify_script_sources_stage_eleven_source_semantics_v1@.
pverifyScriptSourcesStageElevenSourceSemanticsV1 ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyScriptSourcesStageElevenSourceSemanticsV1 = phoistAcyclic $
  plam $ \pre witness srcIdx originKind srcKey langTag sh totLen comm sibs ->
    plet (pscriptSourcesStageElevenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
      withDiscoveryFrame witness ctrlD $ \df ->
        pats [9, 26] (pconstrFields ctrlD) $ \case
          [srcCntD, discD] ->
            pats [1, 10] (pconstrFields discD) $ \case
              [sCurD, inlBmpD] ->
                plet (pasInt # sCurD) $ \sCur ->
                  pstage11ControlBound pre ctrlD df.dfFrameExact
                    #&& sCur #< pasInt # srcCntD
                    #&& pauthSourceLeaf
                      ctrlD
                      sCur
                      srcIdx
                      originKind
                      srcKey
                      langTag
                      sh
                      totLen
                      comm
                      sibs
                      ( \_ authOk ->
                          authOk
                            #&& pif
                              (originKind #== 0 #&& pinvert (pscriptDiscoveryBitmapHas # (pasInt # inlBmpD) # srcIdx))
                              ( prejectedSuccessorIsExact
                                  # pre
                                  # pat 1 (pconstrFields witness)
                                  # pconstrOf reasonUnusedScriptWitness [pI srcIdx]
                              )
                              (df.dfSuccessor pre witness 11 (pstage11SourceNextDisc discD srcIdx))
                      )
              _ -> perror
          _ -> perror

-- Stage 12 ---------------------------------------------------------------------

pstage12ControlBound :: Term s PData -> Term s PData -> Term s PBool -> Term s PBool
pstage12ControlBound pre ctrlD frameExact =
  frameExact
    #&& pdiscoveryCommonBound
      pre
      ctrlD
      12
      ( \srcCnt redCnt purpCnt discD ->
          pfieldsN 15 (pconstrFields discD) $ \case
            [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, _, eCntD, ePeaksD] -> \_ ->
              plet (pasInt # pCurD) $ \pCur ->
                plet (pasInt # rCurD) $ \rCur ->
                  plet (pasInt # inlBmpD) $ \inlBmp ->
                    plet (pasInt # redBmpD) $ \redBmp ->
                      purpCnt #== pCur
                        #&& pasInt # sCurD #== srcCnt
                        #&& 0 #<= rCur
                        #&& rCur #<= redCnt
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

-- | @script_sources_stage_twelve@.
pscriptSourcesStageTwelve :: Term s (PData :--> PData :--> PData :--> PData :--> PBool)
pscriptSourcesStageTwelve = phoistAcyclic $ plam $ \pre witness auxiliary ctrlD ->
  pats [11, 26] (pconstrFields ctrlD) $ \case
    [redCntD, discD] ->
      plet (pasInt # redCntD) $ \redCnt ->
        pats [2, 11, 12] (pconstrFields discD) $ \case
          [rCurD, redBmpD, redHashD] ->
            plet (pasInt # rCurD) $ \rCur ->
              plet (pasByteStr # redHashD) $ \redHash ->
                pif
                  (rCur #== redCnt)
                  ( plet (pencodeNativeScriptsWitnessV1 # ctrlD # 0 # 0) $ \nextCtrl ->
                      pats [7, 9] (pconstrFields (pat 1 (pconstrFields witness))) $ \case
                        [succPhaseD, succWorkRootD] ->
                          redHash #== pconstant ""
                            #&& auxiliary #== pconstant (PD.Constr auxNoAuxiliaryWitness [])
                            #&& pconstrTag succPhaseD #== pconstant phaseNativeScripts
                            #&& pasByteStr # succWorkRootD
                              #== phashWorkWitness
                                # pconstant phaseNativeScripts
                                # (pasInt # pat 8 (pconstrFields pre) + 1)
                                # nextCtrl
                        _ -> perror
                  )
                  ( pif
                      (redHash #== pconstant "")
                      (pmonolithicRedeemerBegin pre witness auxiliary ctrlD 12)
                      ( pconstr auxiliary $ \aTag aFs ->
                          pguard (aTag #== pconstant auxRedeemerItemStepWitness) $
                            pfieldsN 3 aFs $ \case
                              [rcOptD, itemCtrlD, itemWitD] -> \_ ->
                                pguard (pisNone # rcOptD) $
                                  pats [1, 3, 4] (pconstrFields itemCtrlD) $ \case
                                    [icModeD, icIdxD, icCntD] ->
                                      plet
                                        ( pasInt # icModeD #== pconstant RedeemerItem.modeDescriptor
                                            #&& pasInt # icIdxD #== rCur
                                            #&& pasInt # icCntD #== redCnt
                                            #&& RedeemerItem.phashControlV1 # itemCtrlD #== redHash
                                        )
                                        $ \curMatches ->
                                          pmatch (RedeemerItem.pstepV1 # itemCtrlD # itemWitD) $ \case
                                            PNothing -> pconstant False
                                            PJust stepRes ->
                                              pconstr stepRes $ \srTag srFs ->
                                                pif
                                                  (srTag #== 0)
                                                  ( plet (pat 0 srFs) $ \nextCtrlD ->
                                                      pif
                                                        (pasInt # pat 2 (pconstrFields nextCtrlD) #== pconstant RedeemerItem.stageTerminal)
                                                        ( pmatch (RedeemerItem.pdescriptorV1 # nextCtrlD) $ \case
                                                            PNothing -> pconstant False
                                                            PJust descD ->
                                                              plet (pasInt # pat 0 (pconstrFields descD)) $ \dIdx ->
                                                                curMatches
                                                                  #&& pif
                                                                    (pinvert (pscriptDiscoveryBitmapHas # (pasInt # redBmpD) # dIdx))
                                                                    ( prejectedSuccessorIsExact
                                                                        # pre
                                                                        # pat 1 (pconstrFields witness)
                                                                        # pconstrOf reasonUnusedRedeemer [pI dIdx]
                                                                    )
                                                                    ( pscriptDiscoverySuccessorIsExact
                                                                        # pre
                                                                        # witness
                                                                        # ctrlD
                                                                        # 12
                                                                        # padvanceRedCursorDisc discD dIdx
                                                                    )
                                                        )
                                                        ( curMatches
                                                            #&& pscriptDiscoverySuccessorIsExact
                                                              # pre
                                                              # witness
                                                              # ctrlD
                                                              # 12
                                                              # psetRedHashDisc discD (RedeemerItem.phashControlV1 # nextCtrlD)
                                                        )
                                                  )
                                                  (pconstant False)
                                    _ -> perror
                              _ -> \_ -> perror
                      )
                  )
          _ -> perror
    _ -> perror

-- | @verify_script_sources_stage_twelve_finish_semantics_v1@.
pverifyScriptSourcesStageTwelveFinishSemanticsV1 :: Term s (PData :--> PData :--> PBool)
pverifyScriptSourcesStageTwelveFinishSemanticsV1 = phoistAcyclic $ plam $ \pre witness ->
  plet (pscriptSourcesStageTwelveControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [11, 26] (pconstrFields ctrlD) $ \case
        [redCntD, discD] ->
          plet (pencodeNativeScriptsWitnessV1 # ctrlD # 0 # 0) $ \nextCtrl ->
            pats [7, 9] (pconstrFields (pat 1 (pconstrFields witness))) $ \case
              [succPhaseD, succWorkRootD] ->
                pstage12ControlBound pre ctrlD df.dfFrameExact
                  #&& pasInt # pat 2 (pconstrFields discD) #== pasInt # redCntD
                  #&& pconstrTag succPhaseD #== pconstant phaseNativeScripts
                  #&& pasByteStr # succWorkRootD
                    #== phashWorkWitness
                      # pconstant phaseNativeScripts
                      # (pasInt # pat 8 (pconstrFields pre) + 1)
                      # nextCtrl
              _ -> perror
        _ -> perror

-- Split descriptor yield & step verifiers --------------------------------------

-- | @verify_descriptor_step_claim(witness, claim)@.
pverifyDescriptorStepClaim :: Term s (PData :--> PData :--> PBool)
pverifyDescriptorStepClaim = phoistAcyclic $ plam $ \witness claimD ->
  plet (pscriptSourcesRedeemerScanControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    pfieldsN 5 (pconstrFields claimD) $ \case
      [descCtrlD, openTailD, chunkProofD, nextChunkOptD, claimedNextD] -> \_ ->
        plet (RedeemerItem.pdescriptorFullControl # descCtrlD) $ \curFullD ->
          pats [11, 26] (pconstrFields ctrlD) $ \case
            [redCntD, discD] ->
              pats [2, 12] (pconstrFields discD) $ \case
                [rCurD, redHashD] ->
                  pats [3, 4] (pconstrFields curFullD) $ \case
                    [curIdxD, curCntD] ->
                      plet (pasInt # rCurD) $ \rCur ->
                        plet (pasInt # redCntD) $ \redCnt ->
                          plet (pasByteStr # redHashD) $ \redHash ->
                            rCur #< redCnt
                              #&& pinvert (redHash #== pconstant "")
                              #&& pasInt # curIdxD #== rCur
                              #&& pasInt # curCntD #== redCnt
                              #&& RedeemerItem.phashDescriptorControlV1 # curFullD #== redHash
                              #&& pmatch
                                (RedeemerItem.pdescriptorStepV1 # curFullD # pboolFromData openTailD # chunkProofD # nextChunkOptD)
                                ( \case
                                    PNothing -> pconstant False
                                    PJust stepRes ->
                                      stepRes #== pconstrOf 0 [RedeemerItem.pdescriptorFullControl # claimedNextD]
                                )
                    _ -> perror
                _ -> perror
            _ -> perror
      _ -> \_ -> perror

-- | @verify_descriptor_match(pre, witness, claim)@.
pverifyDescriptorMatch :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyDescriptorMatch = phoistAcyclic $ plam $ \pre witness claimD ->
  plet (pscriptSourcesStageTenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [11, 26] (pconstrFields ctrlD) $ \case
        [redCntD, discD] ->
          plet (RedeemerItem.pdescriptorFullControl # pat 4 (pconstrFields claimD)) $ \nextFullD ->
            pats [2, 3, 5, 6, 9, 10] (pconstrFields nextFullD) $ \case
              [nStageD, nIdxD, nLenD, nCommD, nPurpTagD, nPtrIdxD] ->
                pats [2, 3, 4, 8, 9, 10, 11, 12] (pconstrFields discD) $ \case
                  [rCurD, cpKindD, cpIdxD, mLangD, mLeafD, inlBmpD, redBmpD, redHashD] ->
                    plet (pasInt # nIdxD) $ \nIdx ->
                      pstage10ControlBound pre ctrlD df.dfFrameExact
                        #&& pasInt # rCurD #< pasInt # redCntD
                        #&& pinvert (pasByteStr # redHashD #== pconstant "")
                        #&& pasInt # nStageD #== pconstant RedeemerItem.stageTerminal
                        #&& predeemerPointerMatchesPurposeV1
                          # (pasInt # cpKindD)
                          # (pasInt # cpIdxD)
                          # (pasInt # nPurpTagD)
                          # (pasInt # nPtrIdxD)
                        #&& plet
                          (predeemerItemLeafHash nIdx (pasInt # nLenD) (pasByteStr # nCommD))
                          ( \rLeaf ->
                              plet (pappendScriptExecution # discD # (pcurrentScriptPurposeLeaf # discD) # (pasByteStr # mLeafD) # (pasInt # mLangD) # rLeaf) $ \exec ->
                                plet (pscriptDiscoveryBitmapInsert # (pasInt # redBmpD) # nIdx) $ \nextRedBmp ->
                                  df.dfSuccessor pre witness 8 (pcompleteExecutionDisc discD (pasInt # inlBmpD) nextRedBmp exec)
                          )
                  _ -> perror
              _ -> perror
        _ -> perror

-- | @verify_descriptor_mismatch(pre, witness, claim)@.
pverifyDescriptorMismatch :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyDescriptorMismatch = phoistAcyclic $ plam $ \pre witness claimD ->
  plet (pscriptSourcesStageTenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [11, 26] (pconstrFields ctrlD) $ \case
        [redCntD, discD] ->
          plet (RedeemerItem.pdescriptorFullControl # pat 4 (pconstrFields claimD)) $ \nextFullD ->
            pats [2, 3, 9, 10] (pconstrFields nextFullD) $ \case
              [nStageD, nIdxD, nPurpTagD, nPtrIdxD] ->
                pats [2, 3, 4, 12] (pconstrFields discD) $ \case
                  [rCurD, cpKindD, cpIdxD, redHashD] ->
                    plet (pasInt # nStageD #== pconstant RedeemerItem.stageTerminal) $ \isTerm ->
                      pstage10ControlBound pre ctrlD df.dfFrameExact
                        #&& pasInt # rCurD #< pasInt # redCntD
                        #&& pinvert (pasByteStr # redHashD #== pconstant "")
                        #&& pinvert
                          ( isTerm
                              #&& predeemerPointerMatchesPurposeV1
                                # (pasInt # cpKindD)
                                # (pasInt # cpIdxD)
                                # (pasInt # nPurpTagD)
                                # (pasInt # nPtrIdxD)
                          )
                        #&& df.dfSuccessor
                          pre
                          witness
                          10
                          ( pif
                              isTerm
                              (padvanceRedCursorDisc discD (pasInt # nIdxD))
                              (psetRedHashDisc discD (RedeemerItem.phashDescriptorControlV1 # nextFullD))
                          )
                  _ -> perror
              _ -> perror
        _ -> perror

-- | @verify_descriptor_used(pre, witness, claim)@.
pverifyDescriptorUsed :: Term s (PData :--> PData :--> PData :--> PBool)
pverifyDescriptorUsed = phoistAcyclic $ plam $ \pre witness claimD ->
  plet (pscriptSourcesStageTwelveControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
    withDiscoveryFrame witness ctrlD $ \df ->
      pats [11, 26] (pconstrFields ctrlD) $ \case
        [redCntD, discD] ->
          plet (RedeemerItem.pdescriptorFullControl # pat 4 (pconstrFields claimD)) $ \nextFullD ->
            pats [2, 3] (pconstrFields nextFullD) $ \case
              [nStageD, nIdxD] ->
                pats [2, 11, 12] (pconstrFields discD) $ \case
                  [rCurD, redBmpD, redHashD] ->
                    plet (pasInt # nStageD #== pconstant RedeemerItem.stageTerminal) $ \isTerm ->
                      plet (pasInt # nIdxD) $ \nIdx ->
                        pstage12ControlBound pre ctrlD df.dfFrameExact
                          #&& pasInt # rCurD #< pasInt # redCntD
                          #&& pinvert (pasByteStr # redHashD #== pconstant "")
                          #&& pif
                            (isTerm #&& pinvert (pscriptDiscoveryBitmapHas # (pasInt # redBmpD) # nIdx))
                            ( prejectedSuccessorIsExact
                                # pre
                                # pat 1 (pconstrFields witness)
                                # pconstrOf reasonUnusedRedeemer [pI nIdx]
                            )
                            ( df.dfSuccessor
                                pre
                                witness
                                12
                                ( pif
                                    isTerm
                                    (padvanceRedCursorDisc discD nIdx)
                                    (psetRedHashDisc discD (RedeemerItem.phashDescriptorControlV1 # nextFullD))
                                )
                            )
                  _ -> perror
              _ -> perror
        _ -> perror

-- | Shared split begin-redeemer successor check (stages 10 & 12).
pdescriptorBeginWith ::
  DiscoveryFrame s ->
  Term s PData ->
  Term s PData ->
  Term s PData ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pdescriptorBeginWith df pre witness ctrlD stageVal itemIdx itemCnt totLen comm sibs =
  pats [11, 12, 26] (pconstrFields ctrlD) $ \case
    [redCntD, redPeaksD, discD] ->
      pats [2, 12] (pconstrFields discD) $ \case
        [rCurD, redHashD] ->
          plet (pasInt # redCntD) $ \redCnt ->
            plet (pasInt # rCurD) $ \rCur ->
              plet (RedeemerItem.pinitialControlHash # pconstant RedeemerItem.modeDescriptor # itemIdx # itemCnt # totLen # comm # (-1) # (-1)) $ \initHash ->
                rCur #< redCnt
                  #&& pasByteStr # redHashD #== pconstant ""
                  #&& itemIdx #== rCur
                  #&& itemCnt #== redCnt
                  #&& pverifyMembership # redCnt # (pasList # redPeaksD) # itemIdx # predeemerItemLeafHash itemIdx totLen comm # sibs
                  #&& df.dfSuccessor pre witness stageVal (psetRedHashDisc discD initHash)
        _ -> perror
    _ -> perror

-- | @verify_descriptor_begin_ten@.
pverifyDescriptorBeginTen ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyDescriptorBeginTen = phoistAcyclic $
  plam $ \pre witness itemIdx itemCnt totLen comm sibs ->
    plet (pscriptSourcesStageTenControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
      withDiscoveryFrame witness ctrlD $ \df ->
        pstage10ControlBound pre ctrlD df.dfFrameExact
          #&& pdescriptorBeginWith df pre witness ctrlD 10 itemIdx itemCnt totLen comm sibs

-- | @verify_descriptor_begin_twelve@.
pverifyDescriptorBeginTwelve ::
  Term
    s
    ( PData
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PBool
    )
pverifyDescriptorBeginTwelve = phoistAcyclic $
  plam $ \pre witness itemIdx itemCnt totLen comm sibs ->
    plet (pscriptSourcesStageTwelveControlFromWitness # (pasByteStr # pat 0 (pconstrFields witness))) $ \ctrlD ->
      withDiscoveryFrame witness ctrlD $ \df ->
        pstage12ControlBound pre ctrlD df.dfFrameExact
          #&& pdescriptorBeginWith df pre witness ctrlD 12 itemIdx itemCnt totLen comm sibs
