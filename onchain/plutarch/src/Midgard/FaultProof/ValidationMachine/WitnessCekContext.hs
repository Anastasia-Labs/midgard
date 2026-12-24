{-# LANGUAGE OverloadedStrings #-}

{- | CEK context witness codecs and well-formedness predicates from
@onchain/aiken/lib/midgard/validation-machine/witness.ak:3049-3580@ (completing
the final non-K090 slice of @witness.ak@):

* 'pemptyDataSummaryV1', 'pdataSequenceSummaryIsWellFormed',
  'poptionalDataSummaryIsWellFormed'
* 'pencodeCekContextControlV1', 'pcekContextControlFromCbor',
  'pcekContextControlIsWellFormed'
* 'pencodeCekRedeemerContextControlV1', 'phashCekRedeemerContextControlV1',
  'pcekRedeemerContextControlIsWellFormed', 'pinitialCekRedeemerContextControlV1'
* 'pencodeCekFinalContextControlV1', 'phashCekFinalContextControlV1'
* 'pencodeCekContextPartsControlV1', 'phashCekContextPartsControlV1',
  'phashCekContextPartsFields'
* 'pencodeCekTxInfoAssemblyControlV1', 'phashCekTxInfoAssemblyControlV1'
* 'pemptyObserverItemsV1', 'pobserverContextIsPristine'

Also provides O(1)-prefix in-place field updaters ('pupdateContextStage',
'pupdateContextHash', 'pupdateContextStageAndHash') for @CekContextControlV1@
@Data@ records so validators that only update @stage@ and\/or
@redeemer_context_control_hash@ avoid unpacking and re-boxing all 24 fields.
-}
module Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  -- * Domains & constants
  cekRedeemerContextDomain,
  cekFinalContextDomain,
  cekContextPartsDomain,
  cekTxInfoAssemblyDomain,
  pemptyDataSummaryV1,
  pemptyObserverItemsV1,

  -- * Summary helpers
  pdataSequenceSummaryIsWellFormed,
  poptionalDataSummaryIsWellFormed,
  pencodeDataSequenceSummaryV1,
  pencodeDataSummaryV1,

  -- * CekContextControlV1 (@witness.ak:3092-3172, 3367-3579@)
  pencodeCekContextControlV1,
  pcekContextControlFromCbor,
  pobserverContextIsPristine,
  pcekContextControlIsWellFormed,
  pupdateContextStage,
  pupdateContextHash,
  pupdateContextStageAndHash,

  -- * CekRedeemerContextControlV1 (@witness.ak:3214-3277@)
  pencodeCekRedeemerContextControlV1,
  pencodeCekRedeemerContextPrefix,
  phashCekRedeemerContextControlV1,
  pcekRedeemerContextControlIsWellFormed,
  pinitialCekRedeemerContextControlV1,

  -- * Final / parts / assembly controls (@witness.ak:3279-3345@)
  pencodeCekFinalContextControlV1,
  phashCekFinalContextControlV1,
  phashCekContextPartsControlV1,
  phashCekContextPartsFields,
  pencodeCekTxInfoAssemblyControlV1,
  phashCekTxInfoAssemblyControlV1,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxTxSizeDerivedCollectionItemCount,
  pfinalizeCekObserverItemsV1,
 )
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.CekData (pemptyDataListSummary, pemptyDataPairSummary)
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
  (#||),
 )
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusLedgerApi.V3 (Data (..))

-- Domains & constants ---------------------------------------------------------

cekRedeemerContextDomain, cekFinalContextDomain, cekContextPartsDomain, cekTxInfoAssemblyDomain :: ByteString
cekRedeemerContextDomain = "MidgardCekRedeemerContextControlV1"
cekFinalContextDomain = "MidgardCekFinalContextControlV1"
cekContextPartsDomain = "MidgardCekContextPartsControlV1"
cekTxInfoAssemblyDomain = "MidgardCekTxInfoAssemblyControlV1"

-- | @witness.empty_data_summary_v1()@.
pemptyDataSummaryV1 :: Term s PData
pemptyDataSummaryV1 = pconstant (Constr 0 [B "", I 0, I 0])

-- | @witness.empty_observer_items_v1(language_tag)@.
pemptyObserverItemsV1 :: Term s (PInteger :--> PData)
pemptyObserverItemsV1 = phoistAcyclic $ plam $ \langTag ->
  pif (langTag #== 128) pemptyDataListSummary pemptyDataPairSummary

-- Summary helpers -------------------------------------------------------------

-- | Serialise a strictly forced integer @Data@ field (@cbor.serialise@).
pserIntD :: Term s PData -> Term s PByteString
pserIntD d = pserialiseData # pI (pasInt # d)

-- | @encode_data_sequence_summary_v1@ on a @DataSequenceSummaryV1@ @Data@ record.
pencodeDataSequenceSummaryV1 :: Term s (PData :--> PByteString)
pencodeDataSequenceSummaryV1 = phoistAcyclic $ plam $ \summaryD ->
  pconstr summaryD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 4 fs $ \case
        [rootD, lenD, payloadLenD, memD] -> \more ->
          pnoMore more $
            pconstant "\x84"
              <> (pdefiniteBytes # (pasByteStr # rootD))
              <> pserIntD lenD
              <> pserIntD payloadLenD
              <> pserIntD memD
        _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @encode_data_summary_v1@ on a @DataSummaryV1@ @Data@ record.
pencodeDataSummaryV1 :: Term s (PData :--> PByteString)
pencodeDataSummaryV1 = phoistAcyclic $ plam $ \summaryD ->
  pconstr summaryD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [rootD, cborLenD, memD] -> \more ->
          pnoMore more $
            pconstant "\x83"
              <> (pdefiniteBytes # (pasByteStr # rootD))
              <> pserIntD cborLenD
              <> pserIntD memD
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | Decode a 4-element CBOR @List@ into @DataSequenceSummaryV1@ @Data@.
pdataSequenceSummaryFromListD :: Term s (PData :--> PData)
pdataSequenceSummaryFromListD = phoistAcyclic $ plam $ \listD ->
  pfieldsN 4 (pasList # listD) $ \case
    [rootD, lenD, payloadLenD, memD] -> \more ->
      pnoMore more $
        plet (pasByteStr # rootD) $ \root ->
          plet (pasInt # lenD) $ \len ->
            plet (pasInt # payloadLenD) $ \pLen ->
              plet (pasInt # memD) $ \mem ->
                pconstrOf 0 [pB root, pI len, pI pLen, pI mem]
    _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | Decode a 3-element CBOR @List@ into @DataSummaryV1@ @Data@.
pdataSummaryFromListD :: Term s (PData :--> PData)
pdataSummaryFromListD = phoistAcyclic $ plam $ \listD ->
  pfieldsN 3 (pasList # listD) $ \case
    [rootD, cborLenD, memD] -> \more ->
      pnoMore more $
        plet (pasByteStr # rootD) $ \root ->
          plet (pasInt # cborLenD) $ \cLen ->
            plet (pasInt # memD) $ \mem ->
              pconstrOf 0 [pB root, pI cLen, pI mem]
    _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @data_sequence_summary_is_well_formed@ on @DataSequenceSummaryV1@ @Data@.
pdataSequenceSummaryIsWellFormed :: Term s (PData :--> PBool)
pdataSequenceSummaryIsWellFormed = phoistAcyclic $ plam $ \summaryD ->
  pconstr summaryD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 4 fs $ \case
        [rootD, lenD, payloadLenD, memD] -> \more ->
          pnoMore more $
            plengthBS # (pasByteStr # rootD) #== 32
              #&& 0 #<= pasInt # lenD
              #&& 0 #<= pasInt # payloadLenD
              #&& 0 #<= pasInt # memD
        _ -> \_ -> error "pfieldsN 4 binds four fields"

-- | @optional_data_summary_is_well_formed@ on @DataSummaryV1@ @Data@.
poptionalDataSummaryIsWellFormed :: Term s (PData :--> PBool)
poptionalDataSummaryIsWellFormed = phoistAcyclic $ plam $ \summaryD ->
  pconstr summaryD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [rootD, cborLenD, memD] -> \more ->
          pnoMore more $
            plet (pasByteStr # rootD) $ \root ->
              pif
                (root #== pconstant "")
                (pasInt # cborLenD #== 0 #&& pasInt # memD #== 0)
                (plengthBS # root #== 32 #&& 0 #<= pasInt # cborLenD #&& 0 #<= pasInt # memD)
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | Validate non-empty @DataSummaryV1@ (32-byte root, non-negative length & memory)
-- and encode directly with fixed @\x83\x58\x20@ prefix.
pencodeCheckedNonEmptyDataSummary :: Term s (PData :--> PByteString)
pencodeCheckedNonEmptyDataSummary = phoistAcyclic $ plam $ \summaryD ->
  pconstr summaryD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [rootD, cborLenD, memD] -> \more ->
          pnoMore more $
            plet (pasByteStr # rootD) $ \root ->
              plet (pasInt # cborLenD) $ \cLen ->
                plet (pasInt # memD) $ \mem ->
                  pguard (plengthBS # root #== 32 #&& 0 #<= cLen #&& 0 #<= mem) $
                    pconstant "\x83\x58\x20" <> root <> (pserialiseData # pI cLen) <> (pserialiseData # pI mem)
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | Validate @DataSequenceSummaryV1@ and encode directly with fixed @\x84\x58\x20@ prefix.
pencodeCheckedDataSequenceSummary :: Bool -> Term s PData -> Term s PByteString
pencodeCheckedDataSequenceSummary requirePositive summaryD =
  pconstr summaryD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 4 fs $ \case
        [rootD, lenD, payloadLenD, memD] -> \more ->
          pnoMore more $
            plet (pasByteStr # rootD) $ \root ->
              plet (pasInt # lenD) $ \len ->
                plet (pasInt # payloadLenD) $ \pLen ->
                  plet (pasInt # memD) $ \mem ->
                    let lenOk = if requirePositive then 0 #< len else 0 #<= len
                     in pguard (plengthBS # root #== 32 #&& lenOk #&& 0 #<= pLen #&& 0 #<= mem) $
                          pconstant "\x84\x58\x20"
                            <> root
                            <> (pserialiseData # pI len)
                            <> (pserialiseData # pI pLen)
                            <> (pserialiseData # pI mem)
        _ -> \_ -> error "pfieldsN 4 binds four fields"

pseqLen :: Term s PData -> Term s PInteger
pseqLen s = pasInt # pat 1 (pconstrFields s)

psummaryRoot :: Term s PData -> Term s PByteString
psummaryRoot s = pasByteStr # pat 0 (pconstrFields s)

-- CekContextControlV1 (@witness.ak:3092-3172, 3367-3579@) ---------------------

-- | @witness.encode_cek_context_control_v1@.
pencodeCekContextControlV1 :: Term s (PData :--> PByteString)
pencodeCekContextControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 24 fs $ \case
        [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23 ] -> \more ->
          pnoMore more $
            plet pencodeDataSequenceSummaryV1 $ \encSeq ->
              plet pencodeDataSummaryV1 $ \encSum ->
                plet pdefiniteBytes $ \defB ->
                  pconstant "\x98\x18"
                    <> pserIntD f0
                    <> pserIntD f1
                    <> (defB # (pasByteStr # f2))
                    <> pserIntD f3
                    <> pserIntD f4
                    <> (defB # (pasByteStr # f5))
                    <> (defB # (pasByteStr # f6))
                    <> (defB # (pasByteStr # f7))
                    <> (defB # (pasByteStr # f8))
                    <> pserIntD f9
                    <> pserIntD f10
                    <> (encSeq # f11)
                    <> (encSeq # f12)
                    <> (encSeq # f13)
                    <> (encSeq # f14)
                    <> pserIntD f15
                    <> (encSeq # f16)
                    <> (defB # (pasByteStr # f17))
                    <> (encSum # f18)
                    <> pserIntD f19
                    <> (defB # (pasByteStr # f20))
                    <> (encSeq # f21)
                    <> (encSeq # f22)
                    <> (encSum # f23)
        _ -> \_ -> error "pfieldsN 24 binds twenty-four fields"

-- | @witness.cek_context_control_from_cbor@.
pcekContextControlFromCbor :: Term s (PByteString :--> PData)
pcekContextControlFromCbor = phoistAcyclic $ plam $ \controlCbor ->
  pfieldsN 24 (pasList # (pdecode # pconstant dataBound # controlCbor)) $ \case
    [ f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23 ] -> \more ->
      pnoMore more $
        plet pasInt $ \unI ->
          plet pasByteStr $ \unB ->
            plet pdataSequenceSummaryFromListD $ \decSeq ->
              plet pdataSummaryFromListD $ \decSum ->
                plet (unI # f0) $ \v0 ->
                  plet (unI # f1) $ \v1 ->
                    plet (unB # f2) $ \v2 ->
                      plet (unI # f3) $ \v3 ->
                        plet (unI # f4) $ \v4 ->
                          plet (unB # f5) $ \v5 ->
                            plet (unB # f6) $ \v6 ->
                              plet (unB # f7) $ \v7 ->
                                plet (unB # f8) $ \v8 ->
                                  plet (unI # f9) $ \v9 ->
                                    plet (unI # f10) $ \v10 ->
                                      plet (decSeq # f11) $ \v11 ->
                                        plet (decSeq # f12) $ \v12 ->
                                          plet (decSeq # f13) $ \v13 ->
                                            plet (decSeq # f14) $ \v14 ->
                                              plet (unI # f15) $ \v15 ->
                                                plet (decSeq # f16) $ \v16 ->
                                                  plet (unB # f17) $ \v17 ->
                                                    plet (decSum # f18) $ \v18 ->
                                                      plet (unI # f19) $ \v19 ->
                                                        plet (unB # f20) $ \v20 ->
                                                          plet (decSeq # f21) $ \v21 ->
                                                            plet (decSeq # f22) $ \v22 ->
                                                              plet (decSum # f23) $ \v23 ->
                                                                pconstrOf
                                                                  0
                                                                  [ pI v0
                                                                  , pI v1
                                                                  , pB v2
                                                                  , pI v3
                                                                  , pI v4
                                                                  , pB v5
                                                                  , pB v6
                                                                  , pB v7
                                                                  , pB v8
                                                                  , pI v9
                                                                  , pI v10
                                                                  , v11
                                                                  , v12
                                                                  , v13
                                                                  , v14
                                                                  , pI v15
                                                                  , v16
                                                                  , pB v17
                                                                  , v18
                                                                  , pI v19
                                                                  , pB v20
                                                                  , v21
                                                                  , v22
                                                                  , v23
                                                                  ]
    _ -> \_ -> error "pfieldsN 24 binds twenty-four fields"

-- | @witness.observer_context_is_pristine@.
pobserverContextIsPristine :: Term s (PData :--> PBool)
pobserverContextIsPristine = phoistAcyclic $ plam $ \ctrlD ->
  pats [1, 15, 16, 17, 18] (pconstrFields ctrlD) $ \case
    [langD, obsCntD, obsItemsD, prevObsD, obsSumD] ->
      pasInt # obsCntD #== 0
        #&& obsItemsD #== (pemptyObserverItemsV1 # (pasInt # langD))
        #&& pasByteStr # prevObsD #== pconstant ""
        #&& obsSumD #== pemptyDataSummaryV1
    _ -> perror

-- | @witness.cek_context_control_is_well_formed(native_control, control)@.
pcekContextControlIsWellFormed :: Term s (PData :--> PData :--> PBool)
pcekContextControlIsWellFormed = phoistAcyclic $ plam $ \nativeD ctrlD ->
  pats [4, 5, 7, 15, 18] (pconstrFields nativeD) $ \case
    [resCntD, spendCntD, sigCntD, outCntD, mintCntD] ->
      plet (pasInt # spendCntD) $ \spendCnt ->
        plet (pasInt # resCntD - spendCnt) $ \refCnt ->
          plet (pasInt # sigCntD) $ \sigCnt ->
            plet (pasInt # outCntD) $ \outCnt ->
              plet (pasInt # mintCntD) $ \mintCnt ->
                pfieldsN 24 (pconstrFields ctrlD) $ \case
                  [ stageD, langD, progRootD, purpKindD, purpIdxD, shD, _subjD, redLeafD, redCtxHashD, memLimD, cpuLimD, refItemsD, spendItemsD, outItemsD, sigItemsD, obsCntD, obsItemsD, prevObsD, obsSumD, mintCurD, curMintPolD, curMintAssetsD, mintPolsD, mintSumD ] -> \_ ->
                    plet (pasInt # stageD) $ \stage ->
                      plet (pasInt # langD) $ \lang ->
                        plet (pasInt # purpKindD) $ \purpKind ->
                          plet (pasByteStr # redCtxHashD) $ \redCtxHash ->
                            plet (pasInt # obsCntD) $ \obsCnt ->
                              plet (pasByteStr # prevObsD) $ \prevObs ->
                                plet (pasInt # mintCurD) $ \mintCur ->
                                  plet (pasByteStr # curMintPolD) $ \curMintPol ->
                                    plet (pseqLen refItemsD) $ \refLen ->
                                      plet (pseqLen spendItemsD) $ \spendLen ->
                                        plet (pseqLen outItemsD) $ \outLen ->
                                          plet (pseqLen sigItemsD) $ \sigLen ->
                                            plet (pseqLen obsItemsD) $ \obsLen ->
                                              plet pdataSequenceSummaryIsWellFormed $ \seqWf ->
                                                plet poptionalDataSummaryIsWellFormed $ \optSumWf ->
                                                  let obsPristine =
                                                        obsCnt #== 0
                                                          #&& obsItemsD #== (pemptyObserverItemsV1 # lang)
                                                          #&& prevObs #== pconstant ""
                                                          #&& obsSumD #== pemptyDataSummaryV1
                                                      obsPartial =
                                                        0 #<= obsCnt
                                                          #&& obsCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                                                          #&& obsLen #<= obsCnt
                                                          #&& obsSumD #== pemptyDataSummaryV1
                                                          #&& pif
                                                            (obsLen #== 0)
                                                            ( obsCnt #== 0
                                                                #&& obsItemsD #== (pemptyObserverItemsV1 # lang)
                                                                #&& prevObs #== pconstant ""
                                                            )
                                                            (0 #< obsCnt #&& plengthBS # prevObs #== 28)
                                                      obsComplete =
                                                        0 #<= obsCnt
                                                          #&& obsCnt #<= pconstant maxTxSizeDerivedCollectionItemCount
                                                          #&& obsLen #== obsCnt
                                                          #&& plengthBS # psummaryRoot obsSumD #== 32
                                                          #&& obsSumD #== (pfinalizeCekObserverItemsV1 # obsItemsD # (lang #== 128))
                                                          #&& pif
                                                            (obsCnt #== 0)
                                                            ( obsItemsD #== (pemptyObserverItemsV1 # lang)
                                                                #&& prevObs #== pconstant ""
                                                            )
                                                            (plengthBS # prevObs #== 28)
                                                      mintPristine =
                                                        mintCur #== 0
                                                          #&& curMintPol #== pconstant ""
                                                          #&& curMintAssetsD #== pemptyDataPairSummary
                                                          #&& mintPolsD #== pemptyDataPairSummary
                                                          #&& mintSumD #== pemptyDataSummaryV1
                                                      mintFinal =
                                                        obsComplete
                                                          #&& mintCur #== mintCnt
                                                          #&& curMintPol #== pconstant ""
                                                          #&& curMintAssetsD #== pemptyDataPairSummary
                                                          #&& plengthBS # psummaryRoot mintSumD #== 32
                                                      hasRedHash = plengthBS # redCtxHash #== 32
                                                      stageOk =
                                                        pif
                                                          (stage #< 10)
                                                          ( pcaseInt
                                                              stage
                                                              [ pasInt # memLimD #== 0
                                                                  #&& pasInt # cpuLimD #== 0
                                                                  #&& refLen #== 0
                                                                  #&& spendLen #== 0
                                                                  #&& outLen #== 0
                                                                  #&& sigLen #== 0
                                                                  #&& obsPristine
                                                                  #&& mintPristine
                                                              , hasRedHash
                                                                  #&& spendLen #== 0
                                                                  #&& outLen #== 0
                                                                  #&& sigLen #== 0
                                                                  #&& obsPristine
                                                                  #&& mintPristine
                                                              , hasRedHash
                                                                  #&& refLen #== refCnt
                                                                  #&& outLen #== 0
                                                                  #&& sigLen #== 0
                                                                  #&& obsPristine
                                                                  #&& mintPristine
                                                              , hasRedHash
                                                                  #&& refLen #== refCnt
                                                                  #&& spendLen #== spendCnt
                                                                  #&& sigLen #== 0
                                                                  #&& obsPristine
                                                                  #&& mintPristine
                                                              , hasRedHash
                                                                  #&& refLen #== refCnt
                                                                  #&& spendLen #== spendCnt
                                                                  #&& outLen #== outCnt
                                                                  #&& sigLen #<= sigCnt
                                                                  #&& obsPristine
                                                                  #&& mintPristine
                                                              , hasRedHash
                                                                  #&& sigLen #== sigCnt
                                                                  #&& obsPartial
                                                                  #&& mintPristine
                                                              , hasRedHash
                                                                  #&& sigLen #== sigCnt
                                                                  #&& obsComplete
                                                                  #&& mintPristine
                                                              , pconstant False
                                                              , hasRedHash
                                                                  #&& sigLen #== sigCnt
                                                                  #&& obsComplete
                                                                  #&& 0 #< mintCnt
                                                                  #&& pif
                                                                    (mintCur #== 0)
                                                                    ( curMintPol #== pconstant ""
                                                                        #&& curMintAssetsD #== pemptyDataPairSummary
                                                                        #&& mintPolsD #== pemptyDataPairSummary
                                                                    )
                                                                    (plengthBS # curMintPol #== 28 #&& 0 #< pseqLen curMintAssetsD)
                                                                  #&& psummaryRoot mintSumD #== pconstant ""
                                                              , sigLen #== sigCnt
                                                                  #&& mintFinal
                                                                  #&& hasRedHash
                                                              ]
                                                          )
                                                          (sigLen #== sigCnt #&& mintFinal #&& hasRedHash)
                                                   in 0 #<= stage
                                                        #&& stage #<= 13
                                                        #&& (lang #== 3 #|| lang #== 128)
                                                        #&& plengthBS # (pasByteStr # progRootD) #== 32
                                                        #&& 0 #<= purpKind
                                                        #&& purpKind #<= 3
                                                        #&& 0 #<= pasInt # purpIdxD
                                                        #&& plengthBS # (pasByteStr # shD) #== 28
                                                        #&& plengthBS # (pasByteStr # redLeafD) #== 32
                                                        #&& (redCtxHash #== pconstant "" #|| hasRedHash)
                                                        #&& 0 #<= pasInt # memLimD
                                                        #&& 0 #<= pasInt # cpuLimD
                                                        #&& (seqWf # refItemsD)
                                                        #&& (seqWf # spendItemsD)
                                                        #&& (seqWf # outItemsD)
                                                        #&& (seqWf # sigItemsD)
                                                        #&& (seqWf # obsItemsD)
                                                        #&& (optSumWf # obsSumD)
                                                        #&& 0 #<= mintCur
                                                        #&& mintCur #<= mintCnt
                                                        #&& (curMintPol #== pconstant "" #|| plengthBS # curMintPol #== 28)
                                                        #&& (seqWf # curMintAssetsD)
                                                        #&& (seqWf # mintPolsD)
                                                        #&& (optSumWf # mintSumD)
                                                        #&& refLen #<= refCnt
                                                        #&& spendLen #<= spendCnt
                                                        #&& outLen #<= outCnt
                                                        #&& stageOk
                  _ -> \_ -> error "pfieldsN 24 binds twenty-four fields"
    _ -> perror

-- In-place CekContextControlV1 field updaters ---------------------------------

-- | Replace field 0 (@stage@) of a @CekContextControlV1@ @Data@ record without
-- walking fields 1..23.
pupdateContextStage :: Term s (PData :--> PInteger :--> PData)
pupdateContextStage = phoistAcyclic $ plam $ \ctrlD newStage ->
  pnonEmpty (pconstrFields ctrlD) $ \_ rest ->
    pforgetData (pconstrBuiltin # 0 # (pconsBuiltin # pI newStage # rest))

-- | Replace field 8 (@redeemer_context_control_hash@) of a @CekContextControlV1@
-- @Data@ record without walking fields 9..23.
pupdateContextHash :: Term s (PData :--> PByteString :--> PData)
pupdateContextHash = phoistAcyclic $ plam $ \ctrlD newHash ->
  pfieldsN 9 (pconstrFields ctrlD) $ \case
    [f0, f1, f2, f3, f4, f5, f6, f7, _] -> \tail9 ->
      pforgetData
        ( pconstrBuiltin
            # 0
            # foldr
              (\x acc -> pconsBuiltin # x # acc)
              tail9
              [f0, f1, f2, f3, f4, f5, f6, f7, pB newHash]
        )
    _ -> \_ -> error "pfieldsN 9 binds nine fields"

-- | Replace field 0 (@stage@) and field 8 (@redeemer_context_control_hash@) of a
-- @CekContextControlV1@ @Data@ record without walking fields 9..23.
pupdateContextStageAndHash :: Term s (PData :--> PInteger :--> PByteString :--> PData)
pupdateContextStageAndHash = phoistAcyclic $ plam $ \ctrlD newStage newHash ->
  pfieldsN 9 (pconstrFields ctrlD) $ \case
    [_, f1, f2, f3, f4, f5, f6, f7, _] -> \tail9 ->
      pforgetData
        ( pconstrBuiltin
            # 0
            # foldr
              (\x acc -> pconsBuiltin # x # acc)
              tail9
              [pI newStage, f1, f2, f3, f4, f5, f6, f7, pB newHash]
        )
    _ -> \_ -> error "pfieldsN 9 binds nine fields"

-- CekRedeemerContextControlV1 (@witness.ak:3214-3277@) ------------------------

-- | Encode the first 6 fields (after @#87@) of @CekRedeemerContextControlV1@
-- plus return the 7th (@purpose_bound@) so callers updating only @purpose_bound@
-- reuse the prefix without re-encoding the first 6 fields.
pencodeCekRedeemerContextPrefix ::
  Term s PData ->
  (Term s PByteString -> Term s PData -> Term s PByteString -> Term s r) ->
  Term s r
pencodeCekRedeemerContextPrefix ctrlD k =
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 7 fs $ \case
        [cursorD, mapItemsD, scanHashD, redLeafD, actPurpD, curRedD, purpBoundD] -> \more ->
          pnoMore more $
            plet (pasByteStr # scanHashD) $ \scanHash ->
              plet
                ( pconstant "\x87"
                    <> pserIntD cursorD
                    <> (pencodeDataSequenceSummaryV1 # mapItemsD)
                    <> (pdefiniteBytes # scanHash)
                    <> (pdefiniteBytes # (pasByteStr # redLeafD))
                    <> (pencodeDataSummaryV1 # actPurpD)
                    <> (pencodeDataSummaryV1 # curRedD)
                )
                $ \prefix6 ->
                  k prefix6 purpBoundD scanHash
        _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- | @witness.encode_cek_redeemer_context_control_v1@.
pencodeCekRedeemerContextControlV1 :: Term s (PData :--> PByteString)
pencodeCekRedeemerContextControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pencodeCekRedeemerContextPrefix ctrlD $ \prefix6 purpBoundD _ ->
    prefix6 <> pserIntD purpBoundD

-- | @witness.hash_cek_redeemer_context_control_v1@.
phashCekRedeemerContextControlV1 :: Term s (PData :--> PByteString)
phashCekRedeemerContextControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pblake2b_256 # (pconstant cekRedeemerContextDomain <> (pencodeCekRedeemerContextControlV1 # ctrlD))

-- | @witness.cek_redeemer_context_control_is_well_formed(redeemer_count, control)@.
pcekRedeemerContextControlIsWellFormed :: Term s (PInteger :--> PData :--> PBool)
pcekRedeemerContextControlIsWellFormed = phoistAcyclic $ plam $ \redCnt ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 7 fs $ \case
        [cursorD, mapItemsD, scanHashD, redLeafD, actPurpD, curRedD, purpBoundD] -> \more ->
          pnoMore more $
            plet (pasInt # cursorD) $ \cursor ->
              plet (pasByteStr # scanHashD) $ \scanHash ->
                plet (pasByteStr # redLeafD) $ \redLeaf ->
                  0 #<= cursor
                    #&& cursor #<= redCnt
                    #&& 0 #<= pasInt # purpBoundD
                    #&& (pdataSequenceSummaryIsWellFormed # mapItemsD)
                    #&& pseqLen mapItemsD #<= cursor
                    #&& (poptionalDataSummaryIsWellFormed # actPurpD)
                    #&& (poptionalDataSummaryIsWellFormed # curRedD)
                    #&& pif
                      (scanHash #== pconstant "")
                      (redLeaf #== pconstant "" #&& actPurpD #== pemptyDataSummaryV1)
                      ( cursor #< redCnt
                          #&& plengthBS # scanHash #== 32
                          #&& plengthBS # redLeaf #== 32
                      )
        _ -> \_ -> error "pfieldsN 7 binds seven fields"

-- | @witness.initial_cek_redeemer_context_control_v1(purpose_count)@.
pinitialCekRedeemerContextControlV1 :: Term s (PInteger :--> PData)
pinitialCekRedeemerContextControlV1 = phoistAcyclic $ plam $ \purposeCount ->
  pconstrOf
    0
    [ pconstant (I 0)
    , pemptyDataPairSummary
    , pconstant (B "")
    , pconstant (B "")
    , pemptyDataSummaryV1
    , pemptyDataSummaryV1
    , pI purposeCount
    ]

-- Final / parts / assembly controls (@witness.ak:3279-3345@) ------------------

-- | @witness.encode_cek_final_context_control_v1@.
pencodeCekFinalContextControlV1 :: Term s (PData :--> PByteString)
pencodeCekFinalContextControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [txInfoD, redD, infoD] -> \more ->
          pnoMore more $
            pconstant "\x83"
              <> (pencodeDataSummaryV1 # txInfoD)
              <> (pencodeDataSummaryV1 # redD)
              <> (pencodeDataSummaryV1 # infoD)
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @witness.hash_cek_final_context_control_v1@.
phashCekFinalContextControlV1 :: Term s (PData :--> PByteString)
phashCekFinalContextControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [txInfoD, redD, infoD] -> \more ->
          pnoMore more $
            pblake2b_256
              # ( pconstant (cekFinalContextDomain <> "\x83")
                    <> (pencodeCheckedNonEmptyDataSummary # txInfoD)
                    <> (pencodeCheckedNonEmptyDataSummary # redD)
                    <> (pencodeCheckedNonEmptyDataSummary # infoD)
                )
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | Unboxed @hash_cek_context_parts_control_v1@ avoiding @CekContextPartsControlV1@
-- allocation and unpacking.
phashCekContextPartsFields :: Term s (PData :--> PData :--> PData :--> PByteString)
phashCekContextPartsFields = phoistAcyclic $ plam $ \redItemsD redD infoD ->
  pblake2b_256
    # ( pconstant (cekContextPartsDomain <> "\x83")
          <> pencodeCheckedDataSequenceSummary False redItemsD
          <> (pencodeCheckedNonEmptyDataSummary # redD)
          <> (pencodeCheckedNonEmptyDataSummary # infoD)
      )

-- | @witness.hash_cek_context_parts_control_v1@.
phashCekContextPartsControlV1 :: Term s (PData :--> PByteString)
phashCekContextPartsControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [redItemsD, redD, infoD] -> \more ->
          pnoMore more $ phashCekContextPartsFields # redItemsD # redD # infoD
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @witness.encode_cek_tx_info_assembly_control_v1@.
pencodeCekTxInfoAssemblyControlV1 :: Term s (PData :--> PByteString)
pencodeCekTxInfoAssemblyControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [tailFieldsD, redD, infoD] -> \more ->
          pnoMore more $
            pconstant "\x83"
              <> (pencodeDataSequenceSummaryV1 # tailFieldsD)
              <> (pencodeDataSummaryV1 # redD)
              <> (pencodeDataSummaryV1 # infoD)
        _ -> \_ -> error "pfieldsN 3 binds three fields"

-- | @witness.hash_cek_tx_info_assembly_control_v1@.
phashCekTxInfoAssemblyControlV1 :: Term s (PData :--> PByteString)
phashCekTxInfoAssemblyControlV1 = phoistAcyclic $ plam $ \ctrlD ->
  pconstr ctrlD $ \tag fs ->
    pguard (tag #== 0) $
      pfieldsN 3 fs $ \case
        [tailFieldsD, redD, infoD] -> \more ->
          pnoMore more $
            pblake2b_256
              # ( pconstant (cekTxInfoAssemblyDomain <> "\x83")
                    <> pencodeCheckedDataSequenceSummary True tailFieldsD
                    <> (pencodeCheckedNonEmptyDataSummary # redD)
                    <> (pencodeCheckedNonEmptyDataSummary # infoD)
                )
        _ -> \_ -> error "pfieldsN 3 binds three fields"
