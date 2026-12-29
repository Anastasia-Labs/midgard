{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Validation-machine script-sources witness codecs and control binding
(K090-vm-witness, Part 2b of @onchain/aiken/lib/midgard/validation-machine/witness.ak@):

* Purpose scan controls (@witness.ak:488-558@):
  'pemptyObserverPurposeScanControlData', 'pencodeObserverPurposeScanControlData',
  'pemptyReceivePurposeScanControlData', 'pencodeReceivePurposeScanControlData';
* Base witness encoder (@witness.ak:560-657@):
  'pencodeScriptSourcesWitness';
* Mint-fold & script-discovery controls (@witness.ak:1532-1676, 2363-2379, 2644-2654@):
  'pemptyMintFoldControlData', 'pencodeMintFoldControlData',
  'pmintFoldActiveStateIsEmptyData', 'pemptyScriptDiscoveryControlData',
  'pencodeScriptDiscoveryBitmap', 'pdecodeScriptDiscoveryBitmap',
  'pencodeScriptDiscoveryControlData', 'presetScriptDiscoveryCurrentData';
* Inline source hash control (@witness.ak:1875-1934@):
  'pencodeInlineSourceHashControlV1Data', 'pinlineSourceHashControlFromCbor';
* Extended witness encoders & exact dispatch (@witness.ak:1936-2231@):
  'pencodeScriptSourcesPendingSourceWitness', 'pencodeScriptSourcesOutputProofWitness',
  'pencodeScriptSourcesRedeemerItemWitness', 'pencodeScriptSourcesDiscoveryWitness',
  'pexactScriptSourcesControl';
* Control decoders (@witness.ak:1738-1873, 2233-2258, 2348-2463, 2524-2564@):
  'pscriptSourcesControlFromDataItems', 'pscriptSourcesControlFromWitness',
  'pscriptSourcesStageZeroControlFromWitness',
  'pscriptSourcesStageSevenControlFromWitness',
  'pscriptSourcesStageEightControlFromWitness',
  'pscriptSourcesStageNineControlFromWitness',
  'pscriptSourcesRedeemerScanControlFromWitness',
  'pscriptSourcesStageTenControlFromWitness',
  'pscriptSourcesStageElevenControlFromWitness',
  'pscriptSourcesStageTwelveControlFromWitness';
* Binding predicate (@witness.ak:2718-2833@):
  'pscriptSourcesControlIsBound'.

All controls stay in their exact Aiken @Constr 0 [...]@ @Data@ representation
(matching "Midgard.FaultProof.ValidationMachine.WitnessPostResolve"), giving O(1)
interoperability with @pencodeNativeScriptsWitnessV1@ and downstream stage
validators.

Optimization notes:
* All 6 script-sources witness encoders share one body builder ('pencodeScriptSourcesBody')
  that takes the 2-byte array header (@0x98 0x1c@ or @0x98 0x1d@) directly —
  eliminating Aiken's 28-item encode + slice + re-concatenation copy.
* All 9 @*_from_witness@ decoders split the 28-element prefix in a single pass
  (drop 27, require the 28th) instead of Aiken's 3-pass @list.length@ + @split_last_data@ copy,
  and stage-specialized decoders omit linking @LOP.pdecodeControl@ and (for
  stages 0 & 7) @pscriptDiscoveryFromCbor@.
* 'pinlineSourceHashControlFromCbor' reuses the already-verified @hash_control@
  CBOR bytes from 'Blake2b.p224DecodeControl' instead of re-encoding it a second time.
* 'pscriptSourcesControlIsBound' calls unchecked body/sub-control encoders after
  validating all 8 frontiers and scalar bounds as @Bool@ conjuncts.
-}
module Midgard.FaultProof.ValidationMachine.WitnessScriptSources (
  -- * Observer & receive purpose scan controls (@witness.ak:488-558@)
  pemptyObserverPurposeScanControlData,
  pencodeObserverPurposeScanControlData,
  pemptyReceivePurposeScanControlData,
  pencodeReceivePurposeScanControlData,

  -- * Mint-fold & script-discovery controls (@witness.ak:1532-1676, 2363-2379, 2644-2654@)
  pemptyMintFoldControlData,
  pencodeMintFoldControlData,
  pmintFoldActiveStateIsEmptyData,
  pemptyScriptDiscoveryControlData,
  pencodeScriptDiscoveryBitmap,
  pdecodeScriptDiscoveryBitmap,
  pencodeScriptDiscoveryControlData,
  presetScriptDiscoveryCurrentData,

  -- * Inline source hash control (@witness.ak:1875-1934@)
  pencodeInlineSourceHashControlV1Data,
  pinlineSourceHashControlFromCbor,

  -- * Script-sources witness encoders (@witness.ak:560-657, 1936-2231@)
  pencodeScriptSourcesWitness,
  pencodeScriptSourcesPendingSourceWitness,
  pencodeScriptSourcesOutputProofWitness,
  pencodeScriptSourcesRedeemerItemWitness,
  pencodeScriptSourcesDiscoveryWitness,
  pexactScriptSourcesControl,

  -- * Script-sources decoders (@witness.ak:1738-1873, 2233-2564@)
  pisEmptyReceiveScan,
  pstageOneRawCommonInitial,
  pmintFoldFromData,
  pscriptSourcesControlFromDataItems,
  pscriptSourcesControlFromWitness,
  pscriptSourcesStageZeroControlFromWitness,
  pscriptSourcesStageSevenControlFromWitness,
  pscriptSourcesStageEightControlFromWitness,
  pscriptSourcesStageNineControlFromWitness,
  pscriptSourcesRedeemerScanControlFromWitness,
  pscriptSourcesStageTenControlFromWitness,
  pscriptSourcesStageElevenControlFromWitness,
  pscriptSourcesStageTwelveControlFromWitness,

  -- * Script-sources control binding (@witness.ak:2718-2833@)
  pscriptSourcesControlIsBound,
) where

import Midgard.FaultProof.ValidationMachine.Shared (pdefiniteBytes)
import Midgard.FaultProof.ValidationMachine.SharedExt (
  maxAggregateFieldPreimageBytes,
  maxTxSizeDerivedCollectionItemCount,
  pscriptDiscoveryBit,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (
  maxDistinctAssetCount,
  pcheckedBytesD,
  pcheckedIntD,
  pdecodeFrontierPeaks,
  pserialiseFields,
 )
import Midgard.FaultProof.ValidationMachine.WitnessPhaseA (pserInt)
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phashValidationContext)
import Midgard.Lib.Blake2bTrace qualified as Blake2b
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstr,
  pconstrFields,
  pconstrOf,
  pdropStatic,
  pfieldsN,
  pguard,
  pinvert,
  pisEmpty,
  pisNone,
  pnoMore,
  pnonEmpty,
  (#&&),
  (#/=),
  (#||),
 )
import Midgard.Lib.LedgerOutput.Proof.Control qualified as LOP
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pencodeFrontier, pfrontierIsWellFormed)
import Plutarch.Builtin.ByteString (
  pbyteStringToInteger,
  pintegerToByteString,
  pmostSignificantFirst,
 )
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Shared helpers ---------------------------------------------------------------

noneD :: Term s PData
noneD = pconstant (PD.Constr 1 [])

-- | Balanced concatenation of byte-string chunks.
catBS :: [Term s PByteString] -> Term s PByteString
catBS [] = pconstant ""
catBS [x] = x
catBS xs = let (l, r) = splitAt (length xs `div` 2) xs in catBS l <> catBS r

-- | Encode a byte string known to be either empty (@""@ -> @0x40@) or 28 bytes (@0x58 0x1c <> h@).
pencodeHash28OrEmpty :: Term s PByteString -> Term s PByteString
pencodeHash28OrEmpty h = pif (h #== pconstant "") (pconstant "\x40") (pconstant "\x58\x1c" <> h)

-- | Encode a byte string known to be 32 bytes (@0x58 0x20 <> h@).
pencodeHash32 :: Term s PByteString -> Term s PByteString
pencodeHash32 h = pconstant "\x58\x20" <> h

-- 1. Observer & receive purpose scan controls (@witness.ak:488-558@) -----------

-- | @empty_observer_purpose_scan_control()@.
pemptyObserverPurposeScanControlData :: Term s PData
pemptyObserverPurposeScanControlData = pconstant (PD.Constr 0 [PD.I 0, PD.I 0, PD.B ""])

pencodeObserverUnchecked :: Term s (PData :--> PByteString)
pencodeObserverUnchecked = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 3 (pconstrFields ctrlD) $ \case
    [totD, seenD, prevD] -> \_ ->
      pconstant "\x83"
        <> pserialiseData # totD
        <> pencodeHash28OrEmpty (pasByteStr # prevD)
        <> pserialiseData # seenD
    _ -> \_ -> perror

-- | @encode_observer_purpose_scan_control(control)@.
pencodeObserverPurposeScanControlData :: Term s (PData :--> PByteString)
pencodeObserverPurposeScanControlData = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 3 (pconstrFields ctrlD) $ \case
    [totD, seenD, prevD] -> \_ ->
      plet (pasInt # totD) $ \tot ->
        plet (pasInt # seenD) $ \seen ->
          plet (pasByteStr # prevD) $ \prev ->
            pguard
              ( 0 #<= tot
                  #&& 0 #<= seen
                  #&& seen #<= tot
                  #&& pif (seen #== 0) (prev #== pconstant "") (plengthBS # prev #== 28)
              )
              $ pconstant "\x83"
                <> pserialiseData # totD
                <> pif (seen #== 0) (pconstant "\x40") (pconstant "\x58\x1c" <> prev)
                <> pserialiseData # seenD
    _ -> \_ -> perror

-- | @empty_receive_purpose_scan_control()@.
pemptyReceivePurposeScanControlData :: Term s PData
pemptyReceivePurposeScanControlData =
  pconstant (PD.Constr 0 [PD.I 0, PD.List [], PD.I 0, PD.B "", PD.B "", PD.List []])

pencodeReceiveUnchecked :: Term s (PData :--> PByteString)
pencodeReceiveUnchecked = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 6 (pconstrFields ctrlD) $ \case
    [scD, spD, rcD, prevD, candD, dpD] -> \_ ->
      catBS
        [ pconstant "\x86" <> pserialiseData # scD
        , pencodeFrontier # (pasList # spD)
        , pserialiseData # rcD
        , pencodeHash28OrEmpty (pasByteStr # prevD)
        , pencodeHash28OrEmpty (pasByteStr # candD)
        , pencodeFrontier # (pasList # dpD)
        ]
    _ -> \_ -> perror

-- | @encode_receive_purpose_scan_control(control)@.
pencodeReceivePurposeScanControlData :: Term s (PData :--> PByteString)
pencodeReceivePurposeScanControlData = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 6 (pconstrFields ctrlD) $ \case
    [scD, spD, rcD, prevD, candD, dpD] -> \_ ->
      plet (pasInt # scD) $ \sc ->
        plet (pasList # spD) $ \sp ->
          plet (pasInt # rcD) $ \rc ->
            plet (pasByteStr # prevD) $ \prev ->
              plet (pasByteStr # candD) $ \cand ->
                pguard
                  ( 0 #<= sc
                      #&& pfrontierIsWellFormed # sc # sp
                      #&& 0 #<= rc
                      #&& pif (rc #== 0) (prev #== pconstant "") (plengthBS # prev #== 28)
                      #&& ( cand #== pconstant ""
                              #|| ( plengthBS # cand #== 28
                                      #&& (prev #== pconstant "" #|| prev #< cand)
                                  )
                          )
                  )
                  $ catBS
                    [ pconstant "\x86" <> pserialiseData # scD
                    , pencodeFrontier # sp
                    , pserialiseData # rcD
                    , pif (rc #== 0) (pconstant "\x40") (pconstant "\x58\x1c" <> prev)
                    , pencodeHash28OrEmpty cand
                    , pencodeFrontier # (pasList # dpD)
                    ]
    _ -> \_ -> perror

-- 2. Mint-fold & script-discovery controls (@witness.ak:1532-1676, 2363-2379) --

-- | @empty_mint_fold_control()@.
pemptyMintFoldControlData :: Term s PData
pemptyMintFoldControlData =
  pconstant
    ( PD.Constr
        0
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

-- | @encode_mint_fold_control(control)@.
pencodeMintFoldControlData :: Term s (PData :--> PByteString)
pencodeMintFoldControlData = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 12 (pconstrFields ctrlD) $ \case
    [pcD, pcurD, prevPD, actPD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \_ ->
      catBS
        [ pconstant "\x8c" <> pserialiseData # pcD <> pserialiseData # pcurD
        , pdefiniteBytes # (pasByteStr # prevPD) <> pdefiniteBytes # (pasByteStr # actPD)
        , pserialiseData # iLenD <> pdefiniteBytes # (pasByteStr # iCommD)
        , pserialiseFields [iCurD, aRemD, paCurD]
        , pdefiniteBytes # (pasByteStr # prevAD) <> pserialiseData # aCntD <> pencodeFrontier # (pasList # aPeaksD)
        ]
    _ -> \_ -> perror

-- | @mint_fold_active_state_is_empty(control)@.
pmintFoldActiveStateIsEmptyData :: Term s (PData :--> PBool)
pmintFoldActiveStateIsEmptyData = phoistAcyclic $ plam $ \ctrlD ->
  pats [3, 4, 5, 6, 7, 8, 9] (pconstrFields ctrlD) $ \case
    [actPD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD] ->
      pasByteStr # actPD #== pconstant ""
        #&& pasInt # iLenD #== 0
        #&& pasByteStr # iCommD #== pconstant ""
        #&& pasInt # iCurD #== 0
        #&& pasInt # aRemD #== 0
        #&& pasInt # paCurD #== 0
        #&& pasByteStr # prevAD #== pconstant ""
    _ -> perror

-- | @empty_script_discovery_control()@.
pemptyScriptDiscoveryControlData :: Term s PData
pemptyScriptDiscoveryControlData =
  pconstant
    ( PD.Constr
        0
        [ PD.I 0
        , PD.I 0
        , PD.I 0
        , PD.I (-1)
        , PD.I (-1)
        , PD.B ""
        , PD.B ""
        , PD.I (-1)
        , PD.I (-1)
        , PD.B ""
        , PD.I 0
        , PD.I 0
        , PD.B ""
        , PD.I 0
        , PD.List []
        ]
    )

-- | @encode_script_discovery_bitmap(value)@.
pencodeScriptDiscoveryBitmap :: Term s (PInteger :--> PByteString)
pencodeScriptDiscoveryBitmap = phoistAcyclic $ plam $ \val ->
  pguard (0 #<= val) $
    pif
      (val #== 0)
      (pconstant "")
      ( plet (pintegerToByteString # pmostSignificantFirst # 0 # val) $ \bs ->
          pguard (plengthBS # bs #<= 2048) bs
      )

-- | @decode_script_discovery_bitmap(bytes)@.
pdecodeScriptDiscoveryBitmap :: Term s (PByteString :--> PInteger)
pdecodeScriptDiscoveryBitmap = phoistAcyclic $ plam $ \bs ->
  plet (plengthBS # bs) $ \len ->
    pguard (len #<= 2048 #&& (len #== 0 #|| pbyteAt bs 0 #/= 0)) $
      pbyteStringToInteger # pmostSignificantFirst # bs

-- | @encode_script_discovery_control(control)@.
pencodeScriptDiscoveryControlData :: Term s (PData :--> PByteString)
pencodeScriptDiscoveryControlData = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 15 (pconstrFields ctrlD) $ \case
    [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, redHashD, eCntD, ePeaksD] -> \_ ->
      catBS
        [ pconstant "\x8f" <> pserialiseFields [pCurD, sCurD, rCurD, cpKindD, cpIdxD]
        , pdefiniteBytes # (pasByteStr # cShD) <> pdefiniteBytes # (pasByteStr # cSubD)
        , pserialiseData # mSrcD <> pserialiseData # mLangD <> pdefiniteBytes # (pasByteStr # mLeafD)
        , pdefiniteBytes # (pencodeScriptDiscoveryBitmap # (pasInt # inlBmpD))
        , pdefiniteBytes # (pencodeScriptDiscoveryBitmap # (pasInt # redBmpD))
        , pdefiniteBytes # (pasByteStr # redHashD) <> pserialiseData # eCntD <> pencodeFrontier # (pasList # ePeaksD)
        ]
    _ -> \_ -> perror

pscriptDiscoveryFromCbor :: Term s (PByteString :--> PData)
pscriptDiscoveryFromCbor = phoistAcyclic $ plam $ \discCbor ->
  pfieldsN 15 (pasList # (pdecode # pconstant envelopeBound # discCbor)) $ \case
    [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, redHashD, eCntD, ePeaksD] -> \more ->
      pnoMore more $
        pconstrOf
          0
          [ pcheckedIntD pCurD
          , pcheckedIntD sCurD
          , pcheckedIntD rCurD
          , pcheckedIntD cpKindD
          , pcheckedIntD cpIdxD
          , pcheckedBytesD cShD
          , pcheckedBytesD cSubD
          , pcheckedIntD mSrcD
          , pcheckedIntD mLangD
          , pcheckedBytesD mLeafD
          , pI (pdecodeScriptDiscoveryBitmap # (pasByteStr # inlBmpD))
          , pI (pdecodeScriptDiscoveryBitmap # (pasByteStr # redBmpD))
          , pcheckedBytesD redHashD
          , pcheckedIntD eCntD
          , plistData # (pdecodeFrontierPeaks # ePeaksD)
          ]
    _ -> \_ -> perror

-- | @reset_script_discovery_current(control)@.
presetScriptDiscoveryCurrentData :: Term s (PData :--> PData)
presetScriptDiscoveryCurrentData = phoistAcyclic $ plam $ \ctrlD ->
  pats [0, 10, 11, 13, 14] (pconstrFields ctrlD) $ \case
    [pCurD, inlBmpD, redBmpD, eCntD, ePeaksD] ->
      pconstrOf
        0
        [ pCurD
        , pconstant (PD.I 0)
        , pconstant (PD.I 0)
        , pconstant (PD.I (-1))
        , pconstant (PD.I (-1))
        , pconstant (PD.B "")
        , pconstant (PD.B "")
        , pconstant (PD.I (-1))
        , pconstant (PD.I (-1))
        , pconstant (PD.B "")
        , inlBmpD
        , redBmpD
        , pconstant (PD.B "")
        , eCntD
        , ePeaksD
        ]
    _ -> perror

-- 3. Inline source hash control (@witness.ak:1875-1934@) -----------------------

pinlineHashScalarsValid ::
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PBool
pinlineHashScalarsValid v srcIdx inlCnt lang payOff payLen itemLen itemComm =
  v #== 1
    #&& 0 #<= srcIdx
    #&& srcIdx #< inlCnt
    #&& (lang #== 0 #|| lang #== 3 #|| lang #== 128)
    #&& 0 #< payOff
    #&& 0 #<= payLen
    #&& itemLen #== payOff + payLen
    #&& 0 #< itemLen
    #&& itemLen #<= pconstant maxAggregateFieldPreimageBytes
    #&& plengthBS # itemComm #== 32

-- | @encode_inline_source_hash_control_v1(control)@.
pencodeInlineSourceHashControlV1Data :: Term s (PData :--> PByteString)
pencodeInlineSourceHashControlV1Data = phoistAcyclic $ plam $ \ctrlD ->
  pfieldsN 9 (pconstrFields ctrlD) $ \case
    [vD, srcIdxD, inlCntD, langD, payOffD, payLenD, itemLenD, itemCommD, hcD] -> \_ ->
      plet (pasByteStr # itemCommD) $ \itemComm ->
        pguard
          ( pinlineHashScalarsValid
              (pasInt # vD)
              (pasInt # srcIdxD)
              (pasInt # inlCntD)
              (pasInt # langD)
              (pasInt # payOffD)
              (pasInt # payLenD)
              (pasInt # itemLenD)
              itemComm
          )
          $ plet (Blake2b.pfromControlData hcD)
          $ \hc ->
            catBS
              [ pconstant "\x89\x01"
                  <> pserialiseFields [srcIdxD, inlCntD, langD, payOffD, payLenD, itemLenD]
              , pencodeHash32 itemComm
              , pdefiniteBytes # (Blake2b.p224EncodeControl # hc)
              ]
    _ -> \_ -> perror

-- | @inline_source_hash_control_from_cbor(control_cbor)@.
pinlineSourceHashControlFromCbor :: Term s (PByteString :--> PData)
pinlineSourceHashControlFromCbor = phoistAcyclic $ plam $ \controlCbor ->
  pfieldsN 9 (pasList # (pdecode # pconstant envelopeBound # controlCbor)) $ \case
    [vD, srcIdxD, inlCntD, langD, payOffD, payLenD, itemLenD, itemCommD, hcBytesD] -> \more ->
      pnoMore more $
        plet (pasInt # vD) $ \v ->
          plet (pasInt # srcIdxD) $ \srcIdx ->
            plet (pasInt # inlCntD) $ \inlCnt ->
              plet (pasInt # langD) $ \lang ->
                plet (pasInt # payOffD) $ \payOff ->
                  plet (pasInt # payLenD) $ \payLen ->
                    plet (pasInt # itemLenD) $ \itemLen ->
                      plet (pasByteStr # itemCommD) $ \itemComm ->
                        plet (pasByteStr # hcBytesD) $ \hcBytes ->
                          -- Decode & canonical-verify hash_control once, then reuse hcBytes
                          -- for the outer round-trip equality instead of re-encoding it.
                          plet (Blake2b.p224DecodeControl # hcBytes) $ \hc ->
                            pguard
                              ( pinlineHashScalarsValid v srcIdx inlCnt lang payOff payLen itemLen itemComm
                                  #&& ( catBS
                                          [ pconstant "\x89\x01"
                                              <> pserialiseFields [srcIdxD, inlCntD, langD, payOffD, payLenD, itemLenD]
                                          , pencodeHash32 itemComm
                                          , pdefiniteBytes # hcBytes
                                          ]
                                          #== controlCbor
                                      )
                              )
                              $ pconstrOf
                                0
                                [ vD
                                , srcIdxD
                                , inlCntD
                                , langD
                                , payOffD
                                , payLenD
                                , itemLenD
                                , itemCommD
                                , Blake2b.ptoControlData hc
                                ]
    _ -> \_ -> perror

-- 4. Script-sources witness encoders (@witness.ak:560-657, 1936-2231@) ---------

{- | Shared 28-item body encoder on the 31-field list of @ScriptSourcesControlV1@,
taking the 2-byte array header (@0x98 0x1c@ or @0x98 0x1d@) and stage override
(or @ctrl.stage@), with optional guard checking.
-}
pencodeScriptSourcesBodyFromFields ::
  Bool ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString
pencodeScriptSourcesBodyFromFields checked hdr stageOverride fs =
  pfieldsN 31 fs $ \case
    [ compactD
      , wsD
      , lengthsD
      , ctxD
      , resInCntD
      , sigCntD
      , sigCommD
      , resPeaksD
      , _stageD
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
      , _discD
      , _outProofD
      , _pendD
      , mintFoldD
      , resSchedD
      ] -> \_ ->
        plet stageOverride $ \st ->
          plet (pasByteStr # sigCommD) $ \sigComm ->
            plet (pasByteStr # replayRemD) $ \replayRem ->
              plet (pasByteStr # resSchedD) $ \resSched ->
                plet (pasList # resPeaksD) $ \resPeaks ->
                  plet (pasList # srcPeaksD) $ \srcPeaks ->
                    plet (pasList # redPeaksD) $ \redPeaks ->
                      plet (pasList # purpPeaksD) $ \purpPeaks ->
                        plet (pasList # outPeaksD) $ \outPeaks ->
                          let body =
                                catBS
                                  [ hdr
                                      <> pdefiniteBytes # (pasByteStr # compactD)
                                      <> pdefiniteBytes # (pasByteStr # wsD)
                                      <> pdefiniteBytes # (pasByteStr # lengthsD)
                                      <> pdefiniteBytes # (pasByteStr # ctxD)
                                  , pserialiseData # resInCntD
                                      <> pserialiseData # sigCntD
                                      <> pencodeHash32 sigComm
                                      <> pencodeFrontier # resPeaks
                                      <> pserInt # st
                                  , pserialiseData # srcCntD
                                      <> pencodeFrontier # srcPeaks
                                      <> pserialiseData # redCntD
                                      <> pencodeFrontier # redPeaks
                                  , pserialiseData # replayCurD
                                      <> pencodeHash32 replayRem
                                      <> pserialiseData # spendIdxD
                                      <> pserialiseData # purpCntD
                                      <> pencodeFrontier # purpPeaks
                                  , pserialiseData # outCurD
                                      <> pserialiseData # outCntD
                                      <> pencodeFrontier # outPeaks
                                      <> pserialiseData # outTotD
                                  , (if checked then pencodeReceivePurposeScanControlData else pencodeReceiveUnchecked) # recvScanD
                                      <> pserialiseData # inlCntD
                                      <> pserialiseData # redTotD
                                      <> (if checked then pencodeObserverPurposeScanControlData else pencodeObserverUnchecked) # obsScanD
                                  , pencodeMintFoldControlData # mintFoldD
                                      <> pencodeHash32 resSched
                                  ]
                           in if not checked
                                then pguard (0 #<= st #&& plengthBS # resSched #== 32) body
                                else
                                  plet (pasInt # srcCntD) $ \srcCnt ->
                                    plet (pasInt # redCntD) $ \redCnt ->
                                      plet (pasInt # replayCurD) $ \replayCur ->
                                        plet (pasInt # outCurD) $ \outCur ->
                                          plet (pasInt # outCntD) $ \outCnt ->
                                            plet (pasInt # inlCntD) $ \inlCnt ->
                                              pguard
                                                ( 0 #<= pasInt # resInCntD
                                                    #&& 0 #<= pasInt # sigCntD
                                                    #&& plengthBS # sigComm #== 32
                                                    #&& pfrontierIsWellFormed # replayCur # resPeaks
                                                    #&& 0 #<= st
                                                    #&& 0 #<= srcCnt
                                                    #&& pfrontierIsWellFormed # srcCnt # srcPeaks
                                                    #&& 0 #<= redCnt
                                                    #&& pfrontierIsWellFormed # redCnt # redPeaks
                                                    #&& 0 #<= replayCur
                                                    #&& plengthBS # replayRem #== 32
                                                    #&& 0 #<= pasInt # spendIdxD
                                                    #&& plet (pasInt # purpCntD) (\pc -> 0 #<= pc #&& pfrontierIsWellFormed # pc # purpPeaks)
                                                    #&& 0 #<= outCur
                                                    #&& 0 #<= outCnt
                                                    #&& pfrontierIsWellFormed # outCnt # outPeaks
                                                    #&& outCur #<= outCnt
                                                    #&& outCnt #<= pasInt # outTotD
                                                    #&& 0 #<= inlCnt
                                                    #&& pif (st #<= 2) (srcCnt #<= inlCnt) (inlCnt #<= srcCnt)
                                                    #&& redCnt #<= pasInt # redTotD
                                                    #&& plengthBS # resSched #== 32
                                                )
                                                body
    _ -> \_ -> perror

pencodeChecked28 :: Term s (PByteString :--> PInteger :--> PData :--> PByteString)
pencodeChecked28 = phoistAcyclic $ plam $ \hdr st ctrlD ->
  pencodeScriptSourcesBodyFromFields True hdr st (pconstrFields ctrlD)

-- | @validation_machine/witness.encode_script_sources_witness@ (28 arguments).
pencodeScriptSourcesWitness ::
  Term
    s
    ( PByteString
        :--> PByteString
        :--> PByteString
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PByteString
        :--> PBuiltinList PData
        :--> PInteger
        :--> PInteger
        :--> PBuiltinList PData
        :--> PInteger
        :--> PBuiltinList PData
        :--> PInteger
        :--> PByteString
        :--> PInteger
        :--> PInteger
        :--> PBuiltinList PData
        :--> PInteger
        :--> PInteger
        :--> PBuiltinList PData
        :--> PInteger
        :--> PData
        :--> PInteger
        :--> PInteger
        :--> PData
        :--> PData
        :--> PByteString
        :--> PByteString
    )
pencodeScriptSourcesWitness = phoistAcyclic $
  plam $
    \compact ws lengths ctx resInCnt sigCnt sigComm resPeaks st srcCnt srcPeaks redCnt redPeaks replayCur replayRem spendIdx purpCnt purpPeaks outCur outCnt outPeaks outTot recvScanD inlCnt redTot obsScanD mintFoldD resSched ->
      pguard
        ( 0 #<= resInCnt
            #&& 0 #<= sigCnt
            #&& plengthBS # sigComm #== 32
            #&& pfrontierIsWellFormed # replayCur # resPeaks
            #&& 0 #<= st
            #&& 0 #<= srcCnt
            #&& pfrontierIsWellFormed # srcCnt # srcPeaks
            #&& 0 #<= redCnt
            #&& pfrontierIsWellFormed # redCnt # redPeaks
            #&& 0 #<= replayCur
            #&& plengthBS # replayRem #== 32
            #&& 0 #<= spendIdx
            #&& 0 #<= purpCnt
            #&& pfrontierIsWellFormed # purpCnt # purpPeaks
            #&& 0 #<= outCur
            #&& 0 #<= outCnt
            #&& pfrontierIsWellFormed # outCnt # outPeaks
            #&& outCur #<= outCnt
            #&& outCnt #<= outTot
            #&& 0 #<= inlCnt
            #&& pif (st #<= 2) (srcCnt #<= inlCnt) (inlCnt #<= srcCnt)
            #&& redCnt #<= redTot
            #&& plengthBS # resSched #== 32
        )
        $ catBS
          [ pconstant "\x98\x1c"
              <> pdefiniteBytes # compact
              <> pdefiniteBytes # ws
              <> pdefiniteBytes # lengths
              <> pdefiniteBytes # ctx
          , pserInt # resInCnt
              <> pserInt # sigCnt
              <> pencodeHash32 sigComm
              <> pencodeFrontier # resPeaks
              <> pserInt # st
          , pserInt # srcCnt
              <> pencodeFrontier # srcPeaks
              <> pserInt # redCnt
              <> pencodeFrontier # redPeaks
          , pserInt # replayCur
              <> pencodeHash32 replayRem
              <> pserInt # spendIdx
              <> pserInt # purpCnt
              <> pencodeFrontier # purpPeaks
          , pserInt # outCur
              <> pserInt # outCnt
              <> pencodeFrontier # outPeaks
              <> pserInt # outTot
          , pencodeReceivePurposeScanControlData # recvScanD
              <> pserInt # inlCnt
              <> pserInt # redTot
              <> pencodeObserverPurposeScanControlData # obsScanD
          , pencodeMintFoldControlData # mintFoldD
              <> pencodeHash32 resSched
          ]

-- | @encode_script_sources_pending_source_witness(control, pending_source_cbor)@.
pencodeScriptSourcesPendingSourceWitness :: Term s (PData :--> PByteString :--> PByteString)
pencodeScriptSourcesPendingSourceWitness = phoistAcyclic $ plam $ \ctrlD pendBs ->
  pguard (pasInt # pat 8 (pconstrFields ctrlD) #== 0 #&& pinvert (pendBs #== pconstant "")) $
    pencodeChecked28 # pconstant "\x98\x1d" # 0 # ctrlD <> pdefiniteBytes # pendBs

-- | @encode_script_sources_output_proof_witness(control, output_proof)@.
pencodeScriptSourcesOutputProofWitness :: Term s (PData :--> LOP.PProofControl :--> PByteString)
pencodeScriptSourcesOutputProofWitness = phoistAcyclic $ plam $ \ctrlD outProof ->
  pguard (pasInt # pat 8 (pconstrFields ctrlD) #== 5) $
    pencodeChecked28 # pconstant "\x98\x1d" # 5 # ctrlD
      <> pdefiniteBytes # (LOP.pencodeControl # outProof)

-- | @encode_script_sources_redeemer_item_witness(control, redeemer_item_control_hash)@.
pencodeScriptSourcesRedeemerItemWitness :: Term s (PData :--> PByteString :--> PByteString)
pencodeScriptSourcesRedeemerItemWitness = phoistAcyclic $ plam $ \ctrlD hash ->
  pguard (pasInt # pat 8 (pconstrFields ctrlD) #== 1 #&& plengthBS # hash #== 32) $
    pencodeChecked28 # pconstant "\x98\x1d" # 1 # ctrlD <> pencodeHash32 hash

-- | @encode_script_sources_discovery_witness(control, stage, discovery)@.
pencodeScriptSourcesDiscoveryWitness :: Term s (PData :--> PInteger :--> PData :--> PByteString)
pencodeScriptSourcesDiscoveryWitness = phoistAcyclic $ plam $ \ctrlD st discD ->
  pguard (8 #<= st) $
    pencodeChecked28 # pconstant "\x98\x1d" # st # ctrlD
      <> pdefiniteBytes # (pencodeScriptDiscoveryControlData # discD)

pexactScriptSourcesWith :: Bool -> Term s PData -> Term s PByteString
pexactScriptSourcesWith checked ctrlD =
  plet (pconstrFields ctrlD) $ \fs ->
    pats [8, 26, 27, 28] fs $ \case
      [stD, discD, outProofOptD, pendD] ->
        plet (pasInt # stD) $ \st ->
          plet (pasByteStr # pendD) $ \pend ->
            let enc28 = pencodeScriptSourcesBodyFromFields checked (pconstant "\x98\x1c") st fs
                enc29 = pencodeScriptSourcesBodyFromFields checked (pconstant "\x98\x1d") st fs
             in pif
                  (st #== 0 #&& pinvert (pend #== pconstant ""))
                  (enc29 <> pdefiniteBytes # pend)
                  ( pif
                      (st #== 1 #&& pinvert (pend #== pconstant ""))
                      (pguard (plengthBS # pend #== 32) (enc29 <> pencodeHash32 pend))
                      ( pif
                          (st #== 5)
                          ( pconstr outProofOptD $ \ot ofs ->
                              pif
                                (ot #== 1)
                                enc28
                                (enc29 <> pdefiniteBytes # (LOP.pencodeControl # LOP.pfromProofControlData (pat 0 ofs)))
                          )
                          ( pif
                              (st #< 8)
                              (pguard (pisNone # outProofOptD) enc28)
                              ( pguard (pisNone # outProofOptD) $
                                  enc29 <> pdefiniteBytes # (pencodeScriptDiscoveryControlData # discD)
                              )
                          )
                      )
                  )
      _ -> perror

-- | @validation_machine/witness.exact_script_sources_control(control)@.
pexactScriptSourcesControl :: Term s (PData :--> PByteString)
pexactScriptSourcesControl = phoistAcyclic $ plam (pexactScriptSourcesWith True)

-- 5. Script-sources decoders (@witness.ak:1738-1873, 2233-2564@) ---------------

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
    #&& pisEmpty (pasList # resPeaksD)
    #&& pasInt # replayCurD #== 0
    #&& pasInt # spendIdxD #== 0
    #&& pasInt # purpCntD #== 0
    #&& pasInt # outCurD #== 0
    #&& pasInt # outCntD #== 0
    #&& pisEmptyReceiveScan recvScanD

pisEmptyReceiveScan :: Term s PData -> Term s PBool
pisEmptyReceiveScan d =
  pfieldsN 6 (pasList # d) $ \case
    [sources, peaks, count, prev, candidate, descriptors] -> \rest ->
      pisEmpty rest
        #&& pasInt # sources #== 0
        #&& pisEmpty (pasList # peaks)
        #&& pasInt # count #== 0
        #&& pasByteStr # prev #== pconstant ""
        #&& pasByteStr # candidate #== pconstant ""
        #&& pisEmpty (pasList # descriptors)
    _ -> \_ -> perror

pmintFoldFromData :: Term s (PData :--> PData)
pmintFoldFromData = phoistAcyclic $ plam $ \d ->
  pfieldsN 12 (pasList # d) $ \case
    [pcD, pcurD, prevPD, actPD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \more ->
      pnoMore more $
        pconstrOf
          0
          [ pcheckedIntD pcD
          , pcheckedIntD pcurD
          , pcheckedBytesD prevPD
          , pcheckedBytesD actPD
          , pcheckedIntD iLenD
          , pcheckedBytesD iCommD
          , pcheckedIntD iCurD
          , pcheckedIntD aRemD
          , pcheckedIntD paCurD
          , pcheckedBytesD prevAD
          , pcheckedIntD aCntD
          , plistData # (pdecodeFrontierPeaks # aPeaksD)
          ]
    _ -> \_ -> perror

-- | Build @ScriptSourcesControlV1@ @Data@ from an already-unpacked 28-item list + 3 extension fields.
pscriptSourcesFrom28 ::
  Term s (PBuiltinList PData :--> PData :--> PData :--> PByteString :--> PData)
pscriptSourcesFrom28 = phoistAcyclic $ plam $ \items28 discD outProofOptD pendBs ->
  pfieldsN 28 items28 $ \case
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
      ] -> \_ ->
        pfieldsN 3 (pasList # obsScanD) $ \case
          [obsTotD, obsPrevD, obsSeenD] -> \obsMore ->
            pnoMore obsMore $
              pfieldsN 6 (pasList # recvScanD) $ \case
                [rSrcCntD, rSrcPeaksD, rCntD, rPrevD, rCandD, rDescPeaksD] -> \recvMore ->
                  pnoMore recvMore $
                    plet (pasByteStr # resSchedD) $ \resSched ->
                      pguard (plengthBS # resSched #== 32) $
                        pconstrOf
                          0
                          [ pcheckedBytesD compactD
                          , pcheckedBytesD wsD
                          , pcheckedBytesD lengthsD
                          , pcheckedBytesD ctxD
                          , pcheckedIntD resInCntD
                          , pcheckedIntD sigCntD
                          , pcheckedBytesD sigCommD
                          , plistData # (pdecodeFrontierPeaks # resPeaksD)
                          , pcheckedIntD stageD
                          , pcheckedIntD srcCntD
                          , plistData # (pdecodeFrontierPeaks # srcPeaksD)
                          , pcheckedIntD redCntD
                          , plistData # (pdecodeFrontierPeaks # redPeaksD)
                          , pcheckedIntD replayCurD
                          , pcheckedBytesD replayRemD
                          , pcheckedIntD spendIdxD
                          , pcheckedIntD purpCntD
                          , plistData # (pdecodeFrontierPeaks # purpPeaksD)
                          , pcheckedIntD outCurD
                          , pcheckedIntD outCntD
                          , plistData # (pdecodeFrontierPeaks # outPeaksD)
                          , pcheckedIntD outTotD
                          , pconstrOf
                              0
                              [ pcheckedIntD rSrcCntD
                              , plistData # (pdecodeFrontierPeaks # rSrcPeaksD)
                              , pcheckedIntD rCntD
                              , pcheckedBytesD rPrevD
                              , pcheckedBytesD rCandD
                              , plistData # (pdecodeFrontierPeaks # rDescPeaksD)
                              ]
                          , pcheckedIntD inlCntD
                          , pcheckedIntD redTotD
                          , pconstrOf
                              0
                              [ pcheckedIntD obsTotD
                              , pcheckedIntD obsSeenD
                              , pcheckedBytesD obsPrevD
                              ]
                          , discD
                          , outProofOptD
                          , pB pendBs
                          , pmintFoldFromData # mintFoldD
                          , resSchedD
                          ]
                _ -> \_ -> perror
          _ -> \_ -> perror
    _ -> \_ -> perror

-- | @script_sources_control_from_data_items(items, discovery, output_proof)@.
pscriptSourcesControlFromDataItems ::
  Term s (PBuiltinList PData :--> PData :--> PData :--> PData)
pscriptSourcesControlFromDataItems = phoistAcyclic $ plam $ \items discD outProofOptD ->
  pnonEmpty (pdropStatic 27 items) $ \_ more ->
    pnoMore more $ pscriptSourcesFrom28 # items # discD # outProofOptD # pconstant ""

-- | @script_sources_control_from_witness(work_witness_cbor)@.
pscriptSourcesControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesControlFromWitness = phoistAcyclic $ plam $ \workWitnessCbor ->
  plet (pasList # (pdecode # pconstant envelopeBound # workWitnessCbor)) $ \items ->
    pnonEmpty (pdropStatic 27 items) $ \_ rest ->
      pcaseList
        rest
        (pscriptSourcesFrom28 # items # pemptyScriptDiscoveryControlData # noneD # pconstant "")
        $ \ext more ->
          pnoMore more $
            plet (pasInt # pat 8 items) $ \st ->
              pif
                (st #== 0 #|| st #== 1)
                (pscriptSourcesFrom28 # items # pemptyScriptDiscoveryControlData # noneD # (pasByteStr # ext))
                ( pif
                    (st #== 5)
                    ( pscriptSourcesFrom28
                        # items
                        # pemptyScriptDiscoveryControlData
                        # pconstrOf 0 [LOP.ptoProofControlData (LOP.pdecodeControl # (pasByteStr # ext))]
                        # pconstant ""
                    )
                    ( pguard (8 #<= st) $
                        pscriptSourcesFrom28
                          # items
                          # (pscriptDiscoveryFromCbor # (pasByteStr # ext))
                          # noneD
                          # pconstant ""
                    )
                )

-- | @script_sources_stage_zero_control_from_witness(work_witness_cbor)@.
pscriptSourcesStageZeroControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageZeroControlFromWitness = phoistAcyclic $ plam $ \workWitnessCbor ->
  plet (pasList # (pdecode # pconstant envelopeBound # workWitnessCbor)) $ \items ->
    pnonEmpty (pdropStatic 27 items) $ \_ rest ->
      pcaseList
        rest
        (pscriptSourcesFrom28 # items # pemptyScriptDiscoveryControlData # noneD # pconstant "")
        $ \ext more ->
          pnoMore more $
            pguard (pasInt # pat 8 items #== 0) $
              pscriptSourcesFrom28 # items # pemptyScriptDiscoveryControlData # noneD # (pasByteStr # ext)

-- | @script_sources_stage_seven_control_from_witness(work_witness_cbor)@.
pscriptSourcesStageSevenControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageSevenControlFromWitness = phoistAcyclic $ plam $ \workWitnessCbor ->
  plet (pasList # (pdecode # pconstant envelopeBound # workWitnessCbor)) $ \items ->
    pnonEmpty (pdropStatic 27 items) $ \_ more ->
      pnoMore more $
        pguard (pasInt # pat 8 items #== 7) $
          pscriptSourcesFrom28 # items # pemptyScriptDiscoveryControlData # noneD # pconstant ""

-- | Shared 29-item discovery stage decoder (@stages 8..12@).
pscriptSourcesDiscoveryStageFromWitness ::
  (Term s PInteger -> Term s PBool) ->
  Term s PByteString ->
  Term s PData
pscriptSourcesDiscoveryStageFromWitness stageOk workWitnessCbor =
  plet (pasList # (pdecode # pconstant envelopeBound # workWitnessCbor)) $ \items ->
    pnonEmpty (pdropStatic 27 items) $ \_ rest ->
      pcaseList rest perror $ \ext more ->
        pnoMore more $
          pguard (stageOk (pasInt # pat 8 items)) $
            pscriptSourcesFrom28
              # items
              # (pscriptDiscoveryFromCbor # (pasByteStr # ext))
              # noneD
              # pconstant ""

-- | @script_sources_stage_eight_control_from_witness@.
pscriptSourcesStageEightControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageEightControlFromWitness =
  phoistAcyclic $ plam (pscriptSourcesDiscoveryStageFromWitness (#== 8))

-- | @script_sources_stage_nine_control_from_witness@.
pscriptSourcesStageNineControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageNineControlFromWitness =
  phoistAcyclic $ plam (pscriptSourcesDiscoveryStageFromWitness (#== 9))

-- | @script_sources_redeemer_scan_control_from_witness@ (stage 10 or 12).
pscriptSourcesRedeemerScanControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesRedeemerScanControlFromWitness =
  phoistAcyclic $ plam (pscriptSourcesDiscoveryStageFromWitness (\s -> s #== 10 #|| s #== 12))

-- | @script_sources_stage_ten_control_from_witness@.
pscriptSourcesStageTenControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageTenControlFromWitness =
  phoistAcyclic $ plam (pscriptSourcesDiscoveryStageFromWitness (#== 10))

-- | @script_sources_stage_eleven_control_from_witness@.
pscriptSourcesStageElevenControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageElevenControlFromWitness =
  phoistAcyclic $ plam (pscriptSourcesDiscoveryStageFromWitness (#== 11))

-- | @script_sources_stage_twelve_control_from_witness@.
pscriptSourcesStageTwelveControlFromWitness :: Term s (PByteString :--> PData)
pscriptSourcesStageTwelveControlFromWitness =
  phoistAcyclic $ plam (pscriptSourcesDiscoveryStageFromWitness (#== 12))

-- 6. Script-sources binding (@witness.ak:2105-2140, 2260-2346, 2566-2833@) -----

pobserverScanWf :: Term s (PInteger :--> PData :--> PBool)
pobserverScanWf = phoistAcyclic $ plam $ \st scanD ->
  pfieldsN 3 (pconstrFields scanD) $ \case
    [totD, seenD, prevD] -> \_ ->
      plet (pasInt # totD) $ \tot ->
        plet (pasInt # seenD) $ \seen ->
          plet (pasByteStr # prevD) $ \prev ->
            0 #<= tot
              #&& 0 #<= seen
              #&& seen #<= tot
              #&& pif (seen #== 0) (prev #== pconstant "") (plengthBS # prev #== 28)
              #&& pif (st #== 7) (pconstant True) (tot #== 0 #&& seen #== 0 #&& prev #== pconstant "")
    _ -> \_ -> perror

preceiveScanWf :: Term s (PInteger :--> PInteger :--> PInteger :--> PData :--> PBool)
preceiveScanWf = phoistAcyclic $ plam $ \st outCur outCnt scanD ->
  pfieldsN 6 (pconstrFields scanD) $ \case
    [scD, spD, rcD, prevD, candD, dpD] -> \_ ->
      plet (pif (st #< 5) 0 (pif (st #== 5) outCur outCnt)) $ \descCnt ->
        plet (pasInt # scD) $ \sc ->
          plet (pasList # spD) $ \sp ->
            plet (pasInt # rcD) $ \rc ->
              plet (pasByteStr # prevD) $ \prev ->
                plet (pasByteStr # candD) $ \cand ->
                  plet (pasList # dpD) $ \dp ->
                    pfrontierIsWellFormed # descCnt # dp
                      #&& 0 #<= sc
                      #&& sc #<= outCnt
                      #&& pfrontierIsWellFormed # sc # sp
                      #&& 0 #<= rc
                      #&& rc #<= sc
                      #&& pif (rc #== 0) (prev #== pconstant "") (plengthBS # prev #== 28)
                      #&& ( cand #== pconstant ""
                              #|| (plengthBS # cand #== 28 #&& (prev #== pconstant "" #|| prev #< cand))
                          )
                      #&& pif
                        (st #< 5)
                        (sc #== 0 #&& pisEmpty sp #&& rc #== 0 #&& prev #== pconstant "" #&& cand #== pconstant "" #&& pisEmpty dp)
                        ( pif
                            (st #< 7)
                            (rc #== 0 #&& prev #== pconstant "" #&& cand #== pconstant "")
                            ( pif
                                (st #== 7)
                                (pconstant True)
                                (sc #== 0 #&& pisEmpty sp #&& rc #== 0 #&& prev #== pconstant "" #&& cand #== pconstant "")
                            )
                        )
    _ -> \_ -> perror

pmintFoldWf :: Term s (PInteger :--> PData :--> PBool)
pmintFoldWf = phoistAcyclic $ plam $ \st ctrlD ->
  pfieldsN 12 (pconstrFields ctrlD) $ \case
    [pcD, pcurD, prevPD, actPD, iLenD, iCommD, iCurD, aRemD, paCurD, prevAD, aCntD, aPeaksD] -> \_ ->
      plet (pasInt # pcD) $ \pc ->
        plet (pasInt # pcurD) $ \pcur ->
          plet (pasByteStr # prevPD) $ \prevP ->
            plet (pasByteStr # actPD) $ \actP ->
              plet (pasInt # iLenD) $ \iLen ->
                plet (pasByteStr # iCommD) $ \iComm ->
                  plet (pasInt # iCurD) $ \iCur ->
                    plet (pasInt # aRemD) $ \aRem ->
                      plet (pasInt # paCurD) $ \paCur ->
                        plet (pasByteStr # prevAD) $ \prevA ->
                          plet (pasInt # aCntD) $ \aCnt ->
                            plet (pasList # aPeaksD) $ \aPeaks ->
                              let activeEmpty =
                                    actP #== pconstant ""
                                      #&& iLen #== 0
                                      #&& iComm #== pconstant ""
                                      #&& iCur #== 0
                                      #&& aRem #== 0
                                      #&& paCur #== 0
                                      #&& prevA #== pconstant ""
                                  isEmptyAll =
                                    pc #== -1
                                      #&& pcur #== 0
                                      #&& prevP #== pconstant ""
                                      #&& activeEmpty
                                      #&& aCnt #== 0
                                      #&& pisEmpty aPeaks
                                  commonOk =
                                    (-1) #<= pc
                                      #&& pc #<= pconstant maxTxSizeDerivedCollectionItemCount
                                      #&& 0 #<= pcur
                                      #&& 0 #<= aCnt
                                      #&& aCnt #<= pconstant maxDistinctAssetCount
                                      #&& pfrontierIsWellFormed # aCnt # aPeaks
                                      #&& pif (pcur #== 0) (prevP #== pconstant "") (plengthBS # prevP #== 28)
                               in pif
                                    (st #< 6)
                                    isEmptyAll
                                    ( pif
                                        (st #== 6)
                                        ( commonOk
                                            #&& pif
                                              (pc #== -1)
                                              isEmptyAll
                                              ( pif
                                                  (actP #== pconstant "")
                                                  (pcur #<= pc #&& activeEmpty)
                                                  ( pcur #< pc
                                                      #&& plengthBS # actP #== 28
                                                      #&& 0 #< iLen
                                                      #&& iLen #<= pconstant maxAggregateFieldPreimageBytes
                                                      #&& plengthBS # iComm #== 32
                                                      #&& 0 #< iCur
                                                      #&& iCur #< iLen
                                                      #&& 0 #< aRem
                                                      #&& 0 #<= paCur
                                                      #&& pif (paCur #== 0) (prevA #== pconstant "") (plengthBS # prevA #<= 32)
                                                      #&& aCnt + aRem #<= pconstant maxDistinctAssetCount
                                                  )
                                              )
                                        )
                                        (commonOk #&& 0 #<= pc #&& pcur #== pc #&& activeEmpty)
                                    )
    _ -> \_ -> perror

pdiscoveryWf :: Term s (PInteger :--> PInteger :--> PInteger :--> PInteger :--> PData :--> PBool)
pdiscoveryWf = phoistAcyclic $ plam $ \st purpCnt srcCnt redCnt discD ->
  pfieldsN 15 (pconstrFields discD) $ \case
    [pCurD, sCurD, rCurD, cpKindD, cpIdxD, cShD, cSubD, mSrcD, mLangD, mLeafD, inlBmpD, redBmpD, redHashD, eCntD, ePeaksD] -> \_ ->
      plet (pasInt # pCurD) $ \pCur ->
        plet (pasInt # sCurD) $ \sCur ->
          plet (pasInt # rCurD) $ \rCur ->
            plet (pasInt # cpKindD) $ \cpKind ->
              plet (pasInt # cpIdxD) $ \cpIdx ->
                plet (pasByteStr # cShD) $ \cSh ->
                  plet (pasByteStr # cSubD) $ \cSub ->
                    plet (pasInt # mSrcD) $ \mSrc ->
                      plet (pasInt # mLangD) $ \mLang ->
                        plet (pasByteStr # mLeafD) $ \mLeaf ->
                          plet (pasInt # inlBmpD) $ \inlBmp ->
                            plet (pasInt # redBmpD) $ \redBmp ->
                              plet (pasByteStr # redHashD) $ \redHash ->
                                plet (pasInt # eCntD) $ \eCnt ->
                                  plet (pasList # ePeaksD) $ \ePeaks ->
                                    let currentEmpty =
                                          cpKind #== -1
                                            #&& cpIdx #== -1
                                            #&& cSh #== pconstant ""
                                            #&& cSub #== pconstant ""
                                            #&& mSrc #== -1
                                            #&& mLang #== -1
                                            #&& mLeaf #== pconstant ""
                                        baseOk =
                                          0 #<= pCur
                                            #&& 0 #<= sCur
                                            #&& 0 #<= rCur
                                            #&& (-1) #<= cpKind
                                            #&& cpKind #<= 3
                                            #&& (-1) #<= cpIdx
                                            #&& (cSh #== pconstant "" #|| plengthBS # cSh #== 28)
                                            #&& (-1) #<= mSrc
                                            #&& (mLang #== -1 #|| mLang #== 0 #|| mLang #== 3 #|| mLang #== 128)
                                            #&& (mLeaf #== pconstant "" #|| plengthBS # mLeaf #== 32)
                                            #&& 0 #<= inlBmp
                                            #&& 0 #<= redBmp
                                            #&& pfrontierIsWellFormed # eCnt # ePeaks
                                            #&& plet (plengthBS # redHash) (\l -> l #== 0 #|| l #== 32)
                                     in baseOk
                                          #&& pif
                                            (st #< 8)
                                            ( pCur #== 0
                                                #&& sCur #== 0
                                                #&& rCur #== 0
                                                #&& currentEmpty
                                                #&& inlBmp #== 0
                                                #&& redBmp #== 0
                                                #&& redHash #== pconstant ""
                                                #&& eCnt #== 0
                                                #&& pisEmpty ePeaks
                                            )
                                            ( st #<= 12
                                                #&& pCur #<= purpCnt
                                                #&& sCur #<= srcCnt
                                                #&& rCur #<= redCnt
                                                #&& eCnt #== pCur
                                                #&& inlBmp #< pscriptDiscoveryBit # srcCnt
                                                #&& redBmp #< pscriptDiscoveryBit # redCnt
                                                #&& pif
                                                  (st #== 8)
                                                  (redHash #== pconstant "" #&& currentEmpty)
                                                  ( pif
                                                      (st #== 9)
                                                      ( redHash #== pconstant ""
                                                          #&& pCur #< purpCnt
                                                          #&& 0 #<= cpKind
                                                          #&& cpKind #<= 3
                                                          #&& 0 #<= cpIdx
                                                          #&& plengthBS # cSh #== 28
                                                          #&& pinvert (cSub #== pconstant "")
                                                          #&& mSrc #== -1
                                                          #&& mLang #== -1
                                                          #&& mLeaf #== pconstant ""
                                                      )
                                                      ( pif
                                                          (st #== 10)
                                                          ( pCur #< purpCnt
                                                              #&& 0 #<= cpKind
                                                              #&& cpKind #<= 3
                                                              #&& 0 #<= cpIdx
                                                              #&& plengthBS # cSh #== 28
                                                              #&& pinvert (cSub #== pconstant "")
                                                              #&& 0 #<= mSrc
                                                              #&& mSrc #< srcCnt
                                                              #&& (mLang #== 3 #|| mLang #== 128)
                                                              #&& plengthBS # mLeaf #== 32
                                                          )
                                                          ( pif (st #== 11) (redHash #== pconstant "") (pconstant True)
                                                              #&& pCur #== purpCnt
                                                              #&& currentEmpty
                                                          )
                                                      )
                                                  )
                                            )
    _ -> \_ -> perror

-- | @validation_machine/witness.script_sources_control_is_bound(pre, witness, control)@.
pscriptSourcesControlIsBound :: Term s (PData :--> PData :--> PData :--> PBool)
pscriptSourcesControlIsBound = phoistAcyclic $ plam $ \pre witness ctrlD ->
  pfieldsN 31 (pconstrFields ctrlD) $ \case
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
      , outProofOptD
      , pendD
      , mintFoldD
      , _resSchedD
      ] -> \_ ->
        pats [3, 4, 5] (pconstrFields pre) $ \case
          [preTxCommD, preCtxHashD, preSrcKindD] ->
            plet (pasInt # stageD) $ \st ->
              plet (pasInt # srcCntD) $ \srcCnt ->
                plet (pasInt # inlCntD) $ \inlCnt ->
                  plet (pasInt # redCntD) $ \redCnt ->
                    plet (pasInt # replayCurD) $ \replayCur ->
                      plet (pasInt # spendIdxD) $ \spendIdx ->
                        plet (pasInt # purpCntD) $ \purpCnt ->
                          plet (pasInt # outCurD) $ \outCur ->
                            plet (pasInt # outCntD) $ \outCnt ->
                              plet (pasInt # outTotD) $ \outTot ->
                                plet (pasByteStr # pendD) $ \pend ->
                                  ptxProofCommitmentV1 (pconstrTag preSrcKindD) (pasByteStr # compactD) (pasByteStr # wsD) (pasByteStr # lengthsD)
                                    #== pasByteStr # preTxCommD
                                    #&& phashValidationContext (pasByteStr # ctxD) #== pasByteStr # preCtxHashD
                                    #&& plengthBS # (pasByteStr # sigCommD) #== 32
                                    #&& 0 #<= pasInt # resInCntD
                                    #&& 0 #<= pasInt # sigCntD
                                    #&& pfrontierIsWellFormed # srcCnt # (pasList # srcPeaksD)
                                    #&& 0 #<= inlCnt
                                    #&& pif (st #<= 2) (srcCnt #<= inlCnt) (inlCnt #<= srcCnt)
                                    #&& pfrontierIsWellFormed # redCnt # (pasList # redPeaksD)
                                    #&& redCnt #<= pasInt # redTotD
                                    #&& plengthBS # (pasByteStr # replayRemD) #== 32
                                    #&& 0 #<= replayCur
                                    #&& pfrontierIsWellFormed # replayCur # (pasList # resPeaksD)
                                    #&& 0 #<= spendIdx
                                    #&& spendIdx #<= replayCur
                                    #&& pfrontierIsWellFormed # purpCnt # (pasList # purpPeaksD)
                                    #&& 0 #<= outCur
                                    #&& outCur #<= outCnt
                                    #&& pfrontierIsWellFormed # outCnt # (pasList # outPeaksD)
                                    #&& outCnt #<= outTot
                                    #&& outTot #<= pconstant maxTxSizeDerivedCollectionItemCount
                                    #&& pif
                                      (st #== 0)
                                      ( pif
                                          (pend #== pconstant "")
                                          (pconstant True)
                                          ( plet (pinlineSourceHashControlFromCbor # pend) $ \pendingD ->
                                              pats [1, 2] (pconstrFields pendingD) $ \case
                                                [pSrcIdxD, pInlCntD] ->
                                                  pasInt # pSrcIdxD #== srcCnt
                                                    #&& (inlCnt #== 0 #|| pasInt # pInlCntD #== inlCnt)
                                                _ -> perror
                                          )
                                      )
                                      ( pif
                                          (st #== 1)
                                          (plet (plengthBS # pend) (\l -> l #== 0 #|| l #== 32))
                                          (pend #== pconstant "")
                                      )
                                    #&& pif
                                      (st #== 5)
                                      ( pconstr outProofOptD $ \ot ofs ->
                                          pif
                                            (ot #== 1)
                                            (pconstant True)
                                            ( plet (LOP.pfromProofControlData (pat 0 ofs)) $ \op ->
                                                LOP.pcontrolIsWellFormed # op
                                                  #&& plet (pasInt # pat 2 (pto op)) (\opIdx -> opIdx #== outCur #&& opIdx #< outCnt)
                                            )
                                      )
                                      (pisNone # outProofOptD)
                                    #&& pif
                                      (st #< 4)
                                      (outCnt #== 0 #&& outTot #== 0)
                                      ( pif
                                          (st #== 4)
                                          (outCur #== 0)
                                          (pif (st #== 5 #|| st #== 7) (pconstant True) (outCur #== outCnt))
                                      )
                                    #&& pif (st #== 4) (pconstant True) (outTot #== outCnt)
                                    #&& preceiveScanWf # st # outCur # outCnt # recvScanD
                                    #&& pobserverScanWf # st # obsScanD
                                    #&& pmintFoldWf # st # mintFoldD
                                    #&& pdiscoveryWf # st # purpCnt # srcCnt # redCnt # discD
                                    #&& pasByteStr # pat 0 (pconstrFields witness) #== pexactScriptSourcesWith False ctrlD
          _ -> perror
    _ -> \_ -> perror
