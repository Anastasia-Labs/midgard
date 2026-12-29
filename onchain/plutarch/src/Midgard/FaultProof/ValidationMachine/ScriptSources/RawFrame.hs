{-# LANGUAGE DuplicateRecordFields #-}

{- | Canonical @ScriptSources@ frame opening, offset calculation, and splicing
of @onchain/aiken/lib/midgard/script-sources-raw-frame-v1.ak@ (100%).

Optimizations over the Aiken source:

* 'pencodedItemLengthV1' computes CBOR array/byte header lengths directly from
  threshold comparisons without allocating header byte strings.
* 'preplaceItemsV1' computes both @start@ and @end@ offsets in a single walk
  over @frame.items@.
* 'pitemOffsetFromItemsV1' is exposed for callers (such as "RedeemerNorm") that
  already decoded the 29-item @Data@ list and avoid a redundant
  @cbor_deserialise@ call.
-}
module Midgard.FaultProof.ValidationMachine.ScriptSources.RawFrame (
  -- * Constants
  emptyObserverScanCbor,
  emptyMintFoldCbor,

  -- * Frame accessors & opener
  pitemIntV1,
  pitemBytesV1,
  pitemFrontierV1,
  popenFrameV1,

  -- * Canonical CBOR offset & splicing
  pspliceV1,
  pencodedItemLengthV1,
  pitemOffsetV1,
  pitemRangeFromItemsV1,
  pitemRangeFromOffset,
  preplaceItemsV1,
  preplaceStageV1,
  pappendExtensionV1,
  preplaceExtensionV1,
  pdropExtensionV1,
  psuccessorIsExactV1,
) where

import Data.ByteString (ByteString)
import Midgard.FaultProof.ValidationMachine.WitnessCore (pcheckedIntD, pdecodeFrontierPeaks, pserialiseFields)
import Midgard.FaultProof.ValidationTrace.Core (
  pconstrTag,
  phaseScriptSources,
  phashValidationContext,
  phashWorkWitness,
 )
import Midgard.Lib.Cbor.Deserialise (envelopeBound, pdecode)
import Midgard.Lib.Context (pindexFrom0)
import Midgard.Lib.Data (
  pat,
  pats,
  pcaseList,
  pconstrFields,
  pconstrOf,
  pdropList,
  pfieldsN,
  pguard,
  pisEmpty,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pbytesAre, pbytesHead)
import Midgard.Lib.NativeTx.Compact.Source (ptxProofCommitmentV1)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pencodeRawFrontier)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- Constants -------------------------------------------------------------------

emptyObserverScanCbor :: ByteString
emptyObserverScanCbor = "\x83\x00\x40\x00"

emptyMintFoldCbor :: ByteString
emptyMintFoldCbor = "\x8c\x20\x00\x40\x40\x00\x40\x00\x00\x00\x40\x00\x80"

pencodeDefiniteBytes :: Term s PByteString -> Term s PByteString
pencodeDefiniteBytes bs = pbytesHead # (plengthBS # bs) <> bs

plistToData :: Term s (PBuiltinList PData :--> PData)
plistToData = punsafeBuiltin PLC.ListData

pchooseDataBuiltin :: Term s (PData :--> a :--> a :--> a :--> a :--> a :--> a)
pchooseDataBuiltin = pforce (punsafeBuiltin PLC.ChooseData)

-- | Canonical CBOR header byte length for an unsigned count/length @0 <= n <= 2^32 - 1@.
pheaderLen :: Term s PInteger -> Term s PInteger
pheaderLen n =
  pguard (0 #<= n) $
    pif
      (n #<= 23)
      1
      (pif (n #<= 255) 2 (pif (n #<= 65_535) 3 (pguard (n #<= 4_294_967_295) 5)))

-- Accessors -------------------------------------------------------------------

-- | @script_sources_raw_frame_v1.item_int_v1@.
pitemIntV1 :: Term s (PData :--> PInteger :--> PInteger)
pitemIntV1 = phoistAcyclic $ plam $ \frameD idx ->
  pasInt # (pindexFrom0 idx (pasList # pat 0 (pconstrFields frameD)))

-- | @script_sources_raw_frame_v1.item_bytes_v1@.
pitemBytesV1 :: Term s (PData :--> PInteger :--> PByteString)
pitemBytesV1 = phoistAcyclic $ plam $ \frameD idx ->
  pasByteStr # (pindexFrom0 idx (pasList # pat 0 (pconstrFields frameD)))

-- | @script_sources_raw_frame_v1.item_frontier_v1@.
pitemFrontierV1 :: Term s (PData :--> PInteger :--> PBuiltinList PData)
pitemFrontierV1 = phoistAcyclic $ plam $ \frameD idx ->
  pdecodeFrontierPeaks # (pindexFrom0 idx (pasList # pat 0 (pconstrFields frameD)))

-- Opener ----------------------------------------------------------------------

-- | @script_sources_raw_frame_v1.open_frame_v1@.
popenFrameV1 :: Term s (PData :--> PData :--> PInteger :--> PInteger :--> PData)
popenFrameV1 = phoistAcyclic $ plam $ \preD witnessD expectedCount expectedStage ->
  pguard (expectedCount #== 28 #|| expectedCount #== 29) $
    plet (pasByteStr # pat 0 (pconstrFields witnessD)) $ \workWitnessCbor ->
      plet (pasList # (pdecode # pconstant envelopeBound # workWitnessCbor)) $ \items ->
        pguard (pnonEmpty (pdropList # (expectedCount - 1) # items) (\_ more -> pisEmpty more)) $
          pfieldsN 9 items $ \case
            [compactD, wsD, lengthsD, contextD, resCntD, sigCntD, sigFrontD, resPeaksD, stageD] -> \_ ->
              plet (pasByteStr # compactD) $ \compactCbor ->
                plet (pasByteStr # wsD) $ \wsCbor ->
                  plet (pasByteStr # lengthsD) $ \lengthsCbor ->
                    plet (pasByteStr # contextD) $ \contextCbor ->
                      plet
                        ( pif (expectedCount #== 28) (pconstant "\x98\x1c") (pconstant "\x98\x1d")
                            <> pencodeDefiniteBytes compactCbor
                            <> pencodeDefiniteBytes wsCbor
                            <> pencodeDefiniteBytes lengthsCbor
                            <> pencodeDefiniteBytes contextCbor
                            <> pserialiseFields [pcheckedIntD resCntD, pcheckedIntD sigCntD]
                            <> pencodeDefiniteBytes (pasByteStr # sigFrontD)
                            <> (pencodeRawFrontier # (pasList # resPeaksD))
                        )
                        $ \prefix ->
                          plet (plengthBS # prefix) $ \prefixLen ->
                            pguard (psliceBS # 0 # prefixLen # workWitnessCbor #== prefix) $
                              pats [3, 4, 5] (pconstrFields preD) $ \case
                                [txCommD, ctxHashD, srcKindD] ->
                                  pguard
                                    ( ptxProofCommitmentV1 (pconstrTag srcKindD) compactCbor wsCbor lengthsCbor #== pasByteStr # txCommD
                                        #&& phashValidationContext contextCbor #== pasByteStr # ctxHashD
                                        #&& pasInt # stageD #== expectedStage
                                    )
                                    $ pconstrOf
                                      0
                                      [ plistToData # items
                                      , pI expectedCount
                                      , pB prefix
                                      , pI prefixLen
                                      , pB compactCbor
                                      , pB wsCbor
                                      , pB lengthsCbor
                                      , pB contextCbor
                                      ]
                                _ -> perror
            _ -> \_ -> perror

-- Splicing & offsets ----------------------------------------------------------

-- | @script_sources_raw_frame_v1.splice_v1@.
pspliceV1 :: Term s (PByteString :--> PInteger :--> PByteString :--> PByteString :--> PByteString)
pspliceV1 = phoistAcyclic $ plam $ \witnessCbor offset oldEnc newEnc ->
  pguard (0 #<= offset) $
    plet (plengthBS # oldEnc) $ \oldLen ->
      plet (offset + oldLen) $ \suffixOff ->
        plet (plengthBS # witnessCbor) $ \totalLen ->
          pguard (suffixOff #<= totalLen #&& psliceBS # offset # oldLen # witnessCbor #== oldEnc) $
            (psliceBS # 0 # offset # witnessCbor)
              <> newEnc
              <> (psliceBS # suffixOff # (totalLen - suffixOff) # witnessCbor)

-- | @encoded_item_length_v1@ (without allocating CBOR headers for lists or bytes).
pencodedItemLengthV1 :: Term s (PData :--> PInteger)
pencodedItemLengthV1 = phoistAcyclic $
  pfix $ \self -> plam $ \item ->
    pforce $
      pchooseDataBuiltin
        # item
        # pdelay perror
        # pdelay perror
        # pdelay
          ( plet (pasList # item) $ \xs ->
              ( pfix $ \foldSelf -> plam $ \cnt sz ys ->
                  pcaseList
                    ys
                    (pheaderLen cnt + sz)
                    (\v rest -> foldSelf # (cnt + 1) # (sz + self # v) # rest)
              )
                # 0
                # 0
                # xs
          )
        # pdelay (plengthBS # (pserialiseData # item))
        # pdelay
          ( plet (plengthBS # (pasByteStr # item)) $ \len ->
              pheaderLen len + len
          )

-- | @script_sources_raw_frame_v1.item_offset_v1@.
pitemOffsetV1 :: Term s (PData :--> PInteger :--> PInteger)
pitemOffsetV1 = phoistAcyclic $ plam $ \frameD idx ->
  pats [0, 1] (pconstrFields frameD) $ \case
    [itemsD, itemCntD] ->
      plet (pasInt # itemCntD) $ \itemCnt ->
        pguard (0 #<= idx #&& idx #<= itemCnt) $
          ( pfix $ \self -> plam $ \remIdx acc ys ->
              pif
                (remIdx #== 0)
                acc
                (pcaseList ys acc (\v rest -> self # (remIdx - 1) # (acc + pencodedItemLengthV1 # v) # rest))
          )
            # idx
            # pheaderLen itemCnt
            # (pasList # itemsD)
    _ -> perror

{- | Computes @(startOffset, endOffset)@ for @[firstIndex .. firstIndex + count)@
in a single pass over @items@.
-}
pitemRangeFromItemsV1 ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pitemRangeFromItemsV1 items itemCntTerm firstIdxTerm countTerm k =
  plet itemCntTerm $ \itemCnt ->
    plet firstIdxTerm $ \firstIdx ->
      plet countTerm $ \count ->
        pguard (0 #< count #&& 0 #<= firstIdx #&& firstIdx + count #<= itemCnt) $
          pitemRangeFromOffset items (pheaderLen itemCnt) firstIdx count k

-- | Measure a range from an already authenticated byte offset and list suffix.
pitemRangeFromOffset ::
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s PInteger ->
  Term s PInteger ->
  (Term s PInteger -> Term s PInteger -> Term s r) ->
  Term s r
pitemRangeFromOffset items offset first count k =
  pmatch (walk # first # offset # items) $ \(PPair start suffix) ->
    pmatch (walk # count # start # suffix) $ \(PPair end _) -> k start end
  where
    walk = phoistAcyclic $
      pfix $ \self -> plam $ \(remaining :: Term s PInteger) acc xs ->
        pif
          (remaining #== 0)
          (pcon (PPair acc xs))
          (pcaseList xs (pcon (PPair acc xs)) (\v rest -> self # (remaining - 1) # (acc + pencodedItemLengthV1 # v) # rest))

-- | @script_sources_raw_frame_v1.replace_items_v1@.
preplaceItemsV1 :: Term s (PData :--> PByteString :--> PInteger :--> PInteger :--> PByteString :--> PByteString)
preplaceItemsV1 = phoistAcyclic $ plam $ \frameD witnessCbor firstIdx count nextEnc ->
  pats [0, 1] (pconstrFields frameD) $ \case
    [itemsD, itemCntD] ->
      pitemRangeFromItemsV1 (pasList # itemsD) (pasInt # itemCntD) firstIdx count $ \start end ->
        plet (plengthBS # witnessCbor) $ \totalLen ->
          pguard (end #<= totalLen) $
            (psliceBS # 0 # start # witnessCbor)
              <> nextEnc
              <> (psliceBS # end # (totalLen - end) # witnessCbor)
    _ -> perror

-- | @script_sources_raw_frame_v1.replace_stage_v1@.
preplaceStageV1 :: Term s (PData :--> PByteString :--> PInteger :--> PByteString)
preplaceStageV1 = phoistAcyclic $ plam $ \frameD witnessCbor nextStage ->
  pguard (0 #<= nextStage) $
    pats [0, 3] (pconstrFields frameD) $ \case
      [itemsD, stageOffD] ->
        pspliceV1
          # witnessCbor
          # (pasInt # stageOffD)
          # (pserialiseData # pcheckedIntD (pat 8 (pasList # itemsD)))
          # (pserialiseData # pI nextStage)
      _ -> perror

-- | @script_sources_raw_frame_v1.append_extension_v1@.
pappendExtensionV1 :: Term s (PByteString :--> PByteString :--> PByteString)
pappendExtensionV1 = phoistAcyclic $ plam $ \witnessCbor ext ->
  (pspliceV1 # witnessCbor # 0 # pconstant "\x98\x1c" # pconstant "\x98\x1d")
    <> pencodeDefiniteBytes ext

-- | @script_sources_raw_frame_v1.replace_extension_v1@.
preplaceExtensionV1 :: Term s (PByteString :--> PByteString :--> PByteString :--> PByteString)
preplaceExtensionV1 = phoistAcyclic $ plam $ \witnessCbor oldExt nextExt ->
  pguard (pbytesAre witnessCbor 0 "\x98\x1d") $
    plet (pencodeDefiniteBytes oldExt) $ \oldEnc ->
      pspliceV1
        # witnessCbor
        # (plengthBS # witnessCbor - plengthBS # oldEnc)
        # oldEnc
        # pencodeDefiniteBytes nextExt

-- | @script_sources_raw_frame_v1.drop_extension_v1@.
pdropExtensionV1 :: Term s (PByteString :--> PByteString :--> PByteString)
pdropExtensionV1 = phoistAcyclic $ plam $ \witnessCbor oldExt ->
  plet (pencodeDefiniteBytes oldExt) $ \oldEnc ->
    plet
      ( pspliceV1
          # witnessCbor
          # (plengthBS # witnessCbor - plengthBS # oldEnc)
          # oldEnc
          # pconstant ""
      )
      $ \dropped ->
        pspliceV1 # dropped # 0 # pconstant "\x98\x1d" # pconstant "\x98\x1c"

-- | @script_sources_raw_frame_v1.successor_is_exact_v1@.
psuccessorIsExactV1 :: Term s (PData :--> PData :--> PByteString :--> PBool)
psuccessorIsExactV1 = phoistAcyclic $ plam $ \preD witnessD nextCbor ->
  let claimedD = pat 1 (pconstrFields witnessD)
   in pats [7, 9] (pconstrFields claimedD) $ \case
        [postPhaseD, postWorkRootD] ->
          pconstrTag postPhaseD #== pconstant phaseScriptSources
            #&& pasByteStr # postWorkRootD
              #== phashWorkWitness # pconstant phaseScriptSources # (pasInt # pat 8 (pconstrFields preD) + 1) # nextCbor
        _ -> perror
