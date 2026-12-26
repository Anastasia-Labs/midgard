{- | Content-addressed traversal frames of
@onchain/aiken/lib/midgard/cek-data-frame-v1.ak@ (@midgard/cek_data_frame_v1@).

A frame is 'PDataFrame': the 11-element @PBuiltinList PData@ of
@[kind, constructor, constructor_cbor_root, constructor_cbor_length,
constructor_memory, tail, expected_children, child_count, child_peaks,
fold_cursor, sequence]@, giving O(1) conversion from/to @Constr 0 [11 items]@
and preserving exact checked semantics on untrusted redeemer/witness inputs.

Optimisations over the Aiken source:

* 'pencodeFrame' encodes directly via 'pcborUint' and fixed byte headers (every
  field count, length, and memory fits 64 bits) without @serialiseData@.
* 'pchildLeafHash' encodes the 4-element leaf directly via 'pcborUint' and
  @0x58 0x20@ for the checked 32-byte root.
* Initialisers ('pinitialSmallConstrFrame', 'pinitialLargeConstrFrame',
  'pinitialListFrame', 'pinitialMapFrame') validate only the caller-supplied
  arguments and share constant tails instead of running full 'pframeIsWellFormed'.
* 'pappendChild', 'pfoldListChild', and 'pfoldMapPair' reuse unchanged frame
  fields as @PData@ without unpacking and re-boxing them, and 'pappendChild'
  merges the new leaf directly into the already-validated child peaks.

K115 slice 1 of 3 for @cek-data@; K116 adds @cek-data-bytes-v1@ and
@cek-data-integer-v1@, and K117 builds @cek-data-traverse-v1@ over 'PDataFrame'.
-}
module Midgard.Lib.CekData.Frame (
  constrSmallFrame,
  constrLargeFrame,
  listFrame,
  mapFrame,
  PDataFrame (..),
  pfromFrameData,
  ptoFrameData,
  pframeIsWellFormed,
  pencodeFrame,
  pencodeFrameChecked,
  phashFrame,
  phashFrameChecked,
  pchildLeafHash,
  pinitialSmallConstrFrame,
  pinitialLargeConstrFrame,
  pinitialListFrame,
  pinitialMapFrame,
  pappendChild,
  pappendChildChecked,
  pfoldListChild,
  pfoldListChildChecked,
  pfoldMapPair,
  pfoldMapPairChecked,
  pfinalizedSummary,
  pfinalizedSummaryChecked,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.CekData (
  emptyDataListRoot,
  emptyDataPairRoot,
  plargeConstrDataSummaryFromCbor,
  plistDataSummary,
  pmapDataSummary,
  pprependDataListSummary,
  pprependDataPairSummary,
  psmallConstrDataSummary,
 )
import Midgard.Lib.Data (
  pcaseList,
  pconsByte,
  pconstr,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pnonEmpty,
  (#&&),
  (#||),
 )
import Midgard.Lib.NativeTx.Codec (pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ValidationMerkle (pfrontierIsWellFormed, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

constrSmallFrame, constrLargeFrame, listFrame, mapFrame :: Integer
constrSmallFrame = 0
constrLargeFrame = 1
listFrame = 2
mapFrame = 3

uint32Max, uint64Max :: Integer
uint32Max = 4_294_967_295
uint64Max = 18_446_744_073_709_551_615

frameDomain, childDomain, merkleBranchDomain :: ByteString
frameDomain = "MidgardCekDataFrameV1"
childDomain = "MidgardCekDataFrameChildV1"
merkleBranchDomain = "MidgardValidationMerkleBranchV1"

-- Frame type ----------------------------------------------------------------------

newtype PDataFrame (s :: S) = PDataFrame (Term s (PBuiltinList PData))
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)
  deriving (PlutusType) via (DeriveNewtypePlutusType PDataFrame)

pfromFrameData :: Term s PData -> Term s PDataFrame
pfromFrameData d = pcon (PDataFrame (pconstrFields d))

ptoFrameData :: Term s PDataFrame -> Term s PData
ptoFrameData f = pforgetData (pconstrBuiltin # 0 # pto f)

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

consAll :: [Term s PData] -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
consAll xs tl = foldr (\x acc -> pconsD # x # acc) tl xs

emptyListFrameTail, emptyMapFrameTail :: Term s (PBuiltinList PData)
emptyListFrameTail = pconstant [PD.I 0, PD.List [], PD.I 0, PD.Constr 0 [PD.B emptyDataListRoot, PD.I 0, PD.I 0, PD.I 0]]
emptyMapFrameTail = pconstant [PD.I 0, PD.List [], PD.I 0, PD.Constr 0 [PD.B emptyDataPairRoot, PD.I 0, PD.I 0, PD.I 0]]

-- Helpers -------------------------------------------------------------------------

isU32 :: Term s PInteger -> Term s PBool
isU32 v = 0 #<= v #&& v #<= pconstant uint32Max

isU64 :: Term s PInteger -> Term s PBool
isU64 v = 0 #<= v #&& v #<= pconstant uint64Max

isOptHash :: Term s PByteString -> Term s PBool
isOptHash bs = bs #== pconstant "" #|| plengthBS # bs #== 32

encodeOptHash :: Term s PByteString -> Term s PByteString
encodeOptHash bs = pif (bs #== pconstant "") (pconstant "\x40") (pconstant "\x58\x20" <> bs)

psummaryIsWellFormed :: Term s (PData :--> PBool)
psummaryIsWellFormed = phoistAcyclic $ plam $ \summary ->
  pfieldsN 3 (pconstrFields summary) $ \fs _ -> case fs of
    [rD, clD, memD] ->
      plengthBS # (pasByteStr # rD) #== 32
        #&& plet (pasInt # clD) (\cl -> 0 #< cl #&& cl #<= pconstant uint64Max)
        #&& plet (pasInt # memD) (\m -> 4 #<= m #&& m #<= pconstant uint64Max)
    _ -> perror

-- 1. frame_is_well_formed ---------------------------------------------------------

-- | @frame_is_well_formed(frame)@.
pframeIsWellFormed :: Term s (PDataFrame :--> PBool)
pframeIsWellFormed = phoistAcyclic $ plam $ \frame ->
  pfieldsN 11 (pto frame) $ \fs _ -> case fs of
    [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, cursorD, seqD] ->
      plet (pasInt # kindD) $ \kind ->
        0 #<= kind
          #&& kind #<= pconstant mapFrame
          #&& plet (pasInt # ctorD)
            ( \ctor ->
                plet (pasByteStr # cRootD) $ \cRoot ->
                  plet (pasInt # cLenD) $ \cLen ->
                    plet (pasInt # cMemD) $ \cMem ->
                      pif
                        (kind #== pconstant constrSmallFrame)
                        (0 #<= ctor #&& ctor #<= 127 #&& cRoot #== pconstant "" #&& cLen #== 0 #&& cMem #== 0)
                        ( pif
                            (kind #== pconstant constrLargeFrame)
                            (ctor #== 0 #&& plengthBS # cRoot #== 32 #&& 0 #< cLen #&& cLen #<= pconstant uint32Max #&& 5 #<= cMem #&& cMem #<= pconstant uint64Max)
                            (ctor #== 0 #&& cRoot #== pconstant "" #&& cLen #== 0 #&& cMem #== 0)
                        )
            )
          #&& isOptHash (pasByteStr # tailD)
          #&& plet (pasInt # expD)
            ( \expCh ->
                plet (pasInt # countD) $ \cnt ->
                  pif
                    (kind #== pconstant mapFrame)
                    (isU32 expCh #&& pmod # expCh # 2 #== 0 #&& cnt #<= expCh)
                    (expCh #== 0)
                    #&& isU32 cnt
                    #&& pfrontierIsWellFormed # cnt # (pasList # peaksD)
                    #&& plet (pasInt # cursorD)
                      ( \cur ->
                          plet (pif (kind #== pconstant mapFrame) (pdiv # expCh # 2) cnt) $ \completeCur ->
                            isU32 cur
                              #&& cur #<= completeCur
                              #&& pconstr seqD
                                ( \sTag sAll ->
                                    sTag #== 0
                                      #&& pfieldsN 4 sAll
                                        ( \sfs sMore -> case sfs of
                                            [sRootD, sLenD, sPayD, sMemD] ->
                                              pisEmpty sMore
                                                #&& pasInt # sLenD #== cur
                                                #&& plet (pasByteStr # sRootD)
                                                  ( \sRoot ->
                                                      plet (pasInt # sPayD) $ \sPay ->
                                                        plet (pasInt # sMemD) $ \sMem ->
                                                          pif
                                                            (cur #== 0)
                                                            ( sRoot #== pif (kind #== pconstant mapFrame) (pconstant emptyDataPairRoot) (pconstant emptyDataListRoot)
                                                                #&& sPay #== 0
                                                                #&& sMem #== 0
                                                            )
                                                            ( plengthBS # sRoot #== 32
                                                                #&& isU64 sPay
                                                                #&& isU64 sMem
                                                                #&& pif (kind #== pconstant mapFrame) (cnt #== expCh) (pconstant True)
                                                            )
                                                  )
                                            _ -> perror
                                        )
                                )
                      )
            )
    _ -> perror

-- 2. encode_frame_v1 --------------------------------------------------------------

pencodeCheckedPeaks :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PByteString)
pencodeCheckedPeaks = phoistAcyclic $ pfix $ \self -> plam $ \peaks n acc ->
  pcaseList peaks (pif (n #< 24) (pconsByte # (128 + n) # acc) (pconsByte # 0x98 # (pconsByte # n # acc))) $ \p rest ->
    pfieldsN 2 (pconstrFields p) $ \fs _ -> case fs of
      [hD, rD] ->
        plet (pasInt # hD) $ \h ->
          self
            # rest
            # (n + 1)
            # ( acc
                  <> pconsByte
                    # 0x82
                    # ( pif (h #< 24) (pconsByte # h # pconstant "") (pconsByte # 0x18 # (pconsByte # h # pconstant ""))
                          <> pconstant "\x58\x20"
                          <> pasByteStr # rD
                      )
              )
      _ -> perror

pencodeSequence :: Term s (PData :--> PByteString)
pencodeSequence = phoistAcyclic $ plam $ \seqD ->
  pfieldsN 4 (pconstrFields seqD) $ \fs _ -> case fs of
    [rD, lenD, payD, memD] ->
      pconstant "\x84\x58\x20"
        <> pasByteStr # rD
        <> pcborUint # (pasInt # lenD)
        <> pcborUint # (pasInt # payD)
        <> pcborUint # (pasInt # memD)
    _ -> perror

-- | @encode_frame_v1@ for a frame already known to be well formed.
pencodeFrameChecked :: Term s (PDataFrame :--> PByteString)
pencodeFrameChecked = phoistAcyclic $ plam $ \frame ->
  pfieldsN 11 (pto frame) $ \fs _ -> case fs of
    [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, cursorD, seqD] ->
      pconsByte
        # 0x8b
        # ( pconsByte
              # (pasInt # kindD)
              # ( pcborUint # (pasInt # ctorD)
                    <> encodeOptHash (pasByteStr # cRootD)
                    <> pcborUint # (pasInt # cLenD)
                    <> pcborUint # (pasInt # cMemD)
                    <> encodeOptHash (pasByteStr # tailD)
                    <> pcborUint # (pasInt # expD)
                    <> pcborUint # (pasInt # countD)
                    <> pencodeCheckedPeaks # (pasList # peaksD) # 0 # pconstant ""
                    <> pcborUint # (pasInt # cursorD)
                    <> pencodeSequence # seqD
                )
          )
    _ -> perror

-- | @encode_frame_v1(frame)@.
pencodeFrame :: Term s (PDataFrame :--> PByteString)
pencodeFrame = phoistAcyclic $ plam $ \frame ->
  pguard (pframeIsWellFormed # frame) (pencodeFrameChecked # frame)

-- 3. hash_frame_v1 ----------------------------------------------------------------

-- | @hash_frame_v1@ for a frame already known to be well formed.
phashFrameChecked :: Term s (PDataFrame :--> PByteString)
phashFrameChecked = phoistAcyclic $ plam $ \frame ->
  pblake2b_256 # (pconstant frameDomain <> (pencodeFrameChecked # frame))

-- | @hash_frame_v1(frame)@.
phashFrame :: Term s (PDataFrame :--> PByteString)
phashFrame = phoistAcyclic $ plam $ \frame ->
  pguard (pframeIsWellFormed # frame) (phashFrameChecked # frame)

-- 4. child_leaf_hash_v1 -----------------------------------------------------------

pchildLeafHashChecked :: Term s (PInteger :--> PData :--> PByteString)
pchildLeafHashChecked = phoistAcyclic $ plam $ \childIdx childD ->
  pfieldsN 3 (pconstrFields childD) $ \fs _ -> case fs of
    [rD, clD, memD] ->
      pblake2b_256
        # ( pconstant (childDomain <> "\x84")
              <> pcborUint # childIdx
              <> pconstant "\x58\x20"
              <> pasByteStr # rD
              <> pcborUint # (pasInt # clD)
              <> pcborUint # (pasInt # memD)
          )
    _ -> perror

-- | @child_leaf_hash_v1(child_index, child)@.
pchildLeafHash :: Term s (PInteger :--> PData :--> PByteString)
pchildLeafHash = phoistAcyclic $ plam $ \childIdx childD ->
  pguard (isU32 childIdx #&& psummaryIsWellFormed # childD) (pchildLeafHashChecked # childIdx # childD)

-- 5–8. Initial frames -------------------------------------------------------------

zero3 :: [Term s PData]
zero3 = [pconstant (PD.B ""), pconstant (PD.I 0), pconstant (PD.I 0)]

-- | @initial_small_constr_frame_v1(constructor, tail)@.
pinitialSmallConstrFrame :: Term s (PInteger :--> PByteString :--> PDataFrame)
pinitialSmallConstrFrame = phoistAcyclic $ plam $ \ctor tl ->
  pguard (0 #<= ctor #&& ctor #<= 127 #&& isOptHash tl) $
    pcon . PDataFrame $
      consAll ([pI (pconstant constrSmallFrame), pI ctor] <> zero3 <> [pB tl, pI 0]) emptyListFrameTail

-- | @initial_large_constr_frame_v1(constructor_cbor_root, constructor_cbor_length, constructor_memory, tail)@.
pinitialLargeConstrFrame :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PDataFrame)
pinitialLargeConstrFrame = phoistAcyclic $ plam $ \cRoot cLen cMem tl ->
  pguard (plengthBS # cRoot #== 32 #&& 0 #< cLen #&& cLen #<= pconstant uint32Max #&& 5 #<= cMem #&& cMem #<= pconstant uint64Max #&& isOptHash tl) $
    pcon . PDataFrame $
      consAll [pI (pconstant constrLargeFrame), pI 0, pB cRoot, pI cLen, pI cMem, pB tl, pI 0] emptyListFrameTail

-- | @initial_list_frame_v1(tail)@.
pinitialListFrame :: Term s (PByteString :--> PDataFrame)
pinitialListFrame = phoistAcyclic $ plam $ \tl ->
  pguard (isOptHash tl) $
    pcon . PDataFrame $
      consAll ([pI (pconstant listFrame), pI 0] <> zero3 <> [pB tl, pI 0]) emptyListFrameTail

-- | @initial_map_frame_v1(tail, expected_children)@.
pinitialMapFrame :: Term s (PByteString :--> PInteger :--> PDataFrame)
pinitialMapFrame = phoistAcyclic $ plam $ \tl expCh ->
  pguard (isOptHash tl #&& isU32 expCh #&& pmod # expCh # 2 #== 0) $
    pcon . PDataFrame $
      consAll ([pI (pconstant mapFrame), pI 0] <> zero3 <> [pB tl, pI expCh]) emptyMapFrameTail

-- 9. append_child_v1 --------------------------------------------------------------

pappendLeafChecked :: Term s (PInteger :--> PBuiltinList PData :--> PByteString :--> PBuiltinList PData)
pappendLeafChecked = phoistAcyclic $ plam $ \count peaks leaf ->
  ( pfix $ \self -> plam $ \remaining height carry rest ->
      pif
        (pmod # remaining # 2 #== 0)
        (pconsD # pconstrOf 0 [pI height, pB carry] # rest)
        ( pnonEmpty rest $ \p more ->
            pfieldsN 2 (pconstrFields p) $ \fs _ -> case fs of
              [_, hashD] ->
                self
                  # (pdiv # remaining # 2)
                  # (height + 1)
                  # (pblake2b_256 # (pconstant merkleBranchDomain <> pasByteStr # hashD <> carry))
                  # more
              _ -> perror
        )
  )
    # count
    # 0
    # leaf
    # peaks

-- | @append_child_v1@ for a frame and child summary already known to be well formed.
pappendChildChecked :: Term s (PDataFrame :--> PData :--> PMaybe PDataFrame)
pappendChildChecked = phoistAcyclic $ plam $ \frame child ->
  pfieldsN 11 (pto frame) $ \fs _ -> case fs of
    [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, cursorD, seqD] ->
      plet (pasInt # countD) $ \cnt ->
        pif
          ( pasInt # cursorD #== 0
              #&& cnt #< pif (pasInt # kindD #== pconstant mapFrame) (pasInt # expD) (pconstant uint32Max)
          )
          ( plet (pappendLeafChecked # cnt # (pasList # peaksD) # (pchildLeafHashChecked # cnt # child)) $ \nextPeaks ->
              pcon . PJust . pcon . PDataFrame $
                consAll [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, pI (cnt + 1), plistData # nextPeaks, cursorD, seqD] (pcon PNil)
          )
          (pcon PNothing)
    _ -> perror

-- | @append_child_v1(frame, child)@.
pappendChild :: Term s (PDataFrame :--> PData :--> PMaybe PDataFrame)
pappendChild = phoistAcyclic $ plam $ \frame child ->
  pif
    (pframeIsWellFormed # frame #&& psummaryIsWellFormed # child)
    (pappendChildChecked # frame # child)
    (pcon PNothing)

-- 10. fold_list_child_v1 ----------------------------------------------------------

-- | @fold_list_child_v1@ for a frame already known to be well formed.
pfoldListChildChecked :: Term s (PDataFrame :--> PInteger :--> PData :--> PBuiltinList PData :--> PMaybe PDataFrame)
pfoldListChildChecked = phoistAcyclic $ plam $ \frame childIdx child siblings ->
  pfieldsN 11 (pto frame) $ \fs _ -> case fs of
    [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, cursorD, seqD] ->
      plet (pasInt # countD) $ \cnt ->
        plet (pasInt # cursorD) $ \cur ->
          pif
            ( pasInt # kindD #< pconstant mapFrame
                #&& cur #< cnt
                #&& childIdx #== cnt - cur - 1
                #&& pverifyMembership # cnt # (pasList # peaksD) # childIdx # (pchildLeafHash # childIdx # child) # siblings
            )
            ( pcon . PJust . pcon . PDataFrame $
                consAll
                  [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, pI (cur + 1), pprependDataListSummary # child # seqD]
                  (pcon PNil)
            )
            (pcon PNothing)
    _ -> perror

-- | @fold_list_child_v1(frame, child_index, child, siblings)@.
pfoldListChild :: Term s (PDataFrame :--> PInteger :--> PData :--> PBuiltinList PData :--> PMaybe PDataFrame)
pfoldListChild = phoistAcyclic $ plam $ \frame childIdx child siblings ->
  pif
    (pframeIsWellFormed # frame)
    (pfoldListChildChecked # frame # childIdx # child # siblings)
    (pcon PNothing)

-- 11. fold_map_pair_v1 ------------------------------------------------------------

-- | @fold_map_pair_v1@ for a frame already known to be well formed.
pfoldMapPairChecked :: Term s (PDataFrame :--> PInteger :--> PData :--> PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PMaybe PDataFrame)
pfoldMapPairChecked = phoistAcyclic $ plam $ \frame pairIdx key val keySibs valSibs ->
  pfieldsN 11 (pto frame) $ \fs _ -> case fs of
    [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, cursorD, seqD] ->
      plet (pasInt # expD) $ \expCh ->
        plet (pasInt # countD) $ \cnt ->
          plet (pasInt # cursorD) $ \cur ->
            plet (pdiv # expCh # 2) $ \pairCount ->
              pif
                ( pasInt # kindD #== pconstant mapFrame
                    #&& cnt #== expCh
                    #&& cur #< pairCount
                    #&& pairIdx #== pairCount - cur - 1
                    #&& plet
                      (pasList # peaksD)
                      ( \peaks ->
                          plet (pairIdx + pairIdx) $ \keyIdx ->
                            pverifyMembership # cnt # peaks # keyIdx # (pchildLeafHash # keyIdx # key) # keySibs
                              #&& pverifyMembership # cnt # peaks # (keyIdx + 1) # (pchildLeafHash # (keyIdx + 1) # val) # valSibs
                      )
                )
                ( pcon . PJust . pcon . PDataFrame $
                    consAll
                      [kindD, ctorD, cRootD, cLenD, cMemD, tailD, expD, countD, peaksD, pI (cur + 1), pprependDataPairSummary # key # val # seqD]
                      (pcon PNil)
                )
                (pcon PNothing)
    _ -> perror

-- | @fold_map_pair_v1(frame, pair_index, key, value, key_siblings, value_siblings)@.
pfoldMapPair :: Term s (PDataFrame :--> PInteger :--> PData :--> PData :--> PBuiltinList PData :--> PBuiltinList PData :--> PMaybe PDataFrame)
pfoldMapPair = phoistAcyclic $ plam $ \frame pairIdx key val keySibs valSibs ->
  pif
    (pframeIsWellFormed # frame)
    (pfoldMapPairChecked # frame # pairIdx # key # val # keySibs # valSibs)
    (pcon PNothing)

-- 12. finalized_summary_v1 --------------------------------------------------------

-- | @finalized_summary_v1@ for a frame already known to be well formed.
pfinalizedSummaryChecked :: Term s (PDataFrame :--> PMaybe PData)
pfinalizedSummaryChecked = phoistAcyclic $ plam $ \frame ->
  pfieldsN 11 (pto frame) $ \fs _ -> case fs of
    [kindD, ctorD, cRootD, cLenD, cMemD, _, expD, countD, _, cursorD, seqD] ->
      plet (pasInt # kindD) $ \kind ->
        plet (pasInt # expD) $ \expCh ->
          plet (pasInt # countD) $ \cnt ->
            plet (pasInt # cursorD) $ \cur ->
              pif
                (pif (kind #== pconstant mapFrame) (cnt #== expCh #&& cur #== pdiv # expCh # 2) (cur #== cnt))
                ( pcon . PJust $
                    pif
                      (kind #== pconstant constrSmallFrame)
                      (psmallConstrDataSummary # (pasInt # ctorD) # seqD)
                      ( pif
                          (kind #== pconstant constrLargeFrame)
                          (plargeConstrDataSummaryFromCbor # (pasByteStr # cRootD) # (pasInt # cLenD) # (pasInt # cMemD) # seqD)
                          (pif (kind #== pconstant listFrame) (plistDataSummary # seqD) (pmapDataSummary # seqD))
                      )
                )
                (pcon PNothing)
    _ -> perror

-- | @finalized_summary_v1(frame)@.
pfinalizedSummary :: Term s (PDataFrame :--> PMaybe PData)
pfinalizedSummary = phoistAcyclic $ plam $ \frame ->
  pif
    (pframeIsWellFormed # frame)
    (pfinalizedSummaryChecked # frame)
    (pcon PNothing)
