{- | Left-balanced Merkle frontier of 4,095-byte blob chunks of
@onchain/aiken/lib/midgard/cek-blob-frontier-v1.ak@ (@midgard/cek_blob_frontier_v1@).

A @CekBlobFrontierV1@ is its Plutus @Data@ representation
@Constr 0 [I count, I byte_length, List peaks]@, where each peak is
@Constr 0 [I height, B root, I byte_length]@, ordered from rightmost/smallest
to leftmost/largest subtree.

Optimisations over the Aiken source:

* 'ppow2' computes @2^h@ for @0 <= h <= 31@ in 5 branch steps with no recursion.
* 'pappendChunkRoot' validates the input frontier once and omits the redundant
  post-append well-formedness walk (the merged frontier is well-formed by
  construction).
* 'prootFromChunks' hashes and folds chunks in one pass without re-validating
  the intermediate frontier on every chunk while preserving strict chunk-hash
  failure semantics.
* 'pencodeFrontierChecked' writes canonical CBOR directly via 'pcborUint'
  (every count and byte length is below @2^44 < 2^64@, and every peak count
  and height is at most 32).

K115 slice 1 of 3 for @cek-data@; K116 builds @cek-data-bytes-v1@ and
@cek-data-integer-v1@ on top of this module and "Midgard.Lib.CekData.SourceBlob",
and K117 builds @cek-data-traverse-v1@.
-}
module Midgard.Lib.CekData.BlobFrontier (
  version,
  maxBlobChunkBytes,
  pfrontierIsWellFormed,
  pemptyFrontier,
  pappendChunkRoot,
  pappendChunkRootChecked,
  pappendChunk,
  pfinalize,
  pfinalizeChecked,
  pencodeFrontier,
  pencodeFrontierChecked,
  pfrontierData,
  prootFromChunks,
) where

import Midgard.Lib.CekStagedBlob (chunkBytes, pchunkRoot)
import Midgard.Lib.Data (
  pcaseList,
  pconsByte,
  pconstrFields,
  pconstrOf,
  pfieldsN,
  pguard,
  pisEmpty,
  pnonEmpty,
  (#&&),
 )
import Midgard.Lib.NativeTx.Codec (pcborUint)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (phashBlobBranch)
import Midgard.Lib.ValidationMerkle (maximumLeafCount)
import Plutarch.Prelude hiding ((#&&), (#||))
import PlutusCore.Data qualified as PD

-- Constants -----------------------------------------------------------------------

version, maxBlobChunkBytes :: Integer
version = 1
maxBlobChunkBytes = chunkBytes

-- Helpers -------------------------------------------------------------------------

pconsD :: Term s (PData :--> PBuiltinList PData :--> PBuiltinList PData)
pconsD = phoistAcyclic pconsBuiltin

makePeak :: Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PData
makePeak h r bl = pconstrOf 0 [pI h, pB r, pI bl]

makeFrontier :: Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData) -> Term s PData
makeFrontier count bl peaks = pconstrOf 0 [pI count, pI bl, plistData # peaks]

-- | O(1) @2^h@ for @0 <= h <= 31@ (5 branch steps, no recursion).
ppow2 :: Term s (PInteger :--> PInteger)
ppow2 = phoistAcyclic $ plam $ \n ->
  plet (pif (16 #<= n) (n - 16) n) $ \n1 ->
    plet (pif (16 #<= n) 65_536 (pconstant 1)) $ \a1 ->
      plet (pif (8 #<= n1) (n1 - 8) n1) $ \n2 ->
        plet (pif (8 #<= n1) (a1 * 256) a1) $ \a2 ->
          plet (pif (4 #<= n2) (n2 - 4) n2) $ \n3 ->
            plet (pif (4 #<= n2) (a2 * 16) a2) $ \a3 ->
              plet (pif (2 #<= n3) (n3 - 2) n3) $ \n4 ->
                plet (pif (2 #<= n3) (a3 * 4) a3) $ \a4 ->
                  pif (1 #<= n4) (a4 + a4) a4

ppeakLengthsSum :: Term s (PBuiltinList PData :--> PInteger)
ppeakLengthsSum = phoistAcyclic $ pfix $ \self -> plam $ \peaks ->
  pcaseList peaks 0 $ \p rest ->
    pfieldsN 3 (pconstrFields p) $ \fs _ -> case fs of
      [_, _, blD] -> pasInt # blD + self # rest
      _ -> perror

ppeaksWellFormed :: Term s (PInteger :--> PInteger :--> PBuiltinList PData :--> PBool :--> PBool)
ppeaksWellFormed = phoistAcyclic $ pfix $ \self -> plam $ \remaining priorH peaks first ->
  pcaseList peaks (remaining #== 0) $ \p rest ->
    pfieldsN 3 (pconstrFields p) $ \fs _ -> case fs of
      [hD, rD, blD] ->
        plet (pasInt # hD) $ \h ->
          -- Match Aiken's eager `power_of_two(peak.height)` which fails on `h < 0`.
          pguard (0 #<= h) $
            h #<= 31
              #&& priorH #< h
              #&& plengthBS # (pasByteStr # rD) #== 32
              #&& plet (ppow2 # h)
                ( \leaves ->
                    plet (leaves * pconstant maxBlobChunkBytes) $ \maximum ->
                      plet (pif first (maximum - pconstant maxBlobChunkBytes) maximum) $ \minimum ->
                        plet (pasInt # blD) $ \bl ->
                          minimum #<= bl
                            #&& bl #<= maximum
                            #&& leaves #<= pmod # remaining # (leaves + leaves)
                            #&& self # (remaining - leaves) # h # rest # pconstant False
                )
      _ -> perror

-- | @frontier_is_well_formed(frontier)@.
pfrontierIsWellFormed :: Term s (PData :--> PBool)
pfrontierIsWellFormed = phoistAcyclic $ plam $ \frontier ->
  pfieldsN 3 (pconstrFields frontier) $ \fs _ -> case fs of
    [countD, blD, peaksD] ->
      plet (pasInt # countD) $ \count ->
        0 #<= count
          #&& count #<= pconstant maximumLeafCount
          #&& plet (pasInt # blD)
            ( \bl ->
                plet (count * pconstant maxBlobChunkBytes) $ \maximum ->
                  plet (pif (count #== 0) 0 (maximum - pconstant maxBlobChunkBytes)) $ \minimum ->
                    minimum #<= bl
                      #&& bl #<= maximum
                      #&& plet (pasList # peaksD)
                        ( \peaks ->
                            ppeakLengthsSum # peaks #== bl
                              #&& ppeaksWellFormed # count # (-1) # peaks # pconstant True
                        )
            )
    _ -> perror

-- | @empty_frontier_v1()@.
pemptyFrontier :: Term s PData
pemptyFrontier = pconstant (PD.Constr 0 [PD.I 0, PD.I 0, PD.List []])

pmergePeak :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PInteger :--> PBuiltinList PData)
pmergePeak = phoistAcyclic $ pfix $ \self -> plam $ \peaks appH appRoot appLen ->
  pcaseList peaks (pconsD # makePeak appH appRoot appLen # pcon PNil) $ \leftP rest ->
    pfieldsN 3 (pconstrFields leftP) $ \fs _ -> case fs of
      [lhD, lrD, lblD] ->
        pif
          (pasInt # lhD #== appH)
          ( plet (pasInt # lblD + appLen) $ \combined ->
              self # rest # (appH + 1) # (phashBlobBranch # (pasByteStr # lrD) # appRoot # combined) # combined
          )
          (pconsD # makePeak appH appRoot appLen # peaks)
      _ -> perror

{- | Appends an authenticated chunk root to a frontier already known to be well formed.
Returns @PNothing@ when count/length/root/full-prefix guards fail.
-}
pappendChunkRootChecked :: Term s (PData :--> PByteString :--> PInteger :--> PMaybe PData)
pappendChunkRootChecked = phoistAcyclic $ plam $ \frontier chunkRoot chunkLen ->
  pfieldsN 3 (pconstrFields frontier) $ \fs _ -> case fs of
    [countD, blD, peaksD] ->
      plet (pasInt # countD) $ \count ->
        plet (pasInt # blD) $ \bl ->
          pif
            ( count #< pconstant maximumLeafCount
                #&& plengthBS # chunkRoot #== 32
                #&& 0 #<= chunkLen
                #&& chunkLen #<= pconstant maxBlobChunkBytes
                #&& bl #== count * pconstant maxBlobChunkBytes
            )
            (pcon (PJust (makeFrontier (count + 1) (bl + chunkLen) (pmergePeak # (pasList # peaksD) # 0 # chunkRoot # chunkLen))))
            (pcon PNothing)
    _ -> perror

-- | @append_chunk_root_v1(frontier, chunk_root, chunk_length)@.
pappendChunkRoot :: Term s (PData :--> PByteString :--> PInteger :--> PMaybe PData)
pappendChunkRoot = phoistAcyclic $ plam $ \frontier chunkRoot chunkLen ->
  pif
    (pfrontierIsWellFormed # frontier)
    (pappendChunkRootChecked # frontier # chunkRoot # chunkLen)
    (pcon PNothing)

{- | @append_chunk_v1(frontier, chunk)@: strictly hashes @chunk@ via 'pchunkRoot'
first (failing on @len > 4095@ even if @frontier@ is malformed), matching Aiken.
-}
pappendChunk :: Term s (PData :--> PByteString :--> PMaybe PData)
pappendChunk = phoistAcyclic $ plam $ \frontier chunk ->
  plet (pchunkRoot # chunk) $ \root ->
    pappendChunkRoot # frontier # root # (plengthBS # chunk)

paggregatePeaks :: Term s (PByteString :--> PInteger :--> PBuiltinList PData :--> PByteString)
paggregatePeaks = phoistAcyclic $ pfix $ \self -> plam $ \aggRoot aggLen peaks ->
  pcaseList peaks aggRoot $ \leftP rest ->
    pfieldsN 3 (pconstrFields leftP) $ \fs _ -> case fs of
      [_, lrD, lblD] ->
        plet (pasInt # lblD + aggLen) $ \combined ->
          self # (phashBlobBranch # (pasByteStr # lrD) # aggRoot # combined) # combined # rest
      _ -> perror

-- | Finalizes a frontier already known to be well formed.
pfinalizeChecked :: Term s (PData :--> PMaybe PByteString)
pfinalizeChecked = phoistAcyclic $ plam $ \frontier ->
  pfieldsN 3 (pconstrFields frontier) $ \fs _ -> case fs of
    [_, _, peaksD] ->
      pcaseList (pasList # peaksD) (pcon PNothing) $ \rightP leftPeaks ->
        pfieldsN 3 (pconstrFields rightP) $ \pfs _ -> case pfs of
          [_, rrD, rblD] -> pcon (PJust (paggregatePeaks # (pasByteStr # rrD) # (pasInt # rblD) # leftPeaks))
          _ -> perror
    _ -> perror

-- | @finalize_v1(frontier)@.
pfinalize :: Term s (PData :--> PMaybe PByteString)
pfinalize = phoistAcyclic $ plam $ \frontier ->
  pif (pfrontierIsWellFormed # frontier) (pfinalizeChecked # frontier) (pcon PNothing)

pencodePeaks :: Term s (PBuiltinList PData :--> PInteger :--> PByteString :--> PByteString)
pencodePeaks = phoistAcyclic $ pfix $ \self -> plam $ \peaks n acc ->
  pcaseList peaks (pif (n #< 24) (pconsByte # (128 + n) # acc) (pconsByte # 0x98 # (pconsByte # n # acc))) $ \p rest ->
    pfieldsN 3 (pconstrFields p) $ \fs _ -> case fs of
      [hD, rD, blD] ->
        plet (pasInt # hD) $ \h ->
          self
            # rest
            # (n + 1)
            # ( acc
                  <> pconsByte
                    # 0x83
                    # ( pif (h #< 24) (pconsByte # h # pconstant "") (pconsByte # 0x18 # (pconsByte # h # pconstant ""))
                          <> pconstant "\x58\x20"
                          <> pasByteStr # rD
                          <> pcborUint # (pasInt # blD)
                      )
              )
      _ -> perror

-- | Encodes a frontier already known to be well formed.
pencodeFrontierChecked :: Term s (PData :--> PByteString)
pencodeFrontierChecked = phoistAcyclic $ plam $ \frontier ->
  pfieldsN 3 (pconstrFields frontier) $ \fs _ -> case fs of
    [countD, blD, peaksD] ->
      pconstant "\x84\x01"
        <> pcborUint # (pasInt # countD)
        <> pcborUint # (pasInt # blD)
        <> (pencodePeaks # (pasList # peaksD) # 0 # pconstant "")
    _ -> perror

-- | @encode_frontier_v1(frontier)@: fails when not well formed.
pencodeFrontier :: Term s (PData :--> PByteString)
pencodeFrontier = phoistAcyclic $ plam $ \frontier ->
  pguard (pfrontierIsWellFormed # frontier) (pencodeFrontierChecked # frontier)

ppeakDataItems :: Term s (PBuiltinList PData :--> PBuiltinList PData)
ppeakDataItems = phoistAcyclic $ pfix $ \self -> plam $ \peaks ->
  pcaseList peaks (pcon PNil) $ \p rest ->
    pconsD # (plistData # pconstrFields p) # (self # rest)

{- | @frontier_data_v1(frontier)@: Plutus Data list form with version pinned to 1,
without checking well-formedness.
-}
pfrontierData :: Term s (PData :--> PData)
pfrontierData = phoistAcyclic $ plam $ \frontier ->
  pfieldsN 3 (pconstrFields frontier) $ \fs _ -> case fs of
    [countD, blD, peaksD] ->
      plistData # (pconsD # pI (pconstant version) # (pconsD # countD # (pconsD # blD # (pconsD # (plistData # (ppeakDataItems # (pasList # peaksD))) # pcon PNil))))
    _ -> perror

-- | @root_from_chunks_v1(chunks)@: single-pass fold preserving eager chunk-hash failure.
prootFromChunks :: Term s (PBuiltinList PData :--> PMaybe PByteString)
prootFromChunks = phoistAcyclic $ plam $ \chunks ->
  pif
    (pisEmpty chunks)
    (pcon PNothing)
    ( ( pfix $ \self -> plam $ \remChunks count bl peaks ->
          pcaseList
            remChunks
            ( pnonEmpty peaks $ \rightP leftPeaks ->
                pfieldsN 3 (pconstrFields rightP) $ \pfs _ -> case pfs of
                  [_, rrD, rblD] -> pcon (PJust (paggregatePeaks # (pasByteStr # rrD) # (pasInt # rblD) # leftPeaks))
                  _ -> perror
            )
            $ \chunkD rest ->
              plet (pasByteStr # chunkD) $ \chunk ->
                -- Eagerly hash chunk before checking previous partial-leaf refusal, matching Aiken.
                plet (pchunkRoot # chunk) $ \root ->
                  plet (plengthBS # chunk) $ \cLen ->
                    pif
                      (count #< pconstant maximumLeafCount #&& bl #== count * pconstant maxBlobChunkBytes)
                      (self # rest # (count + 1) # (bl + cLen) # (pmergePeak # peaks # 0 # root # cLen))
                      (pcon PNothing)
      )
        # chunks
        # 0
        # 0
        # pcon PNil
    )
