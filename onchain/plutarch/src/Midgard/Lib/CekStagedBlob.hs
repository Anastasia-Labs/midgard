{- | The part of @onchain/aiken/lib/midgard/cek-staged-blob-v1.ak@
(@cek_staged_blob_v1@) the data walks reach: the flat tree's chunk hash and
the balanced concatenation.

@branch_root_v1@ is @phashBlobBranch@ of "Midgard.Lib.ScriptDecode.Summary",
as it is: a flat root is byte for byte @bounded_blob_root_v1@ where that is
defined.
-}
module Midgard.Lib.CekStagedBlob (
  chunkBytes,
  pchunkRoot,
  pconcatBalanced,
) where

import Midgard.Lib.CekData (phashBlobChunkChecked)
import Midgard.Lib.Data (pcaseList)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude

-- | @chunk_bytes@: the chunk size of the flat tree.
chunkBytes :: Integer
chunkBytes = 4095

{- | @chunk_root_v1(chunk)@: the hash of a chunk; one of over 4,095 bytes
fails. A full chunk is hashed under its constant prefix, the domain and the
head @59 0f ff@, as the Aiken function does: one append in place of two.

The full-chunk path belongs in @phashBlobChunk@ of
"Midgard.Lib.ScriptDecode.Summary"; to be folded after landing.
-}
pchunkRoot :: Term s (PByteString :--> PByteString)
pchunkRoot = phoistAcyclic $ plam $ \chunk ->
  pif
    (plengthBS # chunk #== pconstant chunkBytes)
    (pblake2b_256 # (pconstant "MidgardCekBlobChunkV1\x59\x0f\xff" <> chunk))
    (phashBlobChunkChecked # chunk)

{- | @concat_balanced_v1(pieces)@: the byte strings of a list of @B@ items in
order, joined pairwise level by level, so that a byte is copied once per level.
An item that is not a byte string fails.
-}
pconcatBalanced :: Term s (PBuiltinList PData :--> PByteString)
pconcatBalanced = phoistAcyclic $ plam $ \pieces -> levels # (pairs (pasByteStr #) # pieces)
  where
    levels :: Term s (PBuiltinList PByteString :--> PByteString)
    levels = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pconstant "") $ \x rest ->
        pcaseList rest x (\_ _ -> self # (pairs id # xs))
    pairs :: (Term s a -> Term s PByteString) -> Term s (PBuiltinList a :--> PBuiltinList PByteString)
    pairs get = pfix $ \self -> plam $ \xs ->
      pcaseList xs (pcon PNil) $ \left rest ->
        pcaseList rest (pconsBuiltin # get left # pcon PNil) $ \right more ->
          pconsBuiltin # (get left <> get right) # (self # more)
