{- | The chunked item commitment of @onchain/aiken/lib/midgard/bounded-item-v1.ak@
(@midgard/bounded_item_v1@): an item's bytes cut into chunks of 4,095 bytes,
each hashed under its field, item and chunk index, the hashes committed by a
"Midgard.Lib.ValidationMerkle" frontier, and the frontier's root committed with
the item's field, index and length.
-}
module Midgard.Lib.Cbor.BoundedItem (
  version,
  chunkBytes,
  pchunkCount,
  pexpectedChunkLength,
  phashChunk,
  pcommitment,
  pcommitmentFromFrontierRoot,
  pfromBytes,
  pverifyChunk,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pats, pconstrFields, pguard, (#&&))
import Midgard.Lib.ValidationMerkle (pbuildFrontier, pfrontierCommitment, pverifyMembership)
import Plutarch.Builtin.ByteString (pintegerToByteString, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- | @version@.
version :: Integer
version = 1

-- | @chunk_bytes@.
chunkBytes :: Integer
chunkBytes = 4_095

-- | @native_tx_field_access_v1.field_count@.
fieldCount :: Integer
fieldCount = 9

chunkDomain, commitmentDomain :: ByteString
chunkDomain = "MidgardBoundedItemChunkV1"
commitmentDomain = "MidgardBoundedItemCommitmentV1"

-- Local helpers: these belong in the shared library ------------------------------

{- | A CBOR head: the major type's first byte with an argument from 0 to
@2^32 - 1@ in its shortest form. A copy of the private @pcborHead@ of
"Midgard.Lib.ValidationMerkle", to be replaced by it once that module (or
"Midgard.Lib.NativeTx.Codec") exports it.
-}
pcborHead :: Term s (PInteger :--> PInteger :--> PByteString)
pcborHead = phoistAcyclic $ plam $ \major n ->
  pif
    (n #<= 23)
    (byte (major + n) (pconstant ""))
    ( pif
        (n #<= 255)
        (byte (major + 24) (byte n (pconstant "")))
        ( pif
            (n #<= 65_535)
            (byte (major + 25) (byte (pdiv # n # 256) (byte (pmod # n # 256) (pconstant ""))))
            (byte (major + 26) (pintegerToByteString # pmostSignificantFirst # 4 # n))
        )
    )

byte :: Term s PInteger -> Term s PByteString -> Term s PByteString
byte b rest = pconsBS # punsafeCoerce b # rest

{- | @cbor.serialise@ of an integer: the minimal head from 0 to 65,535, the
builtin for any other. Subsumes the private @pcborInteger@ of
"Midgard.FaultProof.NativeTx".
-}
pserialiseInt :: Term s (PInteger :--> PByteString)
pserialiseInt = phoistAcyclic $ plam $ \n ->
  pif (0 #<= n #&& n #<= 65_535) (pcborHead # 0 # n) (pserialiseData # pforgetData (pdata n))

-- The commitment -----------------------------------------------------------------

pfieldIndexIsValid :: Term s PInteger -> Term s PBool
pfieldIndexIsValid f = 0 #<= f #&& f #< pconstant fieldCount

-- | @chunk_count(total_length)@: at least one chunk; a negative length fails.
pchunkCount :: Term s (PInteger :--> PInteger)
pchunkCount = phoistAcyclic $ plam $ \total ->
  pguard (0 #<= total) (pif (total #== 0) 1 (pdiv # (total + pconstant (chunkBytes - 1)) # pconstant chunkBytes))

{- | @expected_chunk_length(total_length, chunk_index)@: 4,095, or what is left
for the last chunk; an index outside the chunks fails.
-}
pexpectedChunkLength :: Term s (PInteger :--> PInteger :--> PInteger)
pexpectedChunkLength = phoistAcyclic $ plam $ \total index ->
  plet (pchunkCount # total) $ \count ->
    pguard (0 #<= index #&& index #< count) (chunkLength total index count)

chunkLength :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
chunkLength total index count =
  pif (index + 1 #< count) (pconstant chunkBytes) (total - index * pconstant chunkBytes)

{- | The chunk hash preimage up to the chunk index: the domain, an array of
five, the version and the field and item indices, for a field index from 0 to
8 and an item index from 0.
-}
chunkPrefix :: Term s PInteger -> Term s PInteger -> Term s PByteString
chunkPrefix field item =
  pconstant (chunkDomain <> "\x85\x01") <> byte field (pserialiseInt # item)

-- | The hash of a chunk of at most 4,095 bytes after its prefix.
hashAfter :: Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PByteString
hashAfter prefix index chunk =
  pblake2b_256 # (prefix <> pserialiseInt # index <> pcborHead # 64 # (plengthBS # chunk) <> chunk)

-- | @hash_chunk(field_index, item_index, chunk_index, chunk)@.
phashChunk :: Term s (PInteger :--> PInteger :--> PInteger :--> PByteString :--> PByteString)
phashChunk = phoistAcyclic $ plam $ \field item index chunk ->
  pguard (pfieldIndexIsValid field #&& 0 #<= item #&& 0 #<= index #&& plengthBS # chunk #<= pconstant chunkBytes) $
    hashAfter (chunkPrefix field item) index chunk

{- | @commitment_from_frontier_root(field_index, item_index, total_length,
frontier_root)@, for any integers and root: it checks nothing.
-}
pcommitmentFromFrontierRoot :: Term s (PInteger :--> PInteger :--> PInteger :--> PByteString :--> PByteString)
pcommitmentFromFrontierRoot = phoistAcyclic $ plam $ \field item total root ->
  commitmentOf field item total (pcborHead # 64 # (plengthBS # root) <> root)

-- | The commitment over the encoded root.
commitmentOf :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
commitmentOf field item total encodedRoot =
  pblake2b_256
    # ( pconstant (commitmentDomain <> "\x85\x01")
          <> pserialiseInt # field
          <> pserialiseInt # item
          <> pserialiseInt # total
          <> encodedRoot
      )

{- | The commitment over a frontier root, which is 32 bytes: the field and
item indices have been checked.
-}
commitmentOver :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
commitmentOver field item total root =
  pblake2b_256
    # ( pconstant (commitmentDomain <> "\x85\x01")
          <> byte field (pserialiseInt # item <> pserialiseInt # total <> pconstant "\x58\x20" <> root)
      )

{- | @commitment(field_index, item_index, total_length, frontier)@. The
frontier is checked by 'pfrontierCommitment', which fails on one that is not
well formed for the count, as Aiken's @expect frontier_is_well_formed@ does.
-}
pcommitment :: Term s (PInteger :--> PInteger :--> PInteger :--> PBuiltinList PData :--> PByteString)
pcommitment = phoistAcyclic $ plam $ \field item total frontier ->
  pguard (pfieldIndexIsValid field #&& 0 #<= item) $
    commitmentOver field item total (pfrontierCommitment # (pchunkCount # total) # frontier)

{- | @from_bytes(field_index, item_index, bytes)@. The chunks are hashed last
first into a list of leaves, each a slice of 4,095 bytes that the builtin
clamps at the end, and the frontier is built from them at once.
-}
pfromBytes :: Term s (PInteger :--> PInteger :--> PByteString :--> PByteString)
pfromBytes = phoistAcyclic $ plam $ \field item bytes ->
  pguard (pfieldIndexIsValid field #&& 0 #<= item) $
    plet (plengthBS # bytes) $ \total ->
      plet (chunkPrefix field item) $ \prefix ->
        pbuildFrontier
          ( ( pfix $ \self -> plam $ \index acc ->
                pif
                  (index #< 0)
                  acc
                  ( self
                      # (index - 1)
                      # (pconsBuiltin # pforgetData (pdata (hashAfter prefix index (psliceBS # (index * pconstant chunkBytes) # pconstant chunkBytes # bytes))) # acc)
                  )
            )
              # (pchunkCount # total - 1)
              # pcon PNil
          )
          $ \count peaks -> commitmentOver field item total (pfrontierCommitment # count # peaks)

{- | @verify_chunk(expected_commitment, proof)@, the proof the @Data@ of a
@ChunkProofV1@, its eight fields read by position. False wherever Aiken's is;
like it, it fails for a sibling that is not 32 bytes in a path of the right
length.
-}
pverifyChunk :: Term s (PByteString :--> PData :--> PBool)
pverifyChunk = phoistAcyclic $ plam $ \expected proof ->
  pats [0, 1, 2, 3, 4, 5, 6, 7] (pconstrFields proof) $ \case
    [versionD, fieldD, itemD, totalD, indexD, chunkD, frontierD, siblingsD] ->
      plet (pasInt # fieldD) $ \field ->
        plet (pasInt # itemD) $ \item ->
          plet (pasInt # totalD) $ \total ->
            pif
              (pasInt # versionD #== pconstant version #&& pfieldIndexIsValid field #&& 0 #<= item #&& 0 #<= total)
              ( plet (pchunkCount # total) $ \count ->
                  plet (pasInt # indexD) $ \index ->
                    plet (pasByteStr # chunkD) $ \chunk ->
                      plet (pasList # frontierD) $ \frontier ->
                        plengthBS # expected #== 32
                          #&& 0 #<= index
                          #&& index #< count
                          #&& plengthBS # chunk #== chunkLength total index count
                          #&& pverifyMembership # count # frontier # index # hashAfter (chunkPrefix field item) index chunk # (pasList # siblingsD)
                          #&& commitmentOver field item total (pfrontierCommitment # count # frontier) #== expected
              )
              (pconstant False)
    _ -> perror
