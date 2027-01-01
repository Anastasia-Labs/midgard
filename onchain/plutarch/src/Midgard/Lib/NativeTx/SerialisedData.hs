{- | A reader of the bytes @serialiseData@ writes, for a caller that must
accept a value's canonical CBOR and no other spelling of it (Aiken: decode,
cast, and require @cbor.serialise@ to give the same bytes back).

'pdataBytes' accepts, at an offset, exactly the spellings @serialiseData@
gives a byte string:

* of 0 to 23 bytes: the head @40@ to @57@, then the bytes;
* of 24 to 64 bytes: @58 n@, then the bytes;
* of more than 64 bytes: @5f@, the bytes in chunks of 64, each under @58 40@,
  a last chunk of the 1 to 63 bytes left over (if any) under its minimal head
  as above, then @ff@.

Everything else fails the script: a head wider than needed, @59@ to @5b@, a
definite string of more than 64 bytes, an indefinite one of 64 bytes or
fewer, a chunk before the last that is not full, an empty chunk, any other
major type.

One thing is left to the caller. A definite string or a last chunk whose
bytes run past the end of the input is cut short, not refused, and the offset
given is then past the end. The caller must read at that offset or compare it
with the input's length, as a parser of a whole value does.
-}
module Midgard.Lib.NativeTx.SerialisedData (
  pdataBytes,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pguard, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | The byte string at an offset: its contents and the offset after it.
pdataBytes :: Term s (PByteString :--> PInteger :--> PPair PByteString PInteger)
pdataBytes = phoistAcyclic $ plam $ \bytes offset ->
  pif
    (pbyteAt bytes offset #== 0x5f)
    -- More than 64 bytes: the first chunk is full, and 'pchunks' reads at
    -- least one more, so a break straight after it fails there.
    ( pguard (pbytesAre bytes (offset + 1) fullChunkHead) $
        pchunks # bytes # (offset + 67) # (psliceBS # (offset + 3) # 64 # bytes)
    )
    (pdefinite bytes offset $ \start n -> pcon (PPair (psliceBS # start # n # bytes) (start + n)))

-- | @58 40@: the head of a 64-byte chunk.
fullChunkHead :: ByteString
fullChunkHead = "\x58\x40"

-- | One or more chunks after the first, joined to it, and the offset after the break.
pchunks :: Term s (PByteString :--> PInteger :--> PByteString :--> PPair PByteString PInteger)
pchunks = phoistAcyclic $ pfix $ \self -> plam $ \bytes offset joined ->
  pif
    (pbytesAre bytes offset fullChunkHead)
    ( plet (offset + 66) $ \next ->
        plet (joined <> (psliceBS # (offset + 2) # 64 # bytes)) $ \joined ->
          pif (pbyteAt bytes next #== 0xff) (pcon (PPair joined (next + 1))) (self # bytes # next # joined)
    )
    -- A last chunk of 1 to 63 bytes; 64 is the branch above.
    ( pdefinite bytes offset $ \start n ->
        pguard (0 #< n #&& pbyteAt bytes (start + n) #== 0xff) $
          pcon (PPair (joined <> (psliceBS # start # n # bytes)) (start + n + 1))
    )

{- | A definite byte string of at most 64 bytes with its minimal head: where
its bytes start and how many.
-}
pdefinite :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdefinite bytes offset k =
  plet (pbyteAt bytes offset) $ \h ->
    pif
      (h #== 0x58)
      ( plet (pbyteAt bytes (offset + 1)) $ \n ->
          pguard (23 #< n #&& n #<= 64) (k (offset + 2) n)
      )
      (pguard (0x3f #< h #&& h #< 0x58) (k (offset + 1) (h - 0x40)))
