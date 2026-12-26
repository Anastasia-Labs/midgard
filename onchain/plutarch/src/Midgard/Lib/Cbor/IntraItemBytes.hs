{- | The failing byte readers of @onchain/aiken/lib/midgard/intra-item-bytes-v1.ak@
(@midgard/intra_item_bytes_v1@), for a caller that has decided and is reading:
a violation fails the script.
-}
module Midgard.Lib.Cbor.IntraItemBytes (
  pheadAt,
  psliceExact,
) where

import Midgard.Lib.Cbor.CanonicalScan (HeadReads (Unchecked), pheadFrom)
import Midgard.Lib.Data (pguard, (#&&))
import Plutarch.Prelude hiding ((#&&), (#||))

{- | @head_at(bytes, offset, expected_major)@: the offset after a definite,
shortest-form head of that major type and its argument, as @PPair next value@.
It fails exactly where @head_at_v1@ of "Midgard.Lib.Cbor.CanonicalScan" gives
no head: an offset outside the bytes, another major type, additional
information 28 to 31, a wider form than needed, an argument past the end.
-}
pheadAt :: Term s (PByteString :--> PInteger :--> PInteger :--> PPair PInteger PInteger)
pheadAt = phoistAcyclic $ plam $ \bytes offset major -> readHead # bytes # offset # (major * 32)
  where
    readHead = pheadFrom Unchecked (\next value -> pcon (PPair next value)) perror

{- | @slice_exact(bytes, offset, length)@: exactly that many bytes from the
offset, all inside the bytes; it never clamps.
-}
psliceExact :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString)
psliceExact = phoistAcyclic $ plam $ \bytes offset n ->
  pguard (0 #<= offset #&& 0 #<= n #&& offset + n #<= plengthBS # bytes) (psliceBS # offset # n # bytes)
