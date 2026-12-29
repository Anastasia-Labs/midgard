{- | The head readers of
@onchain/aiken/lib/midgard/fraud-proofs/native-tx/codec.ak@ and the two
canonical ones of @preimages.ak@ that "Midgard.Lib.NativeTx.Codec" does not
hold: a head's argument and the offset after it, for one major type.

Every reader shares one of four hoisted functions: two for unsigned and
signed integers up to eight bytes ('pheadUint', taking an already non-negative
additional-information value so major 0 skips the subtraction and lower-bound
check, and shared between 'pdecodeCanonicalUintAt' and 'pdecodeCanonicalIntAt'),
and two for major types up to four bytes ('pheadOf', taking the major type's
initial byte). A hoisted 'pdecodeDefiniteBytesAt' rides on @pheadOf AnyWidth@
so modules that decode both maps and byte strings carry one head reader.

A head whose additional information is none of the accepted ones fails, as does
a head that runs past the bytes (Aiken reads each argument byte with
@byte_at@). None checks what follows the head.
-}
module Midgard.Lib.NativeTx.Codec.Heads (
  pbyteAt,
  pdecodeUintAt,
  pdecodeCanonicalUintAt,
  pdecodeCanonicalIntAt,
  pdecodeDefiniteArrayHeaderAt,
  pdecodeDefiniteMapHeaderAt,
  pdecodeCanonicalMapHeaderAt,
  pdecodeDefiniteBytesHeadAt,
  pdecodeDefiniteBytesAt,
  pdecodeCanonicalBytesAt,
) where

import Midgard.Lib.Data (pcaseInt, pguard)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- | @byte_at@: the byte at an index as an integer; an index out of range fails.
pbyteAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pbyteAt bytes offset = punsafeCoerce (pindexBS # bytes # offset)

-- | Whether a reader refuses an argument a narrower width could hold.
data Form = AnyWidth | Minimal

minimal :: Form -> Integer -> Term s PInteger -> Term s r -> Term s r
minimal AnyWidth _ _ = id
minimal Minimal below v = pguard (pconstant below #< v)

-- | A four- or eight-byte argument: the last of its bytes must be there.
wide :: Form -> Term s PByteString -> Term s PInteger -> Integer -> Integer -> Term s (PPair PInteger PInteger)
wide form bytes offset n below =
  plet (offset + pconstant (n + 1)) $ \end ->
    pguard (end #<= plengthBS # bytes) $
      plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (offset + 1) # pconstant n # bytes)) $ \v ->
        minimal form below v (pcon (PPair end v))

-- | Additional information 24, 25 and 26, and optionally 27.
extended :: Form -> Bool -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s (PPair PInteger PInteger)
extended form eightBytes info bytes offset =
  pcaseInt (info - 24) $
    [ plet (pbyteAt bytes (offset + 1)) $ \v -> minimal form 23 v (pcon (PPair (offset + 2) v))
    , plet (pbyteAt bytes (offset + 1) * 256 + pbyteAt bytes (offset + 2)) $ \v -> minimal form 255 v (pcon (PPair (offset + 3) v))
    , wide form bytes offset 4 65_535
    ]
      <> [wide form bytes offset 8 4_294_967_295 | eightBytes]

{- | Four-byte-maximum head reader: given the major type's initial byte (64,
128, 160), the bytes and an offset, the offset after the head and its argument.
-}
pheadOf :: Form -> Term s (PInteger :--> PByteString :--> PInteger :--> PPair PInteger PInteger)
pheadOf form = phoistAcyclic $ plam $ \major bytes offset ->
  plet (pbyteAt bytes offset - major) $ \info ->
    pif
      (info #< 24)
      (pguard (0 #<= info) (pcon (PPair (offset + 1) info)))
      (extended form False info bytes offset)

{- | Eight-byte-maximum non-negative-info reader for major 0 (and major 1 after
subtracting 32), so @info >= 0@ is already established by the caller.
-}
pheadUint :: Form -> Term s (PInteger :--> PByteString :--> PInteger :--> PPair PInteger PInteger)
pheadUint form = phoistAcyclic $ plam $ \info bytes offset ->
  pif
    (info #< 24)
    (pcon (PPair (offset + 1) info))
    (extended form True info bytes offset)

-- | Major-0 reader taking @(bytes, offset)@ directly (sole caller: 'pdecodeUintAt').
puintAny :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
puintAny = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif
      (tag #< 24)
      (pcon (PPair (offset + 1) tag))
      (extended AnyWidth True tag bytes offset)

pcanonicalInt :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
pcanonicalInt = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif
      (tag #< 32)
      (pheadUint Minimal # tag # bytes # offset)
      (pmatch (pheadUint Minimal # (tag - 32) # bytes # offset) $ \(PPair end n) -> pcon (PPair end (-1 - n)))

headAt :: Term s (PInteger :--> PByteString :--> PInteger :--> PPair PInteger PInteger) -> Integer -> Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
headAt reader major bytes offset k = pmatch (reader # pconstant major # bytes # offset) $ \(PPair end v) -> k end v

{- | @decode_uint_at@: an unsigned head of any width, @00@ to @1b@; the
continuation takes the offset after it and the value.
-}
pdecodeUintAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeUintAt bytes offset k = pmatch (puintAny # bytes # offset) $ \(PPair end v) -> k end v

-- | @decode_canonical_uint_at@: as 'pdecodeUintAt', in its shortest form only.
pdecodeCanonicalUintAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeCanonicalUintAt bytes offset k =
  plet bytes $ \bytes ->
    plet offset $ \offset ->
      pmatch (pheadUint Minimal # pbyteAt bytes offset # bytes # offset) $ \(PPair end v) -> k end v

{- | @decode_canonical_int_at@: a canonical unsigned head (@00@ to @1b@) or a
canonical negative one (@20@ to @3b@, the value @-1 - n@).
-}
pdecodeCanonicalIntAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeCanonicalIntAt bytes offset k = pmatch (pcanonicalInt # bytes # offset) $ \(PPair end v) -> k end v

{- | @decode_definite_array_header_at@: @80@ to @97@, @98@, @99@ and @9a@ of
any width; @9b@ and the indefinite @9f@ fail.
-}
pdecodeDefiniteArrayHeaderAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeDefiniteArrayHeaderAt = headAt (pheadOf AnyWidth) 128

-- | @decode_definite_map_header_at@: @a0@ to @ba@ of any width.
pdecodeDefiniteMapHeaderAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeDefiniteMapHeaderAt = headAt (pheadOf AnyWidth) 160

-- | @preimages.decode_canonical_map_header_at@: @a0@ to @ba@, shortest form only.
pdecodeCanonicalMapHeaderAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeCanonicalMapHeaderAt = headAt (pheadOf Minimal) 160

{- | The head of @decode_definite_bytes_at@ (@40@ to @5a@, any width): the
continuation takes the payload's start offset and declared length, without
slicing.
-}
pdecodeDefiniteBytesHeadAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeDefiniteBytesHeadAt = headAt (pheadOf AnyWidth) 64

{- | @decode_definite_bytes_at@: the offset after a byte string's head and
payload, and the payload. Heads @40@ to @57@, @58 LL@, @59 LLLL@ and
@5a LLLLLLLL@, of any width (no minimality); any other head fails, as does a
head that runs past the bytes. The payload is a clamping slice, as
@slice_len@'s is: a payload past the end is cut short, not refused.
-}
pdecodeDefiniteBytesAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PByteString -> Term s r) -> Term s r
pdecodeDefiniteBytesAt bytes offset k =
  plet bytes $ \bytes ->
    pdecodeDefiniteBytesHeadAt bytes offset $ \payload len ->
      k (payload + len) (psliceBS # payload # len # bytes)

{- | @preimages.decode_canonical_bytes_at@: a byte string's head in its
shortest form, @40@ to @5a@, and the payload; the continuation takes the
offset after the payload and the payload. Twin of 'pdecodeDefiniteBytesAt',
which takes any width: the payload is a clamping slice in both, so a payload
past the end is cut short, not refused, and the offset after it lies past the
end.
-}
pdecodeCanonicalBytesAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PByteString -> Term s r) -> Term s r
pdecodeCanonicalBytesAt bytes offset k =
  plet bytes $ \bytes ->
    headAt (pheadOf Minimal) 64 bytes offset $ \payload len ->
      k (payload + len) (psliceBS # payload # len # bytes)
