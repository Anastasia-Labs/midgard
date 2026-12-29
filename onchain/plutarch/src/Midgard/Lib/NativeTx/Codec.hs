{- | Byte-level readers and writers of
@onchain/aiken/lib/midgard/fraud-proofs/native-tx/codec.ak@
(@fraud_proofs/native_tx/codec@), and the CBOR heads every module writes.
-}
module Midgard.Lib.NativeTx.Codec (
  pbyteAt,
  pbytesAre,
  pdecodeDefiniteBytesAt,

  -- * Heads
  Major (..),
  TwoBytes (..),
  Bounds (..),
  pcborHeadWith,
  pcborHead,
  pbytesHead,
  pcborUint,
  pcborNat,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pcaseInt, pconsByte, pguard)
import Plutarch.Builtin.ByteString (pintegerToByteString, pmostSignificantFirst)
import Plutarch.Prelude
import Plutarch.Unsafe (punsafeCoerce)

-- | @byte_at@: the byte at an index as an integer; an index out of range fails.
pbyteAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pbyteAt bytes offset = punsafeCoerce (pindexBS # bytes # offset)

{- | Whether the bytes from an index on are exactly these, as @expect_byte@ of
each in turn: one slice compared with a constant. A slice that runs past the
end is shorter, so unequal, where @byte_at@ fails.
-}
pbytesAre :: Term s PByteString -> Term s PInteger -> ByteString -> Term s PBool
pbytesAre bytes offset expected =
  psliceBS # offset # pconstant (toInteger (BS.length expected)) # bytes #== pconstant expected

{- | @decode_definite_bytes_at@: the offset after a byte string's head and
payload, and the payload. Heads @40@ to @57@, @58 LL@, @59 LLLL@ and
@5a LLLLLLLL@, of any width (no minimality); any other head fails, as does a
head that runs past the bytes. The payload is a clamping slice, as
@slice_len@'s is: a payload past the end is cut short, not refused.
-}
pdecodeDefiniteBytesAt :: Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PByteString -> Term s r) -> Term s r
pdecodeDefiniteBytesAt bytesTerm offsetTerm k =
  plet bytesTerm $ \bytes ->
    plet offsetTerm $ \offset ->
      plet (pbyteAt bytes offset) $ \tag ->
        plet (pif (tag #< 88) (pguard (63 #< tag) 1) (pif (tag #== 88) 2 (pif (tag #== 89) 3 (pguard (tag #== 90) 5)))) $ \width ->
          let at i = pbyteAt bytes (offset + i)
           in plet
                ( pcaseInt
                    (width - 1)
                    [ tag - 64
                    , at 1
                    , at 1 * 256 + at 2
                    , perror
                    , ((at 1 * 256 + at 2) * 256 + at 3) * 256 + at 4
                    ]
                )
                $ \len ->
                  plet (offset + width) $ \payload ->
                    k (payload + len) (psliceBS # payload # len # bytes)

-- Heads -------------------------------------------------------------------------

{- | The major type of a head, as the initial byte it gives additional
information 0 (0 for an unsigned integer, 64 for a byte string, 128 for an
array): a term, or fixed when the script is built. A fixed initial byte of
additional information 24 to 27 is put before the argument by
@consByteString@ ('Fixed') or by appending it as a constant ('Prefixed'):
about 71K CPU less a head, about 2.5 bytes more a width in the script.
-}
data Major s = Given (Term s PInteger) | Fixed Integer | Prefixed Integer

-- | The initial byte for an argument that fits in it.
initial :: Major s -> Term s PInteger -> Term s PInteger
initial (Given m) n = m + n
initial (Fixed m) n = fixed m n
initial (Prefixed m) n = fixed m n

fixed :: Integer -> Term s PInteger -> Term s PInteger
fixed 0 n = n
fixed m n = pconstant m + n

-- | The initial byte of additional information 24 to 27, before the argument's bytes.
prefix :: Major s -> Integer -> Term s PByteString -> Term s PByteString
prefix (Given m) info rest = pconsByte # (m + pconstant info) # rest
prefix (Fixed m) info rest = pconsByte # pconstant (m + info) # rest
prefix (Prefixed m) info rest = pconstant (BS.singleton (fromInteger (m + info))) <> rest

{- | How a two-byte argument is written. Neither is cheaper in every measure:
'Divided' (@divideInteger@ and @modInteger@) costs about 0.69M CPU less a
call, 'Converted' (@integerToByteString@) about 1,400 memory units less a
call and 13 bytes less in the script.
-}
data TwoBytes = Divided | Converted

{- | How a width's bound is compared: @n <= 255@ ('AtMost', the cheaper
builtin, about 1.5K CPU less a comparison) or @n < 256@ ('Below', whose
constants 256 and 65,536 a script that already holds them shares: 2 bytes
less in @script_decode_bytes_v1@).
-}
data Bounds = AtMost | Below

-- | Whether an argument is at most the largest value of a width.
within :: Bounds -> Term s PInteger -> Integer -> Term s PBool
within AtMost n top = n #<= pconstant top
within Below n top = n #< pconstant (top + 1)

{- | A head with an argument from 0 in its shortest form, up to two bytes; the
last function writes the head of an argument past 65,535. The argument must be
a bound term. A negative one gives a negative initial byte for major 0, which
@consByteString@ refuses.

Four- and eight-byte arguments are cheapest by @integerToByteString@ in every
measure (by division four bytes measured 0.5M CPU and 4,700 memory units
dearer; eight bytes as two four-byte conversions, 2.0M CPU dearer).
-}
pcborHeadWith :: Major s -> TwoBytes -> Bounds -> (Term s PInteger -> Term s PByteString) -> Term s PInteger -> Term s PByteString
pcborHeadWith major twoBytes bounds wide n =
  pif
    (within bounds n 23)
    (pconsByte # initial major n # pconstant "")
    ( pif
        (within bounds n 255)
        (prefix major 24 (pconsByte # n # pconstant ""))
        ( pif
            (within bounds n 65_535)
            ( prefix major 25 $ case twoBytes of
                Divided -> pconsByte # (pdiv # n # 256) # (pconsByte # (pmod # n # 256) # pconstant "")
                Converted -> pintegerToByteString # pmostSignificantFirst # 2 # n
            )
            (wide n)
        )
    )

-- | The head of a four-byte argument; an argument from @2^32@ fails.
fourBytes :: Major s -> Term s PInteger -> Term s PByteString
fourBytes major n = prefix major 26 (pintegerToByteString # pmostSignificantFirst # 4 # n)

{- | The head @encode_definite_array_header@ (128), @encode_definite_bytes@
(64) and @encode_definite_map_header@ (160) write, of a major type given as
its initial byte, and @cbor.serialise@ for 0: an argument from 0 to
@2^32 - 1@; from @2^32@ it fails, as those do. Two bytes 'Divided'.
-}
pcborHead :: Term s (PInteger :--> PInteger :--> PByteString)
pcborHead = phoistAcyclic $ plam $ \major n -> pcborHeadWith (Given major) Divided AtMost (fourBytes (Given major)) n

-- | The head of @encode_definite_bytes@ for a byte string of this length. Two bytes 'Converted'.
pbytesHead :: Term s (PInteger :--> PByteString)
pbytesHead = phoistAcyclic $ plam $ \len -> pcborHeadWith (Fixed 64) Converted AtMost (fourBytes (Fixed 64)) len

-- | @cbor.serialise(n)@ of an integer from 0 below @2^64@: a major type 0 head. Two bytes 'Converted', bounds 'Below'.
pcborUint :: Term s (PInteger :--> PByteString)
pcborUint = phoistAcyclic $ plam $ \n ->
  pcborHeadWith
    (Fixed 0)
    Converted
    Below
    (\wide -> pif (within Below wide 4_294_967_295) (fourBytes (Fixed 0) wide) (prefix (Fixed 0) 27 (pintegerToByteString # pmostSignificantFirst # 8 # wide)))
    n

{- | @cbor.serialise(n)@ of a non-negative integer: its shortest major-type-0
head up to 65,535, and @serialiseData@ from 65,536 up (emitting 4-byte, 8-byte
and bignum CBOR). A negative integer fails, in @consByteString@.
-}
pcborNat :: Term s (PInteger :--> PByteString)
pcborNat = phoistAcyclic $ plam $ \n ->
  pcborHeadWith (Fixed 0) Converted Below (\wide -> pserialiseData # pforgetData (pdata wide)) n
