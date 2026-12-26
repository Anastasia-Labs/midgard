{- | The canonical CBOR head reader of
@onchain/aiken/lib/midgard/canonical-cbor-scan-v1.ak@
(@midgard/canonical_cbor_scan_v1@), for a caller that has to decide whether
bytes are canonical: every refusal is a value, never a failure.

A head is read when its major type is the one asked for, its additional
information is 0 to 27 and its argument is in the shortest form; anything else,
an offset outside the bytes and an argument that runs past their end included,
gives the refusal constructor. The failing reader of the same heads is
"Midgard.Lib.Cbor.IntraItemBytes".
-}
module Midgard.Lib.Cbor.CanonicalScan (
  PCborHeadV1 (..),
  PCborBytesV1 (..),
  PCborNonNeg (..),
  pheadAtV1,
  pheadAtMajor,
  pbytesAtV1,
  preadChunkedPayload,
  preadCanonicalNonNeg,
  -- * Shared with the failing reader
  HeadReads (..),
  pheadFrom,
) where

import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Data (pguard, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

{- | @Option<CborHeadV1>@: @PCborHeadV1 next_offset value@, or no head. The
probe's @Data@ of @Some(CborHeadV1 { next_offset, value })@ is
@Constr 0 [Constr 0 [I next_offset, I value]]@.
-}
data PCborHeadV1 (s :: S) = PCborHeadV1 (Term s PInteger) (Term s PInteger) | PNoCborHeadV1
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PCborHeadV1 instance PlutusType PCborHeadV1

-- | @Option<CborBytesV1>@: @PCborBytesV1 next_offset value@, or no byte string.
data PCborBytesV1 (s :: S) = PCborBytesV1 (Term s PInteger) (Term s PByteString) | PNoCborBytesV1
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PCborBytesV1 instance PlutusType PCborBytesV1

{- | How a head reader treats bytes that are not there: 'Checked' refuses an
offset outside the bytes and an argument that runs past them; 'Unchecked'
leaves the first to @indexByteString@, which fails, and fails the script on
the second.
-}
data HeadReads = Checked | Unchecked

{- | The head at an offset whose first byte must lie in @base@ to @base + 31@
(@base@ is 32 times the major type): the result of @some@ with the offset
after the head and its argument, or @none@.

The major type is checked by the subtraction that gives the additional
information, which is then below 0 or above 31 for any other.
-}
pheadFrom ::
  HeadReads ->
  (forall s'. Term s' PInteger -> Term s' PInteger -> Term s' a) ->
  (forall s'. Term s' a) ->
  Term s (PByteString :--> PInteger :--> PInteger :--> a)
pheadFrom reads some none = phoistAcyclic $ plam $ \bytes offset base ->
  let withLength k = case reads of
        Checked -> plet (plengthBS # bytes) k
        Unchecked -> k (plengthBS # bytes)
   in withLength $ \len ->
        let present n x = case reads of
              Checked -> pif (offset + n #< len) x none
              Unchecked -> x
            -- A four- or eight-byte argument and the least value it may hold.
            wide w least =
              let value =
                    plet (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # (offset + 1) # pconstant w # bytes)) $ \v ->
                      pif (pconstant least #<= v) (some (offset + pconstant (w + 1)) v) none
               in pif (offset + pconstant w #< len) value none
            reading =
              plet (pbyteAt bytes offset - base) $ \additional ->
                pif
                  (additional #< 24)
                  (pif (0 #<= additional) (some (offset + 1) additional) none)
                  ( pif
                      (additional #== 24)
                      (present 1 (plet (pbyteAt bytes (offset + 1)) $ \value -> pif (24 #<= value) (some (offset + 2) value) none))
                      ( pif
                          (additional #== 25)
                          ( present 2 $
                              plet (pbyteAt bytes (offset + 1)) $ \high ->
                                pif (0 #< high) (some (offset + 3) (high * 256 + pbyteAt bytes (offset + 2))) none
                          )
                          ( pif
                              (additional #== 26)
                              (wide (4 :: Integer) (65_536 :: Integer))
                              (pif (additional #== 27) (wide 8 4_294_967_296) none)
                          )
                      )
                  )
         in case reads of
              Checked -> pif (0 #<= offset #&& offset #< len) reading none
              Unchecked -> reading

headV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PCborHeadV1)
headV1 = pheadFrom Checked (\next value -> pcon (PCborHeadV1 next value)) (pcon PNoCborHeadV1)

{- | @head_at_v1(bytes, offset, expected_major)@. Any integer is taken for the
offset and the major type: outside the bytes, or outside 0 to 7, no head.
-}
pheadAtV1 :: Term s (PByteString :--> PInteger :--> PInteger :--> PCborHeadV1)
pheadAtV1 = phoistAcyclic $ plam $ \bytes offset major -> headV1 # bytes # offset # (major * 32)

-- | @head_at_v1@ for a major type fixed when the script is built: no multiplication.
pheadAtMajor :: Integer -> Term s PByteString -> Term s PInteger -> Term s PCborHeadV1
pheadAtMajor major bytes offset = headV1 # bytes # offset # pconstant (32 * major)

{- | @bytes_at_v1(bytes, offset)@: a byte string head of major type 2 and the
bytes it announces, all of them inside the input.
-}
pbytesAtV1 :: Term s (PByteString :--> PInteger :--> PCborBytesV1)
pbytesAtV1 = phoistAcyclic $ plam $ \bytes offset ->
  pmatch (headV1 # bytes # offset # 64) $ \case
    PCborHeadV1 start width ->
      plet (start + width) $ \next ->
        pif
          (next #<= plengthBS # bytes)
          (pcon (PCborBytesV1 next (psliceBS # start # width # bytes)))
          (pcon PNoCborBytesV1)
    PNoCborHeadV1 -> pcon PNoCborBytesV1

{- | Result of reading a Plutus Data canonical non-negative integer: the next
byte offset and the decoded value.
-}
data PCborNonNeg (s :: S) = PCborNonNeg (Term s PInteger) (Term s PInteger)
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PCborNonNeg instance PlutusType PCborNonNeg

-- | Reads a chunked byte string starting after @0x5f@ up to @0xff@ (chunks 0..64 bytes).
preadChunkedPayload :: Term s (PByteString :--> PInteger :--> PInteger :--> PByteString :--> PCborNonNeg)
preadChunkedPayload = phoistAcyclic $ pfix $ \self -> plam $ \bs len off acc ->
  pguard (off #< len) $
    pif
      (pbyteAt bs off #== 0xff)
      (pcon (PCborNonNeg (off + 1) (pbyteStringToInteger # pmostSignificantFirst # acc)))
      ( pmatch (pheadAtMajor 2 bs off) $ \case
          PCborHeadV1 start width ->
            plet (start + width) $ \next ->
              pguard (width #<= 64 #&& next #<= len) $
                self # bs # len # next # (acc <> psliceBS # start # width # bs)
          PNoCborHeadV1 -> perror
      )

{- | Reads a Plutus Data canonical non-negative integer starting at @offset@:
fast path via 'pheadAtMajor' for @0 <= n < 2^64@, and tag-2 bignum (definite
or 64-byte chunked) checked against @serialiseData@ for @n >= 2^64@.
-}
preadCanonicalNonNeg :: Term s (PByteString :--> PInteger :--> PInteger :--> PCborNonNeg)
preadCanonicalNonNeg = phoistAcyclic $ plam $ \bs len off ->
  pguard (off #< len) $
    pif
      (pbyteAt bs off #== 0xc2)
      ( plet (off + 1) $ \bodyOff ->
          pguard (bodyOff #< len) $
            plet
              ( pif
                  (pbyteAt bs bodyOff #== 0x5f)
                  (preadChunkedPayload # bs # len # (bodyOff + 1) # pconstant "")
                  ( pmatch (pheadAtMajor 2 bs bodyOff) $ \case
                      PCborHeadV1 start width ->
                        plet (start + width) $ \next ->
                          pguard (width #<= 64 #&& next #<= len) $
                            pcon (PCborNonNeg next (pbyteStringToInteger # pmostSignificantFirst # (psliceBS # start # width # bs)))
                      PNoCborHeadV1 -> perror
                  )
              )
              $ \res ->
                pmatch res $ \(PCborNonNeg next val) ->
                  pguard
                    ( pconstant (18_446_744_073_709_551_616 :: Integer) #<= val
                        #&& pserialiseData # pI val #== psliceBS # off # (next - off) # bs
                    )
                    res
      )
      ( pmatch (pheadAtMajor 0 bs off) $ \case
          PCborHeadV1 next val -> pcon (PCborNonNeg next val)
          PNoCborHeadV1 -> perror
      )
  where
    pI :: Term s' PInteger -> Term s' PData
    pI n = punsafeBuiltin PLC.IData # n
