{- | The fixed-stride item predicates of
@onchain/aiken/lib/midgard/fixed-item-legality-v1.ak@
(@midgard/fixed_item_legality_v1@), shared by CanonicalDecode and the
field-item-width family. Each is total: committed garbage gives @False@,
never a failure.

@bounded_collection_v1.max_tx_size_derived_item_count@, which
@validation_trace@ reaches and no port reads yet, is 16,384 (one byte per item
under the 16,384-byte transaction envelope).
-}
module Midgard.Lib.Cbor.FixedItemLegality (
  maxSerializedOutputPreimageBytes,
  pitemWidthIsLegalV1,
  pisFixedFieldV1,
  pfixedPayloadFollowsV1,
  pfixedItemIsLegalV1,
) where

import Midgard.Lib.Data (pcaseInt, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Plutarch.Builtin.Crypto (pblake2b_224)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @max_serialized_output_preimage_bytes@.
maxSerializedOutputPreimageBytes :: Integer
maxSerializedOutputPreimageBytes = 16_384

-- | A field index from 0 to 8 selects its branch; any other gives @False@.
pbyField :: Term s PInteger -> [Term s PBool] -> Term s PBool
pbyField f branches = pif (0 #<= f #&& f #<= 8) (pcaseInt f branches) (pconstant False)

{- | @item_width_is_legal_v1(field_index, item_width)@: inputs and reference
inputs 38 bytes, observers and signers 28, witnesses 101, an output at most
16,384, a field-5 item not empty, fields 6 and 8 any width.
-}
pitemWidthIsLegalV1 :: Term s (PInteger :--> PInteger :--> PBool)
pitemWidthIsLegalV1 = phoistAcyclic $ plam $ \f w ->
  0 #<= w
    #&& pbyField
      f
      [ w #== 38
      , w #== 38
      , w #<= pconstant maxSerializedOutputPreimageBytes
      , w #== 28
      , w #== 28
      , 0 #< w
      , pconstant True
      , w #== 101
      , pconstant True
      ]

-- | @is_fixed_field_v1(field_index)@: fields 0, 1, 3, 4 and 7.
pisFixedFieldV1 :: Term s (PInteger :--> PBool)
pisFixedFieldV1 = phoistAcyclic $ plam $ \f ->
  pbyField f (pconstant <$> [True, True, False, True, True, False, False, True, False])

{- | @shape_is_legal(field_index, item)@, the item with its two-byte wrapper:
@58 26 82 58 20 <32> 19 <2>@ for fields 0 and 1, @58 1c <28>@ for 3 and 4,
@58 65 82 58 20 <32> 58 40 <64>@ for 7, nothing for the others.
-}
pshapeIsLegal :: Term s (PInteger :--> PByteString :--> PBool)
pshapeIsLegal = phoistAcyclic $ plam $ \f item ->
  plet (plengthBS # item) $ \n ->
    let input = n #== 40 #&& pbytesAre item 0 "\x58\x26\x82\x58\x20" #&& pbyteAt item 37 #== 0x19
        hash = n #== 30 #&& pbytesAre item 0 "\x58\x1c"
        witness = n #== 103 #&& pbytesAre item 0 "\x58\x65\x82\x58\x20" #&& pbytesAre item 37 "\x58\x40"
     in pbyField f [input, input, pconstant False, hash, hash, pconstant False, pconstant False, witness, pconstant False]

{- | @fixed_payload_follows_v1(field_index, previous, current)@ over payloads
without their wrapper: fields 0 and 1 ascend by bytes, repeats allowed;
field 7 ascends strictly by @(blake2b_224(vkey), bytes)@, the vkey being bytes
3 to 35 (as a slice, so a short payload gives a short key); every other field
is unordered.
-}
pfixedPayloadFollowsV1 :: Term s (PInteger :--> PByteString :--> PByteString :--> PBool)
pfixedPayloadFollowsV1 = phoistAcyclic $ plam $ \f previous current ->
  pif
    (f #== 7)
    ( plet (pblake2b_224 # (psliceBS # 3 # 32 # previous)) $ \before ->
        plet (pblake2b_224 # (psliceBS # 3 # 32 # current)) $ \after ->
          before #< after #|| (before #== after #&& previous #< current)
    )
    (pif (f #== 0 #|| f #== 1) (previous #<= current) (pconstant True))

{- | @fixed_item_is_legal_v1(field_index, previous, item)@: the item's shape,
and with a previous item, its shape and the order of the two payloads. The
caller of the only family that uses it builds @previous@ from the item index,
so it is taken as @PMaybe@.
-}
pfixedItemIsLegalV1 :: Term s (PInteger :--> PMaybe PByteString :--> PByteString :--> PBool)
pfixedItemIsLegalV1 = phoistAcyclic $ plam $ \f previous item ->
  pshapeIsLegal # f # item
    #&& pmatch previous (\case
      PNothing -> pconstant True
      PJust prior ->
        pshapeIsLegal # f # prior
          #&& pfixedPayloadFollowsV1 # f # payload prior # payload item)
  where
    -- `bytearray.drop(x, 2)` of an item whose shape fixed its length: the
    -- slice is clamped to the rest.
    payload x = psliceBS # 2 # 65_536 # x
