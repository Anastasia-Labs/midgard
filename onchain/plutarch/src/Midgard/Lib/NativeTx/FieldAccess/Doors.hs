{- | The rest of @onchain/aiken/lib/midgard/native-tx-field-access-v1.ak@
(@native_tx_field_access_v1@) that a fraud-proof script reaches and
"Midgard.Lib.NativeTx.FieldAccess.Views" lacks: the door chosen by a flag,
the doors that materialise a tier-3 field, the committed preimage, the
fixed-stride batch readers and the §5.1 encoders.

Every materialising door of the Aiken module is 'pmaterialisedFieldView' or
'pmaterialisedFieldPreimage' for a 'Source' and an 'Envelope':

* @authenticated_whole_field_view@: 'Compact', 'EnvelopeWalked';
* @authenticated_whole_field_view_by_commitment@: 'Commitment', 'EnvelopeWalked';
* @authenticated_materialised_resumable_field_view_with_commitment@: 'Compact', 'EnvelopeProvisional';
* @authenticated_materialised_resumable_field_view_by_commitment@: 'Commitment', 'EnvelopeProvisional';
* @authenticated_whole_fixed_field_view@ (with @fixed_whole_view@): 'Compact', 'EnvelopeFixed';
* @authenticated_committed_preimage@: the preimage of a 'Compact' source;
* @authenticated_materialised_field_preimage_by_commitment@: the preimage of a 'Commitment' source.

The three readers Aiken restricts to a @Whole@ view are for a view of
'EnvelopeFixed' and are the general ones on it: @whole_view_read_range@ is
'fvRead', @whole_view_item_count@ is 'pfieldItemCount' (which refuses a
provisional count, as Aiken's @expect Whole@ refuses @ProvisionalWhole@) and
@field_fixed_item_extent@ is 'pfieldItemExtent'. A 'FieldView' does not say
which Aiken constructor it stands for, so on a @Chunked@ view these serve
where Aiken's fail; an 'EnvelopeFixed' view is never one.

@decode_field_array_header_at@ is `FieldAccess.pdecodeArrayHeader`: every
call outside the tests passes offset 0.

Not ported, as no fraud-proof script reaches them:
@field_commitment_from_items@, @max_spend_inputs_preimage_bytes@,
@maximum_cardano_spend_redeemer_count@, @max_tier1_redeemer_preimage_bytes@,
@max_tier3_chunk_count@ and @address_witness_item_bytes@.
-}
module Midgard.Lib.NativeTx.FieldAccess.Doors (
  -- * Constants
  hash28ItemBytes,
  hash28Stride,
  addressWitnessStride,
  emptyFieldCommitment,

  -- * §5.1 and §5.3
  pencodeFieldArrayHeader,
  pencodeFieldPreimage,
  pfieldStride,

  -- * The door by a flag
  pfieldViewBy,

  -- * Materialising doors
  Source (..),
  Envelope (..),
  pmaterialisedFieldView,
  pmaterialisedFieldPreimage,
  pwalkedFieldView,

  -- * Fixed-stride readers
  pfixedStrideItemBatch,
  pfieldFixedEncodedItemAt,

  -- * For the modules built on the doors
  pwitnessSetData,
  pitemsEndIn,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pat, pcaseInt, pcaseList, pconsByte, pconstr, pconstrFields, pguard, pinvert, pnonEmpty, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbytesHead)
import Midgard.Lib.NativeTx.Compact (NativeTxWitnessSetCompact (..))
import Midgard.Lib.NativeTx.FieldAccess (
  fieldStrides,
  maxTransactionAggregateFieldBytes,
  pcertifiedTotal,
  pchunkWalk,
  pcommitmentFor,
  pdecodeArrayHeader,
  pitemsEnd,
  prawCarriageBytes,
 )
import Midgard.Lib.NativeTx.FieldAccess.Views
import Midgard.Lib.NativeTx.MachineWalk (pbe2)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- Constants ---------------------------------------------------------------------

-- | @hash28_item_bytes@ and @hash28_stride@ (fields 3 and 4).
hash28ItemBytes, hash28Stride :: Integer
hash28ItemBytes = 28
hash28Stride = 30

-- | @address_witness_stride@ (field 7).
addressWitnessStride :: Integer
addressWitnessStride = 103

-- | @empty_field_commitment@: @blake2b_256@ of @80@, what every empty field commits to.
emptyFieldCommitment :: ByteString
emptyFieldCommitment = "\x45\xb0\xcf\xc2\x20\xce\xec\x5b\x7c\x1c\x62\xc4\xd4\x19\x3d\x38\xe4\xeb\xa4\x8e\x88\x15\x72\x9c\xe7\x5f\x9c\x0a\xb0\xe4\xc1\xc0"

-- §5.1 and §5.3 -----------------------------------------------------------------

{- | @encode_field_array_header@: minimal width, at most @99 NNNN@. A negative
count and a count above 65,535 fail (the latter in 'pbe2').
-}
pencodeFieldArrayHeader :: Term s (PInteger :--> PByteString)
pencodeFieldArrayHeader = phoistAcyclic $ plam $ \count ->
  pguard (0 #<= count) $
    pif
      (count #<= 23)
      (pconsByte # (128 + count) # pconstant "")
      (pif (count #<= 255) (pconsByte # 0x98 # (pconsByte # count # pconstant "")) (pconstant "\x99" <> pbe2 # count))

{- | @encode_field_preimage@ of items given as a list of @B@ data: the header
of their number, then each under @encode_definite_bytes@. More than 65,535
items fail, as does an element that is not bytes.
-}
pencodeFieldPreimage :: Term s (PBuiltinList PData :--> PByteString)
pencodeFieldPreimage = phoistAcyclic $ plam $ \items -> pencodeFieldArrayHeader # (plength # items) <> encoded # items
  where
    encoded = pfix $ \self -> plam $ \items ->
      pcaseList items (pconstant "") $ \item rest ->
        plet (pasByteStr # item) $ \bytes -> pbytesHead # (plengthBS # bytes) <> bytes <> self # rest

-- | @field_stride@: §5.3's stride, 0 for a variable-width field. An index outside 0 to 8 fails.
pfieldStride :: Term s PInteger -> Term s PInteger
pfieldStride fieldIndex = pcaseInt fieldIndex (pconstant <$> fieldStrides)

-- The door by a flag ------------------------------------------------------------

{- | @authenticated_field_view_with_commitment_by@ (with @whole_view_by@): the
walked door when @resumable@ is false and the resumable one when it is true,
through one door.

The resumable door is opened either way. For a variable-width field under
tier 1 or 2 opened not resumable, the envelope is then walked to its end,
which must be the total, and the count is no longer provisional: that is
@whole_view@'s check, and the resumable door's @header_len + count <= total@
follows from it, every item taking at least a byte. Tier 3 and the
fixed-stride fields open the same under both.
-}
pfieldViewBy ::
  Half ->
  Term s PBool ->
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PByteString -> FieldView s -> Term s r) ->
  Term s r
pfieldViewBy half resumable verified ws fieldIndex carriageTerm refs policy k =
  plet carriageTerm $ \carriage ->
    pfieldView half Resumable verified ws fieldIndex carriage refs policy $ \expected view ->
      plet (view.fvProvisional #&& (resumable #|| pconstr carriage (\tier _ -> tier #== 2))) $ \provisional ->
        pguard (provisional #|| pinvert view.fvProvisional #|| pitemsEndIn view # view.fvHeaderLen # view.fvDeclared #== view.fvTotal) $
          k expected view {fvProvisional = provisional}

{- | @walk_to_end@ through a view's readers: the offset after @n@ items from
an offset (none for @n <= 0@).
-}
-- Twin of `Views.pskipItems` (private there): fold into it.
pitemsEndIn :: FieldView s -> Term s (PInteger :--> PInteger :--> PInteger)
pitemsEndIn view = pfix $ \self -> plam $ \offset n ->
  pif (n #<= 0) offset (pfieldItemHeaderAt view offset $ \payload len -> self # (payload + len) # (n - 1))

-- Materialising doors -----------------------------------------------------------

{- | Where a materialising door takes the commitment from.

'Compact' is @field_door_prologue@: the commitment at the index in the
verified compact view, a witness-set field only once the witness set hashes
to the view's @witness_set_hash@. The witness set is the Aiken record as
@Data@, read only for an index from 6, as Aiken encodes it only then; with
none, the door serves fields 0 to 5 only, which is the Aiken door handed
@unread_witness_set@ (its empty hashes fail the encoder).

'Commitment' is a tx-id and a commitment the caller already extracted from a
compact structure bound to its proof source.
-}
data Source s
  = Compact (Verified s) (Maybe (Term s PData))
  | Commitment (Term s PByteString) (Term s PByteString)

{- | What a materialising door settles about the §5.1 envelope:
@whole_view@ (the walk to the exact end), @resumable_whole_view@ (the count of
a variable-width field left provisional) or @fixed_whole_view@ (a fixed-stride
field only).
-}
data Envelope = EnvelopeWalked | EnvelopeProvisional | EnvelopeFixed

{- | A @NativeTxWitnessSetCompact@ given as @Data@: its three hashes, each
read where it is used, and @encode_native_tx_witness_set_compact@ of them,
which fails unless each is 32 bytes. The encoding is a term to evaluate once,
where Aiken encodes.
-}
pwitnessSetData :: Term s PData -> (NativeTxWitnessSetCompact s -> Term s PByteString -> Term s r) -> Term s r
pwitnessSetData witnessSet k =
  plet (pconstrFields witnessSet) $ \fields ->
    let hash n = pasByteStr # pat n fields
        whole n = plet (hash n) $ \h -> pguard (plengthBS # h #== 32) (pconstant "\x58\x20" <> h)
     in k (NativeTxWitnessSetCompact (hash 0) (hash 1) (hash 2)) (pconstant "\x83" <> whole 0 <> whole 1 <> whole 2)

-- | The tx-id and the expected commitment of a source at an index, for a door that serves the indices @served@ accepts.
psourceCommitment :: (Integer -> Bool) -> Source s -> Term s PInteger -> (Term s PByteString -> Term s PByteString -> Term s r) -> Term s r
psourceCommitment served source fieldIndex k = case source of
  Commitment txId expected -> k txId expected
  Compact verified Nothing ->
    pcommitmentFor (\i -> served i && i < 6) verified.verifiedCompact (error "a body door reads no witness set") perror fieldIndex (k verified.verifiedTxId)
  Compact verified (Just witnessSet) ->
    pwitnessSetData witnessSet $ \fields encoding ->
      pcommitmentFor served verified.verifiedCompact fields encoding fieldIndex (k verified.verifiedTxId)

{- | @materialised_field_preimage@: the bytes a carriage names, tier 3's
chunks joined after @certified_chunks@' checks, before any check of the bytes
themselves.
-}
-- Twin of `FieldAccess.pmaterialisedPreimage` (private there): fold into it.
pcarried :: Term s PByteString -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PData -> Term s (PBuiltinList PData) -> Term s PByteString
pcarried policy txId fieldIndex expected carriage refs =
  pconstr carriage $ \tier fields ->
    pcaseInt
      tier
      [ pasByteStr # pnonEmpty fields const
      , prawCarriageBytes refs (pasInt # pnonEmpty fields const)
      , pnonEmpty fields $ \certIndex afterCertIndex ->
          pcertifiedTotal policy txId fieldIndex expected refs (pasInt # certIndex) $ \total digests ->
            pchunkWalk (pasByteStr #) (\chunk k -> k (plengthBS # chunk)) (\_ _ rest -> rest) (<>) id
              # refs
              # total
              # (pasList # pnonEmpty afterCertIndex const)
              # (pasList # digests)
      ]

{- | The preimage of a field, materialised and held to the §4 commitment and
to nothing else: no aggregate bound on tiers 1 and 2, no header, no stride.

For a 'Compact' source this is @authenticated_committed_preimage@: the index
must be one of the nine and the witness set bound for a witness-set field. It
binds the bytes to the commitment at that index of the verified compact view;
the caller must already hold the view to its thread's transaction.

For a 'Commitment' source it is
@authenticated_materialised_field_preimage_by_commitment@: the index is not
checked at all (only a certificate of tier 3 is compared with it), and the
caller must have taken the commitment from that field of a bound structure.

The term fails when a check does: bind it where Aiken calls the function.
-}
pmaterialisedFieldPreimage ::
  Source s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Term s PByteString
pmaterialisedFieldPreimage source fieldIndexTerm carriage refsTerm policy =
  plet fieldIndexTerm $ \fieldIndex ->
    plet refsTerm $ \refs ->
      psourceCommitment (const True) source fieldIndex $ \txId expectedTerm ->
        plet expectedTerm $ \expected ->
          plet (pcarried policy txId fieldIndex expected carriage refs) $ \preimage ->
            pguard (pblake2b_256 # preimage #== expected) preimage

{- | A field opened as whole bytes under every tier, with the commitment it
was held to. The carriage's bytes (tier 3's chunks joined, no digest
compared) must hash to the commitment and lie within the aggregate bound, the
§5.1 header must decode, and the count must agree with the length: by
arithmetic for a fixed stride; for a variable-width field by the walk to the
exact end ('EnvelopeWalked') or as @header_len + count <= total@ with the
count left provisional ('EnvelopeProvisional'). 'EnvelopeFixed' refuses a
variable-width field before it reads the carriage.

It binds the view to the commitment at the index of a 'Compact' source, or to
the caller's own for a 'Commitment' source, whose index must still be one of
the nine. Every part of the view is bound before the continuation.
-}
pmaterialisedFieldView ::
  Envelope ->
  Source s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PByteString -> FieldView s -> Term s r) ->
  Term s r
pmaterialisedFieldView envelope source fieldIndexTerm carriage refsTerm policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet refsTerm $ \refs ->
      psourceCommitment served source fieldIndex $ \txId expectedTerm ->
        plet expectedTerm $ \expected ->
          plet (pcaseInt fieldIndex [if served i then pconstant stride else perror | (i, stride) <- zip [0 ..] fieldStrides]) $ \stride ->
            -- From here the checks repeat `Views.pwholeView` (private there): fold into it.
            plet (pcarried policy txId fieldIndex expected carriage refs) $ \bytes ->
              pguard (pblake2b_256 # bytes #== expected) $
                plet (plengthBS # bytes) $ \total ->
                  pguard (total #<= pconstant maxTransactionAggregateFieldBytes) $
                    pdecodeArrayHeader bytes $ \headerLen countTerm ->
                      plet countTerm $ \count ->
                        pguard
                          ( pif
                              (0 #< stride)
                              (headerLen + stride * count #== total)
                              ( case envelope of
                                  EnvelopeProvisional -> headerLen + count #<= total
                                  -- 'EnvelopeFixed' has failed in the stride's case by here.
                                  _ -> pitemsEnd # bytes # headerLen # count #== total
                              )
                          )
                          $ plet (pwholeReadRange # bytes # total)
                          $ \readRange ->
                            plet (punsafeCoerce (pindexBS # bytes)) $ \byteAt ->
                              k expected $
                                FieldView
                                  { fvStride = stride
                                  , fvDeclared = count
                                  , fvHeaderLen = headerLen
                                  , fvTotal = total
                                  , fvProvisional = case envelope of EnvelopeProvisional -> stride #== 0; _ -> pconstant False
                                  , fvRead = readRange
                                  , fvByteAt = byteAt
                                  }
  where
    served i = case envelope of
      EnvelopeFixed -> fieldStrides !! fromInteger i > 0
      _ -> True

{- | @walked_field_view@: a view whose count is provisional is walked from its
header to its end, which must be its total, and its count is then
authenticated; any other view is given back as it is.

For a view of a materialising door only. Given a chunked (tier 3) view of a
variable-width field, which `Views.pfieldView`, @popenedFieldView@,
@popenedCertifiedField@ and @popenedFieldGrammarCertification@ can all
return, this walks it through its chunk-checking reader and settles it,
where Aiken gives it back with its count still provisional and fails later.
No caller passes one: Aiken's only callers
(@validation-machine-field-door-v1.ak:307@ and @:580-616@) hold views of the
by-commitment materialised door and of the fixed door.
-}
pwalkedFieldView :: FieldView s -> (FieldView s -> Term s r) -> Term s r
pwalkedFieldView view k =
  pguard (pinvert view.fvProvisional #|| pitemsEndIn view # view.fvHeaderLen # view.fvDeclared #== view.fvTotal) $
    k view {fvProvisional = pconstant False}

-- Fixed-stride readers ----------------------------------------------------------

{- | @fixed_stride_item_batch@: @count@ adjacent payloads of a fixed-stride
field from one read, as a list of @B@ data in order. The stride must wrap 24
to 255 bytes (every §5.3 stride does; Aiken's head decode refuses any other
at the first item), the batch must hold at least one item and lie within the
declared count, and every item's wrapper must be exactly @58@ and
@stride - 2@. The whole list is built, and every wrapper checked, before it
is returned.
-}
pfixedStrideItemBatch :: FieldView s -> Term s PInteger -> Term s PInteger -> Term s (PBuiltinList PData)
pfixedStrideItemBatch view startTerm countTerm =
  plet startTerm $ \start ->
    plet countTerm $ \count ->
      plet (view.fvStride - pconstant fixedItemWrapperBytes) $ \len ->
        pguard (23 #< len #&& 0 #<= start #&& 0 #< count #&& start + count #<= view.fvDeclared) $
          plet (view.fvRead # (view.fvHeaderLen + view.fvStride * start) # (view.fvStride * count)) $ \encoded ->
            plet (pconsByte # 88 # (pconsByte # len # pconstant "")) $ \wrapper ->
              ( pfix $ \self -> plam $ \offset left ->
                  pif (left #== 0) (pcon PNil) $
                    pguard (psliceBS # offset # 2 # encoded #== wrapper) $
                      pcons
                        # pforgetData (pdata (psliceBS # (offset + 2) # len # encoded))
                        # (self # (offset + view.fvStride) # (left - 1))
              )
                # 0
                # count

{- | @field_fixed_encoded_item_at@: an item of a fixed-stride field with its
wrapper, exactly as committed and unparsed. The count must be authenticated
and the index within it.
-}
pfieldFixedEncodedItemAt :: FieldView s -> Term s PInteger -> Term s PByteString
pfieldFixedEncodedItemAt view indexTerm =
  plet indexTerm $ \index ->
    pguard (0 #< view.fvStride #&& 0 #<= index #&& index #< pfieldItemCount view) $
      view.fvRead # (view.fvHeaderLen + view.fvStride * index) # view.fvStride
