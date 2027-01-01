{- | The field-access door of
@onchain/aiken/lib/midgard/native-tx-field-access-v1.ak@
(@native_tx_field_access_v1@) and the view accessors the fraud-proof steps
read: @authenticated_field_view@ with its commitment, the resumable door and
its body-only and witness-only halves, @field_item_at@, @field_item_count@,
@field_item_extent@ and the readers the walk uses.

A @FieldViewV1@ is the record 'FieldView' of its parts, each bound once
where the door built it. The carriage tier is not kept: what differs between
@Whole@, @ProvisionalWhole@ and @Chunked@ is the reader ('fvRead', 'fvByteAt')
and whether the count is provisional. Every accessor of the Aiken module reads
these parts alone:

* @declared_item_count@ is 'fvDeclared';
* @field_count_requires_certification@ is 'fvProvisional': true for
  @ProvisionalWhole@ and for a variable-width @Chunked@ view;
* @field_total_length@ is 'fvTotal': the preimage's length, or under tier 3
  the certificate's total, which the chunk lengths sum to
  (@chunk_lengths_match@);
* @field_header_len@ is 'fvHeaderLen': the decoded header's width, which is
  @header_len_for_count@ of the count since §5.1 heads are minimal;
* @field_read_range@ is 'fvRead', @bytearray.at@ of a one-byte read is
  'fvByteAt'.

A door takes the source as 'Verified' (the tx-id and the verified compact
view), the witness set as 'WitnessSet', and the carriage and the reference
inputs as @Data@, read by position (D1): the constructor index of the carriage
selects the tier and any index outside 0 to 2 fails.

The certificate datum of tier 3 is read by position, where Aiken casts it
whole: the token of the field-preimage certificate policy, which wrote the
datum and checked it at mint, is what authenticates it.
-}
module Midgard.Lib.NativeTx.FieldAccess.Views (
  -- * Constants
  fieldCount,
  maxFieldItemCount,
  fixedItemWrapperBytes,
  spendInputStride,

  -- * Sources and views
  Verified (..),
  WitnessSet,
  pwitnessSet,
  pwitnessSetData,
  pwitnessSetFromData,
  pwitnessSetFromDataLazy,
  noWitnessSet,
  punreadWitnessSet,
  FieldView (..),
  Half (..),
  Door (..),

  -- * The door
  pfieldView,
  pwholeView,
  pauthenticatedResumableBodyFieldViewWithCommitment,

  -- * Accessors
  pfieldItemCount,
  pprovisionalFieldItemCount,
  pfieldItemExtent,
  pfieldItemAt,
  pfieldItemHeaderAt,

  -- * Readers, for a view built elsewhere
  pwholeReadRange,
  preadChunkedRange,
  pchunkedByteAt,
) where

import Midgard.Lib.Context (pindex)
import Midgard.Lib.Data (pat, pcaseInt, pconstr, pconstrFields, pfieldsN, pguard, pguardNot, pnonEmpty, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxWitnessSetCompact (..), TxCompactView (..), pdecodeNativeTxWitnessSetCompact)
import Midgard.Lib.NativeTx.FieldAccess (
  chunkBytesK,
  fieldCommitments,
  fieldStrides,
  maxTransactionAggregateFieldBytes,
  pcertifiedTotal,
  pchunkWalk,
  pcommitmentFor,
  pdecodeArrayHeader,
  pitemsEnd,
  prawCarriageBytes,
 )
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)

-- Constants ---------------------------------------------------------------------

-- | @field_count@: the nine fields of §2.5.
fieldCount :: Integer
fieldCount = 9

-- | @max_field_item_count@: the @99 NNNN@ cap of §5.1.
maxFieldItemCount :: Integer
maxFieldItemCount = 65_535

-- | @fixed_item_wrapper_bytes@: the @58 LL@ wrapper of a fixed-width item.
fixedItemWrapperBytes :: Integer
fixedItemWrapperBytes = 2

-- | @spend_input_stride@ (fields 0 and 1).
spendInputStride :: Integer
spendInputStride = 40

-- Sources and views -------------------------------------------------------------

{- | @VerifiedTxSourceView@: the tx-id and the compact view it verified. The
version is 1 for every view a verifier returns and nothing here reads it.
-}
data Verified s = Verified
  { verifiedTxId :: Term s PByteString
  , verifiedCompact :: TxCompactView s
  }

{- | A @NativeTxWitnessSetCompact@ with the bytes it was decoded from, built
only by 'pwitnessSet': the decoder is strict, so those bytes are
@encode_native_tx_witness_set_compact@ of the fields, and the door hashes them
(for a witness-set field only) where Aiken re-encodes the fields.
-}
data WitnessSet s = WitnessSet
  { witnessFields :: NativeTxWitnessSetCompact s
  , witnessEncoding :: Term s PByteString
  }

-- | The witness set of the body-only door, which reads none.
noWitnessSet :: WitnessSet s
noWitnessSet = WitnessSet (error "the body door reads no witness set") perror

{- | A 'WitnessSet' whose fields and encoding fail if evaluated, for an
'AnyField' door when only body fields (0..5) are allowed.
-}
punreadWitnessSet :: WitnessSet s
punreadWitnessSet = WitnessSet (NativeTxWitnessSetCompact perror perror perror) perror

-- | @decode_native_tx_witness_set_compact@ of the bytes, kept with them.
pwitnessSet :: Term s PByteString -> (WitnessSet s -> Term s r) -> Term s r
pwitnessSet bytesTerm k =
  plet bytesTerm $ \bytes -> pdecodeNativeTxWitnessSetCompact bytes $ \fields -> k (WitnessSet fields bytes)

{- | Build a 'WitnessSet' directly from the @Data@ of a
@NativeTxWitnessSetCompact@ (three 32-byte hashes): binds each hash once,
checks each is 32 bytes, and encodes them without round-tripping through
'pdecodeNativeTxWitnessSetCompact'.
-}
pwitnessSetFromData :: Term s PData -> (WitnessSet s -> Term s r) -> Term s r
pwitnessSetFromData witnessSet k =
  pfieldsN 3 (pconstrFields witnessSet) $ \case
    [h0D, h1D, h2D] -> \_ ->
      plet (pasByteStr # h0D) $ \h0 ->
        plet (pasByteStr # h1D) $ \h1 ->
          plet (pasByteStr # h2D) $ \h2 ->
            pguard (plengthBS # h0 #== 32 #&& plengthBS # h1 #== 32 #&& plengthBS # h2 #== 32) $
              plet (pconstant "\x83\x58\x20" <> h0 <> pconstant "\x58\x20" <> h1 <> pconstant "\x58\x20" <> h2) $ \encoding ->
                k (WitnessSet (NativeTxWitnessSetCompact h0 h1 h2) encoding)
    _ -> \_ -> perror

{- | A @NativeTxWitnessSetCompact@ given as @Data@: its three hashes, each
read where it is used, and @encode_native_tx_witness_set_compact@ of them,
which fails unless each is 32 bytes. The encoding is deferred until evaluated.
-}
pwitnessSetData :: Term s PData -> (NativeTxWitnessSetCompact s -> Term s PByteString -> Term s r) -> Term s r
pwitnessSetData witnessSet k =
  plet (pconstrFields witnessSet) $ \fields ->
    let hash n = pasByteStr # pat n fields
        encoding =
          pfieldsN 3 fields $ \case
            [h0D, h1D, h2D] -> \_ ->
              plet (pasByteStr # h0D) $ \h0 ->
                plet (pasByteStr # h1D) $ \h1 ->
                  plet (pasByteStr # h2D) $ \h2 ->
                    pguard (plengthBS # h0 #== 32 #&& plengthBS # h1 #== 32 #&& plengthBS # h2 #== 32) $
                      pconstant "\x83\x58\x20" <> h0 <> pconstant "\x58\x20" <> h1 <> pconstant "\x58\x20" <> h2
            _ -> \_ -> perror
     in k (NativeTxWitnessSetCompact (hash 0) (hash 1) (hash 2)) encoding

{- | Like 'pwitnessSetFromData', but defers unpacking, 32-byte checks, and
encoding until a witness-set field is actually opened, so an 'AnyField' door
ignores a placeholder or malformed witness set on body fields (0..5).
-}
pwitnessSetFromDataLazy :: Term s PData -> (WitnessSet s -> Term s r) -> Term s r
pwitnessSetFromDataLazy witnessSet k =
  pwitnessSetData witnessSet $ \fields encoding -> k (WitnessSet fields encoding)

-- | A @FieldViewV1@, by its parts (see the module header).
data FieldView s = FieldView
  { fvStride :: Term s PInteger
  , fvDeclared :: Term s PInteger
  , fvHeaderLen :: Term s PInteger
  , fvTotal :: Term s PInteger
  , fvProvisional :: Term s PBool
  , fvRead :: Term s (PInteger :--> PInteger :--> PByteString)
  , fvByteAt :: Term s (PInteger :--> PInteger)
  }

{- | Which fields a door serves and how it finds the commitment:
@field_door_prologue@ (all nine), the body-only door (0 to 5) or the
witness-only door (6 to 8).
-}
data Half = AnyField | BodyField | WitnessField

{- | What a tier-1 or tier-2 variable-width field opens as: @Whole@ after the
full envelope walk (@whole_view@), or @ProvisionalWhole@ with its count left
to the grammar walk (@resumable_whole_view@).
-}
data Door = Walked | Resumable

-- The door ----------------------------------------------------------------------

{- | The door, for the half and the door kind the script uses: the expected
commitment and the view.

* 'AnyField' and 'Walked': @authenticated_field_view_with_commitment@;
* 'AnyField' and 'Resumable': @authenticated_resumable_field_view_with_commitment@;
* 'BodyField' and 'Resumable': @authenticated_resumable_body_field_view_with_commitment@;
* 'WitnessField' and 'Resumable': @authenticated_resumable_witness_field_view_with_commitment@.

The witness set is not read by 'BodyField'.
-}
pfieldView ::
  Half ->
  Door ->
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PByteString -> FieldView s -> Term s r) ->
  Term s r
pfieldView half door verified ws fieldIndexTerm carriage refsTerm policy k =
  plet fieldIndexTerm $ \fieldIndex ->
    plet refsTerm $ \refs ->
      prologue half verified ws fieldIndex $ \expected stride ->
        -- The rest of the script is built once and entered from each tier.
        plet (plam $ \declared headerLen total provisional readRange byteAt -> k expected (FieldView stride declared headerLen total provisional readRange byteAt)) $ \rest ->
          pconstr carriage $ \tier fields ->
            pif
              (tier #== 2)
              ( pnonEmpty fields $ \certIndex afterCert ->
                  pcertifiedView verified.verifiedTxId fieldIndex expected stride refs (pasInt # certIndex) (pasList # pnonEmpty afterCert const) policy rest
              )
              ( pwholeView
                  parrayHeader
                  door
                  (pcaseInt tier [pasByteStr # pnonEmpty fields const, prawCarriageBytes refs (pasInt # pnonEmpty fields const)])
                  expected
                  stride
                  (\view -> rest # view.fvDeclared # view.fvHeaderLen # view.fvTotal # view.fvProvisional # view.fvRead # view.fvByteAt)
              )

-- | @authenticated_resumable_body_field_view_with_commitment@: no witness set.
pauthenticatedResumableBodyFieldViewWithCommitment ::
  Verified s ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  (Term s PByteString -> FieldView s -> Term s r) ->
  Term s r
pauthenticatedResumableBodyFieldViewWithCommitment verified =
  pfieldView BodyField Resumable verified noWitnessSet

{- | The expected commitment and the §5.3 stride. An index outside the half's
range fails in the commitment's case. For a witness-set field the witness set
must hash to the compact view's @witness_set_hash@; 'AnyField' hashes it only
for an index from 6 (a negative index passes that test and fails in the case,
as @expect_field_index@ fails it).
-}
prologue ::
  Half ->
  Verified s ->
  WitnessSet s ->
  Term s PInteger ->
  (Term s PByteString -> Term s PInteger -> Term s r) ->
  Term s r
prologue half verified ws fieldIndex k =
  let commitments = fieldCommitments verified.verifiedCompact.body ws.witnessFields
      strides = pconstant <$> fieldStrides
   in case half of
        AnyField ->
          pcommitmentFor (const True) verified.verifiedCompact ws.witnessFields ws.witnessEncoding fieldIndex $ \expected ->
            plet (pcaseInt fieldIndex strides) (k expected)
        BodyField ->
          plet (pcaseInt fieldIndex (take 6 commitments)) $ \expected ->
            plet (pcaseInt fieldIndex (take 6 strides)) (k expected)
        WitnessField ->
          pguard (pblake2b_256 # ws.witnessEncoding #== verified.verifiedCompact.witnessSetHash) $
            plet (pcaseInt (fieldIndex - 6) (drop 6 commitments)) $ \expected ->
              plet (pcaseInt (fieldIndex - 6) (drop 6 strides)) (k expected)

type Rest s r = Term s (PInteger :--> PInteger :--> PInteger :--> PBool :--> (PInteger :--> PInteger :--> PByteString) :--> (PInteger :--> PInteger) :--> r)

{- | @whole_view@ ('Walked') or @resumable_whole_view@ ('Resumable') for tiers
1 and 2: the hash, the aggregate bound, the header, and the count against the
length: by arithmetic for a fixed stride, by the full walk for a walked
variable-width field, as @header_len + count <= total@ for a resumable one.
-}
pwholeView ::
  (Term s PByteString -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r) ->
  Door ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  (FieldView s -> Term s r) ->
  Term s r
pwholeView header door preimage expected stride k =
  plet preimage $ \bytes ->
    pguard (pblake2b_256 # bytes #== expected) $
      plet (plengthBS # bytes) $ \total ->
        pguard (total #<= pconstant maxTransactionAggregateFieldBytes) $
          header bytes $ \headerLen count ->
            pguard
              ( pif
                  (0 #< stride)
                  (headerLen + stride * count #== total)
                  ( case door of
                      Walked -> pitemsEnd # bytes # headerLen # count #== total
                      Resumable -> headerLen + count #<= total
                  )
              )
              $ k
                FieldView
                  { fvStride = stride
                  , fvDeclared = count
                  , fvHeaderLen = headerLen
                  , fvTotal = total
                  , fvProvisional = case door of Walked -> pconstant False; Resumable -> stride #== 0
                  , fvRead = pwholeReadRange # bytes # total
                  , fvByteAt = punsafeCoerce (pindexBS # bytes)
                  }

{- | @decode_field_array_header@: the header's width and count. Minimal width
only, at most @99 NNNN@; anything else fails.
-}
parrayHeader :: Term s PByteString -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
parrayHeader bytes k = pmatch (parrayHeaderOf # bytes) $ \(PPair headerLen count) -> k headerLen count

parrayHeaderOf :: Term s (PByteString :--> PPair PInteger PInteger)
parrayHeaderOf = phoistAcyclic $ plam $ \bytes -> pdecodeArrayHeader bytes $ \headerLen count -> pcon (PPair headerLen count)

{- | @certified_view@ with @certified_chunks@: the certificate the index names
holds the policy's token, its datum names this transaction, field and
commitment, its total is above @K@ and within the aggregate bound, and the
chunks are the §8.4 split of it. A fixed-stride count comes from the total
(@count_from_total_length@); a variable-width one from the header in chunk 0,
which that read verifies.
-}
pcertifiedView ::
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s PByteString ->
  Rest s r ->
  Term s r
pcertifiedView txId fieldIndex expected stride refs certIndex chunkIndices policy rest =
  pcertifiedTotal policy txId fieldIndex expected refs certIndex $ \total certDigests ->
    pguard (total #<= pconstant maxTransactionAggregateFieldBytes) $
      plet (pcertifiedChunks # refs # total # chunkIndices # (pasList # certDigests)) $ \bytes ->
        plet (pwholeReadRange # bytes # total) $ \readRange ->
          plet (punsafeCoerce (pindexBS # bytes)) $ \byteAt ->
            pif
              (0 #< stride)
              ( -- `count_from_total_length`. Above K no count of 23 or less
                -- fits (that needs fewer than 24 * 103 bytes), and the
                -- aggregate bound keeps a three-byte count below 65,536.
                plet (pdiv # (total - 2) # stride) $ \two ->
                  plet (two #<= 255 #&& 2 + stride * two #== total) $ \isTwo ->
                    rest
                      # pif isTwo two (plet (pdiv # (total - 3) # stride) $ \three -> pguard (255 #< three #&& 3 + stride * three #== total) three)
                      # pif isTwo 2 3
                      # total
                      # pconstant False
                      # readRange
                      # byteAt
              )
              ( -- Above K the total leaves three bytes to read.
                parrayHeader bytes $ \headerLen count ->
                  pguard (headerLen + count #<= total) $
                    rest # count # headerLen # total # pconstant True # readRange # byteAt
              )

{- | The concatenated bytes of the chunks the indices name, after
@certified_chunks@' count, length and digest checks: one index and one digest
per chunk, every chunk but the last exactly @K@ bytes and the last the
remaining @(0, K]@, and each chunk hashed once against its certified digest
before concatenation (at most 3 chunks for totals up to 32,768 bytes).
-}
pcertifiedChunks :: Term s (PBuiltinList PData :--> PInteger :--> PBuiltinList PData :--> PBuiltinList PData :--> PByteString)
pcertifiedChunks =
  pchunkWalk
    (pasByteStr #)
    (\chunk -> plet (plengthBS # chunk))
    (\chunk digest rest -> pguard (pblake2b_256 # chunk #== pasByteStr # digest) rest)
    (<>)
    id

-- Readers -----------------------------------------------------------------------

{- | @slice_exact@ over whole bytes of a known length: the range must lie
inside them.
-}
pwholeReadRange :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger :--> PByteString)
pwholeReadRange = phoistAcyclic $ plam $ \bytes total offset len ->
  pguard (0 #<= offset #&& 0 #<= len #&& offset + len #<= total) (psliceBS # offset # len # bytes)

{- | @read_chunked_range@ over the chunks (as @B@ data) and the certificate's
digests: each chunk a read reaches is hashed against its digest, every time.
-}
preadChunkedRange :: Term s (PBuiltinList PData :--> PBuiltinList PData :--> PInteger :--> PInteger :--> PByteString)
preadChunkedRange = phoistAcyclic $ plam $ \chunks digests ->
  pfix $ \self -> plam $ \offset len ->
    pguard (0 #<= offset #&& 0 #<= len) $
      pif (len #== 0) (pconstant "") $
        plet (pquot # offset # pconstant chunkBytesK) $ \chunkIndex ->
          plet (offset - chunkIndex * pconstant chunkBytesK) $ \within ->
            plet (pasByteStr # (pindex # chunkIndex # chunks)) $ \chunk ->
              pguard (pblake2b_256 # chunk #== pasByteStr # (pindex # chunkIndex # digests)) $
                plet (plengthBS # chunk - within) $ \available ->
                  pguard (0 #< available) $
                    pif
                      (len #<= available)
                      (psliceBS # within # len # chunk)
                      (psliceBS # within # available # chunk <> self # (offset + available) # (len - available))

-- | The byte at an offset, by a one-byte read.
pchunkedByteAt :: Term s ((PInteger :--> PInteger :--> PByteString) :--> PInteger :--> PInteger)
pchunkedByteAt = phoistAcyclic $ plam $ \readRange offset -> pbyteAt (readRange # offset # 1) 0

-- Accessors ---------------------------------------------------------------------

-- | @field_item_count@: the count, failing for a view whose count is provisional.
pfieldItemCount :: FieldView s -> Term s PInteger
pfieldItemCount view = pguardNot view.fvProvisional view.fvDeclared

-- | @provisional_field_item_count_for_certification@: the count of a provisional view only.
pprovisionalFieldItemCount :: FieldView s -> Term s PInteger
pprovisionalFieldItemCount view = pguard view.fvProvisional view.fvDeclared

{- | @field_item_header_at@: the payload offset and length of the §5.1 item
head at an offset. Minimal width; any other head fails.
-}
pfieldItemHeaderAt :: FieldView s -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pfieldItemHeaderAt view offset k = pmatch (pitemHeaderOf # view.fvByteAt # view.fvRead # offset) $ \(PPair payload len) -> k payload len

pitemHeaderOf :: Term s ((PInteger :--> PInteger) :--> (PInteger :--> PInteger :--> PByteString) :--> PInteger :--> PPair PInteger PInteger)
pitemHeaderOf = phoistAcyclic $ plam $ \byteAt readRange offset ->
  plet (byteAt # offset) $ \tag ->
    plet (pif (tag #< 88) (pguard (63 #< tag) 1) (pif (tag #== 88) 2 (pguard (tag #== 89) 3))) $ \width ->
      pcon . PPair (offset + width) $
        pcaseInt
          (width - 1)
          [ tag - 64
          , plet (byteAt # (offset + 1)) $ \len -> pguard (23 #< len) len
          , plet (readRange # (offset + 1) # 2) $ \head2 ->
              plet (pbyteAt head2 0 * 256 + pbyteAt head2 1) $ \len -> pguard (255 #< len) len
          ]

{- | @field_item_extent@: the payload offset and length of an item, the index
within the declared count. A fixed-stride item is located by arithmetic and
its wrapper must be exactly @58@ and @stride - 2@ (one two-byte read); a
variable-width one is found by walking the heads from the first item.
-}
pfieldItemExtent :: FieldView s -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pfieldItemExtent view indexTerm k =
  plet indexTerm $ \index ->
    pguard (0 #<= index #&& index #< view.fvDeclared) $
      pif
        (0 #< view.fvStride)
        ( plet (view.fvHeaderLen + view.fvStride * index) $ \itemOffset ->
            plet (view.fvRead # itemOffset # 2) $ \wrapper ->
              plet (view.fvStride - pconstant fixedItemWrapperBytes) $ \len ->
                pguard (pbyteAt wrapper 0 #== 88 #&& pbyteAt wrapper 1 #== len) $
                  k (itemOffset + 2) len
        )
        ( pfieldItemHeaderAt view (pskipItems view # view.fvHeaderLen # index) k
        )

-- | The offset after @n@ items from an offset (@walk_item_extent@'s walk).
pskipItems :: FieldView s -> Term s (PInteger :--> PInteger :--> PInteger)
pskipItems view = pfix $ \self -> plam $ \offset n ->
  pif (n #<= 0) offset (pfieldItemHeaderAt view offset $ \payload len -> self # (payload + len) # (n - 1))

-- | @field_item_at@: the payload of an item, read from the view.
pfieldItemAt :: FieldView s -> Term s PInteger -> Term s PByteString
pfieldItemAt view index = pfieldItemExtent view index $ \offset len -> view.fvRead # offset # len
