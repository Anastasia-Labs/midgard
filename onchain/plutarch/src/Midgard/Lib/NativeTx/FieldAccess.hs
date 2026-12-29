{- | The parts of @onchain/aiken/lib/midgard/native-tx-field-access-v1.ak@
(@native_tx_field_access_v1@) that the two certificates reach, and the pieces
the door of "Midgard.Lib.NativeTx.FieldAccess.Views" shares with them: the
tier-3 constants, the certificate's asset name and datum layout, the
positional field-commitment table and the strides, the flat field
commitment, the raw carriage read, the §5.1 array header and item head, the
certificate read and the walk over its chunks.

@expected_chunk_count@ and @chunk_lengths_match@ are folded into that walk
('pchunkWalk').

The materialised resumable door
(@authenticated_materialised_resumable_field_view_with_commitment@ with
@field_door_prologue@, @certified_chunks@ and @resumable_whole_view@) is
reached only by the grammar certification, which refuses a view that needs no
certification (@provisional_field_item_count_for_certification@,
@field_count_requires_certification@). A fixed-stride field (0, 1, 3, 4, 7)
always opens as @Whole@ and is refused there, so that door refuses those
indices at once and serves only the variable-width fields 2, 5, 6 and 8.
-}
module Midgard.Lib.NativeTx.FieldAccess (
  chunkBytesK,
  maxTransactionAggregateFieldBytes,
  fieldPreimageCertificateAssetName,
  FieldPreimageCertificateV1 (..),
  pfieldPreimageCertificateV1,
  pfieldCommitmentAt,
  pfieldCommitment,
  prawCarriageBytes,

  -- * Shared with the door
  fieldCommitments,
  fieldStrides,
  pcommitmentFor,
  pdecodeArrayHeader,
  pitemsEnd,
  pcertifiedTotal,
  pchunkWalk,
  pmaterialisedPreimage,

  -- * The materialised resumable door
  ProvisionalView (..),
  popenMaterialisedResumableField,

  -- * Shared certificate helpers
  pretireCertificate,
  pheldByToken,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Context (pindexFrom0, pinlineDatum, pinput, poutput, pquantityIn, ptokensPresent)
import Midgard.Lib.Data (pat, pats, pcaseInt, pcaseList, pconstr, pconstrFields, pfieldsN, pguard, pnoMore, pnonEmpty, punpair, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), NativeTxWitnessSetCompact (..), TxCompactView (..), pdecodeNativeTxWitnessSetCompact)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

-- | @chunk_bytes_k@: the §8.3 tier-2 bound and the tier-3 chunk size.
chunkBytesK :: Integer
chunkBytesK = 15_148

-- | @max_transaction_aggregate_field_bytes@ (§5.4).
maxTransactionAggregateFieldBytes :: Integer
maxTransactionAggregateFieldBytes = 32_768

-- | @field_preimage_certificate_asset_name@: one name for every certificate.
fieldPreimageCertificateAssetName :: ByteString
fieldPreimageCertificateAssetName = "MIDGARD_FIELD_PREIMAGE_CERT"

-- | The six fields of a @FieldPreimageCertificateV1@, as @Data@, in order.
data FieldPreimageCertificateV1 s = FieldPreimageCertificateV1
  { certOwner :: Term s PData
  , certTxId :: Term s PData
  , certFieldIndex :: Term s PData
  , certFieldHash :: Term s PData
  , certTotalLength :: Term s PData
  , certChunkDigests :: Term s PData
  }

{- | The certificate's fields read by position from a constructor's field list,
and what follows the sixth. Nothing about their kinds is checked here.
-}
pfieldPreimageCertificateV1 ::
  Term s (PBuiltinList PData) ->
  (FieldPreimageCertificateV1 s -> Term s (PBuiltinList PData) -> Term s r) ->
  Term s r
pfieldPreimageCertificateV1 fields k =
  pfieldsN 6 fields $ \case
    [owner, txId, fieldIndex, fieldHash, totalLength, chunkDigests] ->
      k (FieldPreimageCertificateV1 owner txId fieldIndex fieldHash totalLength chunkDigests)
    _ -> error "pfieldsN 6 binds six fields"

{- | §2.5's commitments in wire order. Wire positions 6 and 7 are the script
and the address witnesses, the reverse of the record's order. A witness
field is read only when its element is used.
-}
fieldCommitments :: NativeTxBodyCompact s -> NativeTxWitnessSetCompact s -> [Term s PByteString]
fieldCommitments body witnessSet =
  [ body.spendInputsHash
  , body.referenceInputsHash
  , body.outputsHash
  , body.requiredObserversHash
  , body.requiredSignersHash
  , body.mintHash
  , witnessSet.scriptTxWitsHash
  , witnessSet.addrTxWitsHash
  , witnessSet.redeemerTxWitsHash
  ]

-- | §5.3's stride of each field in wire order; 0 for a variable-width field.
fieldStrides :: [Integer]
fieldStrides = [40, 40, 0, 30, 30, 0, 0, 103, 0]

-- | @field_commitment_at@ (§2.5's positional table). An index outside 0..8 fails.
pfieldCommitmentAt :: NativeTxBodyCompact s -> NativeTxWitnessSetCompact s -> Term s PInteger -> Term s PByteString
pfieldCommitmentAt body witnessSet fieldIndex = pcaseInt fieldIndex (fieldCommitments body witnessSet)

{- | @field_door_prologue@'s commitment for a door that serves the fields
@served@ says yes to: for a witness-set field the witness set's bytes must
hash to the compact view's @witness_set_hash@, then the commitment at the
index is bound. An index the door does not serve, or outside 0..8, fails in
the commitment's case (a negative index passes the hash test).
-}
pcommitmentFor ::
  (Integer -> Bool) ->
  TxCompactView s ->
  NativeTxWitnessSetCompact s ->
  Term s PByteString ->
  Term s PInteger ->
  (Term s PByteString -> Term s r) ->
  Term s r
pcommitmentFor served view witnessSet witnessBytes fieldIndex =
  pguard (fieldIndex #< 6 #|| pblake2b_256 # witnessBytes #== view.witnessSetHash)
    . plet (pcaseInt fieldIndex [if served i then c else perror | (i, c) <- zip [0 ..] (fieldCommitments view.body witnessSet)])

-- | @field_commitment@ (§4): plain @blake2b_256@ of the enveloped preimage.
pfieldCommitment :: Term s PByteString -> Term s PByteString
pfieldCommitment preimage = pblake2b_256 # preimage

{- | @raw_carriage_bytes@: the inline datum's bytes of the reference input at an
index. A negative index, an index past the end, a datum that is not inline and
an inline datum that is not bytes each fail the script.
-}
prawCarriageBytes :: Term s (PBuiltinList PData) -> Term s PInteger -> Term s PByteString
prawCarriageBytes referenceInputs index = pinlineDatumAt referenceInputs index (pasByteStr #)

-- | The inline datum of the reference input at an index, as the function reads it.
pinlineDatumAt :: Term s (PBuiltinList PData) -> Term s PInteger -> (Term s PData -> Term s a) -> Term s a
pinlineDatumAt referenceInputs index read =
  pinput (pindexFrom0 index referenceInputs) $ \_ output ->
    poutput output $ \_ _ datum _ -> read (pinlineDatum datum)

-- §5.1 heads ----------------------------------------------------------------------

{- | @decode_field_array_header@: the header's width, and its count as a term
the caller binds. Minimal width only, at most @99 NNNN@; anything else fails.
-}
pdecodeArrayHeader :: Term s PByteString -> (Term s PInteger -> Term s PInteger -> Term s r) -> Term s r
pdecodeArrayHeader bytes k =
  plet (pbyteAt bytes 0) $ \tag ->
    plet (pif (tag #< 152) (pguard (127 #< tag) 1) (pif (tag #== 152) 2 (pguard (tag #== 153) 3))) $ \headerLen ->
      k headerLen $
        pcaseInt
          (headerLen - 1)
          [ tag - 128
          , plet (pbyteAt bytes 1) $ \count -> pguard (23 #< count) count
          , plet (pbyteAt bytes 1 * 256 + pbyteAt bytes 2) $ \count -> pguard (255 #< count) count
          ]

{- | @field_item_header_at@ on a whole view, as the offset after the item:
@payload_offset + length@. Minimal width; any other head, and a head that
runs past the bytes, fails.
-}
pitemEnd :: Term s PByteString -> Term s PInteger -> Term s PInteger
pitemEnd bytes offset =
  plet (pbyteAt bytes offset) $ \tag ->
    pif
      (tag #< 88)
      (pguard (63 #< tag) (offset + tag - 63))
      ( pif
          (tag #== 88)
          (plet (pbyteAt bytes (offset + 1)) $ \len -> pguard (23 #< len) (offset + 2 + len))
          ( pguard (tag #== 89) $
              plet (pbyteAt bytes (offset + 1) * 256 + pbyteAt bytes (offset + 2)) $ \len ->
                pguard (255 #< len) (offset + 3 + len)
          )
      )

-- | @walk_to_end@: the offset after @n@ items from an offset (none for @n <= 0@).
pitemsEnd :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pitemsEnd = phoistAcyclic $ plam $ \bytes ->
  pfix $ \self -> plam $ \offset n ->
    pif (n #<= 0) offset (self # pitemEnd bytes offset # (n - 1))

-- Tier 3 ----------------------------------------------------------------------------

{- | The certificate of tier 3 at a reference-input index: it holds the
policy's token, and its datum names this transaction, field and commitment
and a total above @K@. Gives the total and the digests. The aggregate bound
@<= 32,768@ is enforced by the valid-field doors ('pcertifiedView',
'popenMaterialisedResumableField', 'pmaterialisedFieldView'), not here, so
fault-proof doors ('pmaterialisedFieldPreimage') can open oversized (> 32,768 B)
committed field preimages. The datum is read by position, where Aiken casts it
whole: the token (§8.6), whose policy wrote the datum and checked it at mint, is
what authenticates it. The owner is not read.

Takes the certificate policy, the tx-id, the field index, the expected
commitment, the reference inputs and the index.
-}
pcertifiedTotal ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s (PBuiltinList PData) ->
  Term s PInteger ->
  (Term s PInteger -> Term s PData -> Term s r) ->
  Term s r
pcertifiedTotal policy txId fieldIndex expected refs certIndex k =
  pinput (pindexFrom0 certIndex refs) $ \_ certOutput ->
    poutput certOutput $ \_ value datum _ ->
      -- L3: `pquantityIn` walks the value after its Ada entry.
      pguard (pquantityIn # policy # pconstant fieldPreimageCertificateAssetName # value #== 1) $
        -- Owner, tx-id, field index, field hash, total, digests.
        pats [1, 2, 3, 4, 5] (pconstrFields (pinlineDatum datum)) $ \case
          [certTxId, certFieldIndex, certFieldHash, certTotal, certDigests] ->
            pguard (pasByteStr # certTxId #== txId #&& pasInt # certFieldIndex #== fieldIndex #&& pasByteStr # certFieldHash #== expected) $
              plet (pasInt # certTotal) $ \total ->
                -- §8.4: tier 3 is the `total_length > K` case.
                pguard (pconstant chunkBytesK #< total) $
                  k total certDigests
          _ -> perror

{- | The walk over the chunks the indices name, with @certified_chunks@' count
and length checks: one index and one digest per chunk, every chunk but the
last exactly @K@ bytes and the last the remaining @(0, K]@, and both lists
ending there. Called with a total above @K@, the walk takes a full chunk while
more than @K@ bytes remain and ends at the first chunk that can hold the rest,
so that is @chunk_count == expected_chunk_count(total_length)@,
@list.length(indices) == chunk_count@ and @chunk_lengths_match@.

A chunk is the inline datum of its reference input as @read@ makes it, and
@sized@ gives its length in bytes; @check@ runs on it and its digest before it
is @join@ed to the rest, and @final@ makes the last chunk the whole.
-}
pchunkWalk ::
  (forall s'. Term s' PData -> Term s' c) ->
  (forall s' r. Term s' c -> (Term s' PInteger -> Term s' r) -> Term s' r) ->
  (forall s'. Term s' c -> Term s' PData -> Term s' b -> Term s' b) ->
  (forall s'. Term s' c -> Term s' b -> Term s' b) ->
  (forall s'. Term s' c -> Term s' b) ->
  Term s (PBuiltinList PData :--> PInteger :--> PBuiltinList PData :--> PBuiltinList PData :--> b)
pchunkWalk read sized check join final = phoistAcyclic $ plam $ \refs ->
  pfix $ \self -> plam $ \remaining indices digests ->
    pnonEmpty indices $ \index moreIndices ->
      pnonEmpty digests $ \digest moreDigests ->
        plet (pinlineDatumAt refs (pasInt # index) read) $ \chunk ->
          sized chunk $ \size ->
            pif
              (pconstant chunkBytesK #< remaining)
              ( pguard (size #== pconstant chunkBytesK) $
                  check chunk digest $
                    join chunk (self # (remaining - pconstant chunkBytesK) # moreIndices # moreDigests)
              )
              ( pguard (size #== remaining) $
                  check chunk digest $
                    pnoMore moreIndices (pnoMore moreDigests (final chunk))
              )

-- The materialised resumable door -----------------------------------------------

{- | A @ProvisionalWhole@ view: the hash-checked preimage, its length, the
header's declared count (provisional) and the header's width.
-}
data ProvisionalView s = ProvisionalView
  { viewBytes :: Term s PByteString
  , viewTotal :: Term s PInteger
  , viewDeclared :: Term s PInteger
  , viewHeaderLen :: Term s PInteger
  }

{- | @authenticated_materialised_resumable_field_view_with_commitment@ for a
variable-width field: the expected commitment (§2.5's position; fields 6 and
8 only once the witness set hashes to the compact structure's
@witness_set_hash@), the preimage the carriage names, its §4 hash, the
aggregate bound, the header, and @header_len + count <= total_length@.

Takes the field-preimage certificate policy, the verified compact view, its
tx-id, the witness-set bytes, the field index, the carriage and the reference
inputs.
-}
popenMaterialisedResumableField ::
  Term s PByteString ->
  TxCompactView s ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  (Term s PByteString -> ProvisionalView s -> Term s r) ->
  Term s r
popenMaterialisedResumableField fpPolicy view txId witnessTerm fieldIndexTerm carriage refs k =
  plet witnessTerm $ \witness ->
    plet fieldIndexTerm $ \fieldIndex ->
      -- Decoded for every field index, as the compiled Aiken script does.
      -- `encode(decode(w)) == w` for the strict decoder, so the hash of the
      -- re-encoding is the hash of the bytes.
      pdecodeNativeTxWitnessSetCompact witness $ \ws ->
        pcommitmentFor (`elem` [2, 5, 6, 8]) view ws witness fieldIndex $ \expected ->
          plet (pmaterialisedPreimage fpPolicy txId fieldIndex expected carriage refs) $ \preimage ->
            pguard (pblake2b_256 # preimage #== expected) $
              plet (plengthBS # preimage) $ \total ->
                pguard (total #<= pconstant maxTransactionAggregateFieldBytes) $
                  pdecodeArrayHeader preimage $ \headerLen count ->
                    plet count $ \declared ->
                      pguard (headerLen + declared #<= total) $
                        k expected (ProvisionalView preimage total declared headerLen)

{- | @materialised_field_preimage@: @Inline@ (0) carries the bytes, @RawUtxo@
(1) names a reference input, @Certified@ (2) names the certificate and the
chunks, concatenated after @certified_chunks@' checks; the digests are
counted, not compared, since the door checks the concatenation's hash. Each
carriage is read by position (D1).
-}
pmaterialisedPreimage ::
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PData ->
  Term s (PBuiltinList PData) ->
  Term s PByteString
pmaterialisedPreimage fpPolicy txId fieldIndex expected carriage refs =
  pconstr carriage $ \tag fields ->
    pcaseInt
      tag
      [ pasByteStr # pnonEmpty fields const
      , prawCarriageBytes refs (pasInt # pnonEmpty fields const)
      , pnonEmpty fields $ \certIndex afterCertIndex ->
          pcertifiedTotal fpPolicy txId fieldIndex expected refs (pasInt # certIndex) $ \total digests ->
            pchunkWalk (pasByteStr #) (\chunk k -> k (plengthBS # chunk)) (\_ _ rest -> rest) (<>) id
              # refs
              # total
              # (pasList # pnonEmpty afterCertIndex const)
              # (pasList # digests)
      ]

-- Shared certificate helpers -----------------------------------------------------

{- | @Retire@ arm shared by field-grammar and field-preimage certificates:
every quantity of this policy in the mint field is negative. L15: the policy
is in the mint field; L7: it holds at least one name.
-}
pretireCertificate :: Term s PByteString -> Term s (PBuiltinList PData) -> Term s PUnit
pretireCertificate own tx = pallBurned # (ptokensPresent # own # (pasMap # pat 4 tx))

pallBurned :: Term s (PBuiltinList (PBuiltinPair PData PData) :--> PUnit)
pallBurned = phoistAcyclic $ pfix $ \self -> plam $ \tokens ->
  pcaseList tokens (pconstant ()) $ \entry rest ->
    punpair entry $ \_ quantity -> pguard (pasInt # quantity #< 0) (self # rest)

-- | Whether some output holds a nonzero quantity of the certificate token.
pheldByToken :: ByteString -> Term s (PByteString :--> PBuiltinList PData :--> PBool)
pheldByToken name = phoistAcyclic $ plam $ \own ->
  pfix $ \self -> plam $ \outputs ->
    pcaseList outputs (pconstant False) $ \output rest ->
      pif (pquantityIn # own # pconstant name # pat 1 (pconstrFields output) #== 0) (self # rest) (pconstant True)
