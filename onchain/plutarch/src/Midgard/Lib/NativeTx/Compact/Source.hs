{-# LANGUAGE DuplicateRecordFields #-}

{- | The rest of @onchain/aiken/lib/midgard/fraud-proofs/native-tx/compact.ak@
(@fraud_proofs/native_tx/compact@) beside \"Midgard.Lib.NativeTx.Compact\": the
tx-id, the encoders of a compact transaction, its witness set and its field
preimage lengths, the decoders without a tx-id check, the proof-source
verifiers and commitments, the ledger size and the minimum fee.

Records are Haskell records of terms, as in \"Midgard.Lib.NativeTx.Compact\".
An encoder takes one whose fields the caller has (in Aiken every caller
assembles it by hand from values it has read) and makes Aiken's checks when
its bytes are computed. A decoder makes every check before its continuation,
and a field of the record it passes is computed from the bytes where it is
read: a caller that reads one twice binds it.

A source kind is either fixed when the script is built ('ValidationSourceKind',
the functions ending in @Of@) or an integer read at run time, 0 for a normal
source and 1 for a forced one, any other failing
(@validation_source_kind_v1@ applied first, as in 'pverifyTxCompactCborV1').
-}
module Midgard.Lib.NativeTx.Compact.Source (
  NativeTxCompact (..),
  NativeTxFieldPreimageLengthsV1 (..),

  -- * Tx-id
  pnativeTxIdForVersion,
  pnativeTxIdV1,

  -- * Encoders
  pencodeNativeTxBodyCompact,
  pencodeNativeTxCompactV1,
  pencodeNativeTxWitnessSetCompact,
  pencodeNativeTxFieldPreimageLengthsV1,

  -- * Decoders
  pdecodeNativeTxFieldPreimageLengthsV1,
  pdecodeNativeTxCompactV1,
  pdecodeForcedTxCompactV1,
  pdecodeTxCompactViewV1Of,
  pdecodeTxCompactViewV1,

  -- * Proof sources
  pverifyNativeTxProofSourceV1,
  pverifyForcedTxProofSourceV1,
  pverifyTxProofSourceV1Of,
  pverifyTxProofSourceV1,
  pencodeNativeTxProofSourceV1,
  pnativeTxProofCommitmentV1,
  pforcedTxProofCommitmentV1,
  ptxProofCommitmentV1Of,
  ptxProofCommitmentV1,
  pvalidationSourceKindV1,

  -- * Size and fee
  pdefiniteBytesEncodedSize,
  pledgerTxSizeV1,
  pminFeeLovelaceV1,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pcaseInt, pconsByte, pguard, (#&&))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre, pbytesHead)
import Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  NativeTxWitnessSetCompact (..),
  TxCompactView (..),
  ValidationSourceKind (..),
  pcanonicalUintEndFrom,
  pdecodeNativeTxWitnessSetCompact,
  pverifyTxCompactCborV1,
  pverifyTxCompactCborV1Of,
 )
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- | @NativeTxCompact@: a normal source's body, witness-set hash and validity code.
data NativeTxCompact s = NativeTxCompact
  { body :: NativeTxBodyCompact s
  , witnessSetHash :: Term s PByteString
  , validityCode :: Term s PInteger
  }

{- | @NativeTxFieldPreimageLengthsV1@. The bytes hold the script witnesses
before the address witnesses; the record, as Aiken's, the other way round.
-}
data NativeTxFieldPreimageLengthsV1 s = NativeTxFieldPreimageLengthsV1
  { spendInputs :: Term s PInteger
  , referenceInputs :: Term s PInteger
  , outputs :: Term s PInteger
  , requiredObservers :: Term s PInteger
  , requiredSigners :: Term s PInteger
  , mint :: Term s PInteger
  , addressWitnesses :: Term s PInteger
  , scriptWitnesses :: Term s PInteger
  , redeemers :: Term s PInteger
  }

-- Constants ---------------------------------------------------------------------

-- | @native_tx_body_v1_domain@ and @cbor.serialise(1)@.
txIdPrefix :: ByteString
txIdPrefix = "MidgardNativeTxBodyV1\x01"

-- | @native_tx_proof_source_v1_domain@, @cbor.serialise(1)@ and the array head of the source.
nativeProofPrefix :: ByteString
nativeProofPrefix = "MidgardNativeTxProofSourceV1\x01\x83"

-- | The forced domain, @01@ and the array head of the source.
forcedProofPrefix :: ByteString
forcedProofPrefix = "MidgardForcedTxProofSourceV1\x01\x83"

-- | @58 20@, the head of a 32-byte string.
hash32Head :: ByteString
hash32Head = "\x58\x20"

-- Tx-id -------------------------------------------------------------------------

{- | @native_tx_id_for_version(version, body_cbor)@: version 1 only,
@blake2b_256(domain ++ serialise(1) ++ body_cbor)@.
-}
pnativeTxIdForVersion :: Term s PInteger -> Term s PByteString -> Term s PByteString
pnativeTxIdForVersion version bodyCbor = pguard (version #== 1) (pnativeTxIdV1 bodyCbor)

-- | @native_tx_id_for_version(native_tx_version_v1, body_cbor)@.
pnativeTxIdV1 :: Term s PByteString -> Term s PByteString
pnativeTxIdV1 bodyCbor = pblake2b_256 # (pconstant txIdPrefix <> bodyCbor)

-- Encoders ----------------------------------------------------------------------

{- | @encode_native_tx_body_compact@: @8c@, the three input and output hashes,
the fee, the two validity bounds, the five other hashes, the network id. Every
hash must be 32 bytes, the fee at least 0, each bound at least -1, the network
id 0, 1 or 255.
-}
pencodeNativeTxBodyCompact :: NativeTxBodyCompact s -> Term s PByteString
pencodeNativeTxBodyCompact = bodyBytes "\x8c"

{- | The body after a constant prefix. The three consecutive scalars (@fee@,
@validity_interval_start@, @validity_interval_end@) are checked and serialised
together as one @Data@ list whose indefinite wrapper (@9f@ ... @ff@) is
sliced off, matching @cbor.serialise@ for every integer including bignums.
-}
bodyBytes :: ByteString -> NativeTxBodyCompact s -> Term s PByteString
bodyBytes prefix b =
  plet
    ( pserialiseData
        # ( punsafeBuiltin PLC.ListData
              # ( pconsNonNeg
                    # b.fee
                    # (pconsBound # b.validityIntervalStart # (pconsBound # b.validityIntervalEnd # pcon PNil))
                )
          )
    )
    $ \scalars ->
      ((pconstant prefix <> phash32Field # b.spendInputsHash) <> (phash32Field # b.referenceInputsHash <> phash32Field # b.outputsHash))
        <> ( (psliceBS # 1 # (plengthBS # scalars - 2) # scalars <> phash32Field # b.requiredObserversHash)
               <> ((phash32Field # b.requiredSignersHash <> phash32Field # b.mintHash) <> (phash32Field # b.scriptIntegrityHash <> (phash32Field # b.auxiliaryDataHash <> pnetworkId # b.networkId)))
           )

-- | @encode_definite_bytes(expect_h32(bytes))@: @58 20@ before 32 bytes; any other length fails.
phash32Field :: Term s (PByteString :--> PByteString)
phash32Field = phoistAcyclic $ plam $ \bytes ->
  pguard (plengthBS # bytes #== 32) (pconstant hash32Head <> bytes)

-- | Prepend @IData n@ to a list, failing if @n < 0@.
pconsNonNeg :: Term s (PInteger :--> PBuiltinList PData :--> PBuiltinList PData)
pconsNonNeg = phoistAcyclic $ plet pconsBuiltin $ \cons -> plam $ \n xs ->
  pguard (0 #<= n) (cons # (punsafeBuiltin PLC.IData # n) # xs)

-- | Prepend @IData n@ to a list, failing if @n < -1@ (a validity bound).
pconsBound :: Term s (PInteger :--> PBuiltinList PData :--> PBuiltinList PData)
pconsBound = phoistAcyclic $ plet pconsBuiltin $ \cons -> plam $ \n xs ->
  pguard ((-1) #<= n) (cons # (punsafeBuiltin PLC.IData # n) # xs)

-- | @cbor.serialise@ of a network id, 0, 1 or 255; anything else fails (a negative one in @consByteString@).
pnetworkId :: Term s (PInteger :--> PByteString)
pnetworkId = phoistAcyclic $ plam $ \n ->
  pif (n #<= 1) (pconsByte # n # pconstant "") (pguard (n #== 255) (pconstant "\x18\xff"))

{- | @encode_native_tx_compact_v1@: @84 01@, the body
('pencodeNativeTxBodyCompact'), the witness-set hash, which must be 32 bytes,
and the validity code, which must be 0 or 1.
-}
pencodeNativeTxCompactV1 :: NativeTxCompact s -> Term s PByteString
pencodeNativeTxCompactV1 tx =
  bodyBytes "\x84\x01\x8c" tx.body
    <> (phash32Field # tx.witnessSetHash <> plet tx.validityCode (\code -> pguard (code #<= 1) (pconsByte # code # pconstant "")))

-- | @encode_native_tx_witness_set_compact@: @83@ and the three hashes, each of which must be 32 bytes.
pencodeNativeTxWitnessSetCompact :: NativeTxWitnessSetCompact s -> Term s PByteString
pencodeNativeTxWitnessSetCompact w =
  (pconstant "\x83" <> phash32Field # w.addrTxWitsHash)
    <> (phash32Field # w.scriptTxWitsHash <> phash32Field # w.redeemerTxWitsHash)

{- | @encode_native_tx_field_preimage_lengths_v1@: @89@ and @cbor.serialise@
of the nine lengths, the script witnesses before the address witnesses. Each
must be at least 0 ('pconsNonNeg'). All nine are serialised as one @Data@
list, matching @cbor.serialise@ for every integer including bignums.
-}
pencodeNativeTxFieldPreimageLengthsV1 :: NativeTxFieldPreimageLengthsV1 s -> Term s PByteString
pencodeNativeTxFieldPreimageLengthsV1 l =
  plet
    ( pserialiseData
        # ( punsafeBuiltin PLC.ListData
              # foldr
                (\x xs -> pconsNonNeg # x # xs)
                (pcon PNil)
                [ l.spendInputs
                , l.referenceInputs
                , l.outputs
                , l.requiredObservers
                , l.requiredSigners
                , l.mint
                , l.scriptWitnesses
                , l.addressWitnesses
                , l.redeemers
                ]
          )
    )
    $ \raw -> pconsByte # 0x89 # (psliceBS # 1 # (plengthBS # raw - 2) # raw)

-- Decoders ----------------------------------------------------------------------

{- | @decode_native_tx_field_preimage_lengths_v1@: @89@, nine canonical
unsigned integers (@decode_canonical_uint_at@), the end. Decodes all nine in
one pass; the exact-end check makes 'pcanonicalUintAt' sound on truncated
4- and 8-byte arguments.
-}
pdecodeNativeTxFieldPreimageLengthsV1 :: Term s PByteString -> (NativeTxFieldPreimageLengthsV1 s -> Term s r) -> Term s r
pdecodeNativeTxFieldPreimageLengthsV1 lengthsTerm k =
  plet lengthsTerm $ \bytes ->
    pguard (pbyteAt bytes 0 #== 0x89) $ go bytes (9 :: Int) [] 1
  where
    go bytes 0 vals offset =
      pguard (plengthBS # bytes #== offset) $
        case reverse vals of
          [spendInputs, referenceInputs, outputs, requiredObservers, requiredSigners, mint, scriptWitnesses, addressWitnesses, redeemers] ->
            k NativeTxFieldPreimageLengthsV1 {..}
          _ -> error "nine lengths"
    go bytes n vals offset =
      pmatch (pcanonicalUintAt # bytes # offset) $ \(PPair next val) ->
        go bytes (n - 1) (val : vals) next

{- | @(nextOffset, value)@ of a canonical unsigned integer at @offset@.
Sound only when the caller enforces @finalOffset == length bytes@: for 4- and
8-byte widths @sliceByteString@ clamps if truncated, and exact exhaustion then
refuses it.
-}
pcanonicalUintAt :: Term s (PByteString :--> PInteger :--> PPair PInteger PInteger)
pcanonicalUintAt = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif (tag #< 24) (pcon (PPair (offset + 1) tag)) $
      pcaseInt
        (tag - 24)
        [ plet (pbyteAt bytes (offset + 1)) $ \v -> pguard (23 #< v) (pcon (PPair (offset + 2) v))
        , plet (pbigEndian bytes (offset + 1) 2) $ \v -> pguard (255 #< v) (pcon (PPair (offset + 3) v))
        , plet (pbigEndian bytes (offset + 1) 4) $ \v -> pguard (65_535 #< v) (pcon (PPair (offset + 5) v))
        , plet (pbigEndian bytes (offset + 1) 8) $ \v -> pguard (4_294_967_295 #< v) (pcon (PPair (offset + 9) v))
        ]

{- | @decode_native_tx_field_preimage_lengths_v1@ checked for canonicality
only (no values decoded), matching Aiken's @.spend_inputs >= 0@ force in
@verify_*_proof_source_v1@.

Twin of the private @pfieldPreimageLengths@ of \"Midgard.FaultProof.NativeTx\".
-}
pcheckFieldPreimageLengths :: Term s (PByteString :--> PBool)
pcheckFieldPreimageLengths = phoistAcyclic $ plam $ \bytes ->
  pbyteAt bytes 0 #== 0x89 #&& go (9 :: Int) bytes 1
  where
    go 0 bytes offset = plengthBS # bytes #== offset
    go n bytes offset = plet (pcanonicalUintEndFrom # bytes # offset) $ \next -> go (n - 1) bytes next

{- | @decode_native_tx_compact_v1@: @84 01@, the body, the witness-set hash
under @58 20@, a validity code of 0 or 1, the end. No tx-id is checked.
-}
pdecodeNativeTxCompactV1 :: Term s PByteString -> (NativeTxCompact s -> Term s r) -> Term s r
pdecodeNativeTxCompactV1 compactTerm k =
  decodeEnvelope normalHead (+ 35) compactTerm $ \compact body bodyEnd ->
    k NativeTxCompact {body, witnessSetHash = witnessSetHashAt compact bodyEnd, validityCode = pbyteAt compact (bodyEnd + 34)}

{- | @decode_forced_tx_compact_v1@: @83 01@, the body, the witness-set hash
under @58 20@, the end. The view's validity code is @PNothing@.
-}
pdecodeForcedTxCompactV1 :: Term s PByteString -> (TxCompactView s -> Term s r) -> Term s r
pdecodeForcedTxCompactV1 = pdecodeTxCompactViewV1Of Forced

-- | @decode_tx_compact_view_v1@ for a source kind fixed when the script is built.
pdecodeTxCompactViewV1Of :: ValidationSourceKind -> Term s PByteString -> (TxCompactView s -> Term s r) -> Term s r
pdecodeTxCompactViewV1Of = \case
  Normal -> \compactTerm k -> decodeEnvelope normalHead (+ 35) compactTerm $ \compact body bodyEnd -> k (viewOf compact body bodyEnd (normalCode compact bodyEnd))
  Forced -> \compactTerm k -> decodeEnvelope (\_ _ -> pconstant forcedHead) (+ 34) compactTerm $ \compact body bodyEnd -> k (viewOf compact body bodyEnd (pcon PNothing))

-- | @decode_tx_compact_view_v1(validation_source_kind_v1(kind), cbor)@.
pdecodeTxCompactViewV1 :: Term s PInteger -> Term s PByteString -> (TxCompactView s -> Term s r) -> Term s r
pdecodeTxCompactViewV1 kindTerm compactTerm k =
  plet kindTerm $ \kind ->
    decodeEnvelope
      (\compact bodyEnd -> pcaseInt kind [normalHead compact bodyEnd, pconstant forcedHead])
      (\bodyEnd -> bodyEnd + 35 - kind)
      compactTerm
      $ \compact body bodyEnd -> k (viewOf compact body bodyEnd (pcaseInt kind [normalCode compact bodyEnd, pcon PNothing]))

viewOf :: Term s PByteString -> NativeTxBodyCompact s -> Term s PInteger -> Term s (PMaybe PInteger) -> TxCompactView s
viewOf compact body bodyEnd validityCode = TxCompactView {body, witnessSetHash = witnessSetHashAt compact bodyEnd, validityCode}

witnessSetHashAt :: Term s PByteString -> Term s PInteger -> Term s PByteString
witnessSetHashAt compact bodyEnd = psliceBS # (bodyEnd + 2) # 32 # compact

{- | The checks of an envelope without its tx-id: the body at 2, the
envelope's first five bytes, the end, the witness-set hash's head. Arguments:
the first five bytes and the end, each given the compact bytes or the offset
after the body. The continuation takes the bound bytes, the body and the
offset after it.

Twin of the private @pverifyEnvelope@ of \"Midgard.Lib.NativeTx.Compact\"
without its tx-id check.
-}
decodeEnvelope ::
  (Term s PByteString -> Term s PInteger -> Term s PByteString) ->
  (Term s PInteger -> Term s PInteger) ->
  Term s PByteString ->
  (Term s PByteString -> NativeTxBodyCompact s -> Term s PInteger -> Term s r) ->
  Term s r
decodeEnvelope envelopeHead envelopeEnd compactTerm k =
  plet compactTerm $ \compact ->
    pdecodeNativeTxBodyCompactCborAt2 compact $ \body bodyEnd ->
      pguard (psliceBS # 0 # 5 # compact #== envelopeHead compact bodyEnd) $
        pguard (plengthBS # compact #== envelopeEnd bodyEnd) $
          pguard (pbytesAre compact bodyEnd hash32Head) $
            k compact body bodyEnd

{- | The first five bytes of a normal source, once its validity code is known
to be 0 or 1. Twin of the private @normalHead@ of \"Midgard.Lib.NativeTx.Compact\".
-}
normalHead :: Term s PByteString -> Term s PInteger -> Term s PByteString
normalHead compact bodyEnd = pguard (pbyteAt compact (bodyEnd + 34) #<= 1) (pconstant "\x84\x01\x8c\x58\x20")

-- | The validity code of a normal source.
normalCode :: Term s PByteString -> Term s PInteger -> Term s (PMaybe PInteger)
normalCode compact bodyEnd = pcon (PJust (pbyteAt compact (bodyEnd + 34)))

-- | The first five bytes of a forced source.
forcedHead :: ByteString
forcedHead = "\x83\x01\x8c\x58\x20"

{- | @decode_native_tx_body_compact_cbor_at(cbor, 2)@ and the offset after the
body. The array head @8c@ and the first hash's head at bytes 2 to 4 are
checked by the caller with the envelope's head.

Twin of the private @pdecodeNativeTxBodyCompactCborAt2@ of
\"Midgard.Lib.NativeTx.Compact\", reading the fee and a bound's head through
the exported 'pcanonicalUintEndFrom'.
-}
pdecodeNativeTxBodyCompactCborAt2 ::
  Term s PByteString ->
  (NativeTxBodyCompact s -> Term s PInteger -> Term s r) ->
  Term s r
pdecodeNativeTxBodyCompactCborAt2 compact k =
  pguard (pbytesAre compact 37 hash32Head) $
    pguard (pbytesAre compact 71 hash32Head) $
      plet (pcanonicalUintEndFrom # compact # 105) $ \afterFee ->
        plet (pvalidityBoundEnd # compact # afterFee) $ \afterStart ->
          plet (pvalidityBoundEnd # compact # afterStart) $ \hashes ->
            pguard (pbytesAre compact hashes hash32Head) $
              pguard (pbytesAre compact (hashes + 34) hash32Head) $
                pguard (pbytesAre compact (hashes + 68) hash32Head) $
                  pguard (pbytesAre compact (hashes + 102) hash32Head) $
                    pguard (pbytesAre compact (hashes + 136) hash32Head) $
                      plet (hashes + 170) $ \networkAt ->
                        plet (pbyteAt compact networkAt) $ \network ->
                          plet
                            ( pif
                                (network #<= 1)
                                (networkAt + 1)
                                (pguard (network #== 24) (pguard (pbyteAt compact (networkAt + 1) #== 255) (networkAt + 2)))
                            )
                            $ \end ->
                              k
                                NativeTxBodyCompact
                                  { spendInputsHash = psliceBS # 5 # 32 # compact
                                  , referenceInputsHash = psliceBS # 39 # 32 # compact
                                  , outputsHash = psliceBS # 73 # 32 # compact
                                  , fee = pcanonicalUintValueAt # compact # 105
                                  , validityIntervalStart = pvalidityBoundValueAt compact afterFee
                                  , validityIntervalEnd = pvalidityBoundValueAt compact afterStart
                                  , requiredObserversHash = psliceBS # (hashes + 2) # 32 # compact
                                  , requiredSignersHash = psliceBS # (hashes + 36) # 32 # compact
                                  , mintHash = psliceBS # (hashes + 70) # 32 # compact
                                  , scriptIntegrityHash = psliceBS # (hashes + 104) # 32 # compact
                                  , auxiliaryDataHash = psliceBS # (hashes + 138) # 32 # compact
                                  , networkId = pif (network #<= 1) network 255
                                  }
                                end

-- | A validity bound's end: @20@ (@-1@) is one byte, anything else a canonical unsigned integer.
pvalidityBoundEnd :: Term s (PByteString :--> PInteger :--> PInteger)
pvalidityBoundEnd = phoistAcyclic $ plam $ \bytes offset ->
  pif (pbyteAt bytes offset #== 32) (offset + 1) (pcanonicalUintEndFrom # bytes # offset)

-- | The value of a validity bound the decoder has accepted.
pvalidityBoundValueAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pvalidityBoundValueAt bytes offset =
  pif (pbyteAt bytes offset #== 32) (-1) (pcanonicalUintValueAt # bytes # offset)

{- | The value of a canonical unsigned integer the decoder has accepted at an
offset. It checks nothing, so it is read only from a decoded record.

Twin of the private @pcanonicalUintValueAt@ of \"Midgard.Lib.NativeTx.Compact\".
-}
pcanonicalUintValueAt :: Term s (PByteString :--> PInteger :--> PInteger)
pcanonicalUintValueAt = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif (tag #< 24) tag $
      pcaseInt
        (tag - 24)
        [ pbyteAt bytes (offset + 1)
        , pbigEndian bytes (offset + 1) 2
        , pbigEndian bytes (offset + 1) 4
        , pbigEndian bytes (offset + 1) 8
        ]

pbigEndian :: Term s PByteString -> Term s PInteger -> Integer -> Term s PInteger
pbigEndian bytes at n = pbyteStringToInteger # pmostSignificantFirst # (psliceBS # at # pconstant n # bytes)

-- Proof sources -----------------------------------------------------------------

-- | @verify_native_tx_proof_source_v1@ ('pverifyTxProofSourceV1Of').
pverifyNativeTxProofSourceV1 ::
  Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString -> (TxCompactView s -> NativeTxWitnessSetCompact s -> Term s r) -> Term s r
pverifyNativeTxProofSourceV1 = pverifyTxProofSourceV1Of Normal

-- | @verify_forced_tx_proof_source_v1@ ('pverifyTxProofSourceV1Of').
pverifyForcedTxProofSourceV1 ::
  Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString -> (TxCompactView s -> NativeTxWitnessSetCompact s -> Term s r) -> Term s r
pverifyForcedTxProofSourceV1 = pverifyTxProofSourceV1Of Forced

{- | @verify_tx_proof_source_v1@ for a source kind fixed when the script is
built. Arguments: the tx-id, the compact bytes, the witness set's and the
lengths' bytes. The compact source verifies against the tx-id
('pverifyTxCompactCborV1Of'), the witness set hashes to the source's
@witness_set_hash@ and decodes ('pdecodeNativeTxWitnessSetCompact'), and the
lengths decode ('pdecodeNativeTxFieldPreimageLengthsV1'), whose values Aiken
forces for their checks only. The continuation takes Aiken's pair: the view
(its tx-id is the argument and its version 1) and the witness set.
-}
pverifyTxProofSourceV1Of ::
  ValidationSourceKind ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  (TxCompactView s -> NativeTxWitnessSetCompact s -> Term s r) ->
  Term s r
pverifyTxProofSourceV1Of kind txId compact witnessSet lengths k =
  pverifyTxCompactCborV1Of kind txId compact $ \view -> proofParts view witnessSet lengths (k view)

-- | @verify_tx_proof_source_v1(validation_source_kind_v1(kind), ...)@ ('pverifyTxCompactCborV1').
pverifyTxProofSourceV1 ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PByteString ->
  (TxCompactView s -> NativeTxWitnessSetCompact s -> Term s r) ->
  Term s r
pverifyTxProofSourceV1 kind txId compact witnessSet lengths k =
  pverifyTxCompactCborV1 kind txId compact $ \view -> proofParts view witnessSet lengths (k view)

proofParts :: TxCompactView s -> Term s PByteString -> Term s PByteString -> (NativeTxWitnessSetCompact s -> Term s r) -> Term s r
proofParts view witnessSetTerm lengths k =
  plet witnessSetTerm $ \witnessSet ->
    pguard (pblake2b_256 # witnessSet #== view.witnessSetHash) $
      pdecodeNativeTxWitnessSetCompact witnessSet $ \decoded ->
        pguard (pcheckFieldPreimageLengths # lengths) (k decoded)

{- | @encode_native_tx_proof_source_v1@: @83@ and the three byte strings,
each under its head (@encode_definite_bytes@).
-}
pencodeNativeTxProofSourceV1 :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
pencodeNativeTxProofSourceV1 = sourceAfter (pconstant "\x83")

-- | The three byte strings of a proof source after the given bytes.
sourceAfter :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
sourceAfter prefix compact witnessSet lengths =
  (prefix <> pdefiniteBytes # compact) <> (pdefiniteBytes # witnessSet <> pdefiniteBytes # lengths)

-- | @encode_definite_bytes@: the byte-string head before the bytes.
pdefiniteBytes :: Term s (PByteString :--> PByteString)
pdefiniteBytes = phoistAcyclic $ plam $ \bytes -> pbytesHead # (plengthBS # bytes) <> bytes

-- | @native_tx_proof_commitment_v1@: @blake2b_256(domain ++ serialise(1) ++ encode_native_tx_proof_source_v1(...))@.
pnativeTxProofCommitmentV1 :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
pnativeTxProofCommitmentV1 = ptxProofCommitmentV1Of Normal

-- | @forced_tx_proof_commitment_v1@: as 'pnativeTxProofCommitmentV1' under the forced domain.
pforcedTxProofCommitmentV1 :: Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
pforcedTxProofCommitmentV1 = ptxProofCommitmentV1Of Forced

-- | @tx_proof_commitment_v1@ for a source kind fixed when the script is built.
ptxProofCommitmentV1Of :: ValidationSourceKind -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
ptxProofCommitmentV1Of kind compact witnessSet lengths =
  pblake2b_256 # sourceAfter (pconstant (case kind of Normal -> nativeProofPrefix; Forced -> forcedProofPrefix)) compact witnessSet lengths

-- | @tx_proof_commitment_v1(validation_source_kind_v1(kind), ...)@.
ptxProofCommitmentV1 :: Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
ptxProofCommitmentV1 kind compact witnessSet lengths =
  pblake2b_256 # sourceAfter (pcaseInt kind [pconstant nativeProofPrefix, pconstant forcedProofPrefix]) compact witnessSet lengths

{- | @validation_source_kind_v1(kind)@: 0 is a normal source, 1 a forced one,
any other integer fails. Both branches are compiled; a caller that needs the
kind only to pick a format passes the integer to the run-time variants, which
choose by one @case@ where the formats differ.
-}
pvalidationSourceKindV1 :: Term s PInteger -> (ValidationSourceKind -> Term s r) -> Term s r
pvalidationSourceKindV1 kind k = pcaseInt kind [k Normal, k Forced]

-- Size and fee ------------------------------------------------------------------

{- | @ledger_tx_size_v1(body, lengths)@: the size of the canonical full
transaction, 73 constant bytes (the array and version, the body's array head
and its two 34-byte hashes, the witness set's array head, the validity) and,
for each of the nine lengths, the length and its byte-string head, and for the
fee, the two bounds and the network id the length of @cbor.serialise@. A
negative length fails; the body's integers are not checked.
-}
pledgerTxSizeV1 :: NativeTxBodyCompact s -> NativeTxFieldPreimageLengthsV1 s -> Term s PInteger
pledgerTxSizeV1 b l =
  73
    + pdefiniteBytesEncodedSize # l.spendInputs
    + pdefiniteBytesEncodedSize # l.referenceInputs
    + pdefiniteBytesEncodedSize # l.outputs
    + pintegerCborLength # b.fee
    + pintegerCborLength # b.validityIntervalStart
    + pintegerCborLength # b.validityIntervalEnd
    + pdefiniteBytesEncodedSize # l.requiredObservers
    + pdefiniteBytesEncodedSize # l.requiredSigners
    + pdefiniteBytesEncodedSize # l.mint
    + pintegerCborLength # b.networkId
    + pdefiniteBytesEncodedSize # l.addressWitnesses
    + pdefiniteBytesEncodedSize # l.scriptWitnesses
    + pdefiniteBytesEncodedSize # l.redeemers

-- | @definite_bytes_encoded_size(payload_size)@: the size and its head; a negative size fails.
pdefiniteBytesEncodedSize :: Term s (PInteger :--> PInteger)
pdefiniteBytesEncodedSize = phoistAcyclic $ plam $ \size ->
  pguard (0 #<= size) (size + pif (size #< 24) 1 (pif (size #<= 255) 2 (pif (size #<= 65_535) 3 5)))

{- | @bytearray.length(cbor.serialise(n))@: one to nine bytes below @2^64@ in
magnitude, the builtin's length past it.

Twin of the private @pintegerCborLength@ of \"Midgard.Lib.CekData\".
-}
pintegerCborLength :: Term s (PInteger :--> PInteger)
pintegerCborLength = phoistAcyclic $ plam $ \n ->
  plet (pif (n #< 0) (-1 - n) n) $ \m ->
    pif (m #< 24) 1 $
      pif (m #< 256) 2 $
        pif (m #< 65_536) 3 $
          pif (m #< pconstant (2 ^ (32 :: Integer))) 5 $
            pif (m #< pconstant (2 ^ (64 :: Integer))) 9 (plengthBS # (pserialiseData # pforgetData (pdata n)))

-- | @min_fee_lovelace_v1(min_fee_a, min_fee_b, canonical_tx_size)@: @min_fee_a * canonical_tx_size + min_fee_b@.
pminFeeLovelaceV1 :: Term s PInteger -> Term s PInteger -> Term s PInteger -> Term s PInteger
pminFeeLovelaceV1 a b size = a * size + b
