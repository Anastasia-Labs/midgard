{- | The parts of @onchain/aiken/lib/midgard/fraud-proofs/native-tx/compact.ak@
(@fraud_proofs/native_tx/compact@) that the field-preimage certificate
reaches: the verified decode of a compact transaction against its tx-id, and
the witness-set decoder.

The decoded structures are Haskell records of terms. A field is computed from
the bytes where it is read, so a field nobody reads costs nothing; every
check of the decoder runs before the continuation, read or not.
-}
module Midgard.Lib.NativeTx.Compact (
  NativeTxBodyCompact (..),
  TxCompactView (..),
  NativeTxWitnessSetCompact (..),
  ValidationSourceKind (..),
  pverifyTxCompactCborV1,
  pverifyTxCompactCborV1Of,
  pdecodeNativeTxWitnessSetCompact,
  pcanonicalUintEndFrom,

  -- * Shared with "Midgard.Lib.NativeTx.Compact.Source"
  pdecodeEnvelope,
  normalHead,
  normalCode,
  forcedHead,
  pbigEndian,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pcaseInt, pguard)
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Plutarch.Builtin.ByteString (pbyteStringToInteger, pmostSignificantFirst)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude

-- | @NativeTxBodyCompact@: the twelve fields of a decoded body.
data NativeTxBodyCompact s = NativeTxBodyCompact
  { spendInputsHash :: Term s PByteString
  , referenceInputsHash :: Term s PByteString
  , outputsHash :: Term s PByteString
  , fee :: Term s PInteger
  , validityIntervalStart :: Term s PInteger
  -- ^ @-1@ for an absent bound
  , validityIntervalEnd :: Term s PInteger
  , requiredObserversHash :: Term s PByteString
  , requiredSignersHash :: Term s PByteString
  , mintHash :: Term s PByteString
  , scriptIntegrityHash :: Term s PByteString
  , auxiliaryDataHash :: Term s PByteString
  , networkId :: Term s PInteger
  }

{- | @TxCompactView@: the body, the @witness_set_hash@ and the validity code,
@PJust@ for a normal source and @PNothing@ for a forced one. The tx-id and the
version of Aiken's @VerifiedTxSourceView@ are the caller's argument and 1.
-}
data TxCompactView s = TxCompactView
  { body :: NativeTxBodyCompact s
  , witnessSetHash :: Term s PByteString
  , validityCode :: Term s (PMaybe PInteger)
  }

-- | @NativeTxWitnessSetCompact@.
data NativeTxWitnessSetCompact s = NativeTxWitnessSetCompact
  { addrTxWitsHash :: Term s PByteString
  , scriptTxWitsHash :: Term s PByteString
  , redeemerTxWitsHash :: Term s PByteString
  }

-- | @native_tx_body_v1_domain@.
nativeTxBodyV1Domain :: ByteString
nativeTxBodyV1Domain = "MidgardNativeTxBodyV1"

-- | @58 20@, the head of a 32-byte string (@decode_hash32_at@).
hash32Head :: ByteString
hash32Head = "\x58\x20"

{- | @verify_tx_compact_cbor_v1(validation_source_kind_v1(kind), tx_id, cbor)@.

Kind 0 is a normal source, @84 01 body 58 20 witness_set_hash validity_code@,
with a validity code of 0 or 1; kind 1 a forced one, @83 01 body 58 20
witness_set_hash@; any other kind fails. The bytes must end there, and the
body's §3 tx-id, @blake2b_256(domain ++ serialise(1) ++ body)@, must be the
given one.
-}
pverifyTxCompactCborV1 ::
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  (TxCompactView s -> Term s r) ->
  Term s r
pverifyTxCompactCborV1 sourceKindTerm txId compactTerm k =
  plet sourceKindTerm $ \sourceKind ->
    pverifyEnvelope
      (\compact bodyEnd -> pcaseInt sourceKind [normalHead compact bodyEnd, pconstant forcedHead])
      (\bodyEnd -> bodyEnd + 35 - sourceKind)
      (\compact bodyEnd -> pcaseInt sourceKind [normalCode compact bodyEnd, pcon PNothing])
      txId
      compactTerm
      k

-- | @ValidationSourceKind@, for a caller whose source kind is fixed when the script is built.
data ValidationSourceKind = Normal | Forced

{- | 'pverifyTxCompactCborV1' for a source kind fixed when the script is built:
@verify_native_tx_compact_cbor_v1@ or @verify_forced_tx_compact_cbor_v1@. Only
that envelope's checks are compiled into the script.
-}
pverifyTxCompactCborV1Of ::
  ValidationSourceKind ->
  Term s PByteString ->
  Term s PByteString ->
  (TxCompactView s -> Term s r) ->
  Term s r
pverifyTxCompactCborV1Of = \case
  Normal -> pverifyEnvelope normalHead (+ 35) normalCode
  Forced -> pverifyEnvelope (\_ _ -> pconstant forcedHead) (+ 34) (\_ _ -> pcon PNothing)

{- | The first five bytes of a normal source, array of four, version and, with
the body, @8c 58 20@, once its validity code is known to be 0 or 1.
-}
normalHead :: Term s PByteString -> Term s PInteger -> Term s PByteString
normalHead compact bodyEnd = pguard (pbyteAt compact (bodyEnd + 34) #<= 1) (pconstant "\x84\x01\x8c\x58\x20")

-- | The validity code of a normal source.
normalCode :: Term s PByteString -> Term s PInteger -> Term s (PMaybe PInteger)
normalCode compact bodyEnd = pcon (PJust (pbyteAt compact (bodyEnd + 34)))

-- | The first five bytes of a forced source: array of three, version, @8c 58 20@.
forcedHead :: ByteString
forcedHead = "\x83\x01\x8c\x58\x20"

{- | The checks of an envelope without its tx-id: the body at 2, the
envelope's first five bytes, the end, the witness-set hash's head. Arguments:
the first five bytes and the end, each given the compact bytes or the offset
after the body. The continuation takes the bound bytes, the body and the
offset after it.
-}
pdecodeEnvelope ::
  (Term s PByteString -> Term s PInteger -> Term s PByteString) ->
  (Term s PInteger -> Term s PInteger) ->
  Term s PByteString ->
  (Term s PByteString -> NativeTxBodyCompact s -> Term s PInteger -> Term s r) ->
  Term s r
pdecodeEnvelope envelopeHead envelopeEnd compactTerm k =
  plet compactTerm $ \compact ->
    pdecodeNativeTxBodyCompactCborAt2 compact $ \body bodyEnd ->
      pguard (psliceBS # 0 # 5 # compact #== envelopeHead compact bodyEnd)
        -- The witness-set hash, the normal source's one-byte code, the end.
        $ pguard (plengthBS # compact #== envelopeEnd bodyEnd)
        $ pguard (pbytesAre compact bodyEnd hash32Head)
        $ k compact body bodyEnd

{- | The checks both envelopes share. Arguments: the envelope's first five
bytes, the offset the bytes end at and the validity code, each given the
compact bytes or the offset after the body.
-}
pverifyEnvelope ::
  (Term s PByteString -> Term s PInteger -> Term s PByteString) ->
  (Term s PInteger -> Term s PInteger) ->
  (Term s PByteString -> Term s PInteger -> Term s (PMaybe PInteger)) ->
  Term s PByteString ->
  Term s PByteString ->
  (TxCompactView s -> Term s r) ->
  Term s r
pverifyEnvelope envelopeHead envelopeEnd validityCode txId compactTerm k =
  pdecodeEnvelope envelopeHead envelopeEnd compactTerm $ \compact body bodyEnd ->
    -- Byte 1 is the version, 1, which is `serialise(1)`: the tx-id
    -- preimage is the domain followed by bytes 1 to the end of the body.
    pguard (pblake2b_256 # (pconstant nativeTxBodyV1Domain <> (psliceBS # 1 # (bodyEnd - 1) # compact)) #== txId) $
      k
        TxCompactView
          { body
          , witnessSetHash = psliceBS # (bodyEnd + 2) # 32 # compact
          , validityCode = validityCode compact bodyEnd
          }

{- | @decode_native_tx_body_compact_cbor_at(cbor, 2)@, the one offset either
envelope puts the body at, and the offset after it. The array head @8c@ and
the first hash's head at bytes 2 to 4 are checked by the caller with the
envelope's head.

The fee is a canonical unsigned integer, each validity bound @-1@ (@20@) or a
canonical unsigned integer (@expect_validity_bound@ refuses every other
negative), the network id 0, 1 or 255 (@expect_network_id@).
-}
pdecodeNativeTxBodyCompactCborAt2 ::
  Term s PByteString ->
  (NativeTxBodyCompact s -> Term s PInteger -> Term s r) ->
  Term s r
pdecodeNativeTxBodyCompactCborAt2 compact k =
  pguard (pbytesAre compact 37 hash32Head) $
    pguard (pbytesAre compact 71 hash32Head) $
      plet (pcanonicalUintEndAfter # compact # 105 # pbyteAt compact 105) $ \afterFee ->
        plet (pvalidityBoundEnd # compact # afterFee) $ \afterStart ->
          plet (pvalidityBoundEnd # compact # afterStart) $ \hashes ->
            -- The five hashes after the bounds: observers, signers, mint, script
            -- integrity, auxiliary data.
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

{- | A validity bound's end: @20@ (@-1@) is one byte, anything else is a
canonical unsigned integer.
-}
pvalidityBoundEnd :: Term s (PByteString :--> PInteger :--> PInteger)
pvalidityBoundEnd = phoistAcyclic $ plam $ \bytes offset ->
  plet (pbyteAt bytes offset) $ \tag ->
    pif (tag #== 32) (offset + 1) (pcanonicalUintEndAfter # bytes # offset # tag)

-- | The value of a validity bound the decoder has accepted.
pvalidityBoundValueAt :: Term s PByteString -> Term s PInteger -> Term s PInteger
pvalidityBoundValueAt bytes offset =
  pif (pbyteAt bytes offset #== 32) (-1) (pcanonicalUintValueAt # bytes # offset)

{- | The offset after @decode_canonical_uint_at(bytes, offset)@: the head's
width, failing on a head that is not an unsigned integer (@00@ to @1b@) and
on a non-minimal width.

Not a decoder on its own. Of the argument it reads only the bytes that decide
minimality: the one byte of @18@, the top byte of @19@'s two, the top two of
@1a@'s four, the top four of @1b@'s eight, through a slice that comes back
short instead of failing when it runs past the end. It is sound only when the
caller fails the script unless the returned offset is at most the length of
the bytes, for example by reading a byte at or past it next, or by holding a
total length computed from it to the exact length of the bytes: then every
byte of the argument is there, the slice is whole, and the head is minimal
exactly when this accepts it. It neither returns nor bounds the value.
-}
pcanonicalUintEndFrom :: Term s (PByteString :--> PInteger :--> PInteger)
pcanonicalUintEndFrom = phoistAcyclic $ plam $ \bytes offset -> pcanonicalUintEndAfter # bytes # offset # pbyteAt bytes offset

-- | 'pcanonicalUintEndFrom' given the head byte, for a caller that has read it.
pcanonicalUintEndAfter :: Term s (PByteString :--> PInteger :--> PInteger :--> PInteger)
pcanonicalUintEndAfter = phoistAcyclic $ plam $ \bytes offset tag ->
  pif (tag #< 24) (offset + 1) $
    pcaseInt
      (tag - 24)
      [ -- `18 v`, v >= 24
        pguard (23 #< pbyteAt bytes (offset + 1)) (offset + 2)
      , -- `19 hi lo`, value > 0xff
        pguard (0 #< pbyteAt bytes (offset + 1)) (offset + 3)
      , -- `1a` and four bytes, value > 0xffff
        pguard (0 #< pbigEndian bytes (offset + 1) 2) (offset + 5)
      , -- `1b` and eight bytes, value > 0xffffffff
        pguard (0 #< pbigEndian bytes (offset + 1) 4) (offset + 9)
      ]

{- | The value of a canonical unsigned integer the decoder has accepted at an
offset. It checks nothing, so it is read only from a decoded record.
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

{- | @decode_native_tx_witness_set_compact@: exactly @83@ and three 32-byte
strings, 103 bytes; the script fails otherwise.
-}
pdecodeNativeTxWitnessSetCompact :: Term s PByteString -> (NativeTxWitnessSetCompact s -> Term s r) -> Term s r
pdecodeNativeTxWitnessSetCompact witnessSetTerm k =
  plet witnessSetTerm $ \witnessSet ->
    pguard (plengthBS # witnessSet #== 103) $
      pguard (pbytesAre witnessSet 0 "\x83\x58\x20") $
        pguard (pbytesAre witnessSet 35 hash32Head) $
          pguard (pbytesAre witnessSet 69 hash32Head) $
            k
              NativeTxWitnessSetCompact
                { addrTxWitsHash = psliceBS # 3 # 32 # witnessSet
                , scriptTxWitsHash = psliceBS # 37 # 32 # witnessSet
                , redeemerTxWitsHash = psliceBS # 71 # 32 # witnessSet
                }
