{- | The script-proof leaf commitments of
@onchain/aiken/lib/midgard/script-proof-v1.ak@ (@midgard/script_proof_v1@): the
leaves of the frontiers that say which scripts a transaction carries, which
purposes run them, with which redeemers, and under which language.

Each leaf is @blake2b_256@ of a domain and the CBOR of its parts: an integer as
@cbor.serialise@ writes it, a byte string under the head
@encode_definite_bytes@ writes. Each function gives the Aiken function's result
and fails where it fails, for every argument of the Aiken types. A part whose
value the guards fix is written without computing its head: a hash of 28 or 32
bytes, a language tag, a kind.

The functions take terms and bind what they use more than once. Every argument
is used on every path that does not fail, so an argument that can fail fails
the call, as in Aiken.

@versioned_script_hash@ is 'Midgard.Lib.ScriptDecode.Machine.pscriptHash' of
'planguageTag' and the script's bytes. @source_leaf_hash@, @redeemer_leaf_hash@
and @output_leaf_hash@ are reached by no fraud-proof script and are not here.
-}
module Midgard.Lib.ScriptProof (
  -- * Languages
  languageTagNative,
  languageTagPlutusV3,
  languageTagMidgardV1,
  planguageTag,

  -- * Out-refs (@fraud_proofs/native_tx/components@)
  pencodeMidgardTxInput,
  pcanonicalReferenceSourceKey,

  -- * Source leaves
  pinlineSourceLeafHash,
  preferenceSourceLeafHash,
  psourceDescriptorLeafHash,

  -- * Redeemer, signer and output leaves
  predeemerItemLeafHash,
  predeemerItemLeafHashUnchecked,
  psignerLeafHash,
  poutputItemLeafHash,
  poutputDescriptorLeafHash,

  -- * Purpose and execution leaves
  ppurposeLeafHash,
  ppurposeLeafHashUnchecked,
  pexecutionLeafHash,
  pexecutionLeafHashUnchecked,

  -- * Resolved context items
  presolvedContextItemLeafHash,
) where

import Data.ByteString (ByteString)
import Midgard.Lib.Data (pcaseInt, pconstr, pguard, (#&&), (#||))
import Midgard.Lib.NativeTx.Codec (pbyteAt, pbytesAre)
import Midgard.Lib.NativeTx.Components (midgardTxInputItemBytes)
import Midgard.Lib.ScriptDecode.Machine (pconsByte)
import Midgard.Lib.ScriptDecode.Summary (pbytesHead)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))

sourceLeafDomain, inlineSourceLeafDomain, redeemerLeafDomain, purposeLeafDomain, signerLeafDomain :: ByteString
sourceLeafDomain = "MidgardScriptSourceLeafV1"
inlineSourceLeafDomain = "MidgardInlineScriptSourceLeafV1"
redeemerLeafDomain = "MidgardRedeemerLeafV1"
purposeLeafDomain = "MidgardScriptPurposeLeafV1"
signerLeafDomain = "MidgardSignerLeafV1"

outputItemLeafDomain, outputDescriptorLeafDomain, executionLeafDomain, resolvedContextItemLeafDomain :: ByteString
outputItemLeafDomain = "MidgardOutputItemLeafV1"
outputDescriptorLeafDomain = "MidgardOutputDescriptorLeafV1"
executionLeafDomain = "MidgardScriptExecutionLeafV1"
resolvedContextItemLeafDomain = "MidgardResolvedContextItemLeafV1"

-- CBOR: these belong in the shared library ------------------------------------------
--
-- 'pserialiseNat' is the integer head that "Midgard.Lib.ValidationMerkle",
-- "Midgard.Lib.Cbor.BoundedItem" and "Midgard.FaultProof.NativeTx" each hold
-- privately, here with the builtin past two bytes; one exported writer is owed.

byte :: Term s PInteger -> Term s PByteString -> Term s PByteString
byte b rest = pconsByte # b # rest

serialised :: Term s PInteger -> Term s PByteString
serialised n = pserialiseData # pforgetData (pdata n)

{- | @cbor.serialise@ of an integer that is not negative: the head by hand up to
65,535, the builtin beyond. A negative integer fails, in @consByteString@.
-}
pserialiseNat :: Term s (PInteger :--> PByteString)
pserialiseNat = phoistAcyclic $ plam $ \n ->
  pif (n #<= 23) (byte n (pconstant "")) $
    pif (n #<= 255) (byte 24 (byte n (pconstant ""))) $
      pif (n #<= 65_535) (byte 25 (byte (pdiv # n # 256) (byte (pmod # n # 256) (pconstant "")))) (serialised n)

-- | @cbor.serialise@ of any integer.
pserialiseInt :: Term s (PInteger :--> PByteString)
pserialiseInt = phoistAcyclic $ plam $ \n -> pif (n #< 0) (serialised n) (pserialiseNat # n)

-- | @encode_definite_bytes@.
pencodeBytes :: Term s (PByteString :--> PByteString)
pencodeBytes = phoistAcyclic $ plam $ \b -> pbytesHead # (plengthBS # b) <> b

-- | @encode_definite_bytes@ of a hash that must be 28 bytes.
hash28 :: Term s PByteString -> Term s PByteString
hash28 h = plet h $ \h -> pguard (plengthBS # h #== 28) (pconstant "\x58\x1c" <> h)

-- | @encode_definite_bytes@ of a hash that must be 32 bytes.
hash32 :: Term s PByteString -> Term s PByteString
hash32 h = plet h $ \h -> pguard (plengthBS # h #== 32) (pconstant "\x58\x20" <> h)

-- | @cbor.serialise@ of an integer that must lie from 0 to at most 23.
small :: Integer -> Term s PInteger -> Term s PByteString
small most n = plet n $ \n -> pguard (0 #<= n #&& n #<= pconstant most) (byte n (pconstant ""))

-- Languages -------------------------------------------------------------------------

languageTagNative, languageTagPlutusV3, languageTagMidgardV1 :: Integer
languageTagNative = 0
languageTagPlutusV3 = 3
languageTagMidgardV1 = 128

{- | @language_tag@ of a @MidgardScriptLanguage@, read by its constructor index
alone. A caller that holds the tag byte of a script item has no use for it.
-}
planguageTag :: Term s PData -> Term s PInteger
planguageTag language =
  pconstr language $ \index _ ->
    pcaseInt index (pconstant <$> [languageTagNative, languageTagPlutusV3, languageTagMidgardV1])

-- | @cbor.serialise@ of a language tag that must be 0, 3 or 128.
languageTag :: Term s PInteger -> Term s PByteString
languageTag tag =
  plet tag $ \tag ->
    pif
      (tag #== pconstant languageTagMidgardV1)
      (pconstant "\x18\x80")
      (pguard (tag #== pconstant languageTagNative #|| tag #== pconstant languageTagPlutusV3) (byte tag (pconstant "")))

-- Out-refs --------------------------------------------------------------------------

{- | @encode_midgard_tx_input@: @82 58 20@, the 32-byte tx-id, @19@ and the
index in two bytes. A tx-id of another length fails; an index outside 0 to
65,535 fails in @consByteString@, its high byte being no byte. It belongs in
"Midgard.Lib.NativeTx.Components".
-}
pencodeMidgardTxInput :: Term s PByteString -> Term s PInteger -> Term s PByteString
pencodeMidgardTxInput txId outputIndex =
  plet outputIndex $ \index ->
    pconstant "\x82" <> hash32 txId <> byte 25 (byte (pdiv # index # 256) (byte (pmod # index # 256) (pconstant "")))

{- | @canonical_reference_source_key@: whether the bytes are the one spelling
of an out-ref, never failing. Aiken re-encodes what it reads at fixed offsets
of a 38-byte key; the result is the key again exactly when its first three
bytes are @82 58 20@ and the byte before the index is @19@, the test
'Midgard.Lib.NativeTx.Components.pdecodeMidgardTxInputCbor' makes.
-}
pcanonicalReferenceSourceKey :: Term s PByteString -> Term s PBool
pcanonicalReferenceSourceKey sourceKey =
  plet sourceKey $ \key ->
    plengthBS # key #== pconstant midgardTxInputItemBytes
      #&& pbytesAre key 0 "\x82\x58\x20"
      #&& pbyteAt key 35 #== 25

-- Source leaves ---------------------------------------------------------------------

-- | What both source leaves end with: the language, the script hash, the script item's length and commitment.
sourceFacts :: Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PByteString
sourceFacts tag scriptHash totalLength itemCommitment =
  plet totalLength $ \len ->
    languageTag tag <> hash28 scriptHash <> pguard (0 #< len) (pserialiseNat # len) <> hash32 itemCommitment

inlineLeaf :: Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PByteString
inlineLeaf indexBytes tag scriptHash totalLength itemCommitment =
  pblake2b_256 # (pconstant inlineSourceLeafDomain <> indexBytes <> sourceFacts tag scriptHash totalLength itemCommitment)

{- | @inline_source_leaf_hash@: the leaf of the witness script at an index. A
negative index, a language tag other than 0, 3 and 128, a script hash that is
not 28 bytes, a length below 1 and a commitment that is not 32 bytes fail.
-}
pinlineSourceLeafHash :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PByteString
pinlineSourceLeafHash sourceIndex = inlineLeaf (pserialiseNat # sourceIndex)

{- | @reference_source_leaf_hash@: the leaf of the reference script at an
out-ref. A key that is not canonical fails, and the rest as
'pinlineSourceLeafHash'.
-}
preferenceSourceLeafHash :: Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PInteger -> Term s PByteString -> Term s PByteString
preferenceSourceLeafHash sourceKey tag scriptHash totalLength itemCommitment =
  plet sourceKey $ \key ->
    pguard (pcanonicalReferenceSourceKey key) $
      -- 01 for the reference origin, then the 38-byte key under its head.
      pblake2b_256 # (pconstant (sourceLeafDomain <> "\x01\x58\x26") <> key <> sourceFacts tag scriptHash totalLength itemCommitment)

{- | @source_descriptor_leaf_hash@: the inline leaf for origin 0, whose key must
be @cbor.serialise@ of an index that is not negative, and the reference leaf
for origin 1; any other origin fails.

The first argument is @cbor_deserialise.expect_deserialise@
(@pdecode # pconstant dataBound@ of "Midgard.Lib.Cbor.Deserialise"), taken as
an argument so that a script names its decoder once. The key is the index's
serialisation, so the leaf is built from the key itself.
-}
psourceDescriptorLeafHash ::
  Term s (PByteString :--> PData) ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString
psourceDescriptorLeafHash deserialise originKind sourceKey tag scriptHash totalLength itemCommitment =
  plet sourceKey $ \key ->
    pcaseInt
      originKind
      [ pguard (pserialiseNat # (pasInt # (deserialise # key)) #== key) $
          inlineLeaf key tag scriptHash totalLength itemCommitment
      , preferenceSourceLeafHash key tag scriptHash totalLength itemCommitment
      ]

-- Item leaves -----------------------------------------------------------------------

itemLeaf :: ByteString -> Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
itemLeaf domain index itemLength itemCommitment =
  pblake2b_256 # (pconstant domain <> pserialiseNat # index <> pserialiseNat # itemLength <> hash32 itemCommitment)

{- | @redeemer_item_leaf_hash@: a negative index or length and a commitment
that is not 32 bytes fail.
-}
predeemerItemLeafHash :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
predeemerItemLeafHash = itemLeaf redeemerLeafDomain

-- | @redeemer_item_leaf_hash_unchecked@: of any integers and bytes.
predeemerItemLeafHashUnchecked :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
predeemerItemLeafHashUnchecked index itemLength itemCommitment =
  pblake2b_256
    # (pconstant redeemerLeafDomain <> pserialiseInt # index <> pserialiseInt # itemLength <> pencodeBytes # itemCommitment)

-- | @signer_leaf_hash@: a key hash that is not 28 bytes fails.
psignerLeafHash :: Term s PByteString -> Term s PByteString
psignerLeafHash signerHash = pblake2b_256 # (pconstant signerLeafDomain <> hash28 signerHash)

-- | @output_item_leaf_hash@: as 'predeemerItemLeafHash', under its own domain.
poutputItemLeafHash :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString
poutputItemLeafHash = itemLeaf outputItemLeafDomain

-- | @output_descriptor_leaf_hash@: a negative index fails.
poutputDescriptorLeafHash :: Term s PInteger -> Term s PByteString -> Term s PByteString
poutputDescriptorLeafHash outputIndex descriptor =
  pblake2b_256 # (pconstant outputDescriptorLeafDomain <> pserialiseNat # outputIndex <> pencodeBytes # descriptor)

-- Purpose and execution leaves ------------------------------------------------------

{- | @purpose_leaf_hash@: a kind outside 0 to 3 (spend, mint, observe, protected
receive), a negative index and a script hash that is not 28 bytes fail. The
subject is any bytes.
-}
ppurposeLeafHash :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PByteString
ppurposeLeafHash purposeKind purposeIndex scriptHash subject =
  pblake2b_256
    # (pconstant purposeLeafDomain <> small 3 purposeKind <> pserialiseNat # purposeIndex <> hash28 scriptHash <> pencodeBytes # subject)

-- | @purpose_leaf_hash_unchecked@: of any integers and bytes.
ppurposeLeafHashUnchecked :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PByteString
ppurposeLeafHashUnchecked purposeKind purposeIndex scriptHash subject =
  pblake2b_256
    # ( pconstant purposeLeafDomain
          <> pserialiseInt # purposeKind
          <> pserialiseInt # purposeIndex
          <> pencodeBytes # scriptHash
          <> pencodeBytes # subject
      )

{- | @execution_leaf_hash@: a language tag other than 0, 3 and 128, a purpose
or source leaf that is not 32 bytes, and a redeemer leaf that is neither empty
(a native script) nor 32 bytes fail.
-}
pexecutionLeafHash :: Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
pexecutionLeafHash tag purposeLeaf sourceLeaf redeemerLeaf =
  plet redeemerLeaf $ \redeemer ->
    pblake2b_256
      # ( pconstant executionLeafDomain
            <> languageTag tag
            <> hash32 purposeLeaf
            <> hash32 sourceLeaf
            <> pif (redeemer #== pconstant "") (pconstant "\x40") (hash32 redeemer)
        )

-- | @execution_leaf_hash_unchecked@: of any integer and bytes.
pexecutionLeafHashUnchecked :: Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PByteString -> Term s PByteString
pexecutionLeafHashUnchecked tag purposeLeaf sourceLeaf redeemerLeaf =
  pblake2b_256
    # ( pconstant executionLeafDomain
          <> pserialiseInt # tag
          <> pencodeBytes # purposeLeaf
          <> pencodeBytes # sourceLeaf
          <> pencodeBytes # redeemerLeaf
      )

-- Resolved context items ------------------------------------------------------------

{- | @resolved_context_item_leaf_hash@: a source kind other than 0 and 1 and a
negative index fail. The key and the output are any bytes.
-}
presolvedContextItemLeafHash :: Term s PInteger -> Term s PInteger -> Term s PByteString -> Term s PByteString -> Term s PByteString
presolvedContextItemLeafHash sourceKind itemIndex key output =
  pblake2b_256
    # ( pconstant resolvedContextItemLeafDomain
          <> small 1 sourceKind
          <> pserialiseNat # itemIndex
          <> pencodeBytes # key
          <> pencodeBytes # output
      )
