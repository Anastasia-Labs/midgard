{- | The compact ledger value of an output, of
@onchain/aiken/lib/midgard/ledger-output-commitment-v1.ak@
(@midgard/ledger_output_commitment_v1@): the descriptor that enters
@utxos_root@ in place of the output's bytes, its domain, its one wire form and
the leaves it commits to.

A descriptor is 'PCommitment', a constructor of sixteen evaluated fields, so
reading one never fails. The compiled Aiken record keeps a decoded item
without looking at its kind and fails where the item is first read; here an
item of the wrong kind fails where the descriptor is decoded. No verdict
differs: both decoders hold what they return to the domain, which reads every
field. The three summaries are the @Data@ of @DataSummaryV1@, as
"Midgard.Lib.CekData" takes them.

Each function gives the Aiken function's result and fails where it fails, for
every argument of the Aiken types.
-}
module Midgard.Lib.LedgerOutput.Commitment (
  version,
  outputFieldIndex,
  maxOutputIndex,
  maxOutputBytes,
  maxCardanoValueCborBytes,
  PCommitment (..),
  pdescriptorIsWellFormed,
  pencode,
  pdecodeCommitment,
  pdecodeCanonicalSchema,
  poutputItemCommitment,
  passetLeafHash,
  pverifyAssetMembership,
  pverifyReferenceScriptChunk,

  -- * Summaries, shared with the value fold
  pisUint64,
  psummaryIsWellFormed,
  pencodeSummary,
  psummaryFromList,
) where

import Data.ByteString (ByteString)
import GHC.Generics (Generic)
import Generics.SOP qualified as SOP
import Midgard.Lib.Cbor.BoundedItem (pfromBytes, pverifyChunk)
import Midgard.Lib.Cbor.Deserialise (dataBound, pdecode)
import Midgard.Lib.Cbor.IntraItemBytes (pheadAt)
import Midgard.Lib.Data (pats, pconstrFields, pfieldsN, pguard, pinvert, pnoMore, (#&&), (#||))
import Midgard.Lib.LedgerOutput (pisCanonicalAddress)
import Midgard.Lib.NativeTx.Codec (pbyteAt)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Machine (pconsByte)
import Midgard.Lib.ScriptDecode.Summary (pbytesHead, pcborUint)
import Midgard.Lib.ValidationMerkle (maximumLeafCount, pfrontierCommitment, pverifyMembership)
import Plutarch.Builtin.Crypto (pblake2b_256)
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC

-- | @version@.
version :: Integer
version = 1

-- | @output_field_index@.
outputFieldIndex :: Integer
outputFieldIndex = 2

-- | @max_output_index@.
maxOutputIndex :: Integer
maxOutputIndex = 65_535

-- | @max_output_bytes@: maximum byte length of a canonical ledger output.
maxOutputBytes :: Integer
maxOutputBytes = 16_384

-- | @max_cardano_value_cbor_bytes@.
maxCardanoValueCborBytes :: Integer
maxCardanoValueCborBytes = 5_000

uint64Bound :: Integer
uint64Bound = 18_446_744_073_709_551_616

-- | The asset-leaf domain, then @83 58 1c@: an array of three and the head of a 28-byte policy id.
assetLeafPrefix :: ByteString
assetLeafPrefix = "MidgardLedgerOutputAssetLeafV1\x83\x58\x1c"

-- | @LedgerOutputCommitmentV1@.
data PCommitment (s :: S) = PCommitment
  { descriptorVersion :: Term s PInteger
  , outputIndex :: Term s PInteger
  , totalLength :: Term s PInteger
  , itemCommitment :: Term s PByteString
  , address :: Term s PByteString
  , lovelace :: Term s PInteger
  , assetCount :: Term s PInteger
  , assetFrontierCommitment :: Term s PByteString
  , cardanoValueSize :: Term s PInteger
  , referenceScriptLanguage :: Term s PInteger
  , referenceScriptHash :: Term s PByteString
  , referenceScriptTotalLength :: Term s PInteger
  , referenceScriptItemCommitment :: Term s PByteString
  , cardanoTxOut :: Term s PData
  , midgardTxOut :: Term s PData
  , cardanoSpendDatum :: Term s PData
  }
  deriving stock (Generic)
  deriving anyclass (SOP.Generic)

deriving via DeriveAsSOPStruct PCommitment instance PlutusType PCommitment

-- Summaries -----------------------------------------------------------------------

-- | @uint64_is_valid@.
pisUint64 :: Term s (PInteger :--> PBool)
pisUint64 = phoistAcyclic $ plam $ \n -> 0 #<= n #&& n #< pconstant uint64Bound

-- | @summary_is_well_formed@ of a @DataSummaryV1@: a 32-byte root, a length and a memory of 64 bits.
psummaryIsWellFormed :: Term s (PData :--> PBool)
psummaryIsWellFormed = phoistAcyclic $ plam $ \summary ->
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [root, cborLength, memory] ->
      plengthBS # (pasByteStr # root) #== 32 #&& pisUint64 # (pasInt # cborLength) #&& pisUint64 # (pasInt # memory)
    _ -> perror

{- | @encode_summary@ of a summary 'psummaryIsWellFormed' holds for: its root's
head is then @58 20@ and both integers have a major type 0 head.
-}
pencodeSummary :: Term s (PData :--> PByteString)
pencodeSummary = phoistAcyclic $ plam $ \summary ->
  pats [0, 1, 2] (pconstrFields summary) $ \case
    [root, cborLength, memory] ->
      pconstant "\x83\x58\x20" <> pasByteStr # root <> pcborUint # (pasInt # cborLength) <> pcborUint # (pasInt # memory)
    _ -> perror

{- | @summary_from_data@ of the items of a decoded array: exactly three, as
the @DataSummaryV1@ they spell. Like the compiled Aiken record it does not
look at their kinds: a reader of the summary fails on an item of the wrong one.
-}
psummaryFromList :: Term s (PBuiltinList PData :--> PData)
psummaryFromList = phoistAcyclic $ plam $ \items ->
  pfieldsN 3 items $ \_ rest -> pnoMore rest (pforgetData (pconstrBuiltin # 0 # items))

-- The domain ----------------------------------------------------------------------

{- | @descriptor_is_well_formed@. It never fails: the address check is
'pisCanonicalAddress', which is @decode_canonical_address_bytes(..) != None@.
-}
pdescriptorIsWellFormed :: Term s (PCommitment :--> PBool)
pdescriptorIsWellFormed = phoistAcyclic $ plam $ \descriptor ->
  pmatch descriptor $ \c ->
    c.descriptorVersion #== pconstant version
      #&& 0 #<= c.outputIndex
      #&& c.outputIndex #<= pconstant maxOutputIndex
      #&& 0 #<= c.totalLength
      #&& c.totalLength #<= pconstant maxOutputBytes
      #&& plengthBS # c.itemCommitment #== 32
      #&& pisCanonicalAddress # c.address
      #&& pisUint64 # c.lovelace
      #&& 0 #<= c.assetCount
      #&& c.assetCount #<= pconstant maximumLeafCount
      #&& plengthBS # c.assetFrontierCommitment #== 32
      #&& 0 #<= c.cardanoValueSize
      #&& c.cardanoValueSize #<= pconstant maxCardanoValueCborBytes
      #&& pif
        (c.referenceScriptLanguage #== -1)
        ( c.referenceScriptHash #== pconstant ""
            #&& c.referenceScriptTotalLength #== 0
            #&& c.referenceScriptItemCommitment #== pconstant ""
        )
        ( (c.referenceScriptLanguage #== 0 #|| c.referenceScriptLanguage #== 3 #|| c.referenceScriptLanguage #== 128)
            #&& plengthBS # c.referenceScriptHash #== 28
            #&& 0 #< c.referenceScriptTotalLength
            #&& pisUint64 # c.referenceScriptTotalLength
            -- A native reference script is at most 16,384 bytes; a Plutus one must fit in uint64.
            #&& (pinvert (c.referenceScriptLanguage #== 0) #|| c.referenceScriptTotalLength #<= 16_384)
            #&& plengthBS # c.referenceScriptItemCommitment #== 32
        )
      #&& psummaryIsWellFormed # c.cardanoTxOut
      #&& psummaryIsWellFormed # c.midgardTxOut
      #&& psummaryIsWellFormed # c.cardanoSpendDatum

-- The wire form -------------------------------------------------------------------

{- | @encode@: a descriptor outside the domain fails. The thirteen scalars are
serialised as one @Data@ list, whose indefinite wrapper is cut off, under the
definite head of sixteen items; the summaries follow as definite arrays.
-}
pencode :: Term s (PCommitment :--> PByteString)
pencode = phoistAcyclic $ plam $ \descriptor ->
  pguard (pdescriptorIsWellFormed # descriptor) $
    pmatch descriptor $ \c ->
      plet
        ( pserialiseData
            # ( punsafeBuiltin PLC.ListData
                  # foldr
                    (\x xs -> pconsBuiltin # x # xs)
                    (pcon PNil)
                    [ pI (pconstant version)
                    , pI c.outputIndex
                    , pI c.totalLength
                    , pB c.itemCommitment
                    , pB c.address
                    , pI c.lovelace
                    , pI c.assetCount
                    , pB c.assetFrontierCommitment
                    , pI c.cardanoValueSize
                    , pI c.referenceScriptLanguage
                    , pB c.referenceScriptHash
                    , pI c.referenceScriptTotalLength
                    , pB c.referenceScriptItemCommitment
                    ]
              )
        )
        $ \scalars ->
          pconsByte
            # 0x90
            # ( psliceBS # 1 # (plengthBS # scalars - 2) # scalars
                  <> pencodeSummary # c.cardanoTxOut
                  <> pencodeSummary # c.midgardTxOut
                  <> pencodeSummary # c.cardanoSpendDatum
              )

{- | @decode@: the descriptor the bytes spell, which must be exactly what
'pencode' writes for it. The bytes are read by @expect_deserialise@, so a field
may be any integer the @Data@ decoder reads, a bignum included.

It differs from 'pdecodeCanonicalSchema', as in Aiken, on a @total_length@
(and a Plutus @reference_script_total_length@) of @2^64@ or more: this accepts
the bignum, the schema refuses it. @resolved-output-non-canonical@ (step 3
decodes with this, step 4 with the schema) and @value-not-preserved@ use both
on one descriptor.
-}
pdecodeCommitment :: Term s (PByteString :--> PCommitment)
pdecodeCommitment = phoistAcyclic $ plam $ \descriptorCbor ->
  plet (pdecode # pconstant dataBound # descriptorCbor) $ \decoded ->
    pfieldsN 16 (pasList # decoded) $ \items rest -> case items of
      [v, index, total, item, addr, coin, count, frontier, size, language, hash, scriptTotal, scriptItem, s1, s2, s3] ->
        pnoMore rest $
          plet
            ( pcon
                PCommitment
                  { descriptorVersion = pasInt # v
                  , outputIndex = pasInt # index
                  , totalLength = pasInt # total
                  , itemCommitment = pasByteStr # item
                  , address = pasByteStr # addr
                  , lovelace = pasInt # coin
                  , assetCount = pasInt # count
                  , assetFrontierCommitment = pasByteStr # frontier
                  , cardanoValueSize = pasInt # size
                  , referenceScriptLanguage = pasInt # language
                  , referenceScriptHash = pasByteStr # hash
                  , referenceScriptTotalLength = pasInt # scriptTotal
                  , referenceScriptItemCommitment = pasByteStr # scriptItem
                  , cardanoTxOut = psummaryFromList # (pasList # s1)
                  , midgardTxOut = psummaryFromList # (pasList # s2)
                  , cardanoSpendDatum = psummaryFromList # (pasList # s3)
                  }
            )
            $ \descriptor -> pguard (pencode # descriptor #== descriptorCbor) descriptor
      _ -> perror

-- | @byte_string_at@: the offset after a shortest-form byte string that lies inside the bytes, and the string.
pbyteStringAt :: Term s (PByteString :--> PInteger :--> PPair PInteger PByteString)
pbyteStringAt = phoistAcyclic $ plam $ \bytes offset ->
  pmatch (pheadAt # bytes # offset # 2) $ \(PPair start len) ->
    plet (start + len) $ \next ->
      pguard (next #<= plengthBS # bytes) $ pcon (PPair next (psliceBS # start # len # bytes))

-- | @summary_at@: @83@, a byte string and two unsigned integers.
psummaryAt :: Term s (PByteString :--> PInteger :--> PPair PInteger PData)
psummaryAt = phoistAcyclic $ plam $ \bytes offset ->
  pguard (pbyteAt bytes offset #== 0x83) $
    pmatch (pbyteStringAt # bytes # (offset + 1)) $ \(PPair afterRoot root) ->
      pmatch (pheadAt # bytes # afterRoot # 0) $ \(PPair afterLength cborLength) ->
        pmatch (pheadAt # bytes # afterLength # 0) $ \(PPair next memory) ->
          pcon (PPair next (pforgetData (pconstrBuiltin # 0 # foldr (\x xs -> pconsBuiltin # x # xs) (pcon PNil) [pB root, pI cborLength, pI memory])))

{- | @decode_canonical_schema@: the descriptor read head by head, every head
in its shortest definite form, then held to the domain. Unlike
'pdecodeCommitment' it reads no bignum: an integer field of @2^64@ or more
fails here, where 'pdecodeCommitment' accepts it; see there for the families
that use both on one descriptor.
-}
pdecodeCanonicalSchema :: Term s (PByteString :--> PCommitment)
pdecodeCanonicalSchema = phoistAcyclic $ plam $ \bytes ->
  let uint offset k = pmatch (pheadAt # bytes # offset # 0) $ \(PPair next value) -> k next value
      str offset k = pmatch (pbyteStringAt # bytes # offset) $ \(PPair next value) -> k next value
      summary offset k = pmatch (psummaryAt # bytes # offset) $ \(PPair next value) -> k next value
      -- @language_at@: the one signed field, read under major type 1 from a first byte of 32 or more.
      language offset k =
        plet (32 #<= pbyteAt bytes offset) $ \negative ->
          pmatch (pheadAt # bytes # offset # pif negative 1 0) $ \(PPair next value) ->
            k next (pif negative (-1 - value) value)
   in pguard (psliceBS # 0 # 2 # bytes #== pconstant "\x90\x01") $
        uint 2 $ \o1 index ->
          uint o1 $ \o2 total ->
            str o2 $ \o3 item ->
              str o3 $ \o4 addr ->
                uint o4 $ \o5 coin ->
                  uint o5 $ \o6 count ->
                    str o6 $ \o7 frontier ->
                      uint o7 $ \o8 size ->
                        language o8 $ \o9 scriptLanguage ->
                          str o9 $ \o10 hash ->
                            uint o10 $ \o11 scriptTotal ->
                              str o11 $ \o12 scriptItem ->
                                summary o12 $ \o13 s1 ->
                                  summary o13 $ \o14 s2 ->
                                    summary o14 $ \end s3 ->
                                      pguard (end #== plengthBS # bytes) $
                                        plet
                                          ( pcon
                                              PCommitment
                                                { descriptorVersion = pconstant version
                                                , outputIndex = index
                                                , totalLength = total
                                                , itemCommitment = item
                                                , address = addr
                                                , lovelace = coin
                                                , assetCount = count
                                                , assetFrontierCommitment = frontier
                                                , cardanoValueSize = size
                                                , referenceScriptLanguage = scriptLanguage
                                                , referenceScriptHash = hash
                                                , referenceScriptTotalLength = scriptTotal
                                                , referenceScriptItemCommitment = scriptItem
                                                , cardanoTxOut = s1
                                                , midgardTxOut = s2
                                                , cardanoSpendDatum = s3
                                                }
                                          )
                                          $ \descriptor -> pguard (pdescriptorIsWellFormed # descriptor) descriptor

-- Commitments ---------------------------------------------------------------------

-- | @output_item_commitment@: a negative index fails.
poutputItemCommitment :: Term s PInteger -> Term s PByteString -> Term s PByteString
poutputItemCommitment index outputCbor = pfromBytes # pconstant outputFieldIndex # index # outputCbor

{- | @asset_leaf_hash@: a policy id that is not 28 bytes, a name over 32 bytes
and a quantity below 1 fail. A quantity of @2^64@ or more is written as the
builtin writes it.
-}
passetLeafHash :: Term s (PByteString :--> PByteString :--> PInteger :--> PByteString)
passetLeafHash = phoistAcyclic $ plam $ \policyId assetName quantity ->
  plet (plengthBS # assetName) $ \nameLength ->
    pguard (plengthBS # policyId #== 28 #&& nameLength #<= 32 #&& 0 #< quantity) $
      pblake2b_256
        # ( pconstant assetLeafPrefix
              <> policyId
              <> pbytesHead # nameLength
              <> assetName
              <> pif (quantity #< pconstant uint64Bound) (pcborUint # quantity) (pserialiseData # pI quantity)
          )

{- | @verify_asset_membership@ against a descriptor's asset count and frontier
commitment. As in Aiken, a frontier that is not well formed for the count
fails, and once the commitment matches so does an asset 'passetLeafHash'
refuses; a wrong commitment is False before the leaf is hashed.

This is a Haskell-level function whose arguments are used on the right of
@#&&@: an argument that can fail and is not bound is skipped after a wrong
commitment, where Aiken, which evaluates it before the call, fails. A caller
binds its arguments first.
-}
pverifyAssetMembership ::
  PCommitment s ->
  Term s PInteger ->
  Term s PByteString ->
  Term s PByteString ->
  Term s PInteger ->
  Term s (PBuiltinList PData) ->
  Term s (PBuiltinList PData) ->
  Term s PBool
pverifyAssetMembership c assetIndex policyId assetName quantity peaksTerm siblings =
  plet peaksTerm $ \peaks ->
    pfrontierCommitment # c.assetCount # peaks #== c.assetFrontierCommitment
      #&& pverifyMembership # c.assetCount # peaks # assetIndex # (passetLeafHash # policyId # assetName # quantity) # siblings

{- | @verify_reference_script_chunk@ of a @ChunkProofV1@, read by position:
the descriptor has a reference script, and the proof is a chunk of it.

Haskell-level, as 'pverifyAssetMembership': the proof is read on the right of
@#&&@, so a caller binds a proof term that can fail before the call.
-}
pverifyReferenceScriptChunk :: PCommitment s -> Term s PData -> Term s PBool
pverifyReferenceScriptChunk c proofTerm =
  plet proofTerm $ \proof ->
    pinvert (c.referenceScriptLanguage #== -1)
      #&& pats
        [1, 2, 3]
        (pconstrFields proof)
        ( \case
            [field, item, total] ->
              pasInt # field #== pconstant outputFieldIndex
                #&& pasInt # item #== c.outputIndex
                #&& pasInt # total #== c.referenceScriptTotalLength
            _ -> perror
        )
      #&& pverifyChunk # c.referenceScriptItemCommitment # proof
