{- | Values for the field-access and walk probes, and the adapters that read
the probes' Aiken-typed arguments into the port's records.

The §5.1 encoders ('encItem', 'arrayHeader', 'fieldOf'), the tier-3 split and
the certificate's reference inputs are copied from
@tests/Validators/FieldGrammarCertificate.hs@. A source is a
@VerifiedTxSourceView@ given as data directly: the door trusts it, so no
compact transaction is built.
-}
module Kernels.NativeTxSupport (
  -- * Bytes
  bs,
  blake,
  be,
  zero32,
  encItem,
  arrayHeader,
  fieldOf,
  k,
  split,

  -- * Sources
  Source (..),
  source,
  commitmentOf,
  txIdOf,
  verifiedD,
  witnessD,
  witnessHash,

  -- * Carriage
  inlineC,
  rawC,
  certifiedC,
  fpH,
  rawIn,
  certIn,
  certDatum,
  chunkIns,
  chunkedRefs,

  -- * Views as data
  boolD,
  wholeD,
  provisionalD,
  chunkedD,

  -- * Checkpoints, by the spec
  walkCheckpoint,
  grammarCheckpoint,
  walkDigest,
  grammarDigest,

  -- * Adapters
  pverifiedOf,
  pwitnessSetOf,
  pviewOf,
  pbool,
  psummary,
  pint,
  pbytes,
  pitems,
  pbytesD,
) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Midgard.Lib.Data (pat, pcaseList, pconstr, pconstrFields, pconstrOf, pguard, (#&&))
import Midgard.Lib.NativeTx.Compact (NativeTxBodyCompact (..), TxCompactView (..))
import Midgard.Lib.NativeTx.FieldAccess.Views
import Plutarch.Prelude hiding ((#&&), (#||))
import Plutarch.Unsafe (punsafeCoerce)
import PlutusLedgerApi.V3
import PlutusTx.Builtins qualified as Builtins
import Testing.Tx (adaValue, value)

-- Bytes -------------------------------------------------------------------------

bs :: Int -> Word8 -> ByteString
bs = BS.replicate

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | Big-endian, @w@ bytes.
be :: Int -> Integer -> ByteString
be w n = BS.pack [fromInteger ((n `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

zero32 :: ByteString
zero32 = bs 32 0

-- | §5.1 @definite_bytes@, minimal width.
encItem :: ByteString -> ByteString
encItem b
  | n < 24 = BS.cons (fromIntegral (64 + n)) b
  | n < 256 = BS.pack [0x58, fromIntegral n] <> b
  | otherwise = BS.cons 0x59 (be 2 (toInteger n)) <> b
  where
    n = BS.length b

-- | §5.1 @definite_array_header@, minimal width.
arrayHeader :: Int -> ByteString
arrayHeader n
  | n < 24 = BS.singleton (fromIntegral (128 + n))
  | n < 256 = BS.pack [0x98, fromIntegral n]
  | otherwise = BS.cons 0x99 (be 2 (toInteger n))

fieldOf :: [ByteString] -> ByteString
fieldOf items = arrayHeader (length items) <> mconcat (encItem <$> items)

-- | @chunk_bytes_k@.
k :: Int
k = 15_148

-- | §8.4's split.
split :: ByteString -> [ByteString]
split b
  | BS.length b <= k = [b]
  | otherwise = BS.take k b : split (BS.drop k b)

-- Sources -----------------------------------------------------------------------

{- | A transaction by the preimages of the fields that matter (every other
field commits to 32 zero bytes), with the witness set's commitments given
apart when they are not those of the preimages.
-}
data Source = Source
  { preimages :: [(Integer, ByteString)]
  , witnessOverride :: Maybe (ByteString, ByteString, ByteString)
  -- ^ address, script and redeemer witness commitments
  , txId :: ByteString
  }

source :: [(Integer, ByteString)] -> Source
source ps = Source {preimages = ps, witnessOverride = Nothing, txId = blake ("tx" <> mconcat (snd <$> ps))}

commitmentOf :: Source -> Integer -> ByteString
commitmentOf s i = maybe zero32 blake (lookup i s.preimages)

txIdOf :: Source -> ByteString
txIdOf s = s.txId

witnessParts :: Source -> (ByteString, ByteString, ByteString)
witnessParts s = case s.witnessOverride of
  Just parts -> parts
  Nothing -> (commitmentOf s 7, commitmentOf s 6, commitmentOf s 8)

-- | @NativeTxWitnessSetCompact@: address, script and redeemer witnesses.
witnessD :: Source -> Data
witnessD s = let (a, b, c) = witnessParts s in Constr 0 [B a, B b, B c]

-- | The hash of the witness set's encoding.
witnessHash :: Source -> ByteString
witnessHash s = let (a, b, c) = witnessParts s in blake ("\x83\x58\x20" <> a <> "\x58\x20" <> b <> "\x58\x20" <> c)

-- | @VerifiedTxSourceView@ with a normal validity code.
verifiedD :: Source -> ByteString -> Data
verifiedD s witnessSetHash =
  Constr
    0
    [ B s.txId
    , I 1
    , Constr
        0
        [ Constr 0 ([B (commitmentOf s i) | i <- [0 .. 2]] <> [I 0, I (-1), I (-1)] <> [B (commitmentOf s i) | i <- [3 .. 5]] <> [B zero32, B zero32, I 255])
        , B witnessSetHash
        , Constr 0 [I 0]
        ]
    ]

-- Carriage ----------------------------------------------------------------------

inlineC :: ByteString -> Data
inlineC b = Constr 0 [B b]

rawC :: Integer -> Data
rawC i = Constr 1 [I i]

certifiedC :: Integer -> [Integer] -> Data
certifiedC c is = Constr 2 [I c, List (I <$> is)]

fpH, publisherKey :: ByteString
fpH = bs 28 0x33
publisherKey = bs 28 0x66

tid :: Word8 -> TxId
tid = TxId . toBuiltin . bs 32

inline :: Data -> OutputDatum
inline d = OutputDatum (Datum (dataToBuiltinData d))

-- | A raw carriage UTxO at a key address: reference input @n@ of transaction @44..@.
rawIn :: Integer -> Data -> TxInInfo
rawIn n d = TxInInfo (TxOutRef (tid 0x44) n) (TxOut (Address (PubKeyCredential (PubKeyHash (toBuiltin publisherKey))) Nothing) (adaValue 2_000_000) (inline d) Nothing)

-- | A certificate UTxO holding @quantity@ of the certificate token (0 for none).
certIn :: Integer -> Data -> TxInInfo
certIn quantity d =
  TxInInfo
    (TxOutRef (tid 0x40) 0)
    ( TxOut
        (Address (ScriptCredential (ScriptHash (toBuiltin fpH))) Nothing)
        (if quantity == 0 then adaValue 2_000_000 else value 2_000_000 [(CurrencySymbol (toBuiltin fpH), TokenName "MIDGARD_FIELD_PREIMAGE_CERT", quantity)])
        (inline d)
        Nothing
    )

-- | The certificate datum of a field: owner, tx-id, index, hash, total, digests.
certDatum :: Source -> Integer -> Data
certDatum s i =
  let p = maybe "" id (lookup i s.preimages)
   in Constr 0 [B publisherKey, B s.txId, I i, B (blake p), I (toInteger (BS.length p)), List (B . blake <$> split p)]

-- | The chunks of a preimage as raw UTxOs @0, 1, ..@ of transaction @44..@.
chunkIns :: ByteString -> [TxInInfo]
chunkIns p = [rawIn n (B c) | (n, c) <- zip [0 ..] (split p)]

-- | The certificate (index 0) and the chunks (1, 2, ..), and the carriage naming them.
chunkedRefs :: Source -> Integer -> ([TxInInfo], Data)
chunkedRefs s i =
  let p = maybe "" id (lookup i s.preimages)
      chunks = chunkIns p
   in (certIn 1 (certDatum s i) : chunks, certifiedC 0 [1 .. toInteger (length chunks)])

-- Views as data -----------------------------------------------------------------

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

wholeD, provisionalD :: ByteString -> Integer -> Integer -> Data
wholeD b count stride = Constr 0 [B b, I count, I stride]
provisionalD b count stride = Constr 2 [B b, I count, I stride]

chunkedD :: [ByteString] -> [ByteString] -> Integer -> Integer -> Data
chunkedD chunks digests count stride = Constr 1 [List (B <$> chunks), List (B <$> digests), I count, I stride]

-- Checkpoints -------------------------------------------------------------------

-- | §10.3: @86@, tx-id, field index, total, count, next index, offset.
walkCheckpoint :: ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
walkCheckpoint t fi total count next offset =
  "\x86\x58\x20" <> t <> "\x41" <> be 1 fi <> mconcat ["\x43" <> be 3 x | x <- [total, count, next, offset]]

-- | @87@, tx-id, field index, commitment, total, declared count, next index, offset.
grammarCheckpoint :: ByteString -> Integer -> ByteString -> Integer -> Integer -> Integer -> Integer -> ByteString
grammarCheckpoint t fi c total declared next offset =
  "\x87\x58\x20" <> t <> "\x41" <> be 1 fi <> "\x58\x20" <> c <> mconcat ["\x43" <> be 3 x | x <- [total, declared, next, offset]]

walkDigest, grammarDigest :: ByteString -> ByteString
walkDigest enc = blake ("MidgardFieldWalkCheckpointV1" <> enc)
grammarDigest enc = blake ("MidgardFieldGrammarCheckpointV1" <> enc)

-- Adapters ----------------------------------------------------------------------

pint :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
pint n xs = pasInt # pat n xs

pbytes :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
pbytes n xs = pasByteStr # pat n xs

pitems :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
pitems n xs = pasList # pat n xs

pbytesD :: Term s PByteString -> Term s PData
pbytesD b = pforgetData (pdata b)

pbool :: Term s PBool -> Term s PData
pbool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

-- | A @VerifiedTxSourceView@ read by position.
pverifiedOf :: Term s PData -> (Verified s -> Term s r) -> Term s r
pverifiedOf d f =
  plet (pconstrFields d) $ \fields ->
    plet (pconstrFields (pat 2 fields)) $ \compact ->
      plet (pconstrFields (pat 0 compact)) $ \body ->
        f
          Verified
            { verifiedTxId = pbytes 0 fields
            , verifiedCompact =
                TxCompactView
                  { body =
                      NativeTxBodyCompact
                        { spendInputsHash = pbytes 0 body
                        , referenceInputsHash = pbytes 1 body
                        , outputsHash = pbytes 2 body
                        , fee = pint 3 body
                        , validityIntervalStart = pint 4 body
                        , validityIntervalEnd = pint 5 body
                        , requiredObserversHash = pbytes 6 body
                        , requiredSignersHash = pbytes 7 body
                        , mintHash = pbytes 8 body
                        , scriptIntegrityHash = pbytes 9 body
                        , auxiliaryDataHash = pbytes 10 body
                        , networkId = pint 11 body
                        }
                  , witnessSetHash = pbytes 1 compact
                  , validityCode = pcon PNothing
                  }
            }

{- | A @NativeTxWitnessSetCompact@ given as data, as a caller holds it: the
bytes it decodes from (@encode_native_tx_witness_set_compact@, which fails on
a hash that is not 32 bytes), through the library's constructor. Unlike the
Aiken door, which encodes only for a witness-set field, this runs for every
field: a caller decodes its witness set before it opens any field.
-}
pwitnessSetOf :: Term s PData -> (WitnessSet s -> Term s r) -> Term s r
pwitnessSetOf d f =
  plet (pconstrFields d) $ \fields ->
    plet (pbytes 0 fields) $ \a ->
      plet (pbytes 1 fields) $ \b ->
        plet (pbytes 2 fields) $ \c ->
          pguard (plengthBS # a #== 32 #&& plengthBS # b #== 32 #&& plengthBS # c #== 32) $
            pwitnessSet (pconstant "\x83\x58\x20" <> a <> pconstant "\x58\x20" <> b <> pconstant "\x58\x20" <> c) f

-- | @header_len_for_count@: 1, 2 or 3; a count outside 0 to 65,535 fails.
pheaderLenForCount :: Term s (PInteger :--> PInteger)
pheaderLenForCount = phoistAcyclic $ plam $ \count ->
  pguard (0 #<= count) $
    pif (count #<= 23) 1 (pif (count #<= 255) 2 (pguard (count #<= pconstant maxFieldItemCount) 3))

{- | A @FieldViewV1@ given as data: @Whole@ (0), @Chunked@ (1) or
@ProvisionalWhole@ (2). Each part is computed where it is read, as the Aiken
accessors compute it.
-}
pviewOf :: Term s PData -> (FieldView s -> Term s r) -> Term s r
pviewOf d f =
  pconstr d $ \tag fields ->
    plet (tag #== 1) $ \chunked ->
      plet (pasInt # pif chunked (pat 2 fields) (pat 1 fields)) $ \count ->
        plet (pasInt # pif chunked (pat 3 fields) (pat 2 fields)) $ \stride ->
          let bytes = pbytes 0 fields
              chunks = pitems 0 fields
           in -- The readers are bound once; the length and the header width are computed where they are read.
              plet (pif chunked (preadChunkedRange # chunks # pitems 1 fields) (pwholeReadRange # bytes # (plengthBS # bytes))) $ \readRange ->
                plet (pif chunked (pchunkedByteAt # readRange) (punsafeCoerce (pindexBS # bytes))) $ \byteAt ->
                    f
                      FieldView
                        { fvStride = stride
                        , fvDeclared = count
                        , fvHeaderLen = pheaderLenForCount # count
                        , fvTotal = pif chunked (plengths # chunks) (plengthBS # bytes)
                        , fvProvisional = pif chunked (stride #== 0) (tag #== 2)
                        , fvRead = readRange
                        , fvByteAt = byteAt
                        }
  where
    plengths = pfix $ \self -> plam $ \xs -> pcaseList xs 0 (\x rest -> plengthBS # (pasByteStr # x) + self # rest)

-- | @ViewSummary@: what the accessors say about a view, and the item at @read@ when it is not negative.
psummary :: FieldView s -> Term s PInteger -> Term s PData
psummary view read =
  pconstrOf
    0
    [ pbool view.fvProvisional
    , pforgetData (pdata (pif view.fvProvisional (pprovisionalFieldItemCount view) (pfieldItemCount view)))
    , pforgetData (pdata view.fvStride)
    , pforgetData (pdata view.fvTotal)
    , pforgetData (pdata view.fvHeaderLen)
    , pbytesD (pif (0 #<= read) (pfieldItemAt view read) (pconstant ""))
    ]
