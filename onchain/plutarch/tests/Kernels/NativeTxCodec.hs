{- | The native-transaction codec kernel (lane K011) against its Aiken
functions, through the probes of
@tests/fixtures/aiken-kernel-probes/validators/native_tx_codec.ak@: the head
readers of @codec@ and @preimages@, the output, address, versioned-script and
address-witness decoders and the output and witness encoders of
@components@, and the field-5 policy item decoder of @preimages@.

Every expected value comes from the model below, a line-by-line reading of
the Aiken source in Haskell, never from the port. The model is held to
literal vectors first.
-}
module Kernels.NativeTxCodec (tests) where

import Control.Monad (guard, unless)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (groupBy, stripPrefix)
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word8)
import Kernels.Cbor.Batch (Family, probes)
import Midgard.Lib.Data (pat, pconstrFields, pconstrOf, pmapData)
import Midgard.Lib.NativeTx.Codec.Heads
import Midgard.Lib.NativeTx.Components.Decode
import Midgard.Lib.NativeTx.Components.Encode
import Midgard.Lib.NativeTx.Preimages (pdecodeMintPolicyItemCbor)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

-- The model -----------------------------------------------------------------------

type Bytes = ByteString

-- | @byte_at@: nothing for an index outside the bytes.
byteAt :: Bytes -> Integer -> Maybe Integer
byteAt b i
  | i < 0 || i >= toInteger (BS.length b) = Nothing
  | otherwise = Just (toInteger (BS.index b (fromInteger i)))

-- | @expect_byte@.
expectByte :: Bytes -> Integer -> Integer -> Maybe Integer
expectByte b i v = do
  x <- byteAt b i
  guard (x == v)
  pure (i + 1)

-- | @slice_len@ for a length from 0: the builtin slice, which clamps.
sliceLen :: Bytes -> Integer -> Integer -> Bytes
sliceLen b off n = BS.take (fromInteger n) (BS.drop (fromInteger off) b)

len :: Bytes -> Integer
len = toInteger . BS.length

-- | The @n@ bytes after the head byte at @off@, big-endian, each read by @byte_at@.
argument :: Bytes -> Integer -> Integer -> Maybe Integer
argument b off n = foldl (\acc v -> acc * 256 + v) 0 <$> mapM (\i -> byteAt b (off + i)) [1 .. n]

-- | Additional information 24 to 27: the argument's width and the largest value a narrower head holds.
widthOf :: Integer -> Maybe (Integer, Integer)
widthOf info = lookup info [(24, (1, 23)), (25, (2, 0xff)), (26, (4, 0xffff)), (27, (8, 0xffffffff))]

{- | A head of major type @major@ (its initial byte): @decode_uint_at@,
@decode_definite_array_header_at@ and the like. @widest@ is the largest
additional information read (26 or 27), @canonical@ refuses a value a
narrower head holds.
-}
headAt :: Integer -> Integer -> Bool -> Bytes -> Integer -> Maybe (Integer, Integer)
headAt major widest canonical b off = do
  tag <- byteAt b off
  let info = tag - major
  guard (0 <= info && info <= widest)
  if info <= 23
    then pure (off + 1, info)
    else do
      (n, below) <- widthOf info
      v <- argument b off n
      guard (not canonical || v > below)
      pure (off + 1 + n, v)

uintAt, canonicalUintAt, arrayHeaderAt, mapHeaderAt, canonicalMapHeaderAt :: Bytes -> Integer -> Maybe (Integer, Integer)
uintAt = headAt 0 27 False
canonicalUintAt = headAt 0 27 True
arrayHeaderAt = headAt 128 26 False
mapHeaderAt = headAt 160 26 False
canonicalMapHeaderAt = headAt 160 26 True

-- | @decode_canonical_int_at@.
canonicalIntAt :: Bytes -> Integer -> Maybe (Integer, Integer)
canonicalIntAt b off = do
  tag <- byteAt b off
  if tag <= 27
    then canonicalUintAt b off
    else do
      guard (32 <= tag)
      (next, n) <- headAt 32 27 True b off
      pure (next, -1 - n)

-- | @decode_definite_bytes_at@ (@canonical@ False) and @decode_canonical_bytes_at@.
bytesAt :: Bool -> Bytes -> Integer -> Maybe (Integer, Bytes)
bytesAt canonical b off = do
  (payload, n) <- headAt 64 26 canonical b off
  pure (payload + n, sliceLen b payload n)

-- Addresses, outputs, scripts, witnesses.

data Credential = Credential {isScript :: Bool, hash :: Bytes}

data Address = Address
  { protected :: Bool
  , network :: Integer
  , payment :: Credential
  , stake :: Maybe Credential
  }

-- | @decode_midgard_address_payload@.
addressPayload :: Bytes -> Integer -> Integer -> Maybe Address
addressPayload b off n = do
  guard (n == 29 || n == 57)
  header <- byteAt b off
  let t = header `div` 16
      nibble = header - t * 16
  stakeCredential <-
    if n == 57
      then do
        guard (t <= 3)
        pure (Just (Credential (t == 2 || t == 3) (sliceLen b (off + 29) 28)))
      else do
        guard (t == 6 || t == 7)
        pure Nothing
  pure
    Address
      { protected = nibble >= 8
      , network = if nibble >= 8 then nibble - 8 else nibble
      , payment = Credential (t `elem` [1, 3, 7]) (sliceLen b (off + 1) 28)
      , stake = stakeCredential
      }

-- | @decode_midgard_address_at@.
addressAt :: Bytes -> Integer -> Maybe (Integer, Address)
addressAt b off = do
  _ <- expectByte b off 88
  n <- byteAt b (off + 1)
  a <- addressPayload b (off + 2) n
  pure (off + 2 + n, a)

data Script = Script {language :: Integer, scriptBytes :: Bytes}

-- | @decode_midgard_versioned_script_at@.
versionedScriptAt :: Bytes -> Integer -> Maybe (Integer, Script)
versionedScriptAt b off = do
  o <- expectByte b off 130
  first <- byteAt b o
  (o', tag) <-
    if first == 0 || first == 3
      then pure (o + 1, first)
      else do
        guard (first == 24)
        v <- byteAt b (o + 1)
        pure (o + 2, v)
  (end, bytes) <- bytesAt False b o'
  guard (tag `elem` [0, 3, 128])
  pure (end, Script tag bytes)

data Output = Output
  { oAddress :: Address
  , oLovelace :: Integer
  , oAssets :: [(Bytes, Integer)]
  , oDatum :: Maybe Bytes
  , oScript :: Maybe Script
  }

-- | @decode_midgard_value_at@: the offset after it, the lovelace and the assets.
valueAt :: Bytes -> Integer -> Maybe (Integer, Integer, [(Bytes, Integer)])
valueAt b off = do
  o <- expectByte b off 130
  (o, coin) <- uintAt b o
  (o, policies) <- mapHeaderAt b o
  (o, as) <- policiesAt o policies
  pure (o, coin, as)
  where
    policiesAt o remaining
      | remaining <= 0 = Just (o, [])
      | otherwise = do
          _ <- expectByte b o 88
          _ <- expectByte b (o + 1) 28
          let policy = sliceLen b (o + 2) 28
          (o', count) <- mapHeaderAt b (o + 30)
          guard (count > 0)
          (o', these) <- quantitiesAt policy o' count
          (o', rest) <- policiesAt o' (remaining - 1)
          pure (o', these <> rest)
    quantitiesAt policy o remaining
      | remaining <= 0 = Just (o, [])
      | otherwise = do
          (o', name) <- bytesAt False b o
          guard (BS.length name <= 32)
          (o', q) <- uintAt b o'
          guard (q > 0)
          (o', rest) <- quantitiesAt policy o' (remaining - 1)
          pure (o', (policy <> name, q) : rest)

-- | @decode_midgard_tx_output_cbor@.
decodeOutput :: Bytes -> Maybe Output
decodeOutput b = do
  tag <- byteAt b 0
  guard (162 <= tag && tag <= 164)
  let entries = tag - 160
  o <- expectByte b 1 0
  (o, a) <- addressAt b o
  o <- expectByte b o 1
  (o, coin, as) <- valueAt b o
  let output = Output a coin as
  if entries == 2
    then guard (o == len b) >> pure (output Nothing Nothing)
    else do
      key <- byteAt b o
      if key == 2
        then do
          (o, d) <- bytesAt False b (o + 1)
          if entries == 3
            then guard (o == len b) >> pure (output (Just d) Nothing)
            else do
              guard (entries == 4)
              o <- expectByte b o 3
              (o, s) <- versionedScriptAt b o
              guard (o == len b)
              pure (output (Just d) (Just s))
        else do
          guard (key == 3 && entries == 3)
          (o, s) <- versionedScriptAt b (o + 1)
          guard (o == len b)
          pure (output Nothing (Just s))

-- | @decode_midgard_tx_output_network_id_cbor@.
decodeNetworkId :: Bytes -> Maybe Integer
decodeNetworkId b = do
  tag <- byteAt b 0
  guard (162 <= tag && tag <= 164)
  o <- expectByte b 1 0
  (_, a) <- addressAt b o
  pure a.network

-- | @decode_midgard_address_witness_cbor@.
decodeWitness :: Bytes -> Maybe (Bytes, Bytes)
decodeWitness b = do
  o <- expectByte b 0 130
  (o, key) <- bytesAt False b o
  guard (BS.length key == 32)
  (o, signature) <- bytesAt False b o
  guard (BS.length signature == 64 && o == len b)
  pure (key, signature)

-- | @decode_mint_policy_item_cbor@.
decodeMintItem :: Bytes -> Maybe (Bytes, [(Bytes, Integer)])
decodeMintItem b = do
  o <- expectByte b 0 130
  (o, policy) <- bytesAt True b o
  guard (BS.length policy == 28)
  (o, count) <- canonicalMapHeaderAt b o
  guard (count > 0)
  (o, as) <- assetsAt o count Nothing
  guard (o == len b)
  pure (policy, as)
  where
    assetsAt o remaining previous
      | remaining <= 0 = Just (o, [])
      | otherwise = do
          (o', name) <- bytesAt True b o
          guard (BS.length name <= 32)
          guard (maybe True (< name) previous)
          (o', q) <- canonicalIntAt b o'
          guard (q /= 0)
          (o', rest) <- assetsAt o' (remaining - 1) (Just name)
          pure (o', (name, q) : rest)

-- Encoders.

-- | The shortest head of an argument up to @2^64 - 1@ for a major type's initial byte.
cborHead :: Integer -> Integer -> Bytes
cborHead major n
  | n <= 23 = byte (major + n)
  | n <= 0xff = byte (major + 24) <> big 1 n
  | n <= 0xffff = byte (major + 25) <> big 2 n
  | n <= 0xffffffff = byte (major + 26) <> big 4 n
  | otherwise = byte (major + 27) <> big 8 n
  where
    byte = BS.singleton . fromInteger
    big w v = BS.pack [fromInteger ((v `shiftR` (8 * i)) `mod` 256) | i <- [w - 1, w - 2 .. 0]]

-- | @encode_definite_bytes@.
encodeBytes :: Bytes -> Bytes
encodeBytes b = cborHead 64 (len b) <> b

-- | @cbor.serialise@ of an integer, which is @serialiseData@ of it.
serialiseInt :: Integer -> Bytes
serialiseInt n = Builtins.fromBuiltin (Builtins.serialiseData (Builtins.mkI n))

-- | @encode_midgard_address@.
encodeAddress :: Address -> Maybe Bytes
encodeAddress a = do
  guard (0 <= a.network && a.network <= 7)
  payHash <- h28 a.payment.hash
  let script c = if c.isScript then 1 else 0
      kind = maybe (6 + script a.payment) (\s -> script a.payment + 2 * script s) a.stake
      header = kind * 16 + a.network + (if a.protected then 8 else 0)
  stakeHash <- maybe (pure "") (h28 . (.hash)) a.stake
  pure (BS.singleton (fromInteger header) <> payHash <> stakeHash)
  where
    h28 h = h <$ guard (BS.length h == 28)

-- | @encode_midgard_versioned_script@.
encodeScript :: Script -> Bytes
encodeScript s = "\x82" <> serialiseInt s.language <> encodeBytes s.scriptBytes

-- | @encode_midgard_tx_output@.
encodeOutput :: Output -> Maybe Bytes
encodeOutput o = do
  addressBytes <- encodeAddress o.oAddress
  guard (o.oLovelace >= 0)
  mapM_ (\(u, q) -> guard (BS.length u >= 28 && BS.length u <= 60 && q > 0)) o.oAssets
  let groups = groupBy (\x y -> BS.take 28 (fst x) == BS.take 28 (fst y)) o.oAssets
      group g = encodeBytes (BS.take 28 (fst (head g))) <> cborHead 160 (toInteger (length g)) <> mconcat [encodeBytes (BS.drop 28 u) <> serialiseInt q | (u, q) <- g]
      entries = 2 + (if isJust o.oDatum then 1 else 0) + (if isJust o.oScript then 1 else 0)
  pure $
    BS.singleton (160 + entries)
      <> "\x00"
      <> encodeBytes addressBytes
      <> "\x01\x82"
      <> serialiseInt o.oLovelace
      <> cborHead 160 (toInteger (length groups))
      <> foldMap group groups
      <> maybe "" (("\x02" <>) . encodeBytes) o.oDatum
      <> maybe "" (("\x03" <>) . encodeScript) o.oScript

-- | @encode_midgard_address_witness@.
encodeWitness :: Bytes -> Bytes -> Maybe Bytes
encodeWitness key signature = do
  guard (BS.length key == 32 && BS.length signature == 64)
  pure ("\x82" <> encodeBytes key <> encodeBytes signature)

-- The model as data --------------------------------------------------------------

none :: Data
none = Constr 1 []

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

credentialD :: Credential -> Data
credentialD c = Constr (if c.isScript then 1 else 0) [B c.hash]

addressD :: Address -> Data
addressD a = Constr 0 [boolD a.protected, I a.network, credentialD a.payment, maybe none (\s -> Constr 0 [credentialD s]) a.stake]

scriptD :: Script -> Data
scriptD s = Constr 0 [Constr (case s.language of 0 -> 0; 3 -> 1; _ -> 2) [], B s.scriptBytes]

outputD :: Output -> Data
outputD o =
  Constr
    0
    [ addressD o.oAddress
    , Constr 0 [I o.oLovelace, Map [(B u, I q) | (u, q) <- o.oAssets]]
    , maybe none (\d -> Constr 0 [B d]) o.oDatum
    , maybe none (\s -> Constr 0 [scriptD s]) o.oScript
    ]

headD :: (Integer, Integer) -> Data
headD (next, v) = Constr 0 [I next, I v]

-- | 'Returns' the model's value, or 'Fails' where the model has none.
expecting :: (a -> Data) -> Maybe a -> Want
expecting f = maybe Fails (Returns . f)

-- Literal vectors for the model -------------------------------------------------

modelVectors :: TestTree
modelVectors =
  testCase "the model gives the literal vectors" $ do
    uintAt "\x1b\x00\x00\x00\x01\x00\x00\x00\x00" 0 @?= Just (9, 4294967296)
    uintAt "\x18\x05" 0 @?= Just (2, 5)
    canonicalUintAt "\x18\x05" 0 @?= Nothing
    canonicalUintAt "\x18\x18" 0 @?= Just (2, 24)
    canonicalUintAt "\x1c" 0 @?= Nothing
    canonicalIntAt "\x20" 0 @?= Just (1, -1)
    canonicalIntAt "\x38\x18" 0 @?= Just (2, -25)
    canonicalIntAt "\x38\x17" 0 @?= Nothing
    canonicalIntAt "\x1f" 0 @?= Nothing
    arrayHeaderAt "\x9a\x00\x00\x00\x01" 0 @?= Just (5, 1)
    arrayHeaderAt "\x9b\x00\x00\x00\x00\x00\x00\x00\x01" 0 @?= Nothing
    mapHeaderAt "\xaa\xa3" 1 @?= Just (2, 3)
    canonicalMapHeaderAt "\xb9\x00\xff" 0 @?= Nothing
    canonicalMapHeaderAt "\xb9\x01\x00" 0 @?= Just (3, 256)
    bytesAt True "\x58\x17" 0 @?= Nothing
    bytesAt False "\x43\x01" 0 @?= Just (4, "\x01")
    (encodeBytes <$> [bs 23 1, bs 24 1]) @?= ["\x57" <> bs 23 1, "\x58\x18" <> bs 24 1]
    serialiseInt (2 ^ (64 :: Integer)) @?= "\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00"
    serialiseInt 24 @?= "\x18\x18"
    -- A key address of network 1 with no stake part (header 0x61).
    (addressD <$> addressPayload ("\x61" <> bs 28 7) 0 29) @?= Just (Constr 0 [boolD False, I 1, Constr 0 [B (bs 28 7)], none])
    -- A script payment with a key stake part, protected, network 2 (header 0x1a).
    (addressD <$> addressPayload ("\x1a" <> bs 28 7 <> bs 28 8) 0 57) @?= Just (Constr 0 [boolD True, I 2, Constr 1 [B (bs 28 7)], Constr 0 [Constr 0 [B (bs 28 8)]]])
    (encodeOutput (Output keyAddress 2 [] Nothing Nothing)) @?= Just ("\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0")
    (decodeOutput ("\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0") <&&> (.oLovelace)) @?= Just 2
    decodeMintItem ("\x82\x58\x1c" <> bs 28 9 <> "\xa1\x41\x61\x20") @?= Just (bs 28 9, [("a", -1)])
  where
    (<&&>) = flip fmap

bs :: Int -> Word8 -> Bytes
bs = BS.replicate

-- Inputs ------------------------------------------------------------------------

-- | Argument bytes after a head: none, then each width at, under and over its boundaries.
tails :: [Bytes]
tails =
  [ ""
  , "\x00"
  , "\x17"
  , "\x18"
  , "\xff"
  , "\x00\xff"
  , "\x01\x00"
  , "\x00\x00\xff\xff"
  , "\x00\x01\x00\x00"
  , "\x00\x00\xff"
  , "\x00\x00\x00\x00\xff\xff\xff\xff"
  , "\x00\x00\x00\x01\x00\x00\x00\x00"
  , "\xff\xff\xff\xff\xff\xff\xff"
  , "\xff\xff\xff\xff\xff\xff\xff\xff\xff"
  ]

-- | Every head byte before each tail at offset 0, a few after two bytes, and offsets out of range.
headInputs :: [(String, Bytes, Integer)]
headInputs =
  [ (show tag <> " then " <> show (BS.length t) <> " bytes " <> show (BS.unpack t), BS.cons tag t, 0)
  | tag <- [0 .. 255]
  , t <- tails
  ]
    <> [ ("after two bytes, " <> show tag <> " then " <> show (BS.length t) <> " bytes", "\xaa\xbb" <> BS.cons tag t, 2)
       | tag <- [0 .. 255]
       , t <- ["", "\x01", "\x00\x00\x01\x00\x00", "\x00\x00\x00\x01\x00\x00\x00\x00"]
       ]
    <> [("offset at the end", "\x01\x02", 2), ("negative offset", "\x01\x02", -1), ("no bytes", "", 0)]

headFamily :: (Bytes -> Integer -> Maybe (Integer, Integer)) -> [Family]
headFamily model =
  [
    ( "every head byte before each argument width"
    , [ ProbeCase (cost tag n) [B b, I off] (expecting headD (model b off))
      | (n, b, off) <- headInputs
      , let tag = if off == 0 && not (BS.null b) then BS.head b else 0xff
      ]
    )
  ]
  where
    -- The cost rows: one head of each width that the model accepts.
    cost tag n = (if (tag, n) `elem` costed then "cost: " else "") <> n
    costed = [(t, show t <> " then " <> show (BS.length x) <> " bytes " <> show (BS.unpack x)) | (t, x) <- [(0x05, ""), (0x18, "\x18"), (0x19, "\x01\x00"), (0x1a, "\x00\x01\x00\x00"), (0x1b, "\x00\x00\x00\x01\x00\x00\x00\x00"), (0x38, "\x18"), (0x45, ""), (0x58, "\x18"), (0x59, "\x01\x00"), (0x83, ""), (0x98, "\x18"), (0xa3, ""), (0xb8, "\x18"), (0xb9, "\x01\x00")]]

bytesFamily :: Bool -> [Family]
bytesFamily canonical =
  [
    ( "every head byte before each length width"
    , [ ProbeCase n [B b, I off] (expecting (\(next, p) -> Constr 0 [I next, B p]) (bytesAt canonical b off))
      | (n, b, off) <- headInputs
      ]
        <> [ ProbeCase ((if k == 24 && cut == 0 then "cost: " else "") <> "a payload of " <> show k <> " under its shortest head" <> extra) [B b, I 0] (expecting (\(next, p) -> Constr 0 [I next, B p]) (bytesAt canonical b 0))
           | k <- [0, 23, 24, 255, 256, 300]
           , (extra, cut) <- [("", 0), (", one byte short", 1)]
           , let b = BS.take (BS.length (encodeBytes (bs k 3)) - cut) (encodeBytes (bs k 3))
           ]
    )
  ]

-- Addresses: every header at each length around the two an address may have.
addressFamily :: [Family]
addressFamily =
  [
    ( "every header at each length"
    , [ ProbeCase ((if header == 0x61 && n == 29 then "cost: " else "") <> "header " <> show header <> ", " <> show n <> " bytes") [B b] (expecting addressD (addressPayload b 0 (len b)))
      | n <- [1, 28, 29, 30, 56, 57, 58]
      , header <- [0 .. 255]
      , let b = BS.cons header (BS.pack (take (n - 1) (cycle [1 .. 251])))
      ]
        <> [ProbeCase "no bytes" [B ""] Fails]
    )
  ]

keyAddress :: Address
keyAddress = Address False 1 (Credential False (bs 28 7)) Nothing

-- | Outputs the encoder accepts, of every entry count, address kind and value shape.
outputs :: [(String, Output)]
outputs =
  [ ("lovelace alone", Output keyAddress 2 [] Nothing Nothing)
  , ("a script address with a key stake part", Output (Address True 7 (Credential True (bs 28 1)) (Just (Credential False (bs 28 2)))) 1_000_000 [] Nothing Nothing)
  , ("a key address with a script stake part", Output (Address False 0 (Credential False (bs 28 3)) (Just (Credential True (bs 28 4)))) 24 [] Nothing Nothing)
  , ("both script, network 5", Output (Address False 5 (Credential True (bs 28 5)) (Just (Credential True (bs 28 6)))) 0 [] Nothing Nothing)
  , ("a script address alone, protected", Output (Address True 0 (Credential True (bs 28 9)) Nothing) 255 [] Nothing Nothing)
  , ("cost: two policies, three assets", Output keyAddress 2_000_000 [(policy 1 <> "a", 1), (policy 1 <> "b", 300), (policy 2 <> "", 70_000)] Nothing Nothing)
  , ("assets with a 32-byte name and a large quantity", Output keyAddress (2 ^ (40 :: Integer)) [(policy 3 <> bs 32 0x61, 2 ^ (63 :: Integer)), (policy 4 <> "x", 18_446_744_073_709_551_615)] Nothing Nothing)
  , ("a datum", Output keyAddress 5 [] (Just "\xd8\x79\x80") Nothing)
  , ("an empty datum", Output keyAddress 5 [] (Just "") Nothing)
  , ("a 300-byte datum", Output keyAddress 5 [(policy 1 <> "a", 1)] (Just (bs 300 0x42)) Nothing)
  , ("a native script", Output keyAddress 5 [] Nothing (Just (Script 0 "\x82\x00\x58\x1c")))
  , ("a Plutus V3 script", Output keyAddress 5 [] Nothing (Just (Script 3 (bs 30 0x4d))))
  , ("cost: a datum and a Midgard V1 script", Output keyAddress 5 [(policy 1 <> "a", 1)] (Just "\x01") (Just (Script 128 (bs 24 0x4e))))
  , ("an empty script", Output keyAddress 5 [] (Just "\x02") (Just (Script 3 "")))
  , ("twenty assets under one policy", Output keyAddress 9 [(policy 7 <> BS.singleton i, toInteger i + 1) | i <- [0 .. 19]] Nothing Nothing)
  , ("thirty policies", Output keyAddress 9 [(policy i <> "t", 1) | i <- [0 .. 29]] Nothing Nothing)
  ]

policy :: Word8 -> Bytes
policy i = BS.cons i (bs 27 0xcc)

encoded :: [(String, Bytes)]
encoded = [(n, b) | (n, o) <- outputs, Just b <- [encodeOutput o]]

{- | Encodings the encoder never writes that Aiken's decoder accepts: wider
heads, assets out of order, repeated policies and names, an empty policy map,
@18 00@ and @18 03@ for a language.
-}
lenient :: [(String, Bytes)]
lenient =
  [ ("lovelace under a wider head", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x1b\x00\x00\x00\x00\x00\x00\x00\x02\xa0")
  , ("the policy map under a wider head", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xb8\x00")
  , ("policies out of order and repeated", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa3" <> pol 2 <> "\xa1\x41\x61\x01" <> pol 1 <> "\xa1\x41\x61\x01" <> pol 2 <> "\xa1\x41\x61\x01")
  , ("names out of order, repeated, under wider heads", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa1" <> pol 1 <> "\xb9\x00\x03\x41\x62\x01\x58\x01\x61\x19\x00\x01\x41\x62\x01")
  , ("a 33-byte name", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa1" <> pol 1 <> "\xa1\x58\x21" <> bs 33 1 <> "\x01")
  , ("a zero quantity", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa1" <> pol 1 <> "\xa1\x41\x61\x00")
  , ("an empty asset map", "\xa2\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa1" <> pol 1 <> "\xa0")
  , ("a language as 18 00", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x03\x82\x18\x00\x41\x01")
  , ("a language as 18 03", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x03\x82\x18\x03\x41\x01")
  , ("a language as 18 01", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x03\x82\x18\x01\x41\x01")
  , ("a language as 19 0080", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x03\x82\x19\x00\x80\x41\x01")
  , ("a datum under a wider head", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x02\x59\x00\x01\x07")
  , ("a datum that runs past the end", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x02\x45\x07")
  , ("a script that runs past the end", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x03\x82\x03\x45\x07")
  , ("three entries, keys 2 then 3", "\xa3\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x02\x41\x07\x03\x82\x03\x40")
  , ("four entries, the script alone", "\xa4\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x03\x82\x03\x40")
  , ("four entries, datum then a key 4", "\xa4\x00\x58\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0\x02\x41\x07\x04\x82\x03\x40")
  , ("a 57-byte address of type 6", "\xa2\x00\x58\x39\x61" <> bs 56 7 <> "\x01\x82\x02\xa0")
  , ("a 29-byte address of type 0", "\xa2\x00\x58\x1d\x01" <> bs 28 7 <> "\x01\x82\x02\xa0")
  , ("an address of 30 bytes", "\xa2\x00\x58\x1e\x61" <> bs 29 7 <> "\x01\x82\x02\xa0")
  , ("an address under a 59 head", "\xa2\x00\x59\x00\x1d\x61" <> bs 28 7 <> "\x01\x82\x02\xa0")
  ]
  where
    pol i = "\x58\x1c" <> policy i

{- | Each encoding, truncated at every length, with a byte appended, and with
each byte replaced by its successor and by @ff@.
-}
mutations :: [(String, Bytes)]
mutations =
  concat
    [ [(m <> ", the first " <> show (BS.length p) <> " bytes", p) | p <- init (BS.inits b)]
        <> [(m <> ", a byte appended", BS.snoc b 0)]
        <> [ (m <> ", byte " <> show i <> " set to " <> show v, BS.take i b <> BS.singleton v <> BS.drop (i + 1) b)
           | i <- [0 .. BS.length b - 1]
           , v <- [BS.index b i + 1, 0xff]
           , v /= BS.index b i
           ]
    | (n, b) <- take 8 encoded <> lenient
    , let m = fromMaybe n (stripPrefix "cost: " n)
    ]

outputFamilies :: [Family]
outputFamilies =
  [ ("the encoder's outputs", [ProbeCase n [B b] (expecting outputD (decodeOutput b)) | (n, b) <- encoded])
  , ("lenient encodings", [ProbeCase n [B b] (expecting outputD (decodeOutput b)) | (n, b) <- lenient])
  , ("mutations", [ProbeCase n [B b] (expecting outputD (decodeOutput b)) | (n, b) <- mutations])
  ]

networkFamilies :: [Family]
networkFamilies =
  [ ("the encoder's outputs", [ProbeCase n [B b] (expecting I (decodeNetworkId b)) | (n, b) <- encoded])
  , ("lenient encodings", [ProbeCase n [B b] (expecting I (decodeNetworkId b)) | (n, b) <- lenient])
  , ("mutations", [ProbeCase n [B b] (expecting I (decodeNetworkId b)) | (n, b) <- mutations])
  ]

-- Versioned scripts: the array head, every language spelling, every byte-string head, at two offsets.
scriptFamily :: [Family]
scriptFamily =
  [
    ( "array heads, language spellings, byte-string heads"
    , [ ProbeCase
          ((if (h, l, s, prefix) == ("\x82", "\x03", "\x58\x18" <> bs 24 0x4d, "") then "cost: " else "") <> show (BS.unpack h, BS.unpack l, BS.length s, BS.length prefix))
          [B b, I (len prefix)]
          (expecting (\(next, sc) -> Constr 0 [I next, scriptD sc]) (versionedScriptAt b (len prefix)))
      | h <- ["\x82", "\x81", "\x83", "\x9f", ""]
      , l <- ["\x00", "\x03", "\x18\x00", "\x18\x03", "\x18\x80", "\x18\x01", "\x18", "\x01", "\x02", "\x04", "\x17", "\x19\x00\x80", "\x20"]
      , s <- ["\x40", "\x43\x01\x02\x03", "\x58\x18" <> bs 24 0x4d, "\x58\x03\x01\x02\x03", "\x59\x00\x03\x01\x02\x03", "\x5a\x00\x00\x00\x03\x01\x02\x03", "\x5b\x00\x00\x00\x00\x00\x00\x00\x03\x01\x02\x03", "\x45\x01", "\x80", ""]
      , prefix <- ["", "\xaa\xbb\xcc"]
      , let b = prefix <> h <> l <> s
      ]
        <> [ProbeCase "offset at the end" [B "\x82\x03\x40", I 3] Fails, ProbeCase "negative offset" [B "\x82\x03\x40", I (-1)] Fails]
    )
  ]

-- Address witnesses: each head width, each length around 32 and 64, trailing and missing bytes.
witnessFamily :: [Family]
witnessFamily =
  [
    ( "heads, lengths, ends"
    , [ ProbeCase ((if (a, kh, k, sh, s, t) == ("\x82", 0, 32, 0, 64, "") then "cost: " else "") <> show (BS.unpack a, kh, k, sh, s, BS.unpack t)) [B b] (expecting (\(x, y) -> Constr 0 [B x, B y]) (decodeWitness b))
      | a <- ["\x82", "\x83", "\x81"]
      , kh <- [0, 1, 2 :: Int]
      , k <- [31, 32, 33]
      , sh <- [0, 1 :: Int]
      , s <- [63, 64, 65]
      , t <- ["", "\x00"]
      , let b = a <> wide kh (bs k 0x11) <> wide sh (bs s 0x22) <> t
      ]
        <> [ProbeCase ("the first " <> show n <> " bytes") [B (BS.take n valid)] (expecting (\(x, y) -> Constr 0 [B x, B y]) (decodeWitness (BS.take n valid))) | n <- [0, 1, 2, 3, 34, 35, 36, 37, 100]]
    )
  ]
  where
    valid = "\x82\x58\x20" <> bs 32 0x11 <> "\x58\x40" <> bs 64 0x22
    -- A byte string under its shortest head, or a head one or two widths wider.
    wide :: Int -> Bytes -> Bytes
    wide 0 x = encodeBytes x
    wide 1 x = "\x59\x00" <> BS.singleton (fromIntegral (BS.length x)) <> x
    wide _ x = "\x5a\x00\x00\x00" <> BS.singleton (fromIntegral (BS.length x)) <> x

-- Field-5 policy items.
mintItems :: [(String, Bytes)]
mintItems =
  [ ("cost: one asset", item [asset "a" 1])
  , ("cost: three assets", item [asset "" 5, asset "a" (-1), asset "ab" 1_000_000])
  , ("a 32-byte name and the widest quantities", item [asset (bs 32 0x61) 18_446_744_073_709_551_615, asset (bs 32 0x62) (-18_446_744_073_709_551_616)])
  , ("twenty-four assets", "\x82\x58\x1c" <> bs 28 9 <> "\xb8\x18" <> mconcat [encodeBytes (BS.singleton i) <> "\x01" | i <- [0 .. 23]])
  , ("names equal", item [asset "a" 1, asset "a" 2])
  , ("names descending", item [asset "b" 1, asset "a" 2])
  , ("a name and its prefix", item [asset "ab" 1, asset "a" 2])
  , ("a 33-byte name", item [asset (bs 33 0x61) 1])
  , ("a zero quantity", item [asset "a" 0])
  , ("a quantity under a wider head", "\x82\x58\x1c" <> bs 28 9 <> "\xa1\x41\x61\x18\x05")
  , ("a negative quantity under a wider head", "\x82\x58\x1c" <> bs 28 9 <> "\xa1\x41\x61\x38\x05")
  , ("a quantity as a bignum", "\x82\x58\x1c" <> bs 28 9 <> "\xa1\x41\x61\xc2\x41\x01")
  , ("a name under a wider head", "\x82\x58\x1c" <> bs 28 9 <> "\xa1\x58\x01\x61\x01")
  , ("a policy under a wider head", "\x82\x59\x00\x1c" <> bs 28 9 <> "\xa1\x41\x61\x01")
  , ("a 27-byte policy", "\x82\x58\x1b" <> bs 27 9 <> "\xa1\x41\x61\x01")
  , ("a 29-byte policy", "\x82\x58\x1d" <> bs 29 9 <> "\xa1\x41\x61\x01")
  , ("no assets", "\x82\x58\x1c" <> bs 28 9 <> "\xa0")
  , ("the asset map under a wider head", "\x82\x58\x1c" <> bs 28 9 <> "\xb8\x01\x41\x61\x01")
  , ("an indefinite asset map", "\x82\x58\x1c" <> bs 28 9 <> "\xbf\x41\x61\x01\xff")
  , ("a trailing byte", item [asset "a" 1] <> "\x00")
  , ("an array of three", "\x83" <> BS.drop 1 (item [asset "a" 1]))
  , ("fewer assets than the head says", "\x82\x58\x1c" <> bs 28 9 <> "\xa2\x41\x61\x01")
  ]
  where
    asset n q = encodeBytes n <> serialiseInt q
    item as = "\x82\x58\x1c" <> bs 28 9 <> cborHead 160 (toInteger (length as)) <> mconcat as

mintFamilies :: [Family]
mintFamilies =
  [ ("items", [ProbeCase n [B b] (expecting mintD (decodeMintItem b)) | (n, b) <- mintItems])
  , ( "mutations of a three-asset item"
    , [ ProbeCase n [B b] (expecting mintD (decodeMintItem b))
      | (n, b) <-
          [("the first " <> show (BS.length p) <> " bytes", p) | p <- init (BS.inits three)]
            <> [ ("byte " <> show i <> " set to " <> show v, BS.take i three <> BS.singleton v <> BS.drop (i + 1) three)
               | i <- [0 .. BS.length three - 1]
               , v <- [BS.index three i + 1, BS.index three i - 1, 0xff, 0x00]
               , v /= BS.index three i
               ]
      ]
    )
  ]
  where
    three = snd (mintItems !! 1)
    mintD (p, as) = Constr 0 [B p, Map [(B n, I q) | (n, q) <- as]]

-- Encoder inputs: outputs as data, and how each departs from what the encoder accepts.
encoderOutputs :: [(String, Output)]
encoderOutputs =
  outputs
    <> [ (n, o)
       | (n, o) <-
          [ ("lovelace -1", (base 0) {oLovelace = -1})
          , ("lovelace 2^64 - 1", (base 0) {oLovelace = 18_446_744_073_709_551_615})
          , ("lovelace 2^64", (base 0) {oLovelace = 2 ^ (64 :: Integer)})
          , ("lovelace 2^70", (base 0) {oLovelace = 2 ^ (70 :: Integer)})
          , ("a quantity 2^64", (base 1) {oAssets = [(policy 1 <> "a", 2 ^ (64 :: Integer))]})
          , ("a quantity 0", (base 1) {oAssets = [(policy 1 <> "a", 0)]})
          , ("a quantity -1", (base 1) {oAssets = [(policy 1 <> "a", -1)]})
          , ("a 27-byte unit", (base 1) {oAssets = [(bs 27 1, 1)]})
          , ("a 28-byte unit", (base 1) {oAssets = [(bs 28 1, 1)]})
          , ("a 60-byte unit", (base 1) {oAssets = [(bs 60 1, 1)]})
          , ("a 61-byte unit", (base 1) {oAssets = [(bs 61 1, 1)]})
          , ("one policy in two runs", (base 1) {oAssets = [(policy 1 <> "a", 1), (policy 2 <> "a", 1), (policy 1 <> "b", 1)]})
          , ("assets out of order", (base 1) {oAssets = [(policy 2 <> "b", 1), (policy 2 <> "a", 1), (policy 1 <> "a", 1)]})
          , ("a bad unit after good ones", (base 1) {oAssets = [(policy 1 <> "a", 1), (policy 1 <> "b", 1), (bs 61 1, 1)]})
          , ("a zero quantity last", (base 1) {oAssets = [(policy 1 <> "a", 1), (policy 2 <> "b", 0)]})
          , ("network 8", (base 0) {oAddress = keyAddress {network = 8}})
          , ("network -1", (base 0) {oAddress = keyAddress {network = -1}})
          , ("a 27-byte payment hash", (base 0) {oAddress = keyAddress {payment = Credential False (bs 27 1)}})
          , ("a 29-byte stake hash", (base 0) {oAddress = keyAddress {stake = Just (Credential True (bs 29 1))}})
          , ("a 24-byte datum", (base 0) {oDatum = Just (bs 24 1)})
          , ("a 256-byte script and a datum", (base 0) {oDatum = Just "\x00", oScript = Just (Script 0 (bs 256 1))})
          ]
       ]
  where
    base :: Int -> Output
    base k = snd (outputs !! k)

encoderFamily :: [Family]
encoderFamily =
  [ ("outputs", [ProbeCase n [outputD o] (expecting B (encodeOutput o)) | (n, o) <- encoderOutputs])
  ]

witnessEncoderFamily :: [Family]
witnessEncoderFamily =
  [
    ( "key and signature lengths"
    , [ ProbeCase ((if (k, s) == (32, 64) then "cost: " else "") <> show k <> " and " <> show s <> " bytes") [Constr 0 [B (bs k 1), B (bs s 2)]] (expecting B (encodeWitness (bs k 1) (bs s 2)))
      | k <- [0, 31, 32, 33]
      , s <- [0, 63, 64, 65]
      ]
    )
  ]

-- The ports ---------------------------------------------------------------------

headPort :: (forall s. Term s PByteString -> Term s PInteger -> (Term s PInteger -> Term s PInteger -> Term s PData) -> Term s PData) -> (forall s. Term s (PBuiltinList PData :--> PData))
headPort reader = plam $ \a -> reader (pasByteStr # pat 0 a) (pasInt # pat 1 a) $ \next v -> pconstrOf 0 [pI next, pI v]

outputPort :: MidgardTxOutput s -> Term s PData
outputPort o = pconstrOf 0 [paddressData o.address, pconstrOf 0 [pI o.lovelace, pmapData # o.assets], o.datumCbor, o.scriptRef]

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "native-tx codec"
    [ modelVectors
    , testCase "every encoding the model writes decodes back to its output" $
        unless (and [fmap outputD (decodeOutput b) == Just (outputD o) | (_, o) <- outputs, Just b <- [encodeOutput o]]) (fail "the model's encoder and decoder disagree")
    , probes (title "decode_uint_at") (headPort pdecodeUintAt) (headFamily uintAt)
    , probes (title "decode_canonical_uint_at") (headPort pdecodeCanonicalUintAt) (headFamily canonicalUintAt)
    , probes (title "decode_canonical_int_at") (headPort pdecodeCanonicalIntAt) (headFamily canonicalIntAt)
    , probes (title "decode_definite_array_header_at") (headPort pdecodeDefiniteArrayHeaderAt) (headFamily arrayHeaderAt)
    , probes (title "decode_definite_map_header_at") (headPort pdecodeDefiniteMapHeaderAt) (headFamily mapHeaderAt)
    , probes (title "decode_canonical_map_header_at") (headPort pdecodeCanonicalMapHeaderAt) (headFamily canonicalMapHeaderAt)
    , probes
        "native_tx_components.decode_definite_bytes_at.mint"
        (plam $ \a -> pdecodeDefiniteBytesAt (pasByteStr # pat 0 a) (pasInt # pat 1 a) $ \next p -> pconstrOf 0 [pI next, pB p])
        (bytesFamily False)
    , probes
        (title "decode_canonical_bytes_at")
        (plam $ \a -> pdecodeCanonicalBytesAt (pasByteStr # pat 0 a) (pasInt # pat 1 a) $ \next p -> pconstrOf 0 [pI next, pB p])
        (bytesFamily True)
    , probes
        (title "decode_mint_policy_item_cbor")
        (plam $ \a -> pdecodeMintPolicyItemCbor (pasByteStr # pat 0 a) $ \p as -> pconstrOf 0 [pB p, pmapData # as])
        mintFamilies
    , probes
        (title "decode_midgard_address_bytes")
        (plam $ \a -> pdecodeMidgardAddressBytes (pasByteStr # pat 0 a) paddressData)
        addressFamily
    , probes
        (title "decode_midgard_tx_output_cbor")
        (plam $ \a -> pdecodeMidgardTxOutputCbor (pasByteStr # pat 0 a) outputPort)
        outputFamilies
    , probes
        (title "decode_midgard_tx_output_network_id_cbor")
        (plam $ \a -> pI (pdecodeMidgardTxOutputNetworkIdCbor # (pasByteStr # pat 0 a)))
        networkFamilies
    , probes
        (title "decode_midgard_versioned_script_at")
        (plam $ \a -> pdecodeMidgardVersionedScriptAt (pasByteStr # pat 0 a) (pasInt # pat 1 a) $ \next s -> pconstrOf 0 [pI next, pversionedScriptData s])
        scriptFamily
    , probes
        (title "decode_midgard_address_witness_cbor")
        (plam $ \a -> pdecodeMidgardAddressWitnessCbor (pasByteStr # pat 0 a) $ \w -> pconstrOf 0 [pB w.verificationKey, pB w.signature])
        witnessFamily
    , probes
        (title "encode_midgard_tx_output")
        (plam $ \a -> pB (pencodeMidgardTxOutput # pat 0 a))
        encoderFamily
    , probes
        (title "encode_midgard_address_witness")
        (plam $ \a -> plet (pconstrFields (pat 0 a)) $ \w -> pB (pencodeMidgardAddressWitness (pasByteStr # pat 0 w) (pasByteStr # pat 1 w)))
        witnessEncoderFamily
    ]
  where
    title f = "native_tx_codec." <> f <> ".mint"
