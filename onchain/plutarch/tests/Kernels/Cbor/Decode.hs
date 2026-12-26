{- | 'Midgard.Lib.Cbor.Deserialise' against @midgard/cbor_deserialise@.

Every input is run through the three live entries: @deserialise@ (the Data
bound, never failing), @expect_deserialise@ (the Data bound) and
@expect_deserialise_envelope@ (no bound). The expected outcome is the golden
row's where the Aiken golden file has the input, and otherwise the model's
("Kernels.Cbor.Model"), which is itself held to every golden row and, under
the Data bound, to plutus-core's own decoder. The main evidence for the
dispatch is the grid: every one of the 256 head bytes at every place the
decoder reads a head.
-}
module Kernels.Cbor.Decode (tests) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.ByteString.Short qualified as SBS
import Data.Maybe (fromMaybe)
import Data.Word (Word8)
import Kernels.Cbor.Batch (Family, probes)
import Kernels.Cbor.Goldens
import Kernels.Cbor.Model
import Midgard.Lib.Cbor.Deserialise (dataBound, envelopeBound, pdecode, pdeserialise)
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (serialiseScript)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, testCaseInfo)
import Testing.Probe (ProbeCase (..), Want (..))

-- Inputs -------------------------------------------------------------------------

ab :: Int -> ByteString
ab n = BS.replicate n 0xab

hexName :: ByteString -> String
hexName b
  | BS.length b <= 24 = Char8.unpack (Base16.encode b)
  | otherwise = Char8.unpack (Base16.encode (BS.take 12 b)) <> "..(" <> show (BS.length b) <> " bytes)"

-- | The values on both sides of every minimality boundary.
boundaries :: [Integer]
boundaries = [0, 23, 24, 255, 256, 65_535, 65_536, 4_294_967_295, 4_294_967_296, 18_446_744_073_709_551_615]

widthsFor :: Integer -> [Int]
widthsFor n = [w | w <- [0, 1, 2, 4, 8], fits w]
  where
    fits 0 = n < 24
    fits w = n < 2 ^ (8 * w)

-- | Every major type, every head width that holds each boundary value, non-minimal ones included.
heads :: [(String, ByteString)]
heads =
  [ (label m w n, encodeHead m w n <> payload m n)
  | m <- [0 .. 7]
  , n <- boundaries
  , w <- widthsFor n
  , sensible m n
  ]
    <> [("major " <> show m <> ", additional " <> show ai, BS.singleton (m * 32 + ai) <> BS.replicate 8 0) | m <- [0 .. 7], ai <- [28, 29, 30, 31]]
  where
    label m w n = "major " <> show m <> ", " <> show n <> " in " <> (if w == 0 then "the head" else show w <> " bytes")
    -- The content a head announces, where it fits in a test: bytes for a
    -- string, zeros for a list, pairs of zeros for a map, a list for a tag.
    payload :: Word8 -> Integer -> ByteString
    payload 2 n = BS.replicate (fromInteger n) 0x5a
    payload 3 n = BS.replicate (fromInteger n) 0x61
    payload 4 n = BS.replicate (fromInteger n) 0
    payload 5 n = BS.replicate (2 * fromInteger n) 0
    payload 6 _ = "\x80"
    payload _ _ = ""
    sensible m n = m `notElem` [2, 3, 4, 5] || n <= 256

-- | Tags: the constructor ranges at both ends, 102, the bignum tags in a long head, others.
tags :: [(String, ByteString)]
tags =
  [ ("tag " <> show t <> " in " <> show w <> " bytes", encodeHead 6 w t <> "\x80")
  | t <- [0, 2, 3, 23, 101, 102, 103, 120, 121, 127, 128, 255, 1279, 1280, 1400, 1401, 65_535]
  , w <- [1, 2, 4, 8]
  , t < 2 ^ (8 * w)
  , t /= 102
  ]
    <> [ ("tag 102, index " <> show ix <> " in " <> show w <> " bytes, " <> form, "\xd8\x66" <> open <> encodeHead 0 w ix <> "\x80" <> close)
       | ix <- [0, 23, 24, 127, 128, 255, 256, 18_446_744_073_709_551_615]
       , w <- widthsFor ix
       , (form, open, close) <- [("definite", "\x82", ""), ("indefinite", "\x9f", "\xff"), ("98 02", "\x98\x02", ""), ("9b 00..02", encodeHead 4 8 2, "")]
       ]
    <> [ ("tag 102 " <> label, "\xd8\x66" <> rest)
       | (label, rest) <-
           [ ("over one element", "\x81\x00")
           , ("over three elements", "\x83\x00\x80\x00")
           , ("over a map", "\xa1\x00\x80")
           , ("with a negative index", "\x82\x20\x80")
           , ("with a bignum index", "\x82\xc2\x41\x01\x80")
           , ("with fields that are a map", "\x82\x00\xa0")
           , ("with fields that are bytes", "\x82\x00\x40")
           , ("indefinite without its break", "\x9f\x00\x80")
           , ("indefinite with a third element", "\x9f\x00\x80\x00\xff")
           , ("with an indefinite index head", "\x82\x1f\x80")
           , ("with a reserved index head", "\x82\x1c\x80")
           ]
       ]
    -- An array head claiming another length over exactly an index and fields.
    <> [ ("tag 102 over an array head of " <> show n <> " in " <> show w <> " bytes, then two elements", "\xd8\x66" <> encodeHead 4 w n <> "\x00\x80")
       | n <- [0, 1, 3, 23, 24, 256]
       , w <- widthsFor n
       ]
    <> [("constructor 0 over " <> label, "\xd8\x79" <> rest) | (label, rest) <- [("an integer", "\x00"), ("bytes", "\x40"), ("a map", "\xa0"), ("an indefinite map", "\xbf\xff"), ("a constructor", "\xd8\x79\x80"), ("a break", "\xff")]]

-- | Byte strings and chunks at the 64-byte bound and beyond, and bignums.
strings :: [(String, ByteString)]
strings =
  [("a definite string of " <> show n, minimalHead 2 (toInteger n) <> ab n) | n <- [0, 1, 23, 24, 63, 64, 65, 255, 256, 1000]]
    <> [("a definite string of " <> show n <> " in an 8-byte head", encodeHead 2 8 (toInteger n) <> ab n) | n <- [0, 64, 65]]
    <> [("chunks of " <> show ns, "\x5f" <> mconcat [minimalHead 2 (toInteger n) <> ab n | n <- ns] <> "\xff") | ns <- [[], [0], [64], [65], [64, 64, 1], [1, 0, 2], [24, 63], [64, 65]]]
    <> [ ("a chunk that is " <> label, "\x5f" <> c <> "\xff")
       | (label, c) <- [("indefinite", "\x5f\xff"), ("text", "\x61\x61"), ("an integer", "\x00"), ("a list", "\x80"), ("a break of a list", "\x9f"), ("reserved", "\x5c")]
       ]
    <> [ (sign <> "bignum of " <> show n <> " bytes", BS.singleton t <> minimalHead 2 (toInteger n) <> BS.replicate n 0xff)
       | (sign, t) <- [("a ", 0xc2), ("a negative ", 0xc3)]
       , n <- [0, 1, 8, 9, 64, 65]
       ]
    <> [ (sign <> "bignum in chunks", BS.singleton t <> "\x5f\x41\x01\x58\x40" <> BS.replicate 64 0 <> "\xff")
       | (sign, t) <- [("a ", 0xc2), ("a negative ", 0xc3)]
       ]
    <> [ ("a bignum over " <> label, "\xc2" <> rest)
       | (label, rest) <- [("an integer", "\x00"), ("a list", "\x80"), ("text", "\x61\x01"), ("a bignum", "\xc2\x40"), ("nothing", ""), ("a reserved head", "\x5c")]
       ]

-- | Values with their serialisation, the expected value fixed by the value itself.
values :: [Data]
values =
  [ I 0
  , I (-1)
  , I (2 ^ (64 :: Int))
  , I (negate (2 ^ (64 :: Int)) - 1)
  , I (2 ^ (600 :: Int))
  , I (negate (2 ^ (600 :: Int)))
  , B ""
  , B (ab 64)
  , B (ab 65)
  , B (ab 129)
  , B (ab 1000)
  , List []
  , Map []
  , Constr 0 []
  , Constr 6 [I 1]
  , Constr 7 [B "x"]
  , Constr 127 []
  , Constr 128 [I 0]
  , Constr 1000 [List [I 1, I 2]]
  , Constr 18_446_744_073_709_551_615 []
  , List (replicate 24 (I 5))
  , List (replicate 256 (I 0))
  , Map [(I 0, I 0), (I 0, I 1), (B "k", List [])]
  , List [Constr 128 [], Map [(Constr 1000 [I (2 ^ (70 :: Int))], Constr 200 []), (I 0, List [Constr 18_446_744_073_709_551_615 [B (ab 65)]])]]
  , nested 100
  , contextLike
  ]
  where
    nested :: Int -> Data
    nested 0 = I 0
    nested k = List [nested (k - 1)]

-- | About the shape of a redeemer or control: a record of hashes, integers, a list of records.
contextLike :: Data
contextLike =
  Constr
    0
    [ B (BS.replicate 32 0x11)
    , I 1_000_000
    , Constr 1 [B (BS.replicate 28 0x22), I 42]
    , List [Constr 0 [B (BS.replicate 32 (fromIntegral i)), I (toInteger i)] | i <- [0 .. 9 :: Int]]
    , Map [(B "lovelace", I 5_000_000_000), (B "token", I 1)]
    ]

-- | Truncations at every byte, a string one byte past the end, trailing bytes.
edges :: [(String, ByteString)]
edges =
  [ ("cut at byte " <> show k <> " of " <> hexName whole, BS.take k whole)
  | whole <- cutWholes
  , k <- [0 .. BS.length whole - 1]
  ]
    <> [("one trailing byte after " <> hexName (serialise d), serialise d <> "\x00") | d <- take 12 values]
    <> [("a break after " <> hexName (serialise d), serialise d <> "\xff") | d <- take 6 values]
    <> [ ("a string claiming one byte past the end, " <> label, bytes)
       | (label, bytes) <-
           [ ("alone", "\x41")
           , ("in a list", "\x81\x41")
           , ("in a map", "\xa1\x00\x41")
           , ("in a constructor", "\xd8\x7a\x81\x41")
           , ("in a 2-byte head", "\x59\x00\x02\x01")
           , ("a chunk", "\x5f\x42\x01")
           , ("a bignum", "\xc2\x42\x01")
           ]
       ]
    <> [ ("a list claiming one item more than it holds", "\x82\x00")
       , ("a long declared list", "\x9b\xff\xff\xff\xff\xff\xff\xff\xff\x00")
       , ("a long declared map", "\xbb\xff\xff\xff\xff\xff\xff\xff\xff\x00\x00")
       , ("a break as an item", "\xff")
       , ("a break in a definite list", "\x81\xff")
       , ("an odd indefinite map", "\xbf\x00\xff")
       , ("the empty input", "")
       , ("a float", "\xf9\x3c\x00")
       , ("a simple value", "\xf5")
       , ("text", "\x61\x61")
       ]
  where
    cutWholes =
      [ "\x1b\x00\x00\x00\x01\x00\x00\x00\x00"
      , "\x3b\xff\xff\xff\xff\xff\xff\xff\xff"
      , "\xd8\x66\x82\x1b\x00\x00\x00\x01\x00\x00\x00\x00\x9f\x00\xff"
      , "\xd9\x05\x00\x9f\x07\xff"
      , "\xc2\x49\x01\x00\x00\x00\x00\x00\x00\x00\x00"
      , "\x5f\x41\x01\x42\x02\x03\xff"
      , "\xbf\x01\x02\xff"
      , serialise contextLike
      ]

{- | The grid: each of the 256 head bytes at each place the decoder dispatches
on a head, with the least filler that completes the item where one exists:
the argument's bytes (zero, or 121 for a tag, so that @d8@ to @db@ open a
constructor), the bytes or items an inline length announces, a break after an
indefinite head, @40@ after an inline tag and @80@ after a wide one.
-}
grid :: [(String, [(String, ByteString)])]
grid =
  [ (place, [(place <> " " <> hexName (BS.singleton h) <> ": " <> hexName input, input) | h <- [0 .. 255], let input = build h])
  | (place, build) <- places
  ]
  where
    places :: [(String, Word8 -> ByteString)]
    places =
      [ ("item", \h -> BS.cons h (completion h))
      , ("chunk head", \h -> "\x5f" <> BS.cons h (completion h) <> "\xff")
      , ("bignum magnitude", \h -> "\xc2" <> BS.cons h (completion h))
      , ("constructor fields", \h -> "\xd8\x79" <> BS.cons h (completion h))
      , ("tag-102 array head", \h -> "\xd8\x66" <> BS.cons h (argument h 2) <> "\x00\x80" <> (if h .&. 31 == 31 then "\xff" else ""))
      , ("tag-102 index", \h -> "\xd8\x66\x82" <> BS.cons h (argument h 0) <> "\x80")
      , ("tag-102 break", \h -> "\xd8\x66\x9f\x00\x80" <> BS.singleton h)
      , ("list break", \h -> "\x9f\x00" <> BS.singleton h)
      , ("map break", \h -> "\xbf\x00\x00" <> BS.singleton h)
      ]
    -- The argument bytes of a head, holding the value where it has any.
    argument h v = case h .&. 31 of
      ai | ai >= 24 && ai <= 27 -> let w = 2 ^ (fromIntegral ai - 24 :: Int) :: Integer in BS.pack [fromInteger (v `div` (256 ^ k) `mod` 256) | k <- [w - 1, w - 2 .. 0]]
      _ -> ""
    completion h =
      let major = h `shiftR` 5
          ai = h .&. 31
          n = if ai < 24 then fromIntegral ai else 0
          content
            | ai == 31 = if major `elem` [2, 3, 4, 5] then "\xff" else ""
            | ai > 27 = ""
            | major `elem` [2, 3, 4] = BS.replicate n 0
            | major == 5 = BS.replicate (2 * n) 0
            | major == 6 = if ai < 24 then "\x40" else "\x80"
            | otherwise = ""
       in argument h (if major == 6 then 121 else 0) <> content

-- Cases --------------------------------------------------------------------------

data Entry = Entry {bound :: Maybe Integer, optional :: Bool}

entries :: [Entry]
entries =
  [ Entry (Just 64) True
  , Entry (Just 64) False
  , Entry Nothing False
  ]

-- | The case for an entry given what it decodes to, or Nothing for a refusal.
caseOf :: Entry -> String -> ByteString -> Maybe Data -> ProbeCase
caseOf entry label bytes result
  | entry.optional = ProbeCase label [B bytes] (Returns (maybe (Constr 1 []) (\d -> Constr 0 [d]) result))
  | otherwise = ProbeCase label [B bytes] (maybe Fails Returns result)

modelCases :: Entry -> [(String, ByteString)] -> [ProbeCase]
modelCases entry inputs = [caseOf entry label bytes (decode entry.bound bytes) | (label, bytes) <- inputs]

goldenCases :: Entry -> [ProbeCase]
goldenCases entry =
  [ caseOf entry ("golden row " <> show i <> ": " <> hexName r.input) r.input (expected =<< pick' r)
  | (i, r) <- zip [0 :: Int ..] rows
  ]
    <> modelCases entry [("refused mutated row " <> hexName b, b) | b <- refusedMutatedRows]
    <> modelCases entry [("refused by both entries: " <> hexName b, b) | b <- refusedByBothEntries]
    <> modelCases entry [("decodes_to input " <> hexName b, b) | b <- decodesToInputs]
    <> [ caseOf entry ("head golden: " <> hexName b) b (expected =<< e)
       | entry.bound == Just 64
       , (b, e) <- headDeserialises
       ]
  where
    pick' r = if entry.bound == Just 64 then r.dataEntry else r.envelopeEntry
    expected serialised = Just (fromMaybe (error ("a golden value that does not decode: " <> hexName serialised)) (ledgerDecode serialised))

-- | The main cases first: they head the cost table.
mainCases :: [(String, ByteString)]
mainCases =
  [ ("a small integer", "\x05")
  , ("an integer in 4 bytes", "\x1a\x00\x0f\x42\x40")
  , ("a 32-byte hash", "\x58\x20" <> BS.replicate 32 0x11)
  , ("constructor 0 of two fields", "\xd8\x79\x9f\x00\x41\x01\xff")
  , ("constructor 7 of one field", "\xd9\x05\x00\x81\x00")
  , ("a list of ten integers", serialise (List (I <$> [0 .. 9])))
  , ("a context-like record", serialise contextLike)
  , ("a 1,000-byte string in chunks", serialise (B (ab 1000)))
  , ("a 300-byte definite string", "\x59\x01\x2c" <> ab 300)
  ]

-- | Byte strings and bignums under 2- and 4-byte heads inside chunks and magnitudes, and the tag-102 break.
chunkHeads :: [(String, ByteString)]
chunkHeads =
  [ ("c2590001ff", "\xc2\x59\x00\x01\xff")
  , ("c35a00000001ff", "\xc3\x5a\x00\x00\x00\x01\xff")
  , ("5f590001aaff", "\x5f\x59\x00\x01\xaa\xff")
  , ("5f5a00000001aaff", "\x5f\x5a\x00\x00\x00\x01\xaa\xff")
  , ("d8669f008000, a tag-102 array without its break", "\xd8\x66\x9f\x00\x80\x00")
  ]

families :: Entry -> [Family]
families entry =
  [ ("cost", modelCases entry [("cost: " <> label, b) | (label, b) <- mainCases])
  , ("round trips", [ProbeCase ("round trip of " <> hexName (serialise d)) [B (serialise d)] (Returns (wrap d)) | d <- values])
  , ("heads", modelCases entry heads)
  , ("tags", modelCases entry tags)
  , ("strings and bignums", modelCases entry (strings <> chunkHeads))
  , ("edges", modelCases entry edges)
  , ("goldens", goldenCases entry)
  ]
    <> [("grid: " <> place, modelCases entry inputs) | (place, inputs) <- grid]
  where
    -- A byte string over 64 bytes serialises in chunks of 64, which both bounds accept.
    wrap d = if entry.optional then Constr 0 [d] else d

-- | The model agrees with every golden row, and under the Data bound with plutus-core's decoder.
modelChecks :: TestTree
modelChecks =
  testGroup
    "the model"
    [ testCase "gives every golden row's outcome" $
        mapM_
          ( \r -> do
              let wanted = fmap (fromMaybe (error "golden") . ledgerDecode)
              assertBool ("Data entry, " <> hexName r.input) (decode (Just 64) r.input == wanted r.dataEntry)
              assertBool ("envelope entry, " <> hexName r.input) (decode Nothing r.input == wanted r.envelopeEntry)
          )
          rows
    , testCase "refuses every refused golden input" $
        mapM_ (\b -> assertBool (hexName b) (decode Nothing b == Nothing)) (refusedMutatedRows <> refusedByBothEntries)
    , testCase "agrees with plutus-core's decoder under the Data bound" $
        mapM_
          (\b -> assertBool (hexName b) (decode (Just 64) b == ledgerDecode b))
          (map snd (mainCases <> heads <> tags <> strings <> chunkHeads <> edges <> concatMap snd grid) <> map input rows <> refusedMutatedRows)
    , testCaseInfo "the grid" $ do
        let inputs = concatMap snd grid
            accepted = length [() | (_, b) <- inputs, decode (Just 64) b /= Nothing]
        pure (show (length inputs) <> " inputs, " <> show accepted <> " accepted by the Data entry")
    , testCaseInfo "what the added chunk and bignum heads decode to" $
        pure (unlines [label <> ": Data " <> show (decode (Just 64) b) <> ", envelope " <> show (decode Nothing b) | (label, b) <- chunkHeads])
    ]

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

-- | The compiled sizes: each entry alone, and both failing entries in one script.
sizes :: TestTree
sizes = testCaseInfo "compiled sizes" $ do
  let size :: (forall s. Term s a) -> Int
      size t = SBS.length (serialiseScript (compiled t))
  pure . unlines $
    [ "expect_deserialise alone: " <> show (size (plam $ \b -> pdecode # pconstant dataBound # b)) <> " bytes"
    , "expect_deserialise_envelope alone: " <> show (size (plam $ \b -> pdecode # pconstant envelopeBound # b)) <> " bytes"
    , "both in one script: " <> show (size (plam $ \b c -> pif (c #== (0 :: Term _ PInteger)) (pdecode # pconstant dataBound # b) (pdecode # pconstant envelopeBound # b))) <> " bytes"
    , "deserialise alone: " <> show (size (plam $ \b -> pmatch (pdeserialise # b) (\case PJust d -> d; PNothing -> pconstant (Constr 1 [])))) <> " bytes"
    ]

tests :: TestTree
tests =
  testGroup
    "cbor_deserialise"
    [ modelChecks
    , sizes
    , probes
        "cbor_deserialise.deserialise.mint"
        ( plam $ \a -> pmatch (pdeserialise # str 0 a) $ \case
            PJust d -> pconstrOf 0 [d]
            PNothing -> pconstrOf 1 []
        )
        (families (entries !! 0))
    , probes "cbor_deserialise.expect_deserialise.mint" (plam $ \a -> pdecode # pconstant dataBound # str 0 a) (families (entries !! 1))
    , probes "cbor_deserialise.expect_deserialise_envelope.mint" (plam $ \a -> pdecode # pconstant envelopeBound # str 0 a) (families (entries !! 2))
    ]
