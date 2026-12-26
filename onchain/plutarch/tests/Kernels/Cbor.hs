{- | The canonical-CBOR kernel against its Aiken modules, through the probes of
@tests/fixtures/aiken-kernel-probes@: @cbor_deserialise@ in
"Kernels.Cbor.Decode", the item commitment and legality predicates in
"Kernels.Cbor.Items", the head readers of @canonical_cbor_scan_v1@ and
@intra_item_bytes_v1@ here.

Expected heads come from the golden file @canonical-cbor-head-v1-golden.test.ak@
and from 'headAt' of "Kernels.Cbor.Model".
-}
module Kernels.Cbor (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Kernels.Cbor.Batch (probes, withCost)
import Kernels.Cbor.Decode qualified as Decode
import Kernels.Cbor.Goldens (headReads)
import Kernels.Cbor.Items qualified as Items
import Kernels.Cbor.Model (encodeHead, headAt)
import Midgard.Lib.Cbor.CanonicalScan (PCborBytesV1 (..), PCborHeadV1 (..), pbytesAtV1, pheadAtV1)
import Midgard.Lib.Cbor.IntraItemBytes (pheadAt, psliceExact)
import Midgard.Lib.Data (pat, pconstrOf)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

hexName :: ByteString -> String
hexName b
  | BS.length b <= 16 = Char8.unpack (Base16.encode b)
  | otherwise = Char8.unpack (Base16.encode (BS.take 10 b)) <> "..(" <> show (BS.length b) <> " bytes)"

-- Inputs -------------------------------------------------------------------------

{- | Heads of every major type at every width, at both sides of each
minimality boundary, the reserved and indefinite forms, with a byte after.
-}
headInputs :: [ByteString]
headInputs =
  [ encodeHead m w n <> "\xee"
  | m <- [0 .. 7]
  , (w, n) <- [(0, 0), (0, 23), (1, 23), (1, 24), (1, 255), (2, 255), (2, 256), (2, 65_535), (4, 65_535), (4, 65_536), (4, 4_294_967_295), (8, 4_294_967_295), (8, 4_294_967_296), (8, 18_446_744_073_709_551_615), (2, 0), (8, 0)]
  ]
    <> [BS.pack [m * 32 + ai, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff, 0xff] | m <- [0 .. 7], ai <- [28, 29, 30, 31]]

-- | Every proper prefix of a head of each width: an argument cut at every byte.
cutHeads :: [ByteString]
cutHeads =
  [ BS.take k whole
  | whole <- ["\x18\x18", "\x19\x01\x00", "\x5a\x00\x01\x00\x00", "\x9b\x00\x00\x00\x01\x00\x00\x00\x00"]
  , k <- [1 .. BS.length whole - 1]
  ]

-- | (bytes, offset, major) to ask, with a label.
headQueries :: [(String, ByteString, Integer, Integer)]
headQueries =
  [ ("major " <> show q <> " of " <> hexName b, b, 0, q)
  | b <- headInputs <> cutHeads
  , let m = toInteger (BS.head b `div` 32)
  , q <- [m, (m + 1) `mod` 8]
  ]
    <> [ ("offset " <> show o <> ", major " <> show q <> " of " <> hexName b, b, o, q)
       | let b = "\x00\x18\x18\x19\x01\x00\x58"
       , o <- [-2, -1, 0, 1, 3, 6, 7, 8, 100]
       , q <- [0, 2]
       ]
    <> [("major " <> show q <> " of 00", "\x00", 0, q) | q <- [-1, 8, 9, 1_000]]
    <> [("the empty bytes at 0", "", 0, 0)]
    <> [ ("golden " <> hexName b <> " at " <> show o <> " under " <> show q, b, o, q)
       | (b, o, expected) <- headReads
       , q <- case expected of
           Just (m, _, _) -> [m, (m + 1) `mod` 8, 8]
           Nothing -> [0 .. 7]
       ]

-- | The golden file's own expectation where it has one, the model's otherwise.
goldenAgreesWithModel :: Bool
goldenAgreesWithModel =
  and
    [ headAt b o q == wanted
    | (b, o, expected) <- headReads
    , q <- [0 .. 7]
    , let wanted = case expected of
            Just (m, v, n) | m == q -> Just (n, v)
            _ -> Nothing
    ]

someHead :: Maybe (Integer, Integer) -> Data
someHead = maybe (Constr 1 []) (\(n, v) -> Constr 0 [Constr 0 [I n, I v]])

headAtCases :: [ProbeCase]
headAtCases =
  [ ProbeCase "an inline head" [B "\x05", I 0, I 0] (Returns (someHead (Just (1, 5))))
  , ProbeCase "a one-byte head" [B "\x18\x40", I 0, I 0] (Returns (someHead (Just (2, 64))))
  , ProbeCase "a two-byte head" [B "\x59\x01\x00", I 0, I 2] (Returns (someHead (Just (3, 256))))
  , ProbeCase "an eight-byte head" [B "\x1b\x00\x00\x00\x01\x00\x00\x00\x00", I 0, I 0] (Returns (someHead (Just (9, 4_294_967_296))))
  , ProbeCase "another major type" [B "\x05", I 0, I 1] (Returns (someHead Nothing))
  ]
    <> [ProbeCase label [B b, I o, I q] (Returns (someHead (headAt b o q))) | (label, b, o, q) <- headQueries]

bytesAtCases :: [ProbeCase]
bytesAtCases =
  [ ProbeCase label [B b, I o] (Returns (model b o))
  | (label, b, o) <-
      [ ("an empty string", "\x40", 0)
      , ("a 32-byte hash", "\x58\x20" <> BS.replicate 32 0x11, 0)
      , ("a string ending the bytes exactly", "\x00\x43\x01\x02\x03", 1)
      , ("a string one byte past the end", "\x00\x43\x01\x02", 1)
      , ("a 256-byte string", "\x59\x01\x00" <> BS.replicate 256 1, 0)
      , ("a 24-byte string in a two-byte head", "\x59\x00\x18" <> BS.replicate 24 1, 0)
      , ("a 23-byte string in a one-byte head", "\x58\x17" <> BS.replicate 23 1, 0)
      , ("a 24-byte string", "\x58\x18" <> BS.replicate 24 1, 0)
      , ("an indefinite string", "\x5f\x41\x01\xff", 0)
      , ("text", "\x61\x61", 0)
      , ("an integer", "\x05", 0)
      , ("a negative offset", "\x40", -1)
      , ("an offset at the end", "\x40", 1)
      , ("a cut head", "\x59\x01", 0)
      , ("a string claiming 2^32 bytes", "\x5b\x00\x00\x00\x01\x00\x00\x00\x00\x00", 0)
      ]
  ]
  where
    model b o = case headAt b o 2 of
      Just (n, v) | n + v <= toInteger (BS.length b) -> Constr 0 [Constr 0 [I (n + v), B (BS.take (fromInteger v) (BS.drop (fromInteger n) b))]]
      _ -> Constr 1 []

intraHeadCases :: [ProbeCase]
intraHeadCases =
  [ ProbeCase label [B b, I o, I q] (maybe Fails (\(n, v) -> Returns (Constr 0 [I n, I v])) (headAt b o q))
  | (label, b, o, q) <- headQueries
  ]

sliceExactCases :: [ProbeCase]
sliceExactCases =
  [ ProbeCase ("offset " <> show o <> ", length " <> show n) [B b, I o, I n] (if ok o n then Returns (B (BS.take (fromInteger n) (BS.drop (fromInteger o) b))) else Fails)
  | let b = "\x01\x02\x03\x04"
  , o <- [-1, 0, 1, 3, 4, 5]
  , n <- [-1, 0, 1, 3, 4, 5]
  ]
  where
    ok o n = 0 <= o && 0 <= n && o + n <= 4

-- Ports as the probes see them --------------------------------------------------

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

intD :: Term s PInteger -> Term s PData
intD = pforgetData . pdata

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "canonical CBOR kernel"
    [ testCase "the head model gives every golden head" (assertBool "a golden head the model reads otherwise" goldenAgreesWithModel)
    , Decode.tests
    , testGroup
        "canonical_cbor_scan_v1"
        [ probes
            "canonical_cbor_scan_v1.head_at_v1.mint"
            ( plam $ \a -> pmatch (pheadAtV1 # str 0 a # int 1 a # int 2 a) $ \case
                PCborHeadV1 n v -> pconstrOf 0 [pconstrOf 0 [intD n, intD v]]
                PNoCborHeadV1 -> pconstrOf 1 []
            )
            [("cases", withCost 5 headAtCases)]
        , probes
            "canonical_cbor_scan_v1.bytes_at_v1.mint"
            ( plam $ \a -> pmatch (pbytesAtV1 # str 0 a # int 1 a) $ \case
                PCborBytesV1 n v -> pconstrOf 0 [pconstrOf 0 [intD n, pforgetData (pdata v)]]
                PNoCborBytesV1 -> pconstrOf 1 []
            )
            [("cases", withCost 3 bytesAtCases)]
        ]
    , testGroup
        "intra_item_bytes_v1"
        [ probes
            "intra_item_bytes_v1.head_at.mint"
            (plam $ \a -> pmatch (pheadAt # str 0 a # int 1 a # int 2 a) $ \(PPair n v) -> pconstrOf 0 [intD n, intD v])
            [("cases", withCost 4 intraHeadCases)]
        , probes "intra_item_bytes_v1.slice_exact.mint" (plam $ \a -> pforgetData (pdata (psliceExact # str 0 a # int 1 a # int 2 a))) [("cases", withCost 2 sliceExactCases)]
        ]
    , Items.tests
    ]
