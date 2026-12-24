{- | "Midgard.Lib.Cbor.BoundedItem" against @midgard/bounded_item_v1@ and
"Midgard.Lib.Cbor.FixedItemLegality" against @midgard/fixed_item_legality_v1@.

Expected hashes come from the golden vectors of @bounded-item-v1.test.ak@ and
from a model below: the chunk and commitment preimages as the Aiken module's
comments describe them, with a plain recursive Merkle mountain range for the
frontier. The legality predicates are modelled from their documentation; the
cases of @fixed-item-legality-v1.test.ak@ are among the inputs.
-}
module Kernels.Cbor.Items (tests) where

import Data.Bits (shiftL, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cbor.Model (minimalHead, serialise)
import Midgard.Lib.Cbor.BoundedItem
import Midgard.Lib.Cbor.FixedItemLegality
import Midgard.Lib.Data (pat, pconstr)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Data.Text qualified as Text
import Kernels.Cbor.Batch (probes, withCost)
import Testing.Probe (ProbeCase (..), Want (..))

-- The model ----------------------------------------------------------------------

blake256, blake224 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
blake224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

int :: Integer -> ByteString
int = serialise . I

definiteBytes :: ByteString -> ByteString
definiteBytes b = minimalHead 2 (toInteger (BS.length b)) <> b

chunkHash :: Integer -> Integer -> Integer -> ByteString -> ByteString
chunkHash f i c chunk =
  blake256 ("MidgardBoundedItemChunkV1" <> "\x85" <> int 1 <> int f <> int i <> int c <> definiteBytes chunk)

commitmentOverRoot :: Integer -> Integer -> Integer -> ByteString -> ByteString
commitmentOverRoot f i t root =
  blake256 ("MidgardBoundedItemCommitmentV1" <> "\x85" <> int 1 <> int f <> int i <> int t <> definiteBytes root)

branch :: ByteString -> ByteString -> ByteString
branch l r = blake256 ("MidgardValidationMerkleBranchV1" <> l <> r)

root :: [ByteString] -> ByteString
root [leaf] = leaf
root ls = let (l, r) = splitAt (length ls `div` 2) ls in branch (root l) (root r)

-- | The peaks, lowest first: the highest holds the first leaves.
peaksOf :: [ByteString] -> [(Integer, ByteString)]
peaksOf leaves = reverse (go 31 leaves)
  where
    go :: Int -> [ByteString] -> [(Integer, ByteString)]
    go h rest
      | h < 0 = []
      | testBit (length leaves) h = let (mine, others) = splitAt (1 `shiftL` h) rest in (toInteger h, root mine) : go (h - 1) others
      | otherwise = go (h - 1) rest

-- | The siblings of a leaf, lowest first.
pathOf :: [ByteString] -> Int -> [ByteString]
pathOf leaves = go 31 leaves
  where
    go :: Int -> [ByteString] -> Int -> [ByteString]
    go h rest at
      | not (testBit (length leaves) h) = go (h - 1) rest at
      | at < size = within (take size rest) at
      | otherwise = go (h - 1) (drop size rest) (at - size)
      where
        size = 1 `shiftL` h
    within [_] _ = []
    within tree at =
      let half = length tree `div` 2
          (l, r) = splitAt half tree
       in if at < half then within l at <> [root r] else within r (at - half) <> [root l]

frontierRoot :: [(Integer, ByteString)] -> Integer -> ByteString
frontierRoot peaks count =
  blake256 ("MidgardValidationMerkleFrontierV1" <> int count <> minimalHead 4 (toInteger (length peaks)) <> mconcat ["\x82" <> int h <> definiteBytes p | (h, p) <- peaks])

chunksOf :: ByteString -> [ByteString]
chunksOf b
  | BS.length b <= 4095 = [b]
  | otherwise = BS.take 4095 b : chunksOf (BS.drop 4095 b)

leavesOf :: Integer -> Integer -> ByteString -> [ByteString]
leavesOf f i b = zipWith (chunkHash f i) [0 ..] (chunksOf b)

itemCommitment :: Integer -> Integer -> ByteString -> ByteString
itemCommitment f i b =
  let ls = leavesOf f i b
   in commitmentOverRoot f i (toInteger (BS.length b)) (frontierRoot (peaksOf ls) (toInteger (length ls)))

-- Values -------------------------------------------------------------------------

hex32 :: [Integer] -> ByteString
hex32 = BS.pack . fmap fromInteger

-- | @hello_chunk@ and @hello_commitment@ of @bounded-item-v1.test.ak@.
helloChunk, helloCommitment :: ByteString
helloChunk = hex32 [0x8c, 0x61, 0xc7, 0x97, 0x5b, 0x3f, 0xaa, 0x9d, 0x52, 0x48, 0xd9, 0xdf, 0xd3, 0xeb, 0xd9, 0x92, 0xec, 0x7b, 0x06, 0x79, 0xc7, 0x23, 0xf2, 0x68, 0x41, 0x55, 0x7a, 0x04, 0x0c, 0x42, 0x2f, 0x55]
helloCommitment = hex32 [0x3d, 0xf2, 0x75, 0xa9, 0x63, 0x91, 0x80, 0xb7, 0x4b, 0x52, 0xf3, 0x54, 0xe0, 0xd9, 0xf9, 0xcd, 0x81, 0xa4, 0x09, 0xa1, 0x9e, 0x7b, 0x9e, 0xf6, 0x88, 0x9a, 0x1b, 0x71, 0x9d, 0xb9, 0x8c, 0xf4]

peaksD :: [(Integer, ByteString)] -> Data
peaksD ps = List [Constr 0 [I h, B p] | (h, p) <- ps]

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

filler :: Int -> ByteString
filler n = BS.pack [fromIntegral (i * 7 + 3) | i <- [0 .. n - 1]]

itemSizes :: [Int]
itemSizes = [0, 1, 5, 23, 24, 255, 256, 4094, 4095, 4096, 8190, 8191, 12_286]

-- Cases: bounded_item_v1 ---------------------------------------------------------

chunkCountCases :: [ProbeCase]
chunkCountCases =
  ProbeCase "a negative length" [I (-1)] Fails
    : [ProbeCase ("length " <> show t) [I t] (Returns (I (if t == 0 then 1 else (t + 4094) `div` 4095))) | t <- [0, 1, 4094, 4095, 4096, 8190, 8191, 65_536, 2 ^ (64 :: Int)]]

expectedChunkLengthCases :: [ProbeCase]
expectedChunkLengthCases =
  [ ProbeCase ("length " <> show t <> ", chunk " <> show c) [I t, I c] (model t c)
  | t <- [-1, 0, 5, 4095, 4096, 8190, 8191]
  , c <- [-1, 0, 1, 2, 3]
  ]
  where
    model t c
      | t < 0 = Fails
      | c < 0 || c >= count = Fails
      | c + 1 < count = Returns (I 4095)
      | otherwise = Returns (I (t - c * 4095))
      where
        count = if t == 0 then 1 else (t + 4094) `div` 4095

hashChunkCases :: [ProbeCase]
hashChunkCases =
  ProbeCase "hello, the golden chunk" [I 2, I 7, I 0, B "hello"] (Returns (B helloChunk))
    : [ProbeCase ("field " <> show f <> ", item " <> show i <> ", chunk " <> show c <> ", " <> show n <> " bytes") [I f, I i, I c, B (filler n)] (Returns (B (chunkHash f i c (filler n)))) | (f, i, c, n) <- valid]
    <> [ProbeCase label [I f, I i, I c, B (filler n)] Fails | (label, f, i, c, n) <- invalid]
  where
    valid = [(0, 0, 0, 0), (8, 23, 24, 23), (3, 255, 256, 24), (1, 65_535, 65_536, 255), (2, 2 ^ (32 :: Int), 2 ^ (64 :: Int), 256), (5, 1, 1, 4095)]
    invalid =
      [ ("field 9", 9, 0, 0, 1)
      , ("field -1", -1, 0, 0, 1)
      , ("item -1", 0, -1, 0, 1)
      , ("chunk -1", 0, 0, -1, 1)
      , ("a chunk of 4,096 bytes", 0, 0, 0, 4096)
      ]

commitmentCases :: [ProbeCase]
commitmentCases =
  ProbeCase "hello, the golden commitment" [I 2, I 7, I 5, peaksD [(0, helloChunk)]] (Returns (B helloCommitment))
    : [ ProbeCase ("an item of " <> show n <> " bytes") [I 4, I 3, I (toInteger n), peaksD (peaksOf ls)] (Returns (B (itemCommitment 4 3 (filler n))))
      | n <- itemSizes
      , let ls = leavesOf 4 3 (filler n)
      ]
    <> [ ProbeCase label [I f, I i, I t, peaksD ps] Fails
       | (label, f, i, t, ps) <-
           [ ("field 9", 9, 0, 5, [(0, helloChunk)])
           , ("item -1", 2, -1, 5, [(0, helloChunk)])
           , ("a negative length", 2, 7, -1, [(0, helloChunk)])
           , ("two peaks for one chunk", 2, 7, 5, [(0, helloChunk), (1, helloChunk)])
           , ("no peak", 2, 7, 5, [])
           , ("one peak for two chunks", 2, 7, 4096, [(0, helloChunk)])
           , ("a 31-byte peak", 2, 7, 5, [(0, BS.take 31 helloChunk)])
           ]
       ]

commitmentFromRootCases :: [ProbeCase]
commitmentFromRootCases =
  [ ProbeCase (show (f, i, t, BS.length r)) [I f, I i, I t, B r] (Returns (B (commitmentOverRoot f i t r)))
  | (f, i, t, r) <-
      [ (2, 7, 5, frontierRoot [(0, helloChunk)] 1)
      , (-1, -1, -1, "")
      , (9, 2 ^ (64 :: Int), 65_536, BS.replicate 23 1)
      , (0, 24, 255, BS.replicate 24 1)
      , (0, 0, 0, BS.replicate 256 1)
      ]
  ]

fromBytesCases :: [ProbeCase]
fromBytesCases =
  ProbeCase "hello, the golden commitment" [I 2, I 7, B "hello"] (Returns (B helloCommitment))
    : [ProbeCase ("an item of " <> show n <> " bytes") [I 6, I 1, B (filler n)] (Returns (B (itemCommitment 6 1 (filler n)))) | n <- itemSizes]
    <> [ ProbeCase "field 9" [I 9, I 0, B "hello"] Fails
       , ProbeCase "field -1" [I (-1), I 0, B "hello"] Fails
       , ProbeCase "item -1" [I 0, I (-1), B ""] Fails
       ]

proofD :: Integer -> Integer -> Integer -> Integer -> Integer -> ByteString -> [(Integer, ByteString)] -> [ByteString] -> Data
proofD v f i t c chunk peaks siblings = Constr 0 [I v, I f, I i, I t, I c, B chunk, peaksD peaks, List (B <$> siblings)]

verifyChunkCases :: [ProbeCase]
verifyChunkCases =
  [ ProbeCase "hello, exact chunk membership" [B helloCommitment, proofD 1 2 7 5 0 "hello" [(0, helloChunk)] []] (Returns (boolD True))
  , ProbeCase "hello, cross-item replay" [B helloCommitment, proofD 1 2 8 5 0 "hello" [(0, helloChunk)] []] (Returns (boolD False))
  ]
    <> [ ProbeCase ("chunk " <> show c <> " of " <> show n <> " bytes") [B (itemCommitment 2 9 item), good c] (Returns (boolD True))
       | (n, item) <- items
       , let ls = leavesOf 2 9 item
             good c = proofD 1 2 9 (toInteger n) (toInteger c) (chunksOf item !! c) (peaksOf ls) (pathOf ls c)
       , c <- [0 .. length ls - 1]
       ]
    <> [ProbeCase label [B e, p] (Returns (boolD False)) | (label, e, p) <- broken]
    <> [ ProbeCase "a 31-byte sibling in a path of the right length" [B commitment4, proof4 0 (chunk4 0) (BS.take 31 (path4 0 !! 0) : drop 1 (path4 0))] Fails
       , ProbeCase "a 31-byte sibling in a path too long" [B commitment4, proof4 0 (chunk4 0) (path4 0 <> [BS.replicate 31 0])] (Returns (boolD False))
       ]
  where
    items = [(n, filler n) | n <- [1, 4095, 4096, 3 * 4095 + 5]]
    item4 = filler (3 * 4095 + 5)
    leaves4 = leavesOf 2 9 item4
    commitment4 = itemCommitment 2 9 item4
    chunk4 c = chunksOf item4 !! c
    path4 = pathOf leaves4
    total4 = toInteger (BS.length item4)
    proof4 c chunk siblings = proofD 1 2 9 total4 c chunk (peaksOf leaves4) siblings
    broken =
      [ ("version 2", commitment4, proofD 2 2 9 total4 1 (chunk4 1) (peaksOf leaves4) (path4 1))
      , ("field 9", commitment4, proofD 1 9 9 total4 1 (chunk4 1) (peaksOf leaves4) (path4 1))
      , ("field -1", commitment4, proofD 1 (-1) 9 total4 1 (chunk4 1) (peaksOf leaves4) (path4 1))
      , ("item -1", commitment4, proofD 1 2 (-1) total4 1 (chunk4 1) (peaksOf leaves4) (path4 1))
      , ("a negative length", commitment4, proofD 1 2 9 (-1) 1 (chunk4 1) (peaksOf leaves4) (path4 1))
      , ("a length one byte longer", commitment4, proofD 1 2 9 (total4 + 1) 3 (chunk4 3) (peaksOf leaves4) (path4 3))
      , ("another commitment", helloCommitment, proof4 1 (chunk4 1) (path4 1))
      , ("a 31-byte commitment", BS.take 31 commitment4, proof4 1 (chunk4 1) (path4 1))
      , ("chunk -1", commitment4, proof4 (-1) (chunk4 0) (path4 0))
      , ("chunk 4 of four", commitment4, proof4 4 (chunk4 3) (path4 3))
      , ("a chunk one byte short", commitment4, proof4 1 (BS.drop 1 (chunk4 1)) (path4 1))
      , ("a chunk with a byte changed", commitment4, proof4 1 (BS.cons 0 (BS.drop 1 (chunk4 1))) (path4 1))
      , ("another chunk's bytes", commitment4, proof4 1 (chunk4 2) (path4 1))
      , ("a wrong sibling", commitment4, proof4 1 (chunk4 1) (reverse (path4 1)))
      , ("a sibling too many", commitment4, proof4 1 (chunk4 1) (path4 1 <> [helloChunk]))
      , ("a sibling too few", commitment4, proof4 1 (chunk4 1) (take 1 (path4 1)))
      , ("a frontier with its peak at the wrong height", commitment4, proofD 1 2 9 total4 1 (chunk4 1) [(h + 1, p) | (h, p) <- peaksOf leaves4] (path4 1))
      , ("a frontier with a peak too many", commitment4, proofD 1 2 9 total4 1 (chunk4 1) (peaksOf leaves4 <> [(3, helloChunk)]) (path4 1))
      , ("the last chunk with a sibling", commitment4, proof4 3 (chunk4 3) [helloChunk])
      ]

-- Cases: fixed_item_legality_v1 --------------------------------------------------

widthModel :: Integer -> Integer -> Bool
widthModel f w
  | w < 0 = False
  | f `elem` [0, 1] = w == 38
  | f `elem` [3, 4] = w == 28
  | f == 7 = w == 101
  | f == 2 = w <= 16_384
  | f == 5 = w > 0
  | otherwise = f == 6 || f == 8

shapeModel :: Integer -> ByteString -> Bool
shapeModel f item
  | f `elem` [0, 1] = BS.length item == 40 && BS.take 5 item == "\x58\x26\x82\x58\x20" && BS.index item 37 == 0x19
  | f `elem` [3, 4] = BS.length item == 30 && BS.take 2 item == "\x58\x1c"
  | f == 7 = BS.length item == 103 && BS.take 5 item == "\x58\x65\x82\x58\x20" && BS.take 2 (BS.drop 37 item) == "\x58\x40"
  | otherwise = False

followsModel :: Integer -> ByteString -> ByteString -> Bool
followsModel f previous current
  | f == 7 = (key previous, previous) < (key current, current)
  | f `elem` [0, 1] = previous <= current
  | otherwise = True
  where
    key = blake224 . BS.take 32 . BS.drop 3

legalModel :: Integer -> Maybe ByteString -> ByteString -> Bool
legalModel f previous item =
  shapeModel f item && maybe True (\p -> shapeModel f p && followsModel f (BS.drop 2 p) (BS.drop 2 item)) previous

key, signature :: ByteString
key = BS.pack [0 .. 31]
signature = BS.pack [0 .. 63]

input :: Integer -> ByteString
input index = "\x58\x26\x82\x58\x20" <> key <> "\x19" <> BS.pack [fromInteger (index `div` 256), fromInteger (index `mod` 256)]

hashItem :: ByteString -> ByteString
hashItem = ("\x58\x1c" <>)

witness :: ByteString -> ByteString -> ByteString
witness vkey sig = "\x58\x65\x82\x58\x20" <> vkey <> "\x58\x40" <> sig

-- | The items of the Aiken tests and their neighbours.
fixedItems :: [(Integer, Maybe ByteString, ByteString)]
fixedItems =
  [ (0, Nothing, input 0)
  , (1, Just (input 0), input 65_535)
  , (0, Nothing, "\xff\x26" <> BS.drop 2 (input 0))
  , (1, Nothing, "\x58\x26\x83" <> BS.drop 3 (input 0))
  , (0, Nothing, BS.take 37 (input 0) <> "\x18\x00\x00")
  , (0, Just (input 8), input 8)
  , (1, Just (input 8), input 8)
  , (3, Just high, low)
  , (4, Just low, low)
  , (4, Just high, low)
  , (4, Just low, high)
  , (4, Just low, BS.take 29 low)
  , (4, Just (BS.take 29 low), low)
  , (4, Nothing, "\x58\x1d" <> BS.take 28 key)
  , (3, Nothing, "\x58\x1d" <> BS.take 28 key)
  , (7, Nothing, witness key signature)
  , (7, Nothing, "\x58\x64" <> BS.drop 2 (witness key signature))
  , (7, Nothing, BS.take 37 (witness key signature) <> "\x58\x41" <> signature)
  , (7, Just (witness key signature), witness key signature)
  , (7, Just (witness key signature), afterLow)
  , (7, Just afterLow, witness key signature)
  , (7, Just (witness key signature), witness other signature)
  , (7, Just (witness other signature), witness key signature)
  , (0, Just (input 1), input 2)
  , (0, Just (input 2), input 2)
  , (0, Just (input 2), input 1)
  , (1, Just (input 1), input 2)
  , (1, Just (input 2), input 1)
  , (0, Nothing, "")
  , (3, Nothing, "\x58\x1c")
  , (7, Nothing, "\x58\x65\x82")
  , (7, Just "\x00", witness key signature)
  , (2, Nothing, input 0)
  , (7, Just ("\x58\x64" <> BS.drop 2 (witness key signature)), afterLow)
  , (7, Just (BS.take 37 (witness key signature) <> "\x58\x41" <> signature), afterLow)
  , (5, Nothing, input 0)
  , (9, Nothing, input 0)
  , (-1, Nothing, input 0)
  , (8, Just (input 1), input 0)
  ]
  where
    low = hashItem (BS.take 28 key)
    high = hashItem ("\xff" <> BS.take 27 key)
    other = "\x01" <> BS.take 31 key
    afterLow = witness key ("\xff" <> BS.take 63 signature)

optionD :: Maybe ByteString -> Data
optionD = maybe (Constr 1 []) (\b -> Constr 0 [B b])

fixedLegalCases :: [ProbeCase]
fixedLegalCases =
  [ProbeCase (show f <> ", " <> show (BS.length <$> p) <> ", " <> show (BS.length i) <> " bytes, " <> show n) [I f, optionD p, B i] (Returns (boolD (legalModel f p i))) | (n, (f, p, i)) <- zip [0 :: Int ..] fixedItems]

followsCases :: [ProbeCase]
followsCases =
  [ ProbeCase (show f <> ", " <> show n) [I f, B p, B c] (Returns (boolD (followsModel f p c)))
  | (n, (f, p, c)) <- zip [0 :: Int ..] pairs
  ]
  where
    payloads = [BS.drop 2 i | (_, Just _, i) <- fixedItems] <> ["", "\x01", BS.replicate 40 0]
    pairs = [(f, p, c) | f <- [0, 1, 2, 7, 8], (p, c) <- zip payloads (drop 1 payloads) <> [(p, p) | p <- take 3 payloads]]

widthCases :: [ProbeCase]
widthCases =
  [ ProbeCase ("field " <> show f <> ", width " <> show w) [I f, I w] (Returns (boolD (widthModel f w)))
  | f <- [-1 .. 9]
  , w <- [-1, 0, 1, 28, 29, 37, 38, 101, 102, 16_384, 16_385]
  ]

fixedFieldCases :: [ProbeCase]
fixedFieldCases = [ProbeCase ("field " <> show f) [I f] (Returns (boolD (f `elem` [0, 1, 3, 4, 7]))) | f <- [-2 .. 10]]

-- Ports as the probes see them --------------------------------------------------

intA :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intA n xs = pasInt # pat n xs

strA :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
strA n xs = pasByteStr # pat n xs

bytesD :: Term s PByteString -> Term s PData
bytesD = pforgetData . pdata

intD :: Term s PInteger -> Term s PData
intD = pforgetData . pdata

bool :: Term s PBool -> Term s PData
bool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

option :: Term s PData -> Term s (PMaybe PByteString)
option d = pconstr d $ \tag fields -> pif (tag #== 0) (pcon (PJust (pasByteStr # pat 0 fields))) (pcon PNothing)

tests :: TestTree
tests =
  testGroup
    "items"
    [ testGroup
        "bounded_item_v1"
        [ run "chunk_count" (plam $ \a -> intD (pchunkCount # intA 0 a)) chunkCountCases
        , run "expected_chunk_length" (plam $ \a -> intD (pexpectedChunkLength # intA 0 a # intA 1 a)) expectedChunkLengthCases
        , run "hash_chunk" (plam $ \a -> bytesD (phashChunk # intA 0 a # intA 1 a # intA 2 a # strA 3 a)) hashChunkCases
        , run "commitment" (plam $ \a -> bytesD (pcommitment # intA 0 a # intA 1 a # intA 2 a # (pasList # pat 3 a))) commitmentCases
        , run "commitment_from_frontier_root" (plam $ \a -> bytesD (pcommitmentFromFrontierRoot # intA 0 a # intA 1 a # intA 2 a # strA 3 a)) commitmentFromRootCases
        , run "from_bytes" (plam $ \a -> bytesD (pfromBytes # intA 0 a # intA 1 a # strA 2 a)) fromBytesCases
        , run "verify_chunk" (plam $ \a -> bool (pverifyChunk # strA 0 a # pat 1 a)) verifyChunkCases
        ]
    , testGroup
        "fixed_item_legality_v1"
        [ fixed "item_width_is_legal_v1" (plam $ \a -> bool (pitemWidthIsLegalV1 # intA 0 a # intA 1 a)) widthCases
        , fixed "is_fixed_field_v1" (plam $ \a -> bool (pisFixedFieldV1 # intA 0 a)) fixedFieldCases
        , fixed "fixed_payload_follows_v1" (plam $ \a -> bool (pfixedPayloadFollowsV1 # intA 0 a # strA 1 a # strA 2 a)) followsCases
        , fixed "fixed_item_is_legal_v1" (plam $ \a -> bool (pfixedItemIsLegalV1 # intA 0 a # option (pat 1 a) # strA 2 a)) fixedLegalCases
        ]
    ]
  where
    run :: String -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
    run function port cases = probes (Text.pack ("bounded_item_v1." <> function <> ".mint")) port [(function, withCost 4 cases)]
    fixed :: String -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
    fixed function port cases = probes (Text.pack ("fixed_item_legality_v1." <> function <> ".mint")) port [(function, withCost 4 cases)]
