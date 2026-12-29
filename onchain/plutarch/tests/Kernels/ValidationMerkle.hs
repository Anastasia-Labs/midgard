{- | 'Midgard.Lib.ValidationMerkle' against @midgard/validation_merkle_v1@,
through the probes of @tests/fixtures/aiken-kernel-probes@.

Expected frontiers and paths come from 'peaksOf' and 'pathOf' below, a plain
recursive model of the mountain range that shares nothing with the port or
the Aiken code but the branch hash; the commitment of three leaves is the
golden value of @validation-merkle-v1.test.ak@.
-}
module Kernels.ValidationMerkle (tests) where

import Data.Bits (shiftL, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.ValidationMerkle
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- The model --------------------------------------------------------------------

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

branch :: ByteString -> ByteString -> ByteString
branch left right = blake ("MidgardValidationMerkleBranchV1" <> left <> right)

-- | The root of a full tree over a power of two of leaves.
root :: [ByteString] -> ByteString
root [leaf] = leaf
root leaves = branch (root left) (root right)
  where
    (left, right) = splitAt (length leaves `div` 2) leaves

-- | The peaks over the leaves, lowest first: the highest holds the first leaves.
peaksOf :: [ByteString] -> [(Integer, ByteString)]
peaksOf leaves = reverse (go 31 leaves)
  where
    go :: Int -> [ByteString] -> [(Integer, ByteString)]
    go height rest
      | height < 0 = []
      | testBit (length leaves) height =
          let (mine, others) = splitAt (1 `shiftL` height) rest
           in (toInteger height, root mine) : go (height - 1) others
      | otherwise = go (height - 1) rest

-- | The siblings of a leaf, lowest first.
pathOf :: [ByteString] -> Int -> [ByteString]
pathOf leaves index = go 31 leaves index
  where
    go :: Int -> [ByteString] -> Int -> [ByteString]
    go height rest at
      | not (testBit (length leaves) height) = go (height - 1) rest at
      | at < size = within (take size rest) at
      | otherwise = go (height - 1) (drop size rest) (at - size)
      where
        size = 1 `shiftL` height
    within [_] _ = []
    within tree at
      | at < half = within left at <> [root right]
      | otherwise = within right (at - half) <> [root left]
      where
        half = length tree `div` 2
        (left, right) = splitAt half tree

-- Values ------------------------------------------------------------------------

hA, hB, hC :: ByteString
hA = BS.replicate 32 0xaa
hB = BS.replicate 32 0xbb
hC = BS.replicate 32 0xcc

-- | Distinct leaves: the first seven are @seven_leaves()@ of the Aiken tests.
leaves :: Int -> [ByteString]
leaves n = [blake (BS.singleton (fromIntegral i)) | i <- [0 .. n - 1]]

peakD :: (Integer, ByteString) -> Data
peakD (height, hash) = Constr 0 [I height, B hash]

peaksD :: [(Integer, ByteString)] -> Data
peaksD = List . fmap peakD

frontierD :: [ByteString] -> Data
frontierD = peaksD . peaksOf

bytesD :: [ByteString] -> Data
bytesD = List . fmap B

count :: [a] -> Data
count = I . toInteger . length

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

builtD :: [ByteString] -> Data
builtD ls = Constr 0 [count ls, frontierD ls]

-- | The frontier of @2^32 - 1@ leaves in shape: 32 peaks.
fullPeaks :: [(Integer, ByteString)]
fullPeaks = [(h, hA) | h <- [0 .. 31]]

maxCount :: Integer
maxCount = 4_294_967_295

short, long :: ByteString
short = BS.replicate 31 0xaa
long = BS.replicate 33 0xaa

{- | Frontiers that are not well formed, with their count: every rule of
@frontier_is_well_formed@ broken alone.
-}
malformed :: [(String, Integer, [(Integer, ByteString)])]
malformed =
  [ ("a peak in the empty frontier", 0, [(0, hA)])
  , ("a negative count", -1, [])
  , ("a count of 2^32", maxCount + 1, [(32, hA)])
  , ("count 1 without its peak", 1, [])
  , ("count 1 with a second peak", 1, [(0, hA), (1, hB)])
  , ("count 2 with its peak at height 0", 2, [(0, hA)])
  , ("count 3 with one peak", 3, [(0, hA)])
  , ("count 3 with its peaks highest first", 3, [(1, hB), (0, hA)])
  , ("count 3 with the second peak at height 2", 3, [(0, hA), (2, hB)])
  , ("count 5 with a peak for the clear bit", 5, [(0, hA), (1, hB), (2, hC)])
  , ("count 1 with a 31-byte hash", 1, [(0, short)])
  , ("count 3 with a 33-byte hash in the second peak", 3, [(0, hA), (1, long)])
  , ("count 4 with an empty hash", 4, [(2, "")])
  ]

-- Ports as the probes see them --------------------------------------------------

bytes :: Term s PByteString -> Term s PData
bytes = pforgetData . pdata

bool :: Term s PBool -> Term s PData
bool b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

peaks :: Term s (PBuiltinList PData) -> Term s PData
peaks xs = plistData # xs

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

items :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
items n xs = pasList # pat n xs

-- Cases -------------------------------------------------------------------------

hashBranch :: [ProbeCase]
hashBranch =
  [ ProbeCase "two hashes" [B hA, B hB] (Returns (B (branch hA hB)))
  , ProbeCase "a left child of 31 bytes" [B short, B hB] Fails
  , ProbeCase "a right child of 33 bytes" [B hA, B long] Fails
  , ProbeCase "an empty left child" [B "", B hB] Fails
  ]

encodeFrontier :: [ProbeCase]
encodeFrontier =
  [ ProbeCase "no peaks" [List []] (Returns (B "\x80"))
  , ProbeCase "one peak" [peaksD [(0, hA)]] (Returns (B ("\x81\x82\x00\x58\x20" <> hA)))
  , ProbeCase "height 24" [peaksD [(24, hA)]] (Returns (B ("\x81\x82\x18\x18\x58\x20" <> hA)))
  ]
    <> [ ProbeCase ("height " <> show h) [peaksD [(h, hA)]] Succeeds
       | h <- [23, 255, 256, 65_535, 65_536, maxCount, maxCount + 1, 2 ^ (64 :: Int), -1, -25]
       ]
    <> [ ProbeCase ("a hash of " <> show n <> " bytes") [peaksD [(0, BS.replicate n 0xaa)]] Succeeds
       | n <- [0, 23, 24, 255, 256, 40_000]
       ]
    -- The machine refuses the append that would put these hashes in the encoding.
    <> [ ProbeCase ("a hash of " <> show n <> " bytes") [peaksD [(0, BS.replicate n 0xaa)]] Fails
       | n <- [65_535, 65_536]
       ]
    <> [ ProbeCase (show n <> " peaks") [peaksD [(toInteger h, hB) | h <- [1 .. n]]] Succeeds
       | n <- [3, 23, 24, 256 :: Int]
       ]

wellFormed :: [ProbeCase]
wellFormed =
  [ProbeCase ("count " <> show n) [count ls, frontierD ls] (Returns (boolD True)) | n <- [0, 1, 2, 3, 4, 7, 8], let ls = leaves n]
    <> [ProbeCase "count 2^32 - 1" [I maxCount, peaksD fullPeaks] (Returns (boolD True))]
    <> [ProbeCase label [I c, peaksD ps] (Returns (boolD False)) | (label, c, ps) <- malformed]

commitment :: [ProbeCase]
commitment =
  [ ProbeCase
      "three leaves, the golden value of the Aiken test"
      [I 3, frontierD [hA, hB, hC]]
      (Returns (B "\xf2\x57\x46\x7b\x03\x62\x1e\x7d\x54\xb9\x52\xac\x6b\xe9\xdd\x6b\x96\x5b\xd9\xf8\x6d\xa6\x0b\x36\x7e\xc6\x2b\x3e\xb1\x11\x8e\xa0"))
  , ProbeCase "count 0" [I 0, List []] (Returns (B (blake "MidgardValidationMerkleFrontierV1\x00\x80")))
  ]
    <> [ProbeCase ("count " <> show n) [count ls, frontierD ls] Succeeds | n <- [1, 2, 4, 7, 8], let ls = leaves n]
    <> [ ProbeCase "count 2^24" [I (2 ^ (24 :: Int)), peaksD [(24, hA)]] Succeeds
       , ProbeCase "count 2^32 - 1" [I maxCount, peaksD fullPeaks] Succeeds
       ]
    <> [ProbeCase label [I c, peaksD ps] Fails | (label, c, ps) <- malformed]

appendLeaf :: [ProbeCase]
appendLeaf =
  [ ProbeCase ("to count " <> show n) [I (toInteger n), frontierD (take n ls), B (ls !! n)] (Returns (frontierD ls))
  | n <- [0 .. 8]
  , let ls = leaves (n + 1)
  ]
    <> [ ProbeCase "to count 2^32 - 2" [I (maxCount - 1), peaksD (drop 1 fullPeaks), B hB] (Returns (peaksD ((0, hB) : drop 1 fullPeaks)))
       , ProbeCase "to count 2^32 - 1" [I maxCount, peaksD fullPeaks, B hB] Fails
       , ProbeCase "a leaf of 31 bytes" [I 0, List [], B short] Fails
       , ProbeCase "a leaf of 33 bytes to count 1" [I 1, peaksD [(0, hA)], B long] Fails
       , ProbeCase "a 33-byte peak the carry takes" [I 1, peaksD [(0, long)], B hB] Fails
       , ProbeCase "a peak the carry takes at the wrong height" [I 3, peaksD [(0, hA), (2, hB)], B hC] Fails
       , ProbeCase "a peak above the resting carry at the wrong height" [I 4, peaksD [(3, hA)], B hB] Fails
       , ProbeCase "a 31-byte peak above the resting carry" [I 4, peaksD [(2, short)], B hB] Fails
       , ProbeCase "a peak above a carry of one step at the wrong height" [I 5, peaksD [(0, hA), (3, hB)], B hC] Fails
       ]
    <> [ProbeCase label [I c, peaksD ps, B hC] Fails | (label, c, ps) <- malformed]

buildFrontier :: [ProbeCase]
buildFrontier =
  [ProbeCase (show n <> " leaves") [bytesD ls] (Returns (builtD ls)) | n <- [0, 1, 2, 3, 4, 7, 8, 9, 16, 31, 100], let ls = leaves n]
    <> [ ProbeCase "257 equal leaves" [bytesD (replicate 257 hA)] (Returns (builtD (replicate 257 hA)))
       , ProbeCase "a second leaf of one byte" [bytesD [hA, "\x00"]] Fails
       , ProbeCase "a first leaf of 31 bytes" [bytesD [short, hA]] Fails
       , ProbeCase "a last leaf of 33 bytes among eight" [bytesD (leaves 7 <> [long])] Fails
       ]

verifyMembership :: [ProbeCase]
verifyMembership =
  [ verify "3 leaves, leaf 0" three 0 hA [hB] True
  , verify "3 leaves, leaf 1" three 1 hB [hA] True
  , verify "3 leaves, leaf 2" three 2 hC [] True
  , verify "2 leaves, a wrong sibling" [hA, hB] 0 hA [blake hB] False
  , verify "7 leaves, leaf 0" seven 0 l0 [l1, right] True
  , verify "7 leaves, leaf 3" seven 3 l3 [l2, left] True
  , verify "7 leaves, leaf 4" seven 4 l4 [l5] True
  , verify "7 leaves, leaf 5" seven 5 l5 [l4] True
  , verify "7 leaves, leaf 6" seven 6 l6 [] True
  , verify "7 leaves, leaf 0 at index 1" seven 1 l0 [l1, right] False
  , verify "7 leaves, leaf 3 at index 2" seven 2 l3 [l2, left] False
  , verify "7 leaves, leaf 4 at index 5" seven 5 l4 [l5] False
  , verify "7 leaves, leaf 6 at index 4" seven 4 l6 [] False
  , verify "7 leaves, leaf 5 at index 6" seven 6 l5 [l4] False
  ]
    <> [ verify (show n <> " leaves, leaf " <> show i <> ", by the model") ls (toInteger i) (ls !! i) (pathOf ls i) True
       | (n, is) <- [(1, [0]), (2, [0, 1]), (4, [0, 2, 3]), (8, [0, 3, 7]), (100, [0, 50, 99])]
       , let ls = leaves n
       , i <- is
       ]
    <> [ verify "a path one sibling too long" eight 3 leaf (path <> [hA]) False
       , verify "a path one sibling too short" eight 3 leaf (init path) False
       , verify "a sibling for a leaf that is its own peak" seven 6 l6 [l5] False
       , verify "a path too long by a 31-byte sibling" eight 3 leaf (path <> [short]) False
       , verify "a path too short with a 31-byte sibling" eight 3 leaf [short, path !! 1] False
       , verify "another leaf's hash" eight 3 (eight !! 4) path False
       , verify "an index equal to the count" eight 8 leaf path False
       , verify "a negative index" eight (-1) leaf path False
       , verify "a leaf of 31 bytes" [short] 0 short [] False
       , ProbeCase "no leaves" [I 0, List [], I 0, B hA, List []] (Returns (boolD False))
       , ProbeCase "a negative count and an index below it" [I (-1), peaksD [(0, hA)], I (-2), B hA, List []] (Returns (boolD False))
       , ProbeCase
          "a count of 2^32 with a path that folds to its peak"
          [I (maxCount + 1), peaksD [(32, foldl branch hA (replicate 32 hB))], I 0, B hA, bytesD (replicate 32 hB)]
          (Returns (boolD False))
       , verify "a leaf of 31 bytes with a 33-byte sibling" [hA, hB] 0 short [long] False
       , ProbeCase "a 31-byte sibling in a path of the right length" (membership eight 3 leaf [short, path !! 1, path !! 2]) Fails
       , ProbeCase "a 33-byte last sibling in a path of the right length" (membership eight 3 leaf [path !! 0, path !! 1, long]) Fails
       , ProbeCase
          "a 31-byte peak above the leaf's peak"
          [I 7, peaksD (take 2 sevenPeaks <> [(2, short)]), I 6, B l6, List []]
          (Returns (boolD False))
       , ProbeCase
          "a peak below the leaf's peak at the wrong height"
          [I 7, peaksD ((3, l6) : drop 1 sevenPeaks), I 0, B l0, bytesD [l1, right]]
          (Returns (boolD False))
       , ProbeCase
          "a 31-byte sibling under a frontier that is not well formed"
          [I 7, peaksD (take 2 sevenPeaks <> [(2, short)]), I 4, B l4, bytesD [short]]
          (Returns (boolD False))
       ]
    <> [ProbeCase label [I c, peaksD ps, I 0, B hA, List []] (Returns (boolD False)) | (label, c, ps) <- malformed]
  where
    membership ls i leafHash siblings = [count ls, frontierD ls, I i, B leafHash, bytesD siblings]
    verify label ls i leafHash siblings result =
      ProbeCase label (membership ls i leafHash siblings) (Returns (boolD result))
    three = [hA, hB, hC]
    seven = leaves 7
    sevenPeaks = peaksOf seven
    (l0, l1, l2, l3, l4, l5, l6) = case seven of
      [a, b, c, d, e, f, g] -> (a, b, c, d, e, f, g)
      _ -> error "seven leaves"
    left = branch l0 l1
    right = branch l2 l3
    eight = leaves 8
    leaf = eight !! 3
    path = pathOf eight 3

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation_merkle_v1"
    [ run "hash_branch" (plam $ \a -> bytes (phashBranch # str 0 a # str 1 a)) hashBranch
    , run "empty_frontier" (plam $ \_ -> peaks pemptyFrontier) [ProbeCase "the empty frontier" [] (Returns (List []))]
    , run "encode_frontier" (plam $ \a -> bytes (pencodeFrontier # items 0 a)) encodeFrontier
    , run
        "encode_raw_frontier"
        (plam $ \a -> bytes (pencodeRawFrontier # items 0 a))
        [ ProbeCase "one raw peak" [List [List [I 24, B hA]]] (Returns (B ("\x81\x82\x18\x18\x58\x20" <> hA)))
        , ProbeCase "missing hash" [List [List [I 24]]] Fails
        , ProbeCase "trailing peak field" [List [List [I 24, B hA, I 0]]] Fails
        ]
    , run "frontier_is_well_formed" (plam $ \a -> bool (pfrontierIsWellFormed # int 0 a # items 1 a)) wellFormed
    , run "frontier_commitment" (plam $ \a -> bytes (pfrontierCommitment # int 0 a # items 1 a)) commitment
    , run "append_leaf" (plam $ \a -> peaks (pappendLeaf # int 0 a # items 1 a # str 2 a)) appendLeaf
    , run
        "build_frontier"
        ( plam $ \a ->
            pbuildFrontier (items 0 a) $ \n ps -> pconstrOf 0 [pforgetData (pdata n), peaks ps]
        )
        buildFrontier
    , run
        "verify_membership"
        (plam $ \a -> bool (pverifyMembership # int 0 a # items 1 a # int 2 a # str 3 a # items 4 a))
        verifyMembership
    ]
  where
    run function = probe ledger ("validation_merkle_v1." <> function <> ".mint")
