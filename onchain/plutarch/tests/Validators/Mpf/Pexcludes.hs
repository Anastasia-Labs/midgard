{-# OPTIONS_GHC -O0 #-}

-- | Cases for @pexcludes.exclusion@.
module Validators.Mpf.Pexcludes (tests, Absence (..), absence, absenceOf) where

import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.Mpf.Phas hiding (tests)

redeemerOf :: Bytes -> Bytes -> [Step] -> Data
redeemerOf root k steps = List [B root, B k, proofData steps]

-- | A key a trie lacks, the trie's root, and the proof of its absence.
data Absence = Absence
  { akey :: Bytes
  , aroot :: Bytes
  , asteps :: [Step]
  }

absenceOf :: Bytes -> Trie -> Absence
absenceOf k trie = Absence k (trieRoot trie) (absenceProof trie (blake k))

{- | A key and the trie of the leaves that would sit beside it in the given
shape. The last step is the one that collapses once the key is gone.
-}
absence :: String -> [Shape] -> Absence
absence seed shapes =
  let k = BS8.pack ("absent key of " <> seed)
   in absenceOf k (trieOf (shaped seed (blake k) shapes))

accepts :: String -> Absence -> Case
accepts label a = withdrawCase label Accept (redeemerOf a.aroot a.akey a.asteps)

-- | The steps altered, against the unaltered root.
mismatch :: String -> Absence -> ([Step] -> [Step]) -> Case
mismatch label a f = withdrawCase label Reject (redeemerOf a.aroot a.akey (f a.asteps))

{- | The steps altered, against the root the altered steps reconstruct: only a
well-formedness check can refuse it.
-}
malformed :: String -> Absence -> ([Step] -> [Step]) -> Case
malformed label a f =
  let steps = f a.asteps
   in withdrawCase label Reject (redeemerOf (excluding (blake a.akey) 0 steps) a.akey steps)

lastOf :: (a -> a) -> [a] -> [a]
lastOf f steps = at (length steps - 1) f steps

-- | Alters the high nibble of the byte at an index.
flipHigh :: Int -> Bytes -> Bytes
flipHigh index bytes = BS.pack [if i == index then b `xor` 0x10 else b | (i, b) <- zip [0 ..] (BS.unpack bytes)]

leafEnd, skippedLeafEnd, oddLeafEnd, fiveShared, forkEnd, skippedForkEnd, branchEnd, deep :: Absence
fiveShared = absence "five shared" [SLeaf 5 3]
leafEnd = absence "a leaf at the end" [SBranch 0, SFork 0 3 1, SLeaf 0 6]
skippedLeafEnd = absence "a leaf after four skipped nibbles" [SBranch 0, SBranch 0, SLeaf 4 6]
oddLeafEnd = absence "a leaf after three skipped nibbles from an odd cursor" [SBranch 0, SLeaf 3 9]
forkEnd = absence "a fork at the end" [SBranch 0, SLeaf 1 4, SFork 0 11 2]
skippedForkEnd = absence "a fork after skipped nibbles" [SBranch 0, SFork 3 2 0]
branchEnd = absence "a branch at the end" [SLeaf 0 3, SFork 1 12 0, SBranch 2]
deep = absence "sixty-three leaf steps" (replicate 63 (SLeaf 0 1))

fruitsWithoutApple :: Absence
fruitsWithoutApple = absenceOf (utf8 "apple[uid: 58]") (fruitTrie (drop 1 fruits))

{- | A neighbouring leaf whose nibble also differs from the key's one past the
fork, so that a skip raised by one is refused by the shared-prefix check alone.
-}
divergingTwice :: Absence
divergingTwice =
  head
    [ a
    | n <- [0 :: Int ..]
    , let a = absence ("diverging twice " <> show n) [SBranch 0, SLeaf 2 6]
    , Leaf _ k _ <- [last a.asteps]
    , nibbleAt k 4 /= nibbleAt (blake a.akey) 4
    ]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "pexcludes"
    [ differentialPort ledger "pexcludes.exclusion.withdraw" withdrawCases
    , differentialPort ledger "pexcludes.exclusion.else" elseCases
    ]

elseCases :: [Case]
elseCases =
  accepts "the withdraw handler still accepts" leafEnd
    : otherPurposes (redeemerOf leafEnd.aroot leafEnd.akey leafEnd.asteps)

withdrawCases :: [Case]
withdrawCases =
  concat
    [ [ withdrawCase "the empty-trie sentinel, the empty proof" Accept (redeemerOf emptyRoot "any key" [])
      , withdrawCase "the library's null root, the empty proof" Accept (redeemerOf nullHash "any key" [])
      , accepts "fruit trie without the apple, the package's proof" fruitsWithoutApple
      , withdrawCase "prefix fixture: a fork collapsing after a skipped nibble" Accept (redeemerOf forkVector.vafter forkVector.vkey forkVector.vproof)
      , withdrawCase "prefix fixture: a leaf with a skip, then a branch" Accept (redeemerOf leafVector.vafter leafVector.vkey leafVector.vproof)
      , accepts "a trie of one key, forking on the first nibble" (absence "one other key" [SLeaf 0 5])
      , accepts "a trie of one key sharing five nibbles" fiveShared
      , accepts "a trie of one key sharing sixty-three nibbles" (absence "sixty-three shared" [SLeaf 63 3])
      , accepts "a leaf at the end" leafEnd
      , accepts "a leaf at the end after four skipped nibbles" skippedLeafEnd
      , accepts "a leaf at the end after three skipped nibbles, odd cursor" oddLeafEnd
      , accepts "a leaf at the end after two skipped nibbles, odd cursor to odd" divergingTwice
      , -- Only the part of the collapsing leaf's key from the cursor on is hashed and compared.
        withdrawCase "a leaf at the end whose key differs before the cursor" Accept $
          redeemerOf skippedLeafEnd.aroot skippedLeafEnd.akey (lastOf (onLeaf $ \s k v -> Leaf s (flipByte 0 k) v) skippedLeafEnd.asteps)
      , accepts "a fork at the end" forkEnd
      , accepts "a fork at the end after skipped nibbles" skippedForkEnd
      , accepts "a fork at the end, first step" (absence "a lone fork" [SFork 0 5 0])
      , accepts "a fork at the end whose prefix ends on the last nibble" (absence "longest prefix" [SFork 0 7 62])
      , accepts "a fork at the end with no prefix on nibble 61, the last odd place one fits" (absence "fork at sixty-one" (replicate 61 (SLeaf 0 1) <> [SFork 0 5 0]))
      , accepts "sixty-four branch steps of sixteen children" (absence "full branches" (replicate 64 (SFull 0)))
      , accepts "a fork at the end on the last nibble but one" (absence "fork at sixty-two" (replicate 62 (SLeaf 0 1) <> [SFork 0 5 0]))
      , accepts "a branch at the end" branchEnd
      , accepts "a lone branch" (absence "a lone branch" [SBranch 0])
      , accepts "sixty-four leaf steps" (absence "sixty-four leaves" (replicate 64 (SLeaf 0 7)))
      ]
    , [accepts ("three hundred keys: " <> k) (absenceOf (BS8.pack k) hundredsTrie) | k <- ["missing-1", "missing-2", "missing-3"]]
    , [accepts label (absence label shapes) | (label, shapes) <- mixedShapes]
    , [ accepts ("sixty-four leaf steps, neighbours " <> show offset <> " nibbles away") (absence ("offset " <> show offset) (replicate 64 (SLeaf 0 offset)))
      | offset <- [2, 8, 13 :: Int]
      ]
    , [ accepts ("cost: " <> show n <> " branch steps") (absence ("branch depth " <> show n) (replicate n (SBranch 0)))
      | n <- [1, 4, 8, 16, 32 :: Int]
      ]
    , [ accepts ("cost: " <> show n <> " fork steps, the last collapsing") (absence ("fork depth " <> show n) (replicate n (SFork 0 6 0)))
      | n <- [1, 4, 8, 16, 32 :: Int]
      ]
    , [ accepts ("cost: " <> show n <> " leaf steps, the last collapsing") (absence ("leaf depth " <> show n) (replicate n (SLeaf 0 9)))
      | n <- [1, 4, 8, 16, 32 :: Int]
      ]
    , -- The claim.
      [ withdrawCase "a key the trie holds, with its membership proof" Reject $
          let (k, _) = hundreds !! 9
           in redeemerOf (trieRoot hundredsTrie) k (trieProof hundredsTrie (blake k))
      , withdrawCase "the only key of a trie, with the empty proof" Reject $
          let o = opening "a trie of one key" []
           in redeemerOf o.oroot o.okey o.osteps
      , withdrawCase "a key the trie holds, its proof ending in a leaf" Reject $
          let o = opening "held, leaf" [SBranch 0, SLeaf 0 3]
           in redeemerOf o.oroot o.okey o.osteps
      , withdrawCase "a key the trie holds, its proof ending in a fork" Reject $
          let o = opening "held, fork" [SBranch 0, SFork 1 3 0]
           in redeemerOf o.oroot o.okey o.osteps
      , withdrawCase "a key the trie holds, its proof ending in a branch" Reject $
          let o = opening "held, branch" [SLeaf 0 3, SBranch 0]
           in redeemerOf o.oroot o.okey o.osteps
      , withdrawCase "another root" Reject (redeemerOf (flipByte 0 leafEnd.aroot) leafEnd.akey leafEnd.asteps)
      , withdrawCase "an unproven root, the empty proof" Reject (redeemerOf (BS.replicate 32 0x11) leafEnd.akey [])
      , withdrawCase "a populated root, the empty proof" Reject (redeemerOf leafEnd.aroot leafEnd.akey [])
      , withdrawCase "the sentinel as the root of a populated trie's proof" Reject (redeemerOf emptyRoot leafEnd.akey leafEnd.asteps)
      , withdrawCase "the null root with a populated trie's proof" Reject (redeemerOf nullHash leafEnd.akey leafEnd.asteps)
      , withdrawCase "another key" Reject (redeemerOf leafEnd.aroot (leafEnd.akey <> "x") leafEnd.asteps)
      , withdrawCase "the proof of another absent key" Reject $
          redeemerOf (trieRoot hundredsTrie) "missing-1" (absenceProof hundredsTrie (blake "missing-2"))
      ]
    , -- The steps, against the unaltered root.
      [ mismatch "the proof without its last step" leafEnd init
      , mismatch "the proof without its first step" leafEnd (drop 1)
      , mismatch "the proof with its last step twice" leafEnd (\steps -> steps <> [last steps])
      , mismatch "a branch step after the collapsing leaf" leafEnd (<> [Branch 0 (BS.replicate 128 0)])
      , mismatch "a branch step after the collapsing fork" forkEnd (<> [Branch 0 (BS.replicate 128 0)])
      , mismatch "last leaf: the neighbour's key altered after the fork" leafEnd (lastOf (onLeaf $ \s k v -> Leaf s (flipByte 31 k) v))
      , mismatch "last leaf: the neighbour's value altered" leafEnd (lastOf (onLeaf $ \s k v -> Leaf s k (flipByte 3 v)))
      , mismatch "last fork: skip raised" skippedForkEnd (lastOf (onFork $ \s n p r -> Fork (s + 1) n p r))
      , mismatch "last fork: skip lowered" skippedForkEnd (lastOf (onFork $ \s n p r -> Fork (s - 1) n p r))
      , mismatch "last fork: the neighbour at another nibble" forkEnd (lastOf (onFork $ \s n p r -> Fork s ((n + 1) `mod` 16) p r))
      , mismatch "last fork: the neighbour's prefix altered" forkEnd (lastOf (onFork $ \s n p r -> Fork s n (flipByte 1 p) r))
      , mismatch "last fork: the neighbour's root altered" forkEnd (lastOf (onFork $ \s n p r -> Fork s n p (flipByte 1 r)))
      , mismatch "last branch: skip raised" branchEnd (lastOf (onBranch $ \s n -> Branch (s + 1) n))
      , mismatch "last branch: neighbours altered" branchEnd (lastOf (onBranch $ \s n -> Branch s (flipByte 40 n)))
      , mismatch "an earlier leaf: the neighbour's value altered" branchEnd (at 0 (onLeaf $ \s k v -> Leaf s k (flipByte 0 v)))
      , mismatch "an earlier fork: the neighbour's root altered" branchEnd (at 1 (onFork $ \s n p r -> Fork s n p (flipByte 0 r)))
      , mismatch "a sixty-fifth step" (absence "sixty-four branches" (replicate 64 (SBranch 0))) (<> [Branch 0 (BS.replicate 128 0)])
      ]
    , -- The steps, against the root they reconstruct. The root of a collapsing
      -- leaf does not depend on its skip.
      [ malformed "last leaf: skip raised past the fork" divergingTwice (lastOf (onLeaf $ \s k v -> Leaf (s + 1) k v))
      , malformed "last leaf: skip lowered" skippedLeafEnd (lastOf (onLeaf $ \s k v -> Leaf (s - 1) k v))
      , malformed "last leaf: skip lowered to zero" oddLeafEnd (lastOf (onLeaf $ \_ k v -> Leaf 0 k v))
      , -- The collapsing leaf's root depends neither on its skip nor on its key
        -- before the cursor. With skip -1 the nibbles compared are those one
        -- place back, which the leaf shares with the key, so that nibble is
        -- altered too: only @skip >= 0@ refuses this.
        malformed "last leaf: skip -1, nothing else at fault" leafEnd (lastOf (onLeaf $ \_ k v -> Leaf (-1) (flipByte 0 k) v))
      , malformed "last leaf: a skipped nibble of the neighbour's key rewritten" skippedLeafEnd (lastOf (onLeaf $ \s k v -> Leaf s (flipByte 1 k) v))
      , malformed "last leaf: a skipped nibble rewritten, odd cursor" oddLeafEnd (lastOf (onLeaf $ \s k v -> Leaf s (flipByte 1 k) v))
      , malformed "last leaf: the first skipped nibble rewritten, the low half of a byte" oddLeafEnd (lastOf (onLeaf $ \s k v -> Leaf s (flipByte 0 k) v))
      , malformed "last leaf: the last skipped nibble rewritten, the high half of a byte" fiveShared (lastOf (onLeaf $ \s k v -> Leaf s (flipHigh 2 k) v))
      , malformed "last leaf: a whole skipped byte rewritten" fiveShared (lastOf (onLeaf $ \s k v -> Leaf s (flipHigh 1 k) v))
      , malformed "last leaf: the neighbour on the key's own nibble" leafEnd (lastOf (onLeaf $ \s _ v -> Leaf s (blake leafEnd.akey) v))
      , malformed "last leaf: a neighbour key of 33 bytes" leafEnd (lastOf (onLeaf $ \s k v -> Leaf s (k <> "\0") v))
      , malformed "last leaf: a neighbour key of 31 bytes" leafEnd (lastOf (onLeaf $ \s k v -> Leaf s (BS.take 31 k) v))
      , malformed "last leaf: a neighbour value of 31 bytes" leafEnd (lastOf (onLeaf $ \s k v -> Leaf s k (BS.take 31 v)))
      , malformed "last fork: the neighbour at nibble 16" forkEnd (lastOf (onFork $ \s _ p r -> Fork s 16 p r))
      , malformed "last fork: the neighbour at nibble 255" forkEnd (lastOf (onFork $ \s _ p r -> Fork s 255 p r))
      , malformed "last fork: the neighbour at nibble -1" forkEnd (lastOf (onFork $ \s _ p r -> Fork s (-1) p r))
      , malformed "last fork: the neighbour at the key's own nibble" forkEnd (lastOf (onFork $ \s _ p r -> Fork s (ownNibble forkEnd) p r))
      , malformed "last fork: a neighbour root of 31 bytes" forkEnd (lastOf (onFork $ \s n p r -> Fork s n p (BS.take 31 r)))
      , malformed "last fork: a prefix byte that is not a nibble" forkEnd (lastOf (onFork $ \s n p r -> Fork s n (p <> "\x10") r))
      , malformed "last fork: a prefix running to the end of the path" forkEnd (lastOf (onFork $ \s n _ r -> Fork s n (BS.replicate (64 - cursorAfter forkEnd) 2) r))
      , malformed "last fork: a negative skip" forkEnd (lastOf (onFork $ \_ n p r -> Fork (-1) n p r))
      , malformed "last fork: on the last nibble of the path" deep (<> [Fork 0 (toInteger ((nibbleAt (blake deep.akey) 63 + 1) `mod` 16)) BS.empty (rnd "no branch fits here")])
      , malformed "last branch: 129 bytes of neighbours" branchEnd (lastOf (onBranch $ \s n -> Branch s (n <> "\0")))
      , malformed "an earlier leaf: the neighbour on the key's own nibble" branchEnd (at 0 (onLeaf $ \s _ v -> Leaf s (blake branchEnd.akey) v))
      , malformed "an earlier fork: the neighbour at nibble 16" branchEnd (at 1 (onFork $ \s _ p r -> Fork s 16 p r))
      ]
    , -- The redeemer's parts that are read.
      [ withdrawCase "a step under constructor 3" Reject $
          List [B leafEnd.aroot, B leafEnd.akey, List (lastOf (onConstr $ \_ fs -> Constr 3 fs) (stepData <$> leafEnd.asteps))]
      , withdrawCase "the collapsing leaf without its value" Reject $
          List [B leafEnd.aroot, B leafEnd.akey, List (lastOf (onConstr $ \i fs -> Constr i (init fs)) (stepData <$> leafEnd.asteps))]
      , withdrawCase "the collapsing leaf's skip as bytes" Reject $
          List [B leafEnd.aroot, B leafEnd.akey, List (lastOf (onConstr $ \i fs -> Constr i (B "" : drop 1 fs)) (stepData <$> leafEnd.asteps))]
      , withdrawCase "a redeemer without the proof" Reject (List [B leafEnd.aroot, B leafEnd.akey])
      , withdrawCase "a root that is an integer" Reject (List [I 0, B leafEnd.akey, proofData leafEnd.asteps])
      , withdrawCase "a key that is an integer" Reject (List [B leafEnd.aroot, I 0, proofData leafEnd.asteps])
      , withdrawCase "the membership redeemer, a value before the proof" Reject (List [B leafEnd.aroot, B leafEnd.akey, B "v", proofData leafEnd.asteps])
      ]
    , -- Redeemer shape the walk never reads.
      [ withdrawCase "a fourth item in the redeemer" (ShapeOnly "The port reads the first three items: root, key and proof, and the proof must still reconstruct the root without the key. A fourth item enters no hash and no comparison, and a step script reads the same three positions.") $
          List [B leafEnd.aroot, B leafEnd.akey, proofData leafEnd.asteps, I 7]
      , withdrawCase "the collapsing leaf with a fourth field" (ShapeOnly shapeWhy) $
          List [B leafEnd.aroot, B leafEnd.akey, List (lastOf (onConstr $ \i fs -> Constr i (fs <> [I 1])) (stepData <$> leafEnd.asteps))]
      , withdrawCase "the collapsing fork's neighbour with a fourth field, under constructor 2" (ShapeOnly shapeWhy) $
          List [B forkEnd.aroot, B forkEnd.akey, List (lastOf (onNeighbor $ \_ fs -> Constr 2 (fs <> [B "junk"])) (stepData <$> forkEnd.asteps))]
      , withdrawCase "a branch step with a third field" (ShapeOnly shapeWhy) $
          List [B leafEnd.aroot, B leafEnd.akey, List (at 0 (onConstr $ \i fs -> Constr i (fs <> [I 1])) (stepData <$> leafEnd.asteps))]
      ]
    ]
  where
    shapeWhy = "The port reads a step's constructor index and the fields the hash and the step's checks are built from (skip, neighbours; skip, nibble, prefix, root; skip, key, value), and the result must still equal the root. A field after them, and the neighbour record's constructor index, enter no hash and no check, so the same key is shown absent under the same root."
    cursorAfter a = sum [1 + fromInteger (skipOf step) | step <- a.asteps]
    ownNibble a = toInteger (nibbleAt (blake a.akey) (cursorAfter a - 1))
    skipOf = \case
      Branch s _ -> s
      Fork s _ _ _ -> s
      Leaf s _ _ -> s
