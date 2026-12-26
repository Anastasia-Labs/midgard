{-# LANGUAGE DuplicateRecordFields #-}

{- | Probe suite for "Midgard.Lib.TransitionTrace" against
@onchain/aiken/lib/midgard/transition-trace.ak@ through the eight probes of
@tests/fixtures/aiken-kernel-probes/validators/transition_trace.ak@.

Every expected value comes from the independent Haskell models below (a
16-slot binary hash tree, explicit nibble walks, and CBOR/Blake2b-256
constructions) and from the exact vectors of @transition-trace.test.ak@.
-}
module Kernels.TransitionTrace (tests) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Midgard.Lib.Data (pat)
import Midgard.Lib.Mpf (emptyMerkleTreeRoot)
import Midgard.Lib.TransitionTrace
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3 (Data (B, Constr, I, List), dataToBuiltinData)
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, testCase)
import Testing.Differential (Ledger, evaluated)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- Independent primitives ------------------------------------------------------

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialised :: Data -> ByteString
serialised = Builtins.fromBuiltin . Builtins.serialiseData . dataToBuiltinData

hex :: String -> ByteString
hex = BS.pack . go
  where
    go (a : b : rest) = fromIntegral (digit a * 16 + digit b) : go rest
    go _ = []
    digit c = length (takeWhile (/= c) "0123456789abcdef")

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

domainD :: Integer -> Data
domainD d = Constr d []

comb :: ByteString -> ByteString -> ByteString
comb a b = blake256 (a <> b)

nullH :: ByteString
nullH = BS.replicate 32 0

emptyRoot :: ByteString
emptyRoot = emptyMerkleTreeRoot

-- | Nibble @i@ (0..63) of a byte string, if in bounds.
nibMaybe :: ByteString -> Int -> Maybe Int
nibMaybe bs i
  | i < 0 || byteIdx >= BS.length bs = Nothing
  | otherwise =
      let b = fromIntegral (BS.index bs byteIdx)
       in Just (if even i then b `div` 16 else b `mod` 16)
  where
    byteIdx = i `div` 2

nib :: ByteString -> Int -> Int
nib bs i = case nibMaybe bs i of
  Just n -> n
  Nothing -> error ("nib out of range: " <> show i)

nibs :: ByteString -> Int -> Int -> ByteString
nibs bs start end = BS.pack [fromIntegral (nib bs i) | i <- [start .. end - 1]]

suf :: ByteString -> Int -> ByteString
suf bs c
  | even c = BS.cons 0xff (BS.drop (c `div` 2) bs)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (nib bs c)) (BS.drop ((c + 1) `div` 2) bs))

-- | Independent 16-slot binary Merkle tree root from an explicit 16-slot list.
merkle16Slots :: [ByteString] -> ByteString
merkle16Slots [r] = r
merkle16Slots xs = merkle16Slots (pairs xs)
  where
    pairs [] = []
    pairs (a : b : rest) = comb a b : pairs rest
    pairs _ = error "merkle16Slots: expected power-of-two length"

-- | Extract the four sibling subtrees @(n8, n4, n2, n1)@ for @slot@ in 0..15.
neighborsForSlot :: Int -> [ByteString] -> ByteString
neighborsForSlot slot slots =
  let b3 = testBit slot 3
      b2 = testBit slot 2
      b1 = testBit slot 1
      b0 = testBit slot 0
      (l8, r8) = splitAt 8 slots
      (h4, n8) = if b3 then (r8, merkle16Slots l8) else (l8, merkle16Slots r8)
      (l4, r4) = splitAt 4 h4
      (h2, n4) = if b2 then (r4, merkle16Slots l4) else (l4, merkle16Slots r4)
      (l2, r2) = splitAt 2 h2
      (h1, n2) = if b1 then (r2, merkle16Slots l2) else (l2, merkle16Slots r2)
      n1 = if b0 then head h1 else h1 !! 1
   in n8 <> n4 <> n2 <> n1

merkle16FromNeighbors :: Int -> ByteString -> ByteString -> ByteString
merkle16FromNeighbors branch node neighbors =
  let n8 = BS.take 32 neighbors
      n4 = BS.take 32 (BS.drop 32 neighbors)
      n2 = BS.take 32 (BS.drop 64 neighbors)
      n1 = BS.take 32 (BS.drop 96 neighbors)
      side b a s = if b then comb s a else comb a s
      p = side (testBit branch 0) node n1
      f = side (testBit branch 1) p n2
      e = side (testBit branch 2) f n4
   in side (testBit branch 3) e n8

sparse16Slots :: Int -> ByteString -> Int -> ByteString -> Maybe ByteString
sparse16Slots branch node other otherHash
  | branch == other = Nothing
  | other < 0 || other >= 16 = Nothing
  | otherwise =
      Just . merkle16Slots $
        [ if i == branch then node else if i == other then otherHash else nullH
        | i <- [0 .. 15]
        ]

-- Proof representation & independent models -----------------------------------

data MStep
  = MBranch Integer ByteString
  | MFork Integer Integer ByteString ByteString
  | MLeaf Integer ByteString ByteString
  deriving stock (Eq, Show)

stepD :: MStep -> Data
stepD = \case
  MBranch sk nb -> Constr 0 [I sk, B nb]
  MFork sk n p r -> Constr 1 [I sk, Constr 0 [I n, B p, B r]]
  MLeaf sk k v -> Constr 2 [I sk, B k, B v]

proofD :: [MStep] -> Data
proofD = List . fmap stepD

-- | Independent model of @commit_counted_root@.
modelCommit :: Integer -> ByteString -> Integer -> ByteString
modelCommit dom phasRoot count
  | count == 0 && phasRoot == emptyRoot = emptyRoot
  | otherwise = blake256 ("MidgardRootCountV1" <> serialised (domainD dom) <> phasRoot <> serialised (I count))

-- | Independent model of @counted_root_is_consistent@.
modelConsistent :: Integer -> ByteString -> ByteString -> Integer -> Bool
modelConsistent dom root phasRoot count
  | count < 0 = False
  | count == 0 = phasRoot == emptyRoot && root == emptyRoot
  | otherwise = phasRoot /= emptyRoot && root /= emptyRoot && root == modelCommit dom phasRoot count

-- | Independent model of @mpf.has@ (@Nothing@ = script failure).
modelIncluding :: ByteString -> ByteString -> Int -> [MStep] -> Maybe ByteString
modelIncluding path valHash cursor = \case
  [] -> Just (comb (suf path cursor) valHash)
  MBranch sk nb : rest -> do
    let next = cursor + fromInteger sk
    below <- modelIncluding path valHash (next + 1) rest
    branch <- nibMaybe path next
    let pref = if sk > 0 then nibs path cursor next else ""
    pure (comb pref (merkle16FromNeighbors branch below nb))
  MFork sk n p r : rest -> do
    let next = cursor + fromInteger sk
    below <- modelIncluding path valHash (next + 1) rest
    branch <- nibMaybe path next
    if branch == fromInteger n
      then Nothing
      else
        if n < 0 || n >= 16
          then Just "" -- impossible to equal any 32-byte root
          else do
            let pref = if sk > 0 then nibs path cursor next else ""
            sp <- sparse16Slots branch below (fromInteger n) (comb p r)
            pure (comb pref sp)
  MLeaf sk k v : rest -> do
    let next = cursor + fromInteger sk
    below <- modelIncluding path valHash (next + 1) rest
    branch <- nibMaybe path next
    other <- nibMaybe k next
    let pref = if sk > 0 then nibs path cursor next else ""
    sp <- sparse16Slots branch below other (comb (suf k (next + 1)) v)
    pure (comb pref sp)

modelVerifyRaw :: ByteString -> Integer -> ByteString -> ByteString -> [MStep] -> Maybe Bool
modelVerifyRaw root count keyBytes valBytes steps
  | count <= 0 = Just False
  | otherwise = do
      target <- if root == emptyRoot then Just nullH else if BS.length root == 32 then Just root else Nothing
      reconstructed <- modelIncluding (blake256 keyBytes) (blake256 valBytes) 0 steps
      pure (reconstructed == target)

-- | Independent total model of @mpf_proof_v1.does_not_have@.
modelDoesNotHave :: ByteString -> ByteString -> [MStep] -> Bool
modelDoesNotHave root keyBytes steps =
  let path = blake256 keyBytes
      target = if root == emptyRoot then nullH else root
   in BS.length target == 32 && wellFormed path 0 steps && go path 0 steps == target
  where
    prefixIsNibbles bs = BS.all (< 16) bs
    commonOk c sk = sk >= 0 && c + 1 + fromInteger sk <= 64
    forkOk nc n p r =
      nc + BS.length p < 64 && n >= 0 && n < 16 && BS.length r == 32 && prefixIsNibbles p
    wellFormed path c = \case
      [] -> True
      MBranch sk nb : rest ->
        commonOk c sk && BS.length nb == 128 && wellFormed path (c + 1 + fromInteger sk) rest
      MFork sk n p r : rest ->
        let nc = c + 1 + fromInteger sk
         in commonOk c sk && forkOk nc n p r && nib path (nc - 1) /= fromInteger n && wellFormed path nc rest
      [MLeaf sk k v] ->
        let nc = c + 1 + fromInteger sk
         in commonOk c sk
              && BS.length k == 32
              && BS.length v == 32
              && nib path (nc - 1) /= nib k (nc - 1)
              && nibs path c (nc - 1) == nibs k c (nc - 1)
      MLeaf sk k v : rest ->
        let nc = c + 1 + fromInteger sk
         in commonOk c sk
              && BS.length k == 32
              && BS.length v == 32
              && nib path (nc - 1) /= nib k (nc - 1)
              && wellFormed path nc rest

    go path c = \case
      [] -> nullH
      MBranch sk nb : rest ->
        let nc = c + 1 + fromInteger sk
         in comb (nibs path c (nc - 1)) (merkle16FromNeighbors (nib path (nc - 1)) (go path nc rest) nb)
      [MFork sk n p r] ->
        let nc = c + 1 + fromInteger sk
         in comb (nibs path c (nc - 1) <> BS.cons (fromIntegral n) p) r
      MFork sk n p r : rest ->
        let nc = c + 1 + fromInteger sk
            sp = expectSparse (sparse16Slots (nib path (nc - 1)) (go path nc rest) (fromInteger n) (comb p r))
         in comb (nibs path c (nc - 1)) sp
      [MLeaf _ k v] -> comb (suf k c) v
      MLeaf sk k v : rest ->
        let nc = c + 1 + fromInteger sk
            sp = expectSparse (sparse16Slots (nib path (nc - 1)) (go path nc rest) (nib k (nc - 1)) (comb (suf k nc) v))
         in comb (nibs path c (nc - 1)) sp
    expectSparse = maybe (error "modelDoesNotHave: unreachable invalid sparse16") id

-- Genuine proof fixtures ------------------------------------------------------

-- | Vectors from @onchain/aiken/lib/midgard/transition-trace.test.ak@.
singleRawRoot, singleTypedRoot :: ByteString
singleRawRoot = hex "8e6a655e86132c76e2ee2dfba167949b82854be7a7657567eaf4cb86daf53588"
singleTypedRoot = hex "0fe4e134a5df52ba919e462ade1ba22090792b63f1c99a747deadea952abf1d4"

rawNonMembershipSteps :: [MStep]
rawNonMembershipSteps =
  [ MLeaf
      0
      (hex "ee155ace9c40292074cb6aff8c9ccdd273c81648ff1149ef36bcea6ebb8a3e25")
      (hex "55951e629cad560ea5f8be280c35d8788ee84324b842fee1b41c546efb62d2d5")
  ]

-- | Find the first nibble index where two 32-byte paths diverge.
divergeAt :: ByteString -> ByteString -> Int
divergeAt a b = head [i | i <- [0 .. 63], nib a i /= nib b i]

-- | Construct a valid root directly from a key, value, and well-formed proof.
rootOf :: ByteString -> ByteString -> [MStep] -> ByteString
rootOf k v steps = case modelIncluding (blake256 k) (blake256 v) 0 steps of
  Just r | BS.length r == 32 -> r
  _ -> error "rootOf: invalid fixture steps"

-- | Construct a valid non-membership root for a key and well-formed exclusion proof.
exclRootOf :: ByteString -> [MStep] -> ByteString
exclRootOf k steps =
  let path = blake256 k
      go c = \case
        [] -> nullH
        MBranch sk nb : rest ->
          let nc = c + 1 + fromInteger sk
           in comb (nibs path c (nc - 1)) (merkle16FromNeighbors (nib path (nc - 1)) (go nc rest) nb)
        [MFork sk n p r] ->
          let nc = c + 1 + fromInteger sk
           in comb (nibs path c (nc - 1) <> BS.cons (fromIntegral n) p) r
        MFork sk n p r : rest ->
          let nc = c + 1 + fromInteger sk
              sp = maybe (error "exclRootOf: invalid Fork") id (sparse16Slots (nib path (nc - 1)) (go nc rest) (fromInteger n) (comb p r))
           in comb (nibs path c (nc - 1)) sp
        [MLeaf _ lk lv] -> comb (suf lk c) lv
        MLeaf sk lk lv : rest ->
          let nc = c + 1 + fromInteger sk
              sp = maybe (error "exclRootOf: invalid Leaf") id (sparse16Slots (nib path (nc - 1)) (go nc rest) (nib lk (nc - 1)) (comb (suf lk nc) lv))
           in comb (nibs path c (nc - 1)) sp
   in go 0 steps

-- | Build a 32-byte key path that agrees with @path@ on nibbles @[0, matchLen)@ and differs at @matchLen@.
divergingPath :: ByteString -> Int -> ByteString
divergingPath path matchLen =
  let mutateNib i =
        let orig = nib path i
         in if i == matchLen then (orig + 1) `mod` 16 else if i > matchLen then (orig + 5) `mod` 16 else orig
   in BS.pack [fromIntegral (mutateNib (2 * b) * 16 + mutateNib (2 * b + 1)) | b <- [0 .. 31]]

-- | Build a 128-byte neighbors block for @slot@ with two non-null sibling slots.
branchNeighbors :: Int -> ByteString
branchNeighbors slot =
  let sA = (slot + 1) `mod` 16
      sB = (slot + 7) `mod` 16
      slots =
        [ if i == sA
            then blake256 "sibA"
            else if i == sB then blake256 "sibB" else nullH
        | i <- [0 .. 15]
        ]
   in neighborsForSlot slot slots

-- | A valid @TransitionStep@ Data for the given schema version and step index.
transitionStepD :: Integer -> Integer -> Data
transitionStepD schemaVer idx =
  Constr
    0
    [ I schemaVer
    , I idx
    , Constr 2 [B (BS.replicate 32 0x33)]
    , Constr 2 []
    , B (BS.replicate 32 0x44)
    , B (BS.replicate 32 0x55)
    , I 0
    , I 0
    ]

-- | Build a genuine 2-key MPF trie holding two @(key, value)@ pairs and return @(root, proofA, proofB)@.
twoKeyTrie :: ByteString -> ByteString -> ByteString -> ByteString -> (ByteString, [MStep], [MStep])
twoKeyTrie k1 v1 k2 v2 =
  let p1 = blake256 k1
      p2 = blake256 k2
      sk = toInteger (divergeAt p1 p2)
      pr1 = [MLeaf sk p2 (blake256 v2)]
      pr2 = [MLeaf sk p1 (blake256 v1)]
      r1 = rootOf k1 v1 pr1
      r2 = rootOf k2 v2 pr2
   in if r1 == r2 then (r1, pr1, pr2) else error "twoKeyTrie: roots disagree"

-- Case builders ---------------------------------------------------------------

commitCases :: [ProbeCase]
commitCases =
  [ ProbeCase "cost: empty sentinel (domain 0, count 0)" [domainD 0, B emptyRoot, I 0] (Returns (B emptyRoot))
  , ProbeCase "empty sentinel (domain 4, count 0)" [domainD 4, B emptyRoot, I 0] (Returns (B emptyRoot))
  , ProbeCase "count 0 with non-empty phas_root hashes" [domainD 2, B singleRawRoot, I 0] (Returns (B (modelCommit 2 singleRawRoot 0)))
  , ProbeCase "count 1 with empty phas_root hashes" [domainD 2, B emptyRoot, I 1] (Returns (B (modelCommit 2 emptyRoot 1)))
  ]
    <> [ ProbeCase (prefix d <> "domain " <> show d <> ", count 1") [domainD d, B singleRawRoot, I 1] (Returns (B (modelCommit d singleRawRoot 1)))
       | d <- [0 .. 6]
       ]
    <> [ ProbeCase (cntPrefix c <> "count boundary " <> show c) [domainD 4, B singleTypedRoot, I c] (Returns (B (modelCommit 4 singleTypedRoot c)))
       | c <- [-1000, -25, -1, 23, 24, 255, 256, 500, 65_535, 65_536, 150_000, 2 ^ (32 :: Int), 2 ^ (64 :: Int), 2 ^ (64 :: Int) + 1]
       ]
  where
    prefix 2 = "cost: "
    prefix _ = ""
    cntPrefix 500 = "cost: "
    cntPrefix 150_000 = "cost: "
    cntPrefix _ = ""

consistentCases :: [ProbeCase]
consistentCases =
  [ mk "cost: empty consistent" 0 emptyRoot emptyRoot 0
  , mk "cost: non-empty consistent (count 1)" 2 (modelCommit 2 singleRawRoot 1) singleRawRoot 1
  , mk "cost: non-empty consistent (count 150000)" 4 (modelCommit 4 singleTypedRoot 150_000) singleTypedRoot 150_000
  , mk "count 0, non-empty root" 0 singleRawRoot emptyRoot 0
  , mk "count 0, non-empty phas_root" 0 emptyRoot singleRawRoot 0
  , mk "count 0, both non-empty" 0 (modelCommit 0 singleRawRoot 0) singleRawRoot 0
  , mk "negative count with empty roots" 0 emptyRoot emptyRoot (-1)
  , mk "negative count with committed hash" 0 (modelCommit 0 singleRawRoot (-1)) singleRawRoot (-1)
  , mk "positive count, empty phas_root" 2 (modelCommit 2 emptyRoot 1) emptyRoot 1
  , mk "positive count, empty root" 2 emptyRoot singleRawRoot 1
  , mk "wrong domain" 3 (modelCommit 2 singleRawRoot 1) singleRawRoot 1
  , mk "wrong count" 2 (modelCommit 2 singleRawRoot 2) singleRawRoot 1
  , mk "wrong phas_root" 2 (modelCommit 2 singleRawRoot 1) singleTypedRoot 1
  ]
    <> [mk ("all domains consistent: " <> show d) d (modelCommit d singleRawRoot 7) singleRawRoot 7 | d <- [0 .. 6]]
  where
    mk label d r p c = ProbeCase label [domainD d, B r, B p, I c] (Returns (boolD (modelConsistent d r p c)))

countProofCases :: [ProbeCase]
countProofCases =
  [ mk "cost: valid empty proof" 0 emptyRoot emptyRoot 0 0 emptyRoot 0
  , mk "cost: valid non-empty proof" 2 r2 singleRawRoot 5 2 r2 5
  , mk "wrong domain in proof" 3 r2 singleRawRoot 5 2 r2 5
  , mk "wrong root in proof" 2 singleTypedRoot singleRawRoot 5 2 r2 5
  , mk "wrong count in proof" 2 r2 singleRawRoot 4 2 r2 5
  , mk "inconsistent phas_root" 2 r2 singleTypedRoot 5 2 r2 5
  , mk "negative count" 2 emptyRoot emptyRoot (-1) 2 emptyRoot (-1)
  , mk "empty phas_root with positive count" 2 (modelCommit 2 emptyRoot 1) emptyRoot 1 2 (modelCommit 2 emptyRoot 1) 1
  ]
  where
    r2 = modelCommit 2 singleRawRoot 5
    mk label pd pr pp pc ed er ec =
      let proof = Constr 0 [domainD pd, B pr, B pp, I pc]
          ok = pd == ed && pr == er && pc == ec && modelConsistent pd pr pp pc
       in ProbeCase label [proof, domainD ed, B er, I ec] (Returns (boolD ok))

rawMembershipCases :: [ProbeCase]
rawMembershipCases =
  [ mk "cost: Aiken 1-leaf raw fixture" singleRawRoot 1 "\x01" "\xaa" []
  , mk "Aiken wrong value" singleRawRoot 1 "\x01" "\xab" []
  , mk "Aiken wrong key" singleRawRoot 1 "\x02" "\xaa" []
  , mk "count 0 returns False" singleRawRoot 0 "\x01" "\xaa" []
  , mk "count -1 with short root returns False" "abc" (-1) "\x01" "\xaa" []
  , mk "emptyRoot sentinel with count 1 returns False" emptyRoot 1 "\x01" "\xaa" []
  , mk "cost: 1-step Leaf (skip 0)" leaf0Root 2 kA vA leaf0Steps
  , mk "1-step Leaf (skip 3, odd cursor)" leaf3Root 2 kA vA leaf3Steps
  , mk "cost: 1-step Fork (skip 2, non-empty prefix)" forkRoot 3 kA vA forkSteps
  , mk "cost: 1-step Branch (skip 1)" branchRoot 4 kA vA branchSteps
  , mk "cost: 3-step Branch -> Fork -> Leaf" deepRoot 8 kA vA deepSteps
  , mk "3-step wrong value" deepRoot 8 kA "bad" deepSteps
  , mk "short Branch neighbors returns False (mpf.has)" branchRoot 4 kA vA [MBranch 1 (BS.replicate 127 0)]
  , mk "out-of-range Fork nibble 16 returns False (mpf.has)" forkRoot 3 kA vA [MFork 2 16 "\x01" (blake256 "r")]
  , mk "non-32B root with count 1 fails" (BS.replicate 31 0x01) 1 "\x01" "\xaa" []
  , mk "empty 0B root with count 1 fails" "" 1 "\x01" "\xaa" []
  , mk "Fork with equal nibble fails" forkRoot 3 kA vA [MFork 2 (toInteger (nib pA 2)) "\x01" (blake256 "r")]
  , mk "Leaf with equal nibble fails" leaf0Root 2 kA vA [MLeaf 0 pA (blake256 "v")]
  , mk "Branch cursor >= 64 fails" branchRoot 4 kA vA [MBranch 64 (branchNeighbors 0)]
  , mk "Branch skip -1 at cursor 0 fails" branchRoot 4 kA vA [MBranch (-1) (branchNeighbors 0)]
  ]
  where
    mk label r c k v pr = ProbeCase label [B r, I c, B k, B v, proofD pr] (maybe Fails (Returns . boolD) (modelVerifyRaw r c k v pr))
    kA = "key-alpha"
    vA = "val-alpha"
    pA = blake256 kA
    leaf0Steps = [MLeaf 0 (divergingPath pA 0) (blake256 "other0")]
    leaf0Root = rootOf kA vA leaf0Steps
    leaf3Steps = [MLeaf 3 (divergingPath pA 3) (blake256 "other3")]
    leaf3Root = rootOf kA vA leaf3Steps
    forkSteps = [MFork 2 (toInteger ((nib pA 2 + 1) `mod` 16)) "\x02\x0f" (blake256 "sub")]
    forkRoot = rootOf kA vA forkSteps
    branchSteps = [MBranch 1 (branchNeighbors (nib pA 1))]
    branchRoot = rootOf kA vA branchSteps
    deepSteps =
      [ MBranch 0 (branchNeighbors (nib pA 0))
      , MFork 2 (toInteger ((nib pA 3 + 3) `mod` 16)) "\x00\x09" (blake256 "deep-fork")
      , MLeaf 1 (divergingPath pA 5) (blake256 "deep-leaf")
      ]
    deepRoot = rootOf kA vA deepSteps

membershipWithBytesCases :: [ProbeCase]
membershipWithBytesCases =
  [ ProbeCase "cost: Aiken typed membership fixture" [mkWit 3 typedCounted singleTypedRoot 1 (I 0) (B "\xaa") [], domainD 3, B typedCounted, I 1, B (serialised (I 0)), B (serialised (B "\xaa"))] (Returns (boolD True))
  , ProbeCase "cost: 2-step Branch+Leaf counted membership" [mkWit 5 deepCounted deepPhas 4 (I 7) (B "v") deepSteps, domainD 5, B deepCounted, I 4, B kB, B vB] (Returns (boolD True))
  , ProbeCase "wrong domain" [mkWit 2 typedCounted singleTypedRoot 1 (I 0) (B "\xaa") [], domainD 3, B typedCounted, I 1, B (serialised (I 0)), B (serialised (B "\xaa"))] (Returns (boolD False))
  , ProbeCase "wrong expected_root" [mkWit 3 typedCounted singleTypedRoot 1 (I 0) (B "\xaa") [], domainD 3, B singleRawRoot, I 1, B (serialised (I 0)), B (serialised (B "\xaa"))] (Returns (boolD False))
  , ProbeCase "wrong expected_count" [mkWit 3 typedCounted singleTypedRoot 1 (I 0) (B "\xaa") [], domainD 3, B typedCounted, I 2, B (serialised (I 0)), B (serialised (B "\xaa"))] (Returns (boolD False))
  , ProbeCase "count 0 with consistent empty root returns False" [mkWit 3 emptyRoot emptyRoot 0 (I 0) (B "\xaa") [], domainD 3, B emptyRoot, I 0, B (serialised (I 0)), B (serialised (B "\xaa"))] (Returns (boolD False))
  , ProbeCase "count -1 returns False" [mkWit 3 emptyRoot emptyRoot (-1) (I 0) (B "\xaa") [], domainD 3, B emptyRoot, I (-1), B (serialised (I 0)), B (serialised (B "\xaa"))] (Returns (boolD False))
  , ProbeCase "wrong key_bytes" [mkWit 3 typedCounted singleTypedRoot 1 (I 0) (B "\xaa") [], domainD 3, B typedCounted, I 1, B (serialised (I 1)), B (serialised (B "\xaa"))] (Returns (boolD False))
  , ProbeCase "wrong value_bytes" [mkWit 3 typedCounted singleTypedRoot 1 (I 0) (B "\xaa") [], domainD 3, B typedCounted, I 1, B (serialised (I 0)), B (serialised (B "\xbb"))] (Returns (boolD False))
  , ProbeCase "non-32B phas_root matching counted root fails" [mkWit 3 badLenCounted "short" 1 (I 0) (B "\xaa") [], domainD 3, B badLenCounted, I 1, B "\x01", B "\xaa"] Fails
  , ProbeCase "equal Fork nibble fails" [mkWit 5 deepCounted deepPhas 4 (I 7) (B "v") [MFork 0 (toInteger (nib pB 0)) "" (blake256 "x")], domainD 5, B deepCounted, I 4, B kB, B vB] Fails
  ]
  where
    typedCounted = modelCommit 3 singleTypedRoot 1
    badLenCounted = modelCommit 3 "short" 1
    kB = "event-key-bytes"
    vB = "event-val-bytes"
    pB = blake256 kB
    deepSteps = [MBranch 0 (branchNeighbors (nib pB 0)), MLeaf 2 (divergingPath pB 3) (blake256 "sib")]
    deepPhas = rootOf kB vB deepSteps
    deepCounted = modelCommit 5 deepPhas 4
    mkWit d r p c k v pr = Constr 0 [domainD d, B r, B p, I c, k, v, proofD pr]

nonMembershipCases :: [ProbeCase]
nonMembershipCases =
  [ ProbeCase "cost: Aiken empty root non-membership" [mkWit 3 emptyRoot emptyRoot 0 (B "\x01") [], domainD 3, B emptyRoot, I 0, B "\x01"] (Returns (boolD True))
  , ProbeCase "empty root rejects non-empty proof" [mkWit 3 emptyRoot emptyRoot 0 (B "\x01") rawNonMembershipSteps, domainD 3, B emptyRoot, I 0, B "\x01"] (Returns (boolD False))
  , ProbeCase "cost: Aiken raw terminal Leaf (skip 0)" [mkWit 3 singleCounted singleRawRoot 1 (B "\x02") rawNonMembershipSteps, domainD 3, B singleCounted, I 1, B "\x02"] (Returns (boolD True))
  , ProbeCase "cost: terminal Leaf (skip 3, canonical)" [mkWit 2 leaf3Counted leaf3Phas 1 (B kN) leaf3Steps, domainD 2, B leaf3Counted, I 1, B kN] (Returns (boolD True))
  , ProbeCase "terminal Leaf (skip 2, odd start after Branch)" [mkWit 2 brLeafCounted brLeafPhas 3 (B kN) brLeafSteps, domainD 2, B brLeafCounted, I 3, B kN] (Returns (boolD True))
  , ProbeCase "cost: terminal Fork (skip 2, non-empty prefix)" [mkWit 2 forkCounted forkPhas 2 (B kN) forkSteps, domainD 2, B forkCounted, I 2, B kN] (Returns (boolD True))
  , ProbeCase "terminal Fork (skip 0, empty prefix)" [mkWit 2 fork0Counted fork0Phas 2 (B kN) fork0Steps, domainD 2, B fork0Counted, I 2, B kN] (Returns (boolD True))
  , ProbeCase "Branch to empty slot (Branch -> [])" [mkWit 2 brEmptyCounted brEmptyPhas 3 (B kN) brEmptySteps, domainD 2, B brEmptyCounted, I 3, B kN] (Returns (boolD True))
  , ProbeCase "cost: 2-step Branch -> Leaf (canonical)" [mkWit 2 brLeafCounted brLeafPhas 3 (B kN) brLeafSteps, domainD 2, B brLeafCounted, I 3, B kN] (Returns (boolD True))
  , ProbeCase "2-step Fork -> Leaf (non-terminal Fork)" [mkWit 2 fkLeafCounted fkLeafPhas 4 (B kN) fkLeafSteps, domainD 2, B fkLeafCounted, I 4, B kN] (Returns (boolD True))
  , ProbeCase "2-step Leaf -> Leaf (non-terminal Leaf)" [mkWit 2 lfLeafCounted lfLeafPhas 4 (B kN) lfLeafSteps, domainD 2, B lfLeafCounted, I 4, B kN] (Returns (boolD True))
  , ProbeCase "wrong domain returns False" [mkWit 1 singleCounted singleRawRoot 1 (B "\x02") rawNonMembershipSteps, domainD 3, B singleCounted, I 1, B "\x02"] (Returns (boolD False))
  , ProbeCase "wrong root returns False" [mkWit 3 singleCounted singleRawRoot 1 (B "\x02") rawNonMembershipSteps, domainD 3, B leaf3Counted, I 1, B "\x02"] (Returns (boolD False))
  , ProbeCase "wrong key_bytes returns False" [mkWit 3 singleCounted singleRawRoot 1 (B "\x02") rawNonMembershipSteps, domainD 3, B singleCounted, I 1, B "\x01"] (Returns (boolD False))
  , -- Total malformed proof checks: every single one MUST return False (never Fails!)
    malformed "negative skip returns False" [MBranch (-1) (branchNeighbors 0)]
  , malformed "skip past 64 nibbles returns False" [MBranch 64 (branchNeighbors 0)]
  , malformed "two steps past 64 nibbles returns False" [MBranch 63 (branchNeighbors (nib pN 63)), MBranch 0 (branchNeighbors 0)]
  , malformed "Branch neighbors 127B returns False" [MBranch 0 (BS.replicate 127 0)]
  , malformed "Branch neighbors 129B returns False" [MBranch 0 (BS.replicate 129 0)]
  , malformed "Fork nibble -1 returns False" [MFork 0 (-1) "" (blake256 "r")]
  , malformed "Fork nibble 16 returns False" [MFork 0 16 "" (blake256 "r")]
  , malformed "Fork equal nibble returns False" [MFork 0 (toInteger (nib pN 0)) "" (blake256 "r")]
  , malformed "Fork root 31B returns False" [MFork 0 (toInteger ((nib pN 0 + 1) `mod` 16)) "" (BS.replicate 31 1)]
  , malformed "Fork non-nibble prefix byte 0x10 returns False" [MFork 0 (toInteger ((nib pN 0 + 1) `mod` 16)) "\x10" (blake256 "r")]
  , collidingMalformed "Fork non-nibble prefix byte 0x10 (colliding root) returns False" [MFork 0 (toInteger ((nib pN 0 + 1) `mod` 16)) "\x10" (blake256 "r")]
  , malformed "Fork prefix too long (>= 64) returns False" [MFork 0 (toInteger ((nib pN 0 + 1) `mod` 16)) (BS.replicate 63 0x01) (blake256 "r")]
  , collidingMalformed "Fork at cursor 63 with empty prefix (colliding root) returns False" [MFork 63 (toInteger ((nib pN 63 + 1) `mod` 16)) "" (blake256 "r")]
  , malformed "Leaf key 31B returns False" [MLeaf 0 (BS.replicate 31 1) (blake256 "v")]
  , malformed "Leaf value 31B returns False" [MLeaf 0 (divergingPath pN 0) (BS.replicate 31 1)]
  , malformed "Leaf equal nibble returns False" [MLeaf 0 pN (blake256 "v")]
  , collidingMalformed "terminal Leaf disagrees on skipped nibble 0 (even start)" [MLeaf 3 (divergingPath pN 0) (blake256 "v")]
  , collidingMalformed "terminal Leaf disagrees on skipped nibble 2 (middle byte)" [MLeaf 3 (divergingPath pN 2) (blake256 "v")]
  , collidingMalformed "terminal Leaf disagrees on skipped odd start nibble" [MBranch 0 (branchNeighbors (nib pN 0)), MLeaf 2 (divergingPath pN 1) (blake256 "v")]
  , collidingMalformed "terminal Leaf disagrees on skipped odd end nibble" [MBranch 0 (branchNeighbors (nib pN 0)), MLeaf 3 (divergingPath pN 3) (blake256 "v")]
  , ProbeCase "non-32B empty phas_root returns False" [mkWit 2 emptyLenCounted "" 1 (B kN) [], domainD 2, B emptyLenCounted, I 1, B kN] (Returns (boolD False))
  , ProbeCase "non-32B 3B phas_root returns False" [mkWit 2 shortLenCounted "abc" 1 (B kN) [], domainD 2, B shortLenCounted, I 1, B kN] (Returns (boolD False))
  ]
  where
    kN = "absent-key-v1"
    pN = blake256 kN
    singleCounted = modelCommit 3 singleRawRoot 1
    leaf3Steps = [MLeaf 3 (divergingPath pN 3) (blake256 "lv3")]
    leaf3Phas = exclRootOf kN leaf3Steps
    leaf3Counted = modelCommit 2 leaf3Phas 1
    brLeafSteps = [MBranch 0 (branchNeighbors (nib pN 0)), MLeaf 2 (divergingPath pN 3) (blake256 "blv")]
    brLeafPhas = exclRootOf kN brLeafSteps
    brLeafCounted = modelCommit 2 brLeafPhas 3
    forkSteps = [MFork 2 (toInteger ((nib pN 2 + 1) `mod` 16)) "\x05\x0a" (blake256 "fk")]
    forkPhas = exclRootOf kN forkSteps
    forkCounted = modelCommit 2 forkPhas 2
    fork0Steps = [MFork 0 (toInteger ((nib pN 0 + 1) `mod` 16)) "" (blake256 "fk0")]
    fork0Phas = exclRootOf kN fork0Steps
    fork0Counted = modelCommit 2 fork0Phas 2
    brEmptySteps = [MBranch 1 (branchNeighbors (nib pN 1))]
    brEmptyPhas = exclRootOf kN brEmptySteps
    brEmptyCounted = modelCommit 2 brEmptyPhas 3
    fkLeafSteps =
      [ MFork 0 (toInteger ((nib pN 0 + 2) `mod` 16)) "\x03" (blake256 "fk1")
      , MLeaf 1 (divergingPath pN 2) (blake256 "lf1")
      ]
    fkLeafPhas = exclRootOf kN fkLeafSteps
    fkLeafCounted = modelCommit 2 fkLeafPhas 4
    lfLeafSteps =
      [ MLeaf 0 (divergingPath pN 0) (blake256 "lf0")
      , MLeaf 2 (divergingPath pN 3) (blake256 "lf2")
      ]
    lfLeafPhas = exclRootOf kN lfLeafSteps
    lfLeafCounted = modelCommit 2 lfLeafPhas 4
    emptyLenCounted = modelCommit 2 "" 1
    shortLenCounted = modelCommit 2 "abc" 1
    mkWit d r p c k pr = Constr 0 [domainD d, B r, B p, I c, k, proofD pr]
    malformed label badSteps =
      let ok = modelDoesNotHave leaf3Phas kN badSteps
       in ProbeCase label [mkWit 2 leaf3Counted leaf3Phas 1 (B kN) badSteps, domainD 2, B leaf3Counted, I 1, B kN] (Returns (boolD ok))
    -- Use the exact root the malformed step would reconstruct if unchecked, so only well-formedness guards refuse it.
    collidingMalformed label badSteps =
      let phas = exclRootOf kN badSteps
          counted = modelCommit 2 phas 1
          ok = modelDoesNotHave phas kN badSteps
       in ProbeCase label [mkWit 2 counted phas 1 (B kN) badSteps, domainD 2, B counted, I 1, B kN] (Returns (boolD ok))

indexedTraceCases :: [ProbeCase]
indexedTraceCases =
  [ ProbeCase "cost: valid step 0 of 1" [mkTrace 4 r0 p0 1 0 step0 [], B r0, I 1] (Returns (boolD True))
  , ProbeCase "cost: valid step 2 of 5 (Aiken sample_transition_step_v1)" [mkTrace 4 r2 p2 5 2 step2 [], B r2, I 5] (Returns (boolD True))
  , ProbeCase "valid step 300 of 400 (2-byte CBOR key)" [mkTrace 4 r300 p300 400 300 step300 [], B r300, I 400] (Returns (boolD True))
  , ProbeCase "wrong domain (DepositsRootDomain)" [mkTrace 3 r2 p2 5 2 step2 [], B r2, I 5] (Returns (boolD False))
  , ProbeCase "key /= step.step_index" [mkTrace 4 rBadIdx pBadIdx 5 1 step2 [], B rBadIdx, I 5] (Returns (boolD False))
  , ProbeCase "schema_version 0 rejected" [mkTrace 4 rVer0 pVer0 5 2 (transitionStepD 0 2) [], B rVer0, I 5] (Returns (boolD False))
  , ProbeCase "schema_version 2 rejected" [mkTrace 4 rVer2 pVer2 5 2 (transitionStepD 2 2) [], B rVer2, I 5] (Returns (boolD False))
  , ProbeCase "negative key -1 rejected" [mkTrace 4 rNeg pNeg 5 (-1) (transitionStepD 1 (-1)) [], B rNeg, I 5] (Returns (boolD False))
  , ProbeCase "key == count rejected" [mkTrace 4 rAtCount pAtCount 5 5 (transitionStepD 1 5) [], B rAtCount, I 5] (Returns (boolD False))
  , ProbeCase "wrong expected_count" [mkTrace 4 r2 p2 5 2 step2 [], B r2, I 6] (Returns (boolD False))
  , ProbeCase "equal Fork nibble fails before schema check" [mkTrace 4 rVer0 pVer0 5 2 (transitionStepD 0 2) [MFork 0 (toInteger (nib (blake256 (serialised (I 2))) 0)) "" (blake256 "x")], B rVer0, I 5] Fails
  ]
  where
    step0 = transitionStepD 1 0
    step2 = transitionStepD 1 2
    step300 = transitionStepD 1 300
    commitStep k st cnt =
      let p = rootOf (serialised (I k)) (serialised st) []
       in (p, modelCommit 4 p cnt)
    (p0, r0) = commitStep 0 step0 1
    (p2, r2) = commitStep 2 step2 5
    (p300, r300) = commitStep 300 step300 400
    (pBadIdx, rBadIdx) = commitStep 1 step2 5
    (pVer0, rVer0) = commitStep 2 (transitionStepD 0 2) 5
    (pVer2, rVer2) = commitStep 2 (transitionStepD 2 2) 5
    (pNeg, rNeg) = commitStep (-1) (transitionStepD 1 (-1)) 5
    (pAtCount, rAtCount) = commitStep 5 (transitionStepD 1 5) 5
    mkTrace d r p c k st pr = Constr 0 [domainD d, B r, B p, I c, I k, st, proofD pr]

adjacentTraceCases :: [ProbeCase]
adjacentTraceCases =
  [ ProbeCase "cost: valid adjacent pair (2, 3) of 5" [Constr 0 [wit2, wit3], B counted23, I 5] (Returns (boolD True))
  , ProbeCase "valid adjacent pair (0, 1) of 2" [Constr 0 [wit0, wit1], B counted01, I 2] (Returns (boolD True))
  , ProbeCase "reversed pair (3, 2) rejected" [Constr 0 [wit3, wit2], B counted23, I 5] (Returns (boolD False))
  , ProbeCase "duplicate pair (2, 2) rejected" [Constr 0 [wit2, wit2], B counted23, I 5] (Returns (boolD False))
  , ProbeCase "non-adjacent gap (0, 2) rejected" [Constr 0 [witG0, witG2], B counted02, I 5] (Returns (boolD False))
  , ProbeCase "invalid upper schema_version rejected" [Constr 0 [wit2b, wit3BadVer], B countedBadVer, I 5] (Returns (boolD False))
  , ProbeCase "wrong expected_root rejected" [Constr 0 [wit2, wit3], B counted01, I 5] (Returns (boolD False))
  ]
  where
    mkPair k1 st1 k2 st2 cnt =
      let (p, pr1, pr2) = twoKeyTrie (serialised (I k1)) (serialised st1) (serialised (I k2)) (serialised st2)
          r = modelCommit 4 p cnt
          w1 = Constr 0 [domainD 4, B r, B p, I cnt, I k1, st1, proofD pr1]
          w2 = Constr 0 [domainD 4, B r, B p, I cnt, I k2, st2, proofD pr2]
       in (r, w1, w2)
    (counted23, wit2, wit3) = mkPair 2 (transitionStepD 1 2) 3 (transitionStepD 1 3) 5
    (counted01, wit0, wit1) = mkPair 0 (transitionStepD 1 0) 1 (transitionStepD 1 1) 2
    (counted02, witG0, witG2) = mkPair 0 (transitionStepD 1 0) 2 (transitionStepD 1 2) 5
    (countedBadVer, wit2b, wit3BadVer) = mkPair 2 (transitionStepD 1 2) 3 (transitionStepD 0 3) 5

-- Port adapters ---------------------------------------------------------------

bytesOut :: Term s PByteString -> Term s PData
bytesOut = pforgetData . pdata

boolOut :: Term s PBool -> Term s PData
boolOut b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

-- | Verify compile-time-domain @*Of@ variants agree with the independent model across all 7 domains.
staticDomainTests :: TestTree
staticDomainTests =
  testCase "compile-time domain *Of variants agree with models across domains 0..6" $
    mapM_ checkDomain [0 .. 6]
  where
    checkDomain d = do
      let commitS = compiled (plam $ \r c -> bytesOut (pcommitCountedRootOf d # (pasByteStr # r) # (pasInt # c)))
          consS = compiled (plam $ \r p c -> boolOut (pcountedRootIsConsistentOf d # (pasByteStr # r) # (pasByteStr # p) # (pasInt # c)))
          cntS = compiled (plam $ \pr er ec -> boolOut (pverifyRootCountProofOf d # pr # (pasByteStr # er) # (pasInt # ec)))
          memS = compiled (plam $ \w er ec k v -> boolOut (pverifyRootMembershipWithBytesOf d # w # (pasByteStr # er) # (pasInt # ec) # (pasByteStr # k) # (pasByteStr # v)))
          nonS = compiled (plam $ \w er ec k -> boolOut (pverifyRootNonMembershipWithKeyBytesOf d # w # (pasByteStr # er) # (pasInt # ec) # (pasByteStr # k)))
          evalD s args = fst (evaluated s args)
          expectD v = Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData v))
          cr = modelCommit d singleRawRoot 1
          cntProof = Constr 0 [domainD d, B cr, B singleRawRoot, I 1]
          memWit = Constr 0 [domainD d, B cr, B singleRawRoot, I 1, B "\x01", B "\xaa", proofD []]
          nonWit = Constr 0 [domainD d, B emptyRoot, B emptyRoot, I 0, B "\x01", proofD []]
      assertEqual ("commitOf empty " <> show d) (expectD (B emptyRoot)) (evalD commitS [B emptyRoot, I 0])
      assertEqual ("commitOf non-empty " <> show d) (expectD (B cr)) (evalD commitS [B singleRawRoot, I 1])
      assertEqual ("consistentOf " <> show d) (expectD (boolD True)) (evalD consS [B cr, B singleRawRoot, I 1])
      assertEqual ("consistentOf bad " <> show d) (expectD (boolD False)) (evalD consS [B emptyRoot, B singleRawRoot, I 1])
      assertEqual ("countProofOf " <> show d) (expectD (boolD True)) (evalD cntS [cntProof, B cr, I 1])
      assertEqual ("membershipOf " <> show d) (expectD (boolD True)) (evalD memS [memWit, B cr, I 1, B "\x01", B "\xaa"])
      assertEqual ("nonMembershipOf empty " <> show d) (expectD (boolD True)) (evalD nonS [nonWit, B emptyRoot, I 0, B "\x01"])

-- Suite -----------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "Midgard.Lib.TransitionTrace"
    [ staticDomainTests
    , run
        "transition_trace.commit_counted_root"
        (plam $ \a -> bytesOut (pcommitCountedRoot # pdomainTag (pat 0 a) # str 1 a # int 2 a))
        commitCases
    , run
        "transition_trace.counted_root_is_consistent"
        (plam $ \a -> boolOut (pcountedRootIsConsistent # pdomainTag (pat 0 a) # str 1 a # str 2 a # int 3 a))
        consistentCases
    , run
        "transition_trace.verify_root_count_proof"
        (plam $ \a -> boolOut (pverifyRootCountProof # pat 0 a # pdomainTag (pat 1 a) # str 2 a # int 3 a))
        countProofCases
    , run
        "transition_trace.verify_root_membership_raw"
        (plam $ \a -> boolOut (pverifyRootMembershipRaw # str 0 a # int 1 a # str 2 a # str 3 a # (pasList # pat 4 a)))
        rawMembershipCases
    , run
        "transition_trace.verify_root_membership_with_bytes"
        (plam $ \a -> boolOut (pverifyRootMembershipWithBytes # pat 0 a # pdomainTag (pat 1 a) # str 2 a # int 3 a # str 4 a # str 5 a))
        membershipWithBytesCases
    , run
        "transition_trace.verify_root_non_membership_with_key_bytes"
        (plam $ \a -> boolOut (pverifyRootNonMembershipWithKeyBytes # pat 0 a # pdomainTag (pat 1 a) # str 2 a # int 3 a # str 4 a))
        nonMembershipCases
    , run
        "transition_trace.verify_indexed_trace_proof"
        (plam $ \a -> boolOut (pverifyIndexedTraceProof # pat 0 a # str 1 a # int 2 a))
        indexedTraceCases
    , run
        "transition_trace.verify_adjacent_trace_proof"
        (plam $ \a -> boolOut (pverifyAdjacentTraceProof # pat 0 a # str 1 a # int 2 a))
        adjacentTraceCases
    ]
  where
    run :: Text -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [ProbeCase] -> TestTree
    run fn = probe ledger (fn <> ".mint")
