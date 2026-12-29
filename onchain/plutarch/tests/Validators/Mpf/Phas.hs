{-# OPTIONS_GHC -O0 #-}

{- | Cases for @phas.membership@, and the reference Merkle Patricia Forestry the
three suites of this lane build their proofs from.

The reference is written from the pinned package
(@aiken/merkle_patricia_forestry@ and its @helpers@ and @merkling@): a trie
over 64-nibble paths with its root and its proofs, and a transliteration of
@do_including@ and @do_excluding@ that gives the root any list of steps
reconstructs, well formed or not. It is checked against the package's own
fruit trie and against the vectors of @midgard/mpf_prefix_fixture@.
-}
module Validators.Mpf.Phas (
  tests,

  -- * Reference
  Bytes,
  blake,
  combine,
  nullHash,
  emptyRoot,
  hex,
  nibbleAt,
  nibblesOf,
  suffixOf,
  merkle16,
  sparse16,
  merkleRoot,
  Step (..),
  stepData,
  proofData,
  including,
  excluding,
  Trie,
  trieOf,
  trieRoot,
  trieProof,
  absenceProof,

  -- * Tries of a chosen shape
  Shape (..),
  shaped,
  rnd,

  -- * Mutation
  at,
  flipByte,
  onBranch,
  onFork,
  onLeaf,
  onConstr,
  onNeighbor,

  -- * Vectors and openings
  fruits,
  fruitTrie,
  utf8,
  appleProof,
  mixedShapes,
  Opening (..),
  opening,
  hundreds,
  hundredsTrie,
  full,

  -- * Contexts
  ownCredential,
  walletInput,
  withdrawTx,
  withdrawCase,
  otherPurposes,
  forkVector,
  leafVector,
  Vector (..),
) where

import Data.Bits (xor)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as BS8
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import PlutusLedgerApi.V3
import PlutusTx.AssocMap qualified as AssocMap
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx

-- Reference: hashing and nibbles ---------------------------------------------------

type Bytes = BS.ByteString

blake :: Bytes -> Bytes
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | @helpers.combine@.
combine :: Bytes -> Bytes -> Bytes
combine left right = blake (left <> right)

hex :: String -> Bytes
hex = either error id . Base16.decode . BS8.pack

nullHash, nullHash2, nullHash4, nullHash8 :: Bytes
nullHash = BS.replicate 32 0
nullHash2 = combine nullHash nullHash
nullHash4 = combine nullHash2 nullHash2
nullHash8 = combine nullHash4 nullHash4

-- | @env.empty_merkle_tree_root@.
emptyRoot :: Bytes
emptyRoot = blake BS.empty

-- | @helpers.nibble@.
nibbleAt :: Bytes -> Int -> Int
nibbleAt bytes index =
  let byte = fromIntegral (BS.index bytes (index `div` 2))
   in if even index then byte `div` 16 else byte `mod` 16

nibblesList :: Bytes -> [Int]
nibblesList bytes = [nibbleAt bytes i | i <- [0 .. 2 * BS.length bytes - 1]]

fromNibbles :: [Int] -> Bytes
fromNibbles (high : low : rest) = BS.cons (fromIntegral (16 * high + low)) (fromNibbles rest)
fromNibbles [] = BS.empty
fromNibbles [_] = error "fromNibbles: an odd number of nibbles"

-- | @helpers.nibbles@.
nibblesOf :: Bytes -> Int -> Int -> Bytes
nibblesOf path start end = BS.pack [fromIntegral (nibbleAt path i) | i <- [start .. end - 1]]

-- | @helpers.suffix@.
suffixOf :: Bytes -> Int -> Bytes
suffixOf path cursor
  | even cursor = BS.cons 0xff (BS.drop (cursor `div` 2) path)
  | otherwise =
      BS.cons 0x10 (BS.cons (fromIntegral (nibbleAt path cursor)) (BS.drop ((cursor + 1) `div` 2) path))

-- Reference: merkling.ak, branch for branch ----------------------------------------

merkle16 :: Int -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes
merkle16 branch root n8 n4 n2 n1
  | branch <= 7 = combine (merkle8 branch root n4 n2 n1) n8
  | otherwise = combine n8 (merkle8 (branch - 8) root n4 n2 n1)

merkle8 :: Int -> Bytes -> Bytes -> Bytes -> Bytes -> Bytes
merkle8 branch root n4 n2 n1
  | branch <= 3 = combine (merkle4 branch root n2 n1) n4
  | otherwise = combine n4 (merkle4 (branch - 4) root n2 n1)

merkle4 :: Int -> Bytes -> Bytes -> Bytes -> Bytes
merkle4 branch root n2 n1
  | branch <= 1 = combine (if branch == 0 then combine root n1 else combine n1 root) n2
  | otherwise = combine n2 (if branch == 2 then combine root n1 else combine n1 root)

sparse16 :: Int -> Bytes -> Int -> Bytes -> Bytes
sparse16 me meHash neighbor neighborHash
  | me <= 7 =
      if neighbor <= 7
        then combine (sparse8 me meHash neighbor neighborHash) nullHash8
        else
          combine
            (merkle8 me meHash nullHash4 nullHash2 nullHash)
            (merkle8 (neighbor - 8) neighborHash nullHash4 nullHash2 nullHash)
  | neighbor >= 8 = combine nullHash8 (sparse8 (me - 8) meHash (neighbor - 8) neighborHash)
  | otherwise =
      combine
        (merkle8 neighbor neighborHash nullHash4 nullHash2 nullHash)
        (merkle8 (me - 8) meHash nullHash4 nullHash2 nullHash)

sparse8 :: Int -> Bytes -> Int -> Bytes -> Bytes
sparse8 me meHash neighbor neighborHash
  | me <= 3 =
      if neighbor <= 3
        then combine (sparse4 me meHash neighbor neighborHash) nullHash4
        else
          combine
            (merkle4 me meHash nullHash2 nullHash)
            (merkle4 (neighbor - 4) neighborHash nullHash2 nullHash)
  | neighbor >= 4 = combine nullHash4 (sparse4 (me - 4) meHash (neighbor - 4) neighborHash)
  | otherwise =
      combine
        (merkle4 neighbor neighborHash nullHash2 nullHash)
        (merkle4 (me - 4) meHash nullHash2 nullHash)

sparse4 :: Int -> Bytes -> Int -> Bytes -> Bytes
sparse4 me meHash neighbor neighborHash
  | me <= 1 =
      if neighbor <= 1
        then combine (combineMe neighborHash) nullHash2
        else combine (combineMe nullHash) (combineNeighbor nullHash)
  | neighbor >= 2 = combine nullHash2 (combineMe neighborHash)
  | otherwise = combine (combineNeighbor nullHash) (combineMe nullHash)
  where
    combineMe other = if me `mod` 2 == 0 then combine meHash other else combine other meHash
    combineNeighbor other =
      if neighbor `mod` 2 == 0 then combine neighborHash other else combine other neighborHash

-- Reference: proofs ------------------------------------------------------------------

data Step
  = Branch Integer Bytes
  | -- | skip, then the neighbour's nibble, prefix and root
    Fork Integer Integer Bytes Bytes
  | Leaf Integer Bytes Bytes
  deriving stock (Eq, Show)

stepData :: Step -> Data
stepData = \case
  Branch skip neighbors -> Constr 0 [I skip, B neighbors]
  Fork skip nibble prefix root -> Constr 1 [I skip, Constr 0 [I nibble, B prefix, B root]]
  Leaf skip key value -> Constr 2 [I skip, B key, B value]

proofData :: [Step] -> Data
proofData = List . fmap stepData

doBranch :: Bytes -> Int -> Int -> Bytes -> Bytes -> Bytes
doBranch path cursor next root neighbors =
  combine
    (nibblesOf path cursor (next - 1))
    (merkle16 (nibbleAt path (next - 1)) root (slice 0) (slice 32) (slice 64) (slice 96))
  where
    slice from = BS.take 32 (BS.drop from neighbors)

doFork :: Bytes -> Int -> Int -> Bytes -> (Int, Bytes, Bytes) -> Bytes
doFork path cursor next root (nibble, prefix, neighborRoot) =
  combine
    (nibblesOf path cursor (next - 1))
    (sparse16 (nibbleAt path (next - 1)) root nibble (combine prefix neighborRoot))

leafNeighbor :: Int -> Bytes -> Bytes -> (Int, Bytes, Bytes)
leafNeighbor next key value = (nibbleAt key (next - 1), suffixOf key next, value)

{- | @mpf_proof_v1.do_including@: the root the steps reconstruct with the key's
leaf under the last of them. It makes none of the well-formedness checks.
-}
including :: Bytes -> Bytes -> Int -> [Step] -> Bytes
including path valueHash cursor = \case
  [] -> combine (suffixOf path cursor) valueHash
  Branch skip neighbors : steps ->
    let next = cursor + 1 + fromInteger skip
     in doBranch path cursor next (including path valueHash next steps) neighbors
  Fork skip nibble prefix root : steps ->
    let next = cursor + 1 + fromInteger skip
     in doFork path cursor next (including path valueHash next steps) (fromInteger nibble, prefix, root)
  Leaf skip key value : steps ->
    let next = cursor + 1 + fromInteger skip
     in doFork path cursor next (including path valueHash next steps) (leafNeighbor next key value)

-- | @mpf_proof_v1.do_excluding@.
excluding :: Bytes -> Int -> [Step] -> Bytes
excluding path cursor = \case
  [] -> nullHash
  Branch skip neighbors : steps ->
    let next = cursor + 1 + fromInteger skip
     in doBranch path cursor next (excluding path next steps) neighbors
  [Fork skip nibble prefix root] ->
    combine (nibblesOf path cursor (cursor + fromInteger skip) <> BS.cons (fromInteger nibble) prefix) root
  Fork skip nibble prefix root : steps ->
    let next = cursor + 1 + fromInteger skip
     in doFork path cursor next (excluding path next steps) (fromInteger nibble, prefix, root)
  [Leaf _ key value] -> combine (suffixOf key cursor) value
  Leaf skip key value : steps ->
    let next = cursor + 1 + fromInteger skip
     in doFork path cursor next (excluding path next steps) (leafNeighbor next key value)

-- Reference: the trie ----------------------------------------------------------------

data Node
  = NLeaf Bytes Bytes
  | -- | the nibbles every key below shares, then the children by nibble
    NBranch [Int] (Map.Map Int Node)

-- | A trie over 32-byte paths, each with the hash of its value.
data Trie = Trie (Map.Map Bytes Bytes) (Maybe Node)

trieOf :: [(Bytes, Bytes)] -> Trie
trieOf entries =
  let leaves = Map.fromList entries
   in Trie leaves (if Map.null leaves then Nothing else Just (node 0 (Map.toList leaves)))
  where
    node _ [(path, valueHash)] = NLeaf path valueHash
    node cursor leaves =
      let shared = commonPrefix [drop cursor (nibblesList path) | (path, _) <- leaves]
          fork = cursor + length shared
          groups = Map.fromListWith (flip (<>)) [(nibbleAt path fork, [leaf]) | leaf@(path, _) <- leaves]
       in NBranch shared (node (fork + 1) <$> groups)
    commonPrefix paths
      | any null paths = []
      | all ((== head (head paths)) . head) paths = head (head paths) : commonPrefix (tail <$> paths)
      | otherwise = []

nodeHash :: Int -> Node -> Bytes
nodeHash cursor = \case
  NLeaf path valueHash -> combine (suffixOf path cursor) valueHash
  NBranch shared children ->
    combine (BS.pack (fromIntegral <$> shared)) (merkleRoot (childHashes (cursor + length shared + 1) children))

childHashes :: Int -> Map.Map Int Node -> [Bytes]
childHashes cursor children = [maybe nullHash (nodeHash cursor) (Map.lookup i children) | i <- [0 .. 15]]

merkleRoot :: [Bytes] -> Bytes
merkleRoot [root] = root
merkleRoot hashes = merkleRoot (pairs hashes)
  where
    pairs (left : right : rest) = combine left right : pairs rest
    pairs _ = []

trieRoot :: Trie -> Bytes
trieRoot (Trie _ root) = maybe nullHash (nodeHash 0) root

-- | The proof of a path the trie holds.
trieProof :: Trie -> Bytes -> [Step]
trieProof (Trie _ root) path = maybe (error "trieProof: the trie is empty") (go 0) root
  where
    go _ (NLeaf leafPath _)
      | leafPath == path = []
      | otherwise = error "trieProof: the trie lacks the path"
    go cursor (NBranch shared children) =
      let skip = toInteger (length shared)
          fork = cursor + length shared
          nibble = nibbleAt path fork
          below = fork + 1
          hashes = childHashes below children
          sibling level =
            let width = 2 ^ (level :: Int) :: Int
                start = ((nibble `div` width) `xor` 1) * width
             in merkleRoot (take width (drop start hashes))
          step = case Map.toList (Map.delete nibble children) of
            [(_, NLeaf leafPath valueHash)] -> Leaf skip leafPath valueHash
            [(other, NBranch otherShared otherChildren)] ->
              Fork
                skip
                (toInteger other)
                (BS.pack (fromIntegral <$> otherShared))
                (merkleRoot (childHashes (below + length otherShared + 1) otherChildren))
            _ -> Branch skip (BS.concat (sibling <$> [3, 2, 1, 0]))
       in case Map.lookup nibble children of
            Nothing -> error "trieProof: the trie lacks the path"
            Just child -> step : go below child

-- | The proof that a path is absent: its proof in the trie that also holds it.
absenceProof :: Trie -> Bytes -> [Step]
absenceProof (Trie leaves _) path
  | Map.member path leaves = error "absenceProof: the trie holds the path"
  | otherwise = trieProof (trieOf ((path, nullHash) : Map.toList leaves)) path

-- Tries of a chosen shape ----------------------------------------------------------------

-- | Deterministic filler bytes.
rnd :: String -> Bytes
rnd = blake . BS8.pack

{- | One step of the proof of a target path. Offsets (1 to 15) are added to the
target's own nibble to place a neighbour.
-}
data Shape
  = -- | skip: two leaves beside the target
    SBranch Int
  | -- | skip: a leaf in each of the fifteen other slots
    SFull Int
  | -- | skip, offset, length of the neighbouring branch's prefix
    SFork Int Int Int
  | -- | skip, offset: one leaf beside the target
    SLeaf Int Int
  deriving stock (Eq, Show)

{- | The leaves which, with the target, make a trie where the target's proof
has the given steps.
-}
shaped :: String -> Bytes -> [Shape] -> [(Bytes, Bytes)]
shaped seed target = go 0 (0 :: Int)
  where
    go _ _ [] = []
    go cursor i (shape : rest) =
      let fork = cursor + skipOf shape
          shared = take fork (nibblesList target)
          away k = (nibbleAt target fork + k) `mod` 16
          tag name = seed <> "/" <> show i <> "/" <> name
          leaf name nibbles =
            (fromNibbles (take 64 (nibbles <> nibblesList (rnd (tag name)))), rnd (tag name <> "/value"))
          new = case shape of
            SLeaf _ k -> [leaf "leaf" (shared <> [away k])]
            SFull _ -> [leaf ("slot " <> show k) (shared <> [away k]) | k <- [1 .. 15]]
            SBranch _ ->
              [ leaf "low" (shared <> [away (1 + (3 * i) `mod` 7)])
              , leaf "high" (shared <> [away (8 + (5 * i) `mod` 8)])
              ]
            SFork _ k prefix ->
              let common = shared <> [away k] <> take prefix (nibblesList (rnd (tag "prefix")))
               in [leaf "left" (common <> [3]), leaf "right" (common <> [12])]
       in new <> go (fork + 1) (i + 1) rest
    skipOf = \case
      SBranch skip -> skip
      SFull skip -> skip
      SFork skip _ _ -> skip
      SLeaf skip _ -> skip

-- Mutation -------------------------------------------------------------------------------

at :: Int -> (a -> a) -> [a] -> [a]
at index f xs = [if i == index then f x else x | (i, x) <- zip [0 ..] xs]

flipByte :: Int -> Bytes -> Bytes
flipByte index bytes = BS.pack [if i == index then b `xor` 1 else b | (i, b) <- zip [0 ..] (BS.unpack bytes)]

onBranch :: (Integer -> Bytes -> Step) -> Step -> Step
onBranch f = \case
  Branch skip neighbors -> f skip neighbors
  other -> error ("not a branch step: " <> show other)

onFork :: (Integer -> Integer -> Bytes -> Bytes -> Step) -> Step -> Step
onFork f = \case
  Fork skip nibble prefix root -> f skip nibble prefix root
  other -> error ("not a fork step: " <> show other)

onLeaf :: (Integer -> Bytes -> Bytes -> Step) -> Step -> Step
onLeaf f = \case
  Leaf skip k v -> f skip k v
  other -> error ("not a leaf step: " <> show other)

onConstr :: (Integer -> [Data] -> Data) -> Data -> Data
onConstr f = \case
  Constr index fields -> f index fields
  other -> error ("not a constructor: " <> show other)

-- | Alters the neighbour record of a fork step's data.
onNeighbor :: (Integer -> [Data] -> Data) -> Data -> Data
onNeighbor f = onConstr $ \index fields -> Constr index (take 1 fields <> (onConstr f <$> drop 1 fields))

-- Contexts -------------------------------------------------------------------------------

ownHash :: BuiltinByteString
ownHash = toBuiltin (BS.replicate 28 0xa5)

ownCredential :: Credential
ownCredential = ScriptCredential (ScriptHash ownHash)

refAt :: Integer -> TxOutRef
refAt = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x22)))

wallet :: Address
wallet = Address (PubKeyCredential (PubKeyHash (toBuiltin (BS.replicate 28 0x77)))) Nothing

walletInput :: Integer -> TxInInfo
walletInput index = TxInInfo (refAt index) (TxOut wallet (adaValue 5_000_000) NoOutputDatum Nothing)

-- | A zero withdrawal from the script under test, with its redeemer.
withdrawTx :: Data -> Tx
withdrawTx redeemer =
  emptyTx
    { inputs = [walletInput 0]
    , withdrawals = [(ownCredential, 0)]
    , redeemers = [(Rewarding ownCredential, redeemer)]
    }

withdrawCase :: String -> Expect -> Data -> Case
withdrawCase label verdict redeemer =
  Case
    { name = label
    , params = []
    , scriptContext = rewardingContext (withdrawTx redeemer) ownCredential
    , expect = verdict
    }

-- | The redeemer under each purpose the validators send to @else@.
otherPurposes :: Data -> [Case]
otherPurposes redeemer =
  [ Case
      { name = "minting purpose"
      , params = []
      , scriptContext =
          let policy = CurrencySymbol ownHash
           in mintingContext
                emptyTx{inputs = [walletInput 0], mint = [(policy, TokenName "t", 1)], redeemers = [(Minting policy, redeemer)]}
                policy
      , expect = Reject
      }
  , Case
      { name = "spending purpose"
      , params = []
      , scriptContext =
          let ref = refAt 1
              held = TxOut (Address ownCredential Nothing) (adaValue 2_000_000) (OutputDatum (Datum (toBuiltinData ()))) Nothing
           in spendingContext emptyTx{inputs = [TxInInfo ref held], redeemers = [(Spending ref, redeemer)]} ref
      , expect = Reject
      }
  , Case
      { name = "certifying purpose"
      , params = []
      , scriptContext =
          let cert = TxCertRegStaking ownCredential Nothing
           in certifyingContext
                emptyTx{inputs = [walletInput 0], certs = [cert], redeemers = [(Certifying 0 cert, redeemer)]}
                0
      , expect = Reject
      }
  , -- 'Testing.Tx' does not model votes and proposals: these two are built by hand.
    let voter = DRepVoter (DRepCredential ownCredential)
        action = GovernanceActionId (TxId (toBuiltin (BS.replicate 32 0x44))) 0
     in governing "voting purpose" (Voting voter) (VotingScript voter) $ \info ->
          info{txInfoVotes = AssocMap.unsafeFromList [(voter, AssocMap.unsafeFromList [(action, VoteYes)])]}
  , let proposal = ProposalProcedure (Lovelace 1_000_000) ownCredential InfoAction
     in governing "proposing purpose" (Proposing 0 proposal) (ProposingScript 0 proposal) $ \info ->
          info{txInfoProposalProcedures = [proposal]}
  ]
  where
    governing label purpose info withItem =
      Case
        { name = label
        , params = []
        , scriptContext =
            ScriptContext
              { scriptContextTxInfo =
                  withItem
                    (txInfo emptyTx{inputs = [walletInput 0]})
                      { txInfoRedeemers = AssocMap.unsafeFromList [(purpose, Redeemer (dataToBuiltinData redeemer))]
                      }
              , scriptContextRedeemer = Redeemer (dataToBuiltinData redeemer)
              , scriptContextScriptInfo = info
              }
        , expect = Reject
        }

-- Vectors of the Aiken sources -----------------------------------------------------------

-- | @merkle-patricia-forestry.tests.ak@: the thirty fruits of its @trie@.
fruits :: [(String, String)]
fruits =
  [ ("apple[uid: 58]", "🍎")
  , ("apricot[uid: 0]", "🤷")
  , ("banana[uid: 218]", "🍌")
  , ("blueberry[uid: 0]", "🫐")
  , ("cherry[uid: 0]", "🍒")
  , ("coconut[uid: 0]", "🥥")
  , ("cranberry[uid: 0]", "🤷")
  , ("fig[uid: 68267]", "🤷")
  , ("grapefruit[uid: 0]", "🤷")
  , ("grapes[uid: 0]", "🍇")
  , ("guava[uid: 344]", "🤷")
  , ("kiwi[uid: 0]", "🥝")
  , ("kumquat[uid: 0]", "🤷")
  , ("lemon[uid: 0]", "🍋")
  , ("lime[uid: 0]", "🤷")
  , ("mango[uid: 0]", "🥭")
  , ("orange[uid: 0]", "🍊")
  , ("papaya[uid: 0]", "🤷")
  , ("passionfruit[uid: 0]", "🤷")
  , ("peach[uid: 0]", "🍑")
  , ("pear[uid: 0]", "🍐")
  , ("pineapple[uid: 12577]", "🍍")
  , ("plum[uid: 15492]", "🤷")
  , ("pomegranate[uid: 0]", "🤷")
  , ("raspberry[uid: 0]", "🤷")
  , ("strawberry[uid: 2532]", "🍓")
  , ("tangerine[uid: 11]", "🍊")
  , ("tomato[uid: 83468]", "🍅")
  , ("watermelon[uid: 0]", "🍉")
  , ("yuzu[uid: 0]", "🤷")
  ]

utf8 :: String -> Bytes
utf8 = Text.encodeUtf8 . Text.pack

fruitTrie :: [(String, String)] -> Trie
fruitTrie entries = trieOf [(blake (utf8 key), blake (utf8 value)) | (key, value) <- entries]

-- | Its @proof_apple@.
appleProof :: [Step]
appleProof =
  [ Branch 0 (hex "670cd8fe3049bf2f9c5cbcd01f747da8ac8feafac5c531858ec6bae229170e32f69f145e31d2dc69b65adb5fc2c9d9e87c48210d874d2a2d613793ca90ed906e25069a7a1fd46757d09286b9ee4f67753a06fc706f938d01b200791fd9518f4279519b8cdfbd053e5a86cf28a781debae71638cd77f85aad4b88869373d9dcfd")
  , Leaf 0 (hex "5cddcd30a0a388cf6feb3fd6e112c96e9daf23e3a9c8a334e7044650471aaa9e") (hex "f429821ddf89c9df3c7fbb5aa6fadb6c246d75ceede53173ce59d70dde375d14")
  , Leaf 0 (hex "5e7ccfedd44c90423b191ecca1eb21dfbac865d561bace8c0f3e94ae7edf4440") (hex "7c3715aba2db74d565a6ce6cc72f20d9cb4652ddb29efe6268be15b105e40911")
  ]

-- | A vector of @midgard/mpf_prefix_fixture@.
data Vector = Vector
  { vbefore :: Bytes
  , vafter :: Bytes
  , vkey :: Bytes
  , vvalue :: Bytes
  , vproof :: [Step]
  }

forkVector, leafVector :: Vector
forkVector =
  Vector
    { vbefore = hex "a3cb6c7cc11c8ab91629b7fa17089818c9751c5a9a0f256b0449acc17a6fb5b7"
    , vafter = hex "aae9218b732ed0dd511191290953ea78b87bf1d3a9e53fa0d2753fe678c9ba9b"
    , vkey = hex "abababababababababababababababababababababababababababab001f"
    , vvalue = hex "01"
    , vproof =
        [ Branch 0 (hex "bd3871c02105e5ec24751ba8fb1a5e6d285cdcc8399993a0ca82b26f5ae179d65fed1c2681e29bbb4baed7e7d2a0f618637b48308f351ef786980f3dcdf001205318b031fecedfbfb987a7db1e2fcbb1c1d1c82dbf31e099558ddab0e96e3d38c73adabe2c5d1f9741c04a9dc2e856e29ecb6b96346905f7fb7b266b7865c857")
        , Branch 0 (hex "42a0d1b9e50273451d2a93f195a000843d6a0c114672d0b5fadbf8fce300fb90b6be92c2f492c9bce1b8ecac7b530487537b2f448a80be834ad7a21df127a5468fe7d543b2434538a0c6d78fae96ed7f767ed36752ce7c1f54242d57eeaaf059cec5360efb71d228292cdf2b52f551f199b32bda593c4a4745a9b94aa17f8c9a")
        , Fork 1 8 BS.empty (hex "2f425ececd6ad91ad57238470324c4623ff0bcd1b51f6393ce0105874e651ccb")
        ]
    }
leafVector =
  Vector
    { vbefore = hex "fd518b514bd5dc0c85159d10ceecac77613825d793b5025290291b458fcbd41f"
    , vafter = hex "3e090fbdb93ef5cbeb10616c4f7238e36149d89d9974620230c304e36f7a517b"
    , vkey = hex "abcd"
    , vvalue = hex "01"
    , vproof =
        [ Leaf 1 (hex "9706e52f00c679e548b5155af5026f5af4130d7a15c990a791fff8d652c464f5") (BS.replicate 32 0x11)
        , Branch 0 (BS.replicate 128 0x22)
        ]
    }

referenceChecks :: TestTree
referenceChecks =
  testGroup
    "the reference trie against the Aiken sources' vectors"
    [ testCase "the package's fruit trie has its root" $
        trieRoot (fruitTrie fruits) @?= hex "6e9e11c15686694fbec2e1e685e2aa3f2bb402ab955d02ebbc2a5ec1fc69093b"
    , testCase "without the apple it has the package's without_apple root" $
        trieRoot (fruitTrie (drop 1 fruits)) @?= hex "657ba71331b58ff290847f747f81ab44e5f6716c9c0a1b7936ab3db9b3e5a425"
    , testCase "the apple's proof is the package's proof_apple" $ do
        trieProof (fruitTrie fruits) (blake (utf8 "apple[uid: 58]")) @?= appleProof
        absenceProof (fruitTrie (drop 1 fruits)) (blake (utf8 "apple[uid: 58]")) @?= appleProof
    , testCase "every fruit's proof reconstructs both roots" $
        mapM_
          ( \(k, v) -> do
              let path = blake (utf8 k)
                  steps = trieProof (fruitTrie fruits) path
              including path (blake (utf8 v)) 0 steps @?= trieRoot (fruitTrie fruits)
              excluding path 0 steps @?= trieRoot (fruitTrie (filter ((/= k) . fst) fruits))
          )
          fruits
    , testCase "the prefix fixture's vectors reconstruct their roots" $
        mapM_
          ( \v -> do
              including (blake v.vkey) (blake v.vvalue) 0 v.vproof @?= v.vbefore
              excluding (blake v.vkey) 0 v.vproof @?= v.vafter
          )
          [forkVector, leafVector]
    , testCase "the shaped tries give the steps asked for, at both parities and with skips" $ do
        let kinds = fmap (\case Branch s _ -> ('B', s); Fork s _ _ _ -> ('F', s); Leaf s _ _ -> ('L', s))
            positions steps = zip3 (fst <$> kinds steps) (scanl (\c (_, s) -> c + 1 + fromInteger s) (0 :: Int) (kinds steps)) (snd <$> kinds steps)
            seen = nub . sort $ [(kind, even cursor, skip) | (_, _, steps) <- mixed, (kind, cursor, skip) <- positions steps]
        assertBool (show seen) $
          all (`elem` seen) [(kind, parity, skip) | kind <- ['B', 'F', 'L'], parity <- [True, False], skip <- [0, 1, 2]]
    , testCase "the sparse cases cover every pair of distinct nibbles" $ do
        let pairsOf path steps =
              [ (nibbleAt path cursor, nibbleAt k cursor)
              | (cursor, Leaf _ k _) <- zip [0 ..] steps
              ]
            seen = nub . sort $ concat [pairsOf (blake o.okey) o.osteps | (_, o) <- sparsePairs]
        length seen @?= 240
    , testCase "the full branches are branch steps on every nibble" $ do
        assertBool "branch steps" (all (\case Branch 0 _ -> True; _ -> False) full.osteps)
        nub (sort (take 64 (nibblesList (blake full.okey)))) @?= [0 .. 15]
    ]

-- Cases ----------------------------------------------------------------------------------

redeemerOf :: Bytes -> Bytes -> Bytes -> [Step] -> Data
redeemerOf root k v steps = List [B root, B k, B v, proofData steps]

-- | A key with its value, the trie around it, and the proof.
data Opening = Opening
  { okey :: Bytes
  , ovalue :: Bytes
  , oroot :: Bytes
  , osteps :: [Step]
  }

-- | The target key beside leaves of the given shape.
opening :: String -> [Shape] -> Opening
opening seed shapes =
  let k = BS8.pack ("key of " <> seed)
      v = BS8.pack ("value of " <> seed)
      trie = trieOf ((blake k, blake v) : shaped seed (blake k) shapes)
   in Opening k v (trieRoot trie) (trieProof trie (blake k))

accepts :: String -> Opening -> Case
accepts label o = withdrawCase label Accept (redeemerOf o.oroot o.okey o.ovalue o.osteps)

-- | The steps altered, against the root of the unaltered proof.
mismatch :: String -> Opening -> ([Step] -> [Step]) -> Case
mismatch label o f = withdrawCase label Reject (redeemerOf o.oroot o.okey o.ovalue (f o.osteps))

{- | The steps altered, against the root the altered steps reconstruct: only a
well-formedness check can refuse it.
-}
malformed :: String -> Opening -> ([Step] -> [Step]) -> Case
malformed label o f =
  let steps = f o.osteps
   in withdrawCase label Reject (redeemerOf (including (blake o.okey) (blake o.ovalue) 0 steps) o.okey o.ovalue steps)

{- | Steps of every kind from an even and from an odd cursor, skipping 0, 1 and
2 nibbles. A leaf step with no skip is put in front of a step that would start
on the wrong parity.
-}
mixedShapes :: [(String, [Shape])]
mixedShapes =
  [ ("mixed steps, set " <> show n, place 0 0 wanted)
  | (n, wanted) <- zip [1 :: Int ..] (groups [(kind, parity, skip) | skip <- [0, 1, 2], parity <- [True, False], kind <- ['B', 'F', 'L']])
  ]
  where
    groups [] = []
    groups xs = take 6 xs : groups (drop 6 xs)
    place :: Int -> Int -> [(Char, Bool, Int)] -> [Shape]
    place _ _ [] = []
    place cursor i ((kind, parity, skip) : rest)
      | even cursor /= parity = SLeaf 0 5 : place (cursor + 1) i ((kind, parity, skip) : rest)
      | otherwise =
          ( case kind of
              'B' -> SBranch skip
              'F' -> SFork skip (1 + (4 * i) `mod` 15) (i `mod` 4)
              _ -> SLeaf skip (1 + (7 * i) `mod` 15)
          )
            : place (cursor + 1 + skip) (i + 1) rest

mixed :: [(String, Opening, [Step])]
mixed = [(label, o, o.osteps) | (label, shapes) <- mixedShapes, let o = opening label shapes]

{- | Sixty-four leaf steps beside a key whose path holds every nibble. The
neighbour's nibble is an offset from the key's that moves by one each level,
so the fifteen proofs meet every pair of distinct nibbles.
-}
sparsePairs :: [(String, Opening)]
sparsePairs =
  [ ("sixty-four leaf steps, neighbour offsets from " <> show start, opening seed [SLeaf 0 (1 + (start + level) `mod` 15) | level <- [0 .. 63]])
  | start <- [0 .. 14 :: Int]
  ]
  where
    seed = everyNibbleSeed

-- | A seed whose opening's key has a path holding every nibble.
everyNibbleSeed :: String
everyNibbleSeed =
  head
    [ candidate
    | n <- [0 :: Int ..]
    , let candidate = "every nibble " <> show n
    , all (`elem` nibblesList (blake (BS8.pack ("key of " <> candidate)))) [0 .. 15]
    ]

-- | Sixty-four branch steps, every one with a leaf in each of the sixteen slots.
full :: Opening
full = opening everyNibbleSeed (replicate 64 (SFull 0))

lastBranch :: Opening
lastBranch = opening "a branch at the end" [SLeaf 0 3, SBranch 0]

only, base, wide, deep, lastFork :: Opening
only = opening "a trie of one key" []
base = opening "the proof altered below" [SBranch 0, SFork 1 5 2, SLeaf 2 7, SBranch 1, SFork 0 9 0, SLeaf 0 3]
wide = opening "the widest branch" (replicate 64 (SBranch 0))
deep = opening "sixty-three leaf steps" (replicate 63 (SLeaf 0 1))
lastFork = opening "a fork on the last nibble" (replicate 63 (SLeaf 0 1))

hundreds :: [(Bytes, Bytes)]
hundreds = [(BS8.pack ("key-" <> show i), BS8.pack ("value-" <> show i)) | i <- [0 .. 299 :: Int]]

hundredsTrie :: Trie
hundredsTrie = trieOf [(blake k, blake v) | (k, v) <- hundreds]

fruitOpening :: String -> Opening
fruitOpening name =
  let trie = fruitTrie fruits
      v = maybe (error "no such fruit") utf8 (lookup name fruits)
   in Opening (utf8 name) v (trieRoot trie) (trieProof trie (blake (utf8 name)))

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "phas"
    [ referenceChecks
    , differentialPort ledger "phas.membership.withdraw" withdrawCases
    , differentialPort ledger "phas.membership.else" elseCases
    ]

elseCases :: [Case]
elseCases =
  accepts "the withdraw handler still accepts" base
    : otherPurposes (redeemerOf base.oroot base.okey base.ovalue base.osteps)

withdrawCases :: [Case]
withdrawCases =
  concat
    [ -- Real proofs over tries of several shapes.
      [ accepts "a trie of one key, the empty proof" only
      , accepts "fruit trie: apple, a branch and two leaves" (fruitOpening "apple[uid: 58]")
      , accepts "fruit trie: peach, a fork with a prefix" (fruitOpening "peach[uid: 0]")
      , accepts "fruit trie: kumquat" (fruitOpening "kumquat[uid: 0]")
      , accepts "fruit trie: banana" (fruitOpening "banana[uid: 218]")
      , -- Only the part of a neighbouring leaf's key after the fork is hashed.
        withdrawCase "a neighbouring leaf's key altered before the fork" Accept $
          redeemerOf base.oroot base.okey base.ovalue (at 5 (onLeaf $ \s k v -> Leaf s (flipByte 0 k) v) base.osteps)
      , accepts "a fork on the last nibble but one" (opening "fork at sixty-two" (replicate 62 (SLeaf 0 1) <> [SFork 0 5 0]))
      , accepts "a fork with no prefix on nibble 61, the last odd place one fits" (opening "fork at sixty-one" (replicate 61 (SLeaf 0 1) <> [SFork 0 5 0]))
      , accepts "sixty-four branch steps of sixteen children, the path taking every nibble" full
      , accepts "two keys sharing ten nibbles" (opening "ten shared" [SLeaf 10 1])
      , accepts "two keys sharing eleven nibbles" (opening "eleven shared" [SLeaf 11 15])
      , accepts "two keys sharing sixty-three nibbles" (opening "sixty-three shared" [SLeaf 63 4])
      , accepts "a branch whose prefix is sixty-two nibbles" (opening "sixty-two skipped" [SBranch 62, SLeaf 0 3])
      , accepts "a fork whose neighbour's prefix ends on the last nibble" (opening "longest prefix" [SFork 0 7 62])
      , accepts "a fork after a skip whose neighbour's prefix ends on the last nibble" (opening "longest prefix after a skip" [SBranch 0, SFork 20 7 41])
      ]
    , [ accepts ("three hundred keys: " <> BS8.unpack k) (Opening k v (trieRoot hundredsTrie) (trieProof hundredsTrie (blake k)))
      | (k, v) <- [hundreds !! 0, hundreds !! 137, hundreds !! 299]
      ]
    , [accepts label o | (label, o, _) <- mixed]
    , [accepts label o | (label, o) <- sparsePairs]
    , -- Depths, for the cost of a step.
      [ accepts ("cost: " <> show n <> " branch steps") (opening ("branch depth " <> show n) (replicate n (SBranch 0)))
      | n <- [1, 4, 8, 16, 32, 64 :: Int]
      ]
    , [ accepts ("cost: " <> show n <> " fork steps") (opening ("fork depth " <> show n) (replicate n (SFork 0 6 0)))
      | n <- [1, 4, 8, 16, 32 :: Int]
      ]
    , [ accepts ("cost: " <> show n <> " leaf steps") (opening ("leaf depth " <> show n) (replicate n (SLeaf 0 9)))
      | n <- [1, 4, 8, 16, 32 :: Int]
      ]
    , -- The transaction around the withdrawal is not read.
      [ Case
          { name = "beside other inputs, withdrawals and a mint"
          , params = []
          , scriptContext =
              let redeemer = redeemerOf base.oroot base.okey base.ovalue base.osteps
                  other = ScriptCredential (ScriptHash (toBuiltin (BS.replicate 28 0x01)))
                  later = PubKeyCredential (PubKeyHash (toBuiltin (BS.replicate 28 0xf0)))
                  policy = CurrencySymbol (toBuiltin (BS.replicate 28 0x33))
               in rewardingContext
                    (withdrawTx redeemer)
                      { inputs = [walletInput 0, walletInput 3]
                      , mint = [(policy, TokenName "t", 1)]
                      , withdrawals = [(other, 0), (ownCredential, 0), (later, 7)]
                      , redeemers =
                          [ (Rewarding other, redeemerOf base.oroot base.okey base.ovalue [])
                          , (Rewarding ownCredential, redeemer)
                          , (Minting policy, I 0)
                          ]
                      }
                    ownCredential
          , expect = Accept
          }
      ]
    , -- The claim.
      [ withdrawCase "another root" Reject (redeemerOf (flipByte 31 base.oroot) base.okey base.ovalue base.osteps)
      , withdrawCase "a root of thirty-one bytes" Reject (redeemerOf (BS.take 31 base.oroot) base.okey base.ovalue base.osteps)
      , withdrawCase "another key" Reject (redeemerOf base.oroot (base.okey <> "x") base.ovalue base.osteps)
      , withdrawCase "another value" Reject (redeemerOf base.oroot base.okey (base.ovalue <> "x") base.osteps)
      , withdrawCase "the hash of the value in place of the value" Reject (redeemerOf base.oroot base.okey (blake base.ovalue) base.osteps)
      , withdrawCase "the proof of another key of the same trie" Reject $
          let (k, v) = hundreds !! 5
              (other, _) = hundreds !! 6
           in redeemerOf (trieRoot hundredsTrie) k v (trieProof hundredsTrie (blake other))
      , withdrawCase "the empty proof against a trie of many keys" Reject (redeemerOf base.oroot base.okey base.ovalue [])
      , withdrawCase "the null hash as the root, with the empty proof" Reject (redeemerOf nullHash base.okey base.ovalue [])
      , withdrawCase "the empty-trie sentinel as the root, with the empty proof" Reject (redeemerOf emptyRoot base.okey base.ovalue [])
      ]
    , -- The steps, against the unaltered root.
      [ mismatch "the proof without its last step" base init
      , mismatch "the proof without its first step" base (drop 1)
      , mismatch "the proof with its last step twice" base (\steps -> steps <> [last steps])
      , mismatch "the proof with a further branch step" base (<> [Branch 0 (BS.replicate 128 0)])
      , mismatch "two steps exchanged" base (\steps -> [steps !! 3, steps !! 1, steps !! 2, steps !! 0, steps !! 4, steps !! 5])
      , mismatch "branch: skip raised" base (at 0 (onBranch $ \s n -> Branch (s + 1) n))
      , mismatch "branch after a skip: skip lowered" base (at 3 (onBranch $ \s n -> Branch (s - 1) n))
      , mismatch "branch: the group of eight altered" base (at 0 (onBranch $ \s n -> Branch s (flipByte 0 n)))
      , mismatch "branch: the group of four altered" base (at 0 (onBranch $ \s n -> Branch s (flipByte 32 n)))
      , mismatch "branch: the group of two altered" base (at 0 (onBranch $ \s n -> Branch s (flipByte 64 n)))
      , mismatch "branch: the single neighbour altered" base (at 0 (onBranch $ \s n -> Branch s (flipByte 127 n)))
      , mismatch "fork: skip raised" base (at 1 (onFork $ \s n p r -> Fork (s + 1) n p r))
      , mismatch "fork: skip lowered" base (at 1 (onFork $ \s n p r -> Fork (s - 1) n p r))
      , mismatch "fork: the neighbour at another nibble" base (at 1 (onFork $ \s n p r -> Fork s ((n + 1) `mod` 16) p r))
      , mismatch "fork: the neighbour's prefix altered" base (at 1 (onFork $ \s n p r -> Fork s n (flipByte 0 p) r))
      , mismatch "fork: the neighbour's prefix shortened" base (at 1 (onFork $ \s n p r -> Fork s n (BS.drop 1 p) r))
      , mismatch "fork: the neighbour's root altered" base (at 1 (onFork $ \s n p r -> Fork s n p (flipByte 5 r)))
      , mismatch "leaf: skip raised" base (at 2 (onLeaf $ \s k v -> Leaf (s + 1) k v))
      , mismatch "leaf: skip lowered" base (at 2 (onLeaf $ \s k v -> Leaf (s - 1) k v))
      , mismatch "leaf: the neighbour's key altered in its last byte" base (at 2 (onLeaf $ \s k v -> Leaf s (flipByte 31 k) v))
      , mismatch "leaf: the neighbour's value altered" base (at 2 (onLeaf $ \s k v -> Leaf s k (flipByte 9 v)))
      , mismatch "a leaf step given as a branch" base (at 5 (onLeaf $ \s k v -> Branch s (k <> v <> k <> v)))
      , mismatch "a sixty-fifth step" wide (<> [Branch 0 (BS.replicate 128 0)])
      , mismatch "a last step skipping past the path" deep (<> [Branch 1 (BS.replicate 128 0)])
      , mismatch "a first step skipping sixty-four nibbles" only (const [Branch 64 (BS.replicate 128 0)])
      ]
    , -- The steps, against the root they reconstruct.
      [ malformed "branch: 129 bytes of neighbours" base (at 0 (onBranch $ \s n -> Branch s (n <> "\0")))
      , malformed "branch: 127 bytes of neighbours" base (at 0 (onBranch $ \s n -> Branch s (BS.take 127 n)))
      , malformed "branch: a negative skip" base (at 3 (onBranch $ \_ n -> Branch (-1) n))
      , -- A negative skip moves the cursor back, so in the three cases around
        -- this one a later step is also at fault. Here it is the last step
        -- and a branch, which has no nibble of its own to compare: only
        -- @skip >= 0@ refuses it. (The port refuses a kept node's negative
        -- skip twice, by the guard and by the nibble loop running off the
        -- path; the guard alone decides in the collapsing leaf of pexcludes.)
        malformed "a last branch step with skip -1, nothing else at fault" lastBranch (at 1 (onBranch $ \_ n -> Branch (-1) n))
      , malformed "fork: a negative skip" base (at 4 (onFork $ \_ n p r -> Fork (-1) n p r))
      , malformed "leaf: a negative skip" base (at 5 (onLeaf $ \_ k v -> Leaf (-1) k v))
      , malformed "fork: the neighbour at nibble 16" base (at 1 (onFork $ \s _ p r -> Fork s 16 p r))
      , malformed "fork: the neighbour at nibble -1" base (at 1 (onFork $ \s _ p r -> Fork s (-1) p r))
      , malformed "fork: the neighbour at the key's own nibble" base (at 1 (onFork $ \s _ p r -> Fork s (ownNibble base 1) p r))
      , malformed "fork: a neighbour root of 31 bytes" base (at 1 (onFork $ \s n p r -> Fork s n p (BS.take 31 r)))
      , malformed "fork: a neighbour root of 33 bytes" base (at 1 (onFork $ \s n p r -> Fork s n p (r <> "\0")))
      , malformed "fork: a prefix byte that is not a nibble" base (at 1 (onFork $ \s n p r -> Fork s n (BS.take 1 p <> "\x10") r))
      , malformed "fork: a prefix that is not nibbles, first byte" base (at 4 (onFork $ \s n _ r -> Fork s n "\xf0\x01" r))
      , malformed "fork: a prefix running to the end of the path" base (at 4 (onFork $ \s n _ r -> Fork s n (BS.replicate (64 - nextCursor base 4) 1) r))
      , malformed "fork: on the last nibble of the path" lastFork (<> [Fork 0 (anotherNibble lastFork 63) BS.empty (rnd "no branch fits here")])
      , malformed "leaf: a neighbour key of 31 bytes" base (at 2 (onLeaf $ \s k v -> Leaf s (BS.take 31 k) v))
      , malformed "leaf: a neighbour key of 33 bytes" base (at 2 (onLeaf $ \s k v -> Leaf s (k <> "\0") v))
      , malformed "leaf: a neighbour value of 31 bytes" base (at 2 (onLeaf $ \s k v -> Leaf s k (BS.take 31 v)))
      , malformed "leaf: a neighbour value of 33 bytes" base (at 2 (onLeaf $ \s k v -> Leaf s k (v <> "\0")))
      , malformed "leaf: the neighbour on the key's own nibble" base (at 5 (onLeaf $ \s _ v -> Leaf s (blake base.okey) v))
      ]
    , -- The redeemer's parts that are read.
      [ withdrawCase "a step under constructor 3" Reject $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 5 (onConstr $ \_ fs -> Constr 3 fs) (stepData <$> base.osteps))]
      , withdrawCase "a step that is an integer" Reject $
          List [B base.oroot, B base.okey, B base.ovalue, List (fmap stepData base.osteps <> [I 0])]
      , withdrawCase "a step without its last field" Reject $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 5 (onConstr $ \i fs -> Constr i (init fs)) (stepData <$> base.osteps))]
      , withdrawCase "a skip that is bytes" Reject $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 0 (onConstr $ \i fs -> Constr i (B "" : drop 1 fs)) (stepData <$> base.osteps))]
      , withdrawCase "neighbours that are an integer" Reject $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 0 (onConstr $ \i fs -> Constr i (take 1 fs <> [I 0])) (stepData <$> base.osteps))]
      , withdrawCase "a neighbour without its root" Reject $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 1 (onNeighbor $ \j fs -> Constr j (init fs)) (stepData <$> base.osteps))]
      , withdrawCase "a proof that is not a list" Reject (List [B base.oroot, B base.okey, B base.ovalue, Constr 0 []])
      , withdrawCase "a redeemer without the proof" Reject (List [B base.oroot, B base.okey, B base.ovalue])
      , withdrawCase "a redeemer that is a constructor" Reject (Constr 0 [B base.oroot, B base.okey, B base.ovalue, proofData base.osteps])
      , withdrawCase "a root that is an integer" Reject (List [I 0, B base.okey, B base.ovalue, proofData base.osteps])
      , withdrawCase "a key that is an integer" Reject (List [B base.oroot, I 0, B base.ovalue, proofData base.osteps])
      , withdrawCase "a value that is an integer" Reject (List [B base.oroot, B base.okey, I 0, proofData base.osteps])
      ]
    , -- Redeemer shape the walk never reads.
      [ withdrawCase "a fifth item in the redeemer" (ShapeOnly "The port reads the first four items: root, key, value and proof, and the proof must still reconstruct the root from the key and value. A fifth item enters no hash and no comparison, and a step script reads the same four positions.") $
          List [B base.oroot, B base.okey, B base.ovalue, proofData base.osteps, I 7]
      , withdrawCase "a branch step with a third field" (ShapeOnly shapeWhy) $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 0 (onConstr $ \i fs -> Constr i (fs <> [B "junk"])) (stepData <$> base.osteps))]
      , withdrawCase "a fork step with a third field" (ShapeOnly shapeWhy) $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 1 (onConstr $ \i fs -> Constr i (fs <> [I 1])) (stepData <$> base.osteps))]
      , withdrawCase "a leaf step with a fourth field" (ShapeOnly shapeWhy) $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 2 (onConstr $ \i fs -> Constr i (fs <> [List []])) (stepData <$> base.osteps))]
      , withdrawCase "a neighbour with a fourth field" (ShapeOnly shapeWhy) $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 1 (onNeighbor $ \j fs -> Constr j (fs <> [I 1])) (stepData <$> base.osteps))]
      , withdrawCase "a neighbour under constructor 4" (ShapeOnly "The port reads the neighbour's three fields by position and every one of them enters the hash that must equal the root. The record's constructor index selects nothing and enters no hash.") $
          List [B base.oroot, B base.okey, B base.ovalue, List (at 1 (onNeighbor $ \_ fs -> Constr 4 fs) (stepData <$> base.osteps))]
      ]
    ]
  where
    shapeWhy = "The port reads a step's constructor index and the fields the hash is built from (skip, neighbours; skip, nibble, prefix, root; skip, key, value), and the result must still equal the root. A field after them enters no hash and no check, so the same key and value are proved under the same root."

-- | The cursor after the step at an index.
nextCursor :: Opening -> Int -> Int
nextCursor o index = sum [1 + fromInteger (skipOf step) | step <- take (index + 1) o.osteps]
  where
    skipOf = \case
      Branch s _ -> s
      Fork s _ _ _ -> s
      Leaf s _ _ -> s

-- | The key's nibble that the step at an index branches on.
ownNibble :: Opening -> Int -> Integer
ownNibble o index = toInteger (nibbleAt (blake o.okey) (nextCursor o index - 1))

-- | A nibble other than the key's at a cursor.
anotherNibble :: Opening -> Int -> Integer
anotherNibble o cursor = toInteger ((nibbleAt (blake o.okey) cursor + 1) `mod` 16)
