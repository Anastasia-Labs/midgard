{-# OPTIONS_GHC -O0 #-}

-- | Cases for @mpf_chunked_verify.verify@.
module Validators.Mpf.ChunkedVerify (tests) where

import Data.ByteString qualified as BS
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx
import Validators.Mpf.Pexcludes (Absence (..), absence)
import Validators.Mpf.Phas hiding (tests)

-- | @ChunkedProofClaim@; mode 0 is membership, 1 non-membership.
claim :: Integer -> Bytes -> Bytes -> Bytes -> [Integer] -> Data
claim mode root k valueHash indices =
  Constr 0 [Constr mode [], B root, B k, B valueHash, List (I <$> indices)]

-- | @chunked_inclusion_v1.absent_value_hash@.
absentValueHash :: Bytes
absentValueHash = BS.replicate 32 0

-- | @ProofChunkDatum@.
chunkDatum :: [Step] -> Data
chunkDatum steps = Constr 0 [proofData steps]

holder :: Address
holder = Address (ScriptCredential (ScriptHash (toBuiltin (BS.replicate 28 0x90)))) Nothing

chunkRef :: Integer -> TxOutRef
chunkRef = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x40)))

-- | A publication UTxO: reference inputs sort by index, so chunk @i@ is the @i@th.
chunkWith :: OutputDatum -> Integer -> TxInInfo
chunkWith datum index = TxInInfo (chunkRef index) (TxOut holder (adaValue 2_000_000) datum Nothing)

inline :: Data -> OutputDatum
inline = OutputDatum . Datum . dataToBuiltinData

chunks :: [[Step]] -> [TxInInfo]
chunks parts = [chunkWith (inline (chunkDatum steps)) index | (index, steps) <- zip [0 ..] parts]

-- | Splits a proof into chunks of the given size.
split :: Int -> [Step] -> [[Step]]
split _ [] = []
split size steps = take size steps : split size (drop size steps)

indicesOf :: [a] -> [Integer]
indicesOf parts = [0 .. toInteger (length parts) - 1]

verifyCase :: String -> Expect -> Data -> [TxInInfo] -> Case
verifyCase label verdict redeemer published =
  Case
    { name = label
    , params = []
    , scriptContext = rewardingContext (withdrawTx redeemer){referenceInputs = published} ownCredential
    , expect = verdict
    }

-- | Membership of an opening, its proof published in chunks of a size.
member :: String -> Expect -> Int -> Opening -> Case
member label verdict size o =
  let parts = split size o.osteps
   in verifyCase label verdict (claim 0 o.oroot o.okey (blake o.ovalue) (indicesOf parts)) (chunks parts)

-- | Non-membership, the proof published in chunks of a size.
missing :: String -> Expect -> Int -> Absence -> Case
missing label verdict size a =
  let parts = split size a.asteps
   in verifyCase label verdict (claim 1 a.aroot a.akey absentValueHash (indicesOf parts)) (chunks parts)

branches :: Int -> Opening
branches n = opening ("branch depth " <> show n) (replicate n (SBranch 0))

deepMember, three :: Opening
deepMember = branches 22
three = opening "three steps" [SBranch 0, SFork 0 4 1, SLeaf 1 9]

deepParts :: [[Step]]
deepParts = split 16 deepMember.osteps

deepClaim :: [Integer] -> Data
deepClaim = claim 0 deepMember.oroot deepMember.okey (blake deepMember.ovalue)

gone, goneAcross :: Absence
gone = absence "a leaf at the end" [SBranch 0, SFork 0 3 1, SLeaf 0 6]
goneAcross = absence "every boundary after a fork or leaf" [SLeaf 0 3, SFork 0 4 0, SBranch 0, SLeaf 1 2, SFork 2 9 1, SLeaf 0 12]

goneClaim :: [Integer] -> Data
goneClaim = claim 1 gone.aroot gone.akey absentValueHash

unrelated :: Integer -> TxInInfo
unrelated index =
  TxInInfo
    (TxOutRef (TxId (toBuiltin (BS.replicate 32 0x10))) index)
    (TxOut holder (adaValue 3_000_000) (inline (I 5)) Nothing)

later :: TxInInfo
later =
  TxInInfo
    (TxOutRef (TxId (toBuiltin (BS.replicate 32 0x99))) 0)
    (TxOut holder (adaValue 3_000_000) NoOutputDatum Nothing)

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "mpf_chunked_verify"
    [ differentialPort ledger "mpf_chunked_verify.verify.withdraw" withdrawCases
    , differentialPort ledger "mpf_chunked_verify.verify.else" elseCases
    ]

elseCases :: [Case]
elseCases =
  member "the withdraw handler still accepts" Accept 16 three
    : otherPurposes (claim 0 only.oroot only.okey (blake only.ovalue) [])
  where
    only = opening "a trie of one key" []

withdrawCases :: [Case]
withdrawCases =
  concat
    [ -- Membership.
      [ member "membership: three steps in one chunk" Accept 16 three
      , member "membership: three steps in three chunks" Accept 1 three
      , member "membership: twenty-two branch steps in two chunks" Accept 16 deepMember
      , verifyCase "membership: the chunks published in the other order" Accept (deepClaim [1, 0]) (chunks (reverse deepParts))
      , verifyCase "membership: chunks between unrelated reference inputs" Accept (deepClaim [2, 3]) ([unrelated 0, unrelated 1, later] <> chunks deepParts)
      , member "membership: a trie of one key, no chunk" Accept 16 (opening "a trie of one key" [])
      , member "membership: sixty-four branch steps in four chunks" Accept 16 (branches 64)
      , member "membership: sixty-four leaf steps in eight chunks" Accept 8 (opening "sixty-four leaves" (replicate 64 (SLeaf 0 5)))
      , member "membership: eight steps in eight chunks" Accept 1 (branches 8)
      , member "membership: a chunk of sixteen steps" Accept 16 (branches 16)
      , member "membership: sixty-four branch steps of sixteen children, the path taking every nibble" Accept 16 full
      ]
    , [member ("membership: " <> label <> ", chunks of " <> show size) Accept size (opening label shapes) | (label, shapes) <- mixedShapes, size <- [3, 5]]
    , [member ("cost: " <> show n <> " branch steps, chunks of 16") Accept 16 (branches n) | n <- [1, 4, 8, 16, 32]]
    , -- Non-membership.
      [ missing "non-membership: a leaf at the end, one chunk" Accept 16 gone
      , missing "non-membership: a leaf at the end, a chunk each" Accept 1 gone
      , missing "non-membership: a chunk ends after each fork and leaf" Accept 1 goneAcross
      , missing "non-membership: the same in chunks of two" Accept 2 goneAcross
      , missing "non-membership: a fork at the end, second chunk" Accept 2 (absence "a fork at the end" [SBranch 0, SLeaf 1 4, SFork 0 11 2])
      , missing "non-membership: a branch at the end" Accept 2 (absence "a branch at the end" [SLeaf 0 3, SFork 1 12 0, SBranch 2])
      , verifyCase "non-membership: the empty-trie sentinel, no chunk" Accept (claim 1 emptyRoot "any key" absentValueHash []) []
      , verifyCase "non-membership: the library's null root, no chunk" Accept (claim 1 nullHash "any key" absentValueHash []) []
      , verifyCase "non-membership: a value hash of another length is not read" Accept (claim 1 gone.aroot gone.akey "short" [0]) (chunks [gone.asteps])
      , missing "non-membership: sixty-four leaf steps in four chunks" Accept 16 (absence "sixty-four leaves" (replicate 64 (SLeaf 0 7)))
      ]
    , [missing ("non-membership: " <> label <> ", chunks of " <> show size) Accept size (absence label shapes) | (label, shapes) <- mixedShapes, size <- [3, 5]]
    , [missing ("cost: " <> show n <> " leaf steps absent, chunks of 16") Accept 16 (absence ("leaf depth " <> show n) (replicate n (SLeaf 0 9))) | n <- [1, 4, 8, 16, 32 :: Int]]
    , -- The claim.
      [ verifyCase "a withheld chunk" Reject (deepClaim [0]) (chunks deepParts)
      , verifyCase "the chunks in the wrong order" Reject (deepClaim [1, 0]) (chunks deepParts)
      , verifyCase "a chunk named twice" Reject (deepClaim [0, 0]) (chunks deepParts)
      , verifyCase "a chunk named twice after the proof" Reject (deepClaim [0, 1, 1]) (chunks deepParts)
      , verifyCase "another root" Reject (claim 0 (flipByte 0 deepMember.oroot) deepMember.okey (blake deepMember.ovalue) [0, 1]) (chunks deepParts)
      , verifyCase "another key" Reject (claim 0 deepMember.oroot "another key" (blake deepMember.ovalue) [0, 1]) (chunks deepParts)
      , verifyCase "another value hash" Reject (claim 0 deepMember.oroot deepMember.okey (blake "another value") [0, 1]) (chunks deepParts)
      , verifyCase "the value in place of its hash" Reject (claim 0 three.oroot three.okey three.ovalue [0]) (chunks [three.osteps])
      , verifyCase "a key the trie holds, claimed absent" Reject (claim 1 deepMember.oroot deepMember.okey absentValueHash [0, 1]) (chunks deepParts)
      , verifyCase "a held key ending in a leaf, claimed absent" Reject (claim 1 three.oroot three.okey absentValueHash [0]) (chunks [three.osteps])
      , verifyCase "an absent key, claimed held" Reject (claim 0 gone.aroot gone.akey absentValueHash [0]) (chunks [gone.asteps])
      , verifyCase "membership against the sentinel, no chunk" Reject (claim 0 emptyRoot three.okey (blake three.ovalue) []) []
      , verifyCase "no chunk against a deep root" Reject (deepClaim []) (chunks deepParts)
      , verifyCase "non-membership: a step after the collapsing leaf" Reject (goneClaim [0, 1]) (chunks [gone.asteps, [Branch 0 (BS.replicate 128 0)]])
      , verifyCase "non-membership: an unproven root, no chunk" Reject (claim 1 (BS.replicate 32 0x11) gone.akey absentValueHash []) []
      , verifyCase "non-membership: the sentinel for a populated trie's proof" Reject (claim 1 emptyRoot gone.akey absentValueHash [0]) (chunks [gone.asteps])
      ]
    , -- The chunks, each bound against a proof that is otherwise the right one.
      [ member "nine chunks of one step" Reject 1 (branches 9)
      , member "a chunk of seventeen steps" Reject 17 (branches 17)
      , verifyCase "an empty chunk after the proof" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0, 1]) (chunks [three.osteps, []])
      , verifyCase "an empty chunk before the proof" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0, 1]) (chunks [[], three.osteps])
      , verifyCase "an empty chunk alone, for a trie of one key" Reject (claim 0 only.oroot only.okey (blake only.ovalue) [0]) (chunks [[]])
      , verifyCase "non-membership: an empty chunk after the collapsing leaf" Reject (goneClaim [0, 1]) (chunks [gone.asteps, []])
      , verifyCase "an index past the reference inputs" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [1]) (chunks [three.osteps])
      , verifyCase "a negative index" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [-1]) (chunks [three.osteps])
      , verifyCase "a chunk held by datum hash" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0]) $
          [chunkWith (OutputDatumHash (DatumHash (toBuiltin (BS.replicate 32 0x0d)))) 0]
      , verifyCase "a chunk with no datum" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0]) [chunkWith NoOutputDatum 0]
      , verifyCase "a chunk whose datum is an integer" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0]) [chunkWith (inline (I 0)) 0]
      , verifyCase "a chunk whose steps are not a list" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0]) [chunkWith (inline (Constr 0 [I 0])) 0]
      , verifyCase "a chunk whose datum has no field" Reject (claim 0 three.oroot three.okey (blake three.ovalue) [0]) [chunkWith (inline (Constr 0 [])) 0]
      , verifyCase
          "a value hash of thirty-one bytes, against the root it gives"
          Reject
          (claim 0 (including (blake three.okey) short 0 three.osteps) three.okey short [0])
          (chunks [three.osteps])
      , verifyCase
          "a step with 129 bytes of neighbours, against the root it gives"
          Reject
          threeClaim
          (chunks [at 0 (onBranch $ \s n -> Branch s (n <> "\0")) three.osteps])
      , verifyCase
          "a sixty-fifth step in a fifth chunk"
          Reject
          (claim 0 (branches 64).oroot (branches 64).okey (blake (branches 64).ovalue) [0, 1, 2, 3, 4])
          (chunks (split 16 (branches 64).osteps <> [[Branch 0 (BS.replicate 128 0)]]))
      ]
    , -- The redeemer's parts that are read.
      [ verifyCase "mode 2" Reject (claim 2 three.oroot three.okey (blake three.ovalue) [0]) (chunks [three.osteps])
      , verifyCase "a mode that is an integer" Reject (Constr 0 [I 0, B three.oroot, B three.okey, B (blake three.ovalue), List [I 0]]) (chunks [three.osteps])
      , verifyCase "a root that is an integer" Reject (Constr 0 [Constr 0 [], I 0, B three.okey, B (blake three.ovalue), List [I 0]]) (chunks [three.osteps])
      , verifyCase "a key that is an integer" Reject (Constr 0 [Constr 0 [], B three.oroot, I 0, B (blake three.ovalue), List [I 0]]) (chunks [three.osteps])
      , verifyCase "membership: a value hash that is an integer" Reject (Constr 0 [Constr 0 [], B three.oroot, B three.okey, I 0, List [I 0]]) (chunks [three.osteps])
      , verifyCase "indices that are not a list" Reject (Constr 0 [Constr 0 [], B three.oroot, B three.okey, B (blake three.ovalue), I 0]) (chunks [three.osteps])
      , verifyCase "an index that is bytes" Reject (Constr 0 [Constr 0 [], B three.oroot, B three.okey, B (blake three.ovalue), List [B ""]]) (chunks [three.osteps])
      , verifyCase "a claim without its indices" Reject (Constr 0 [Constr 0 [], B three.oroot, B three.okey, B (blake three.ovalue)]) (chunks [three.osteps])
      , verifyCase "the direct route's redeemer" Reject (List [B three.oroot, B three.okey, B three.ovalue, proofData three.osteps]) (chunks [three.osteps])
      ]
    , -- Redeemer and chunk-datum shape the walk never reads.
      [ verifyCase "a sixth field in the claim" (ShapeOnly claimWhy) (onConstr (\i fs -> Constr i (fs <> [I 1])) threeClaim) (chunks [three.osteps])
      , verifyCase "the claim under constructor 1" (ShapeOnly claimWhy) (onConstr (\_ fs -> Constr 1 fs) threeClaim) (chunks [three.osteps])
      , verifyCase "a mode carrying a field" (ShapeOnly claimWhy) (Constr 0 [Constr 0 [I 9], B three.oroot, B three.okey, B (blake three.ovalue), List [I 0]]) (chunks [three.osteps])
      , verifyCase
          "non-membership: a value hash that is an integer"
          (ShapeOnly "A non-membership claim is decided by the mode's index, the root, the key and the chunk indices, all read. The value-hash slot enters no hash and no comparison in that mode, in either build.")
          (Constr 0 [Constr 1 [], B gone.aroot, B gone.akey, I 0, List [I 0]])
          (chunks [gone.asteps])
      , verifyCase "a chunk datum under constructor 5" (ShapeOnly chunkWhy) threeClaim [chunkWith (inline (Constr 5 [proofData three.osteps])) 0]
      , verifyCase "a chunk datum with a second field" (ShapeOnly chunkWhy) threeClaim [chunkWith (inline (Constr 0 [proofData three.osteps, I 1])) 0]
      , verifyCase "a chunk datum carrying 3,000 unread bytes" (ShapeOnly (chunkWhy <> " This is the only kind of datum the Aiken build's 2,304-byte bound can refuse beyond its cast: sixteen steps the walk accepts serialise to at most 2,246 bytes.")) threeClaim $
          [chunkWith (inline (Constr 0 [proofData three.osteps, List (replicate 50 (B (BS.replicate 60 7)))])) 0]
      , verifyCase "a chunk whose step has a further field" (ShapeOnly chunkWhy) threeClaim $
          [chunkWith (inline (Constr 0 [List (at 0 (onConstr $ \i fs -> Constr i (fs <> [B "junk"])) (stepData <$> three.osteps))])) 0]
      ]
    ]
  where
    only = opening "a trie of one key" []
    short = BS.take 31 (blake three.ovalue)
    threeClaim = claim 0 three.oroot three.okey (blake three.ovalue) [0]
    claimWhy = "The port reads the mode's constructor index, the root, the key, the value hash and the chunk indices by position, and the published steps must still reconstruct that root for that key. The claim's own constructor index, a field after the fifth and a field inside the mode enter no hash and no comparison."
    chunkWhy = "The port reads the first field of a chunk's inline datum as the list of steps, requires one to sixteen of them, and walks every one; the steps must still reconstruct the claimed root. The datum's constructor index and anything beside the fields a step's hash is built from enter no hash and no check, and a chunk is the prover's own data that no other script reads."
