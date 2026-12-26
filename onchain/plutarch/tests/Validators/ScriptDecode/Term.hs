module Validators.ScriptDecode.Term (tests) where

import Data.ByteString qualified as BS
import Data.List (nubBy)
import Midgard.Lib.ScriptDecode.TermStep (ptermTick)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.ScriptDecode.StakeFixtures
import Validators.ScriptDecode.TermGolden qualified as G

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_term_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_term_v1.withdraw" withdrawCases
    , differentialPort ledger "script_decode_v1.script_decode_term_v1.else" purposeCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.spend" coordinatorCases
    ]

prover :: Stepper
prover = stepper ptermTick

-- * Flat terms

data T = Var Integer | Delay T | Lam T | App T T | Con [Bit] | Force T | Err | Builtin Integer | TConstr Integer [T] | TCase T [T] | Raw Integer [Integer]

enc :: T -> [Bit]
enc = \case
  Var n -> bitsOf 4 0 <> word n
  Delay t -> bitsOf 4 1 <> enc t
  Lam t -> bitsOf 4 2 <> enc t
  App f a -> bitsOf 4 3 <> enc f <> enc a
  Con b -> bitsOf 4 4 <> b
  Force t -> bitsOf 4 5 <> enc t
  Err -> bitsOf 4 6
  Builtin b -> bitsOf 4 7 <> bitsOf 7 b
  TConstr tag ts -> bitsOf 4 8 <> word tag <> items ts
  TCase s ts -> bitsOf 4 9 <> enc s <> items ts
  Raw tag bytes -> bitsOf 4 tag <> concatMap (bitsOf 8) bytes
  where
    items ts = concatMap (\t -> True : enc t) ts <> [False]

-- | A program: the version's three naturals, the term, the final padding.
program :: (Integer, Integer, Integer) -> T -> Run
program (major, minor, patch) t = runOf (padded (word major <> word minor <> word patch <> enc t))

initial :: Data
initial = machineAt 0 0 0 0 False [] (ctl 0 [ctl 0 [I 0], I 0, I 0, I 0, I 1, false])

-- | Every term form, in 1.1.0.
mainProgram :: Run
mainProgram = program (1, 1, 0) (App (Lam (TCase (TConstr 300 [Var 1, Err]) [Lam (Var 1), Builtin 7])) (Force (Delay (Builtin 100))))

-- | An open term in 1.0.0: a free variable under a binder.
openProgram :: Run
openProgram = program (1, 0, 0) (Lam (App (Var 2) (Var 1)))

-- | A constant: the walk stops at its value.
constantProgram :: Run
constantProgram = program (1, 0, 0) (App (Builtin 0) (Con ([True] <> bitsOf 4 0 <> [False] <> word 10)))

-- | A run of raw Flat bits, closed with a final padding.
rawRun :: [Bit] -> Run
rawRun = runOf . padded

-- | One tick of the port from a machine whose stack is @frames@, all revealed.
tick1 :: Run -> Data -> [Data] -> (Seg, Data)
tick1 run m frames = let seg = Seg m frames emptyRoot 1 in (seg, fst (step prover run seg))

-- | A segment of up to @fuel@ ticks.
ticks :: Integer -> Run -> Data -> [Data] -> (Seg, Data)
ticks fuel run m frames = let seg = Seg m frames emptyRoot fuel in (seg, fst (step prover run seg))

-- * Names of controls and frames, for the case labels

controlName :: Data -> String
controlName = \case
  Constr i fs -> case i of
    0 -> "CNat " <> (case fs of (Constr p _ : _) -> ["version", "integer", "quantity"] !! fromInteger p; _ -> "?")
    1 -> "CMagnitude"
    2 -> "CTerm"
    3 -> "CReturn"
    4 -> "CConsBit"
    5 -> "CConstrFold"
    6 -> "CCaseFold"
    7 -> "CTypes"
    8 -> "CValue"
    9 -> "CValueReturn"
    12 -> "CAssetInnerBit"
    17 -> "CFinal"
    18 -> "CDone"
    19 -> "CRefused " <> (case fs of (I c : _) -> show c; _ -> "?")
    _ -> "C" <> show i
  _ -> "?"

frameName :: [Data] -> String
frameName = \case
  (Constr i _ : _) -> " under " <> (["FDelay", "FLambda", "FForce", "FApplyFunction", "FApplyArgument", "FCaseScrutinee", "FConstrFields", "FCaseBranches", "FTermChild"] <> repeat "F?") !! fromInteger i
  _ -> ""

-- | One accepting case per kind of tick the walk takes, named by what it does.
tickCases :: String -> Run -> [Case]
tickCases name run =
  [ stakeCase (name <> ": " <> label seg m') Accept (stakeTx run [(seg, m')])
  | (seg, m') <- nubBy (\(a, x) (b, y) -> label a x == label b y) (walkSegments prover run 1 400 initial [])
  ]
  where
    label seg m' =
      controlName (controlOf seg.machine)
        <> (if isReturn seg.machine then frameName seg.reveals else "")
        <> " -> "
        <> controlName (controlOf m')
    isReturn m = case controlOf m of Constr 3 _ -> True; _ -> False

-- * Crafted machines

-- | A machine at bit @cursor@ of the Flat bytes, version 1.1.0 unless given.
at :: Integer -> [Data] -> Data -> Data
at cursor = machineAt cursor 12 0 0 False

cTerm, cConsBit :: Data
cTerm = ctl 2 []
cConsBit = ctl 4 []

cReturn :: BS.ByteString -> Data
cReturn h = ctl 3 [B h]

h32 :: BS.ByteString
h32 = bs 32 0x3c

natInteger, natVersion0 :: Integer -> Data
natInteger start = ctl 0 [ctl 1 [], I start, I 0, I 0, I 1, false]
natVersion0 start = ctl 0 [ctl 0 [I 0], I start, I 0, I 0, I 1, false]

natQuantity :: Data
natQuantity = ctl 0 [ctl 2 [B "tok"], I 0, I 0, I 0, I 1, false]

assetInner :: Data
assetInner = frame 15 [B (bs 28 0x0c), I 0, none, false]

cTypes :: Data
cTypes = ctl 7 [I 0, I 1, I 0, false, List []]

-- | Type tags: a cons bit and four bits each, then the closing bit.
typeBits :: [Integer] -> [Bit]
typeBits tags = concatMap (\t -> True : bitsOf 4 t) tags <> [False]

-- | A natural of @n@ groups, each carrying @payload@, the last one closing it.
groups :: Int -> Integer -> [Bit]
groups n payload = concat (replicate (n - 1) (bitsOf 8 (128 + payload))) <> bitsOf 8 payload

craftedCases :: [Case]
craftedCases =
  [ one "CTerm: a variable of two groups" (rawRun (bitsOf 4 0 <> word 300)) (machineAt 0 12 400 0 False [] cTerm) []
  , one "CTerm: variable 0 at depth 0 opens the term" (rawRun (bitsOf 4 0 <> word 0)) (at 0 [] cTerm) []
  , one "CTerm: a free variable inside a constr keeps the term closed" (rawRun (bitsOf 4 0 <> word 9)) (machineAt 0 12 1 1 False [] cTerm) []
  , one "CTerm: tag 10 is refused" (rawRun (bitsOf 4 10)) (at 0 [] cTerm) []
  , one "CTerm: a tag cut short is refused" (rawRun []) (at 6 [] cTerm) []
  , one "CTerm: builtin 101 is refused" (rawRun (bitsOf 4 7 <> bitsOf 7 101)) (at 0 [] cTerm) []
  , one "CTerm: a builtin cut short is refused" (runOf (BS.pack [0x70])) (at 0 [] cTerm) []
  , one "CTerm: a word of ten groups overflows" (rawRun (bitsOf 4 0 <> groups 10 2)) (at 0 [] cTerm) []
  , one "CTerm: a word cut short is refused" (runOf (BS.pack [0x0f, 0xff])) (at 0 [] cTerm) []
  , one "CTerm: case in 1.0.0 is refused" (rawRun (bitsOf 4 9 <> enc Err)) (machineAt 0 9 0 0 False [] cTerm) []
  , one "CTerm: constr in 1.0.0 is refused" (rawRun (bitsOf 4 8 <> word 0)) (machineAt 0 9 0 0 False [] cTerm) []
  , one "CTerm: constr in 2.0.0" (rawRun (bitsOf 4 8 <> word 0 <> [False])) (machineAt 0 18 0 0 False [] cTerm) []
  , one "CConsBit: over 1024 fields is refused" (rawRun [False]) (at 0 [frame 6 [I 0, I 1025]] cConsBit) [frame 6 [I 0, I 1025]]
  , one "CConsBit: a bit cut short is refused" (runOf (BS.pack [0x01])) (at 8 [] cConsBit) []
  , one "CConsBit: a closing bit under a revealed constr frame" (rawRun [False]) (at 0 [frame 6 [I 4, I 2]] cConsBit) [frame 6 [I 4, I 2]]
  , waits "CReturn: under a hidden frame the step waits" (rawRun []) (machineAt 0 12 0 0 False [frame 0 []] (cReturn h32)) [frame 0 []]
  , one "CReturn: under a frame two deep, both revealed" (rawRun []) (at 0 [frame 2 [], frame 1 []] (cReturn h32)) [frame 2 [], frame 1 []]
  , one "CReturn: an empty stack ends the term" (rawRun []) (at 0 [] (cReturn h32)) []
  , waits "CConstrFold: a child under a hidden frame waits" (rawRun []) (machineAt 0 12 0 1 False [frame 8 [B h32]] (ctl 5 [I 1, I 1, B h32, I 0])) [frame 8 [B h32]]
  , one "CCaseFold: two children" (rawRun []) (machineAt 0 12 0 1 False [frame 8 [B h32], frame 8 [B (bs 32 1)]] (ctl 6 [B h32, I 2, B h32, I 0])) [frame 8 [B h32], frame 8 [B (bs 32 1)]]
  , one "CFinal: a pad ending inside a byte is refused" (runOf (BS.pack [0x02])) (at 0 [] (ctl 17 [B h32])) []
  , one "CFinal: no pad is refused" (runOf (BS.pack [0x00])) (at 0 [] (ctl 17 [B h32])) []
  , one "CFinal: a byte after the CBOR byte string is refused" (let r = rawRun [] in r {script = r.script <> "\x00"}) (at 0 [] (ctl 17 [B h32])) []
  , one "CNat version: a component over 2 counts as 2" (rawRun (word 7)) (machineAt 0 0 0 0 False [] (natVersion0 0)) []
  , many 3 "CNat version: a component of 21 groups is big" (rawRun twentyOne) (machineAt 0 0 0 0 False [] (natVersion0 0)) []
  , many 3 "CNat quantity: 21 groups are refused" (rawRun twentyOne) (at 0 [assetInner] natQuantity) [assetInner]
  , many 2 "CNat quantity: below -2^127 is refused" (rawRun (word (2 ^ (128 :: Integer) + 1))) (at 0 [assetInner] natQuantity) [assetInner]
  , many 2 "CNat integer: eleven groups from bit 3" (rawRun (bitsOf 3 0 <> groups 11 0x35)) (at 3 [] (natInteger 3)) []
  , stakeCase "CNat integer: thirty groups from bit 3" Accept (let r = rawRun (bitsOf 3 0 <> groups 30 0x4b) in stakeTx r (walkSegments prover r 4 10 (at 3 [] (natInteger 3)) []))
  , one "CNat integer: a negative integer" (rawRun (word 9)) (at 0 [] (natInteger 0)) []
  , one "CNat integer: eleven groups take two ticks" (rawRun (groups 11 1)) (at 0 [] (natInteger 0)) []
  , many 3 "CNat integer: twenty-one groups are big" (rawRun twentyOne) (at 0 [] (natInteger 0)) []
  , one "CNat integer: a natural cut short is refused" (runOf (BS.pack [0x81])) (at 0 [] (natInteger 0)) []
  , one "CNat quantity: a token's quantity" (rawRun (word 4)) (at 0 [assetInner] natQuantity) [assetInner]
  , one "CNat quantity: zero marks the asset invalid" (rawRun (word 0)) (at 0 [assetInner] natQuantity) [assetInner]
  , many 2 "CNat quantity: past 2^127 is refused" (rawRun (word (2 ^ (128 :: Integer)))) (at 0 [assetInner] natQuantity) [assetInner]
  , many 2 "CNat quantity: -2^127 is the least" (rawRun (word (2 ^ (128 :: Integer) - 1))) (at 0 [assetInner] natQuantity) [assetInner]
  , waits "CNat quantity: under a hidden frame the step waits" (rawRun (word 4)) (machineAt 0 12 0 0 False [assetInner] natQuantity) [assetInner]
  , one "CTypes: a pair of a list and bytes" (rawRun (typeBits [7, 7, 6, 7, 5, 0, 1])) (at 0 [] cTypes) []
  , one "CTypes: an array of Data, and a Value" (rawRun (typeBits [7, 12, 8])) (at 0 [] cTypes) []
  , one "CTypes: a Value" (rawRun (typeBits [13])) (at 0 [] cTypes) []
  , one "CTypes: nine tags take two ticks" (rawRun (typeBits (concat (replicate 4 [7, 5]) <> [4]))) (at 0 [] cTypes) []
  , one "CTypes: tag 14 is refused" (rawRun (typeBits [14])) (at 0 [] cTypes) []
  , one "CTypes: a pair short of its second type is refused" (rawRun (typeBits [7, 7, 6, 0])) (at 0 [] cTypes) []
  , one "CTypes: a pair applied once is refused" (rawRun (typeBits [7, 6, 0, 0])) (at 0 [] cTypes) []
  , one "CTypes: a type tag cut short is refused" (runOf (BS.pack [0x01])) (at 7 [] cTypes) []
  , one "CTypes: a closing bit cut short is refused" (runOf (BS.pack [0x01])) (at 8 [] cTypes) []
  ]
    <> [ stakeCase "CTypes: thirty-three tags are refused" Accept (stakeTx r [ticks 6 r (at 0 [] cTypes) []])
       | let r = rawRun (typeBits (concat (replicate 16 [7, 5]) <> [0]))
       ]
    <> magnitudeCases
  where
    one name run m frames = stakeCase name Accept (stakeTx run [tick1 run m frames])
    many fuel name run m frames = stakeCase name Accept (stakeTx run [ticks fuel run m frames])
    -- The frames stay hidden: the segment reveals none over their root.
    waits name run m frames =
      let seg = Seg m [] (stackRoot frames emptyRoot) 1
       in stakeCase name Accept (stakeTx run [(seg, fst (step prover run seg))])

-- | Integers of more than 140 bits: magnitudes, short and streamed.
magnitudeCases :: [Case]
magnitudeCases =
  [ walkCase "CMagnitude: a 22-group integer" (groups 21 0x55 <> bitsOf 8 0x2a) 4
  , walkCase "CMagnitude: a negative 30-group integer" (bitsOf 8 (128 + 1) <> groups 29 0x7f) 4
  , walkCase "CMagnitude: a negative 90-group integer of one bits, streamed" (groups 90 0x7f) 6
  , walkCase "CMagnitude: a positive 80-group integer, streamed" (bitsOf 8 (128 + 0x7e) <> groups 79 0x55) 6
  , let r = rawRun (bitsOf 5 0 <> groups 120 0x2d)
     in stakeCase "CMagnitude: a 120-group integer from bit 5, pushed while long" Accept (stakeTx r (walkSegments prover r 6 10 (at 5 [] (natInteger 5)) []))
  ]
  where
    walkCase name b fuel =
      let r = rawRun b in stakeCase name Accept (stakeTx r (walkSegments prover r fuel 10 (at 0 [] (natInteger 0)) []))

-- | A natural of 21 groups whose last is not zero: past the exact range.
twentyOne :: [Bit]
twentyOne = concat (replicate 20 (bitsOf 8 128)) <> bitsOf 8 1

-- * Walks of whole programs

walkCases :: [Case]
walkCases =
  tickCases "main program" mainProgram
    <> tickCases "open program" openProgram
    <> tickCases "constant program" constantProgram
    <> [ stakeCase "main program: the whole walk in segments of 7 ticks" Accept (stakeTx mainProgram (walkSegments prover mainProgram 7 50 initial []))
       , stakeCase "main program: the whole walk in one segment" Accept (stakeTx mainProgram (take 1 (walkSegments prover mainProgram 400 2 initial [])))
       , stakeCase "constr in 1.0.0: the walk to its refusal" Accept (let r = program (1, 0, 0) (TConstr 0 []) in stakeTx r (walkSegments prover r 3 20 initial []))
       , stakeCase "no segment and no link" Accept (stakeTx mainProgram [])
       , stakeCase "open program: the whole walk, a tick a segment" Accept (stakeTx openProgram (walkSegments prover openProgram 1 400 initial []))
       ]

-- * The withdrawal's own checks

{- | The stake-level guards on the term staker: the honest segment is the main
program's first tick (its version natural); the tick that pops nothing is a
delay pushed over a revealed frame; the machine of another class is a bytes
filler.
-}
termSample :: Sample
termSample =
  Sample
    { sampleRun = mainProgram
    , honest = tick1 mainProgram initial []
    , popless = let r = rawRun (enc (Delay Err)) in (r, tick1 r (at 0 [frame 2 []] cTerm) [frame 2 []])
    , otherClass = at 0 [] (ctl 13 [ctl 0 []])
    }

provenCases :: [Case]
provenCases =
  [ stakeCase
      "a returned hash of 31 bytes under a delay"
      (ProvenRedundant "C4: every machine a staker steps in a Walk is reachable; its returned hashes are blake2b_256 outputs, so Aiken's expect_hash never fails there")
      (stakeTx (rawRun []) [tick1 (rawRun []) (at 0 [frame 0 []] (cReturn (bs 31 0x3c))) [frame 0 []]])
  ]

withdrawCases :: [Case]
withdrawCases =
  walkCases
    <> craftedCases
    <> guardCases prover termSample
    <> provenCases
    <> transcribedCases
    <> goldenCases
    <> [Case "walk: the coordinator's walk of the main program, as the staker sees it" [] (snd (coordinatorWalk mainProgram mainWalk)) Accept]

mainWalk :: [(Seg, Data)]
mainWalk = walkSegments prover mainProgram 9 50 initial []

-- * The same Walk through the coordinator

coordinatorCases :: [Case]
coordinatorCases =
  [ Case "walk: the term staker's whole walk of the main program" [List (B <$> stakerHashes)] (fst (coordinatorWalk mainProgram mainWalk)) Accept
  ]

-- * Vectors of @onchain/aiken/lib/midgard/script-decode-v1.test.ak@

blake :: BS.ByteString -> BS.ByteString
blake = blake256

-- | @cbor.serialise@ of a natural below @2^64@.
cborUint :: Integer -> BS.ByteString
cborUint n
  | n < 24 = BS.pack [fromInteger n]
  | n < 256 = BS.pack [24, fromInteger n]
  | n < 65536 = BS.pack [25, fromInteger (n `div` 256), fromInteger (n `mod` 256)]
  | otherwise = BS.cons 27 (BS.pack [fromInteger (n `div` (256 ^ k) `mod` 256) | k <- [7, 6 .. 0 :: Integer]])

termHash :: BS.ByteString -> BS.ByteString
termHash preimage = blake ("MidgardCekTermNodeV1" <> preimage)

errorTermHash :: BS.ByteString
errorTermHash = termHash (BS.pack [0x81, 0x06])

emptySequence :: BS.ByteString
emptySequence = blake ("MidgardCekSequenceNodeV1" <> BS.pack [0x81, 0x00])

-- | @sequence_root@ of these hashes, the first at the head.
sequenceRoot :: [BS.ByteString] -> BS.ByteString
sequenceRoot hs = snd (foldr (\h (n, t) -> (n + 1, blake ("MidgardCekSequenceNodeV1" <> BS.pack [0x84, 0x01, 0x58, 0x20] <> h <> BS.pack [0x58, 0x20] <> t <> cborUint (n + 1)))) (0 :: Integer, emptySequence) hs)

transcribedCases :: [Case]
transcribedCases =
  -- :737-764, the integers past the exact range, at their offset of bit 34
  -- in `program(0, con([0], v_int(n)))`.
  [ let r = program (1, 0, 0) (Con (typeBits [0] <> word (zig n)))
     in stakeCase ("integer " <> label) Accept (stakeTx r (walkSegments prover r 8 100 (machineAt 34 9 0 0 False [] (natInteger 34)) []))
  | (label, n) <-
      [ ("2^200", 2 ^ (200 :: Integer))
      , ("2^511 + 12345", 2 ^ (511 :: Integer) + 12345)
      , ("-2^512 - 1", -(2 ^ (512 :: Integer)) - 1)
      , ("2^1000 - 1", 2 ^ (1000 :: Integer) - 1)
      , ("-2^4000", -(2 ^ (4000 :: Integer)))
      ]
  ]
    -- :646-660, the word64 bounds of a variable and a constr tag.
    <> [ wordCase "word64: index 2^64 - 1" (1, 0, 0) 0 (nines <> [1]) (ctl 3 [B (termHash (BS.pack [0x82, 0x00] <> cborUint (2 ^ (64 :: Integer) - 1)))])
       , wordCase "word64: a tenth group of 2 overflows" (1, 0, 0) 0 (nines <> [2]) (ctl 19 [I 10, I 116])
       , wordCase "word64: a tenth group of 129 overflows" (1, 0, 0) 0 (nines <> [129]) (ctl 19 [I 10, I 116])
       , wordCase "word64: a constr tag over 64 bits" (1, 1, 0) 8 (nines <> [2]) (ctl 19 [I 10, I 116])
       , wordCase "word64: two groups cut short" (1, 0, 0) 0 [255, 255] (ctl 19 [I 3, I 52])
       ]
    -- :626-644, the bound on a constr's fields, at the closing bit.
    <> [ let r = fieldsRun 1024
             (s, m') = expectControl "1,024 fields" (ctl 5 [I 0, I 1024, B emptySequence, I 0]) (closing 1024)
          in stakeCase "constr: 1,024 fields are folded" Accept (stakeTx r [(s, m')])
       , let r = fieldsRun 1024
             (_, m') = closing 1024
             fold = Seg m' children emptyRoot 1025
             folded = expectControl "the fold of 1,024 fields" (ctl 3 [B (termHash (BS.pack [0x84, 0x08] <> cborUint 0 <> cborUint 1024 <> BS.pack [0x58, 0x20] <> sequenceRoot (replicate 1024 errorTermHash)))]) (fold, fst (step prover r fold))
          in stakeCase "constr: the fold of 1,024 fields" Accept (stakeTx r [folded])
       , let r = fieldsRun 1025
             (s, m') = closing 1025
          in case controlOf m' of
               Constr 19 (I 9 : _) -> stakeCase "constr: 1,025 fields are refused" Accept (stakeTx r [(s, m')])
               c -> error ("1,025 fields: " <> show c)
       ]
  where
    zig n = if n >= 0 then 2 * n else -2 * n - 1
    nines = replicate 9 255
    wordCase name version tag b wanted =
      let r = program version (Raw tag b)
       in stakeCase name Accept (stakeTx r [expectControl name wanted (tick1 r (machineAt 24 (versionOf version) 0 0 False [] cTerm) [])])
    versionOf (major, minor, patch) = 9 * major + 3 * minor + patch
    fieldsRun n = program (1, 1, 0) (TConstr 0 (replicate n Err))
    children = replicate 1024 (frame 8 [B errorTermHash])
    -- The closing bit of a constr of `n` errors, its fields' children below
    -- the constr frame; the frame is revealed over their root.
    closing n =
      let kids = replicate (fromInteger n) (frame 8 [B errorTermHash])
          top = frame 6 [I 0, I n]
          m = machineAt (24 + 4 + 8 + 5 * n) 12 0 1 False (top : kids) cConsBit
          seg = Seg m [top] (stackRoot kids emptyRoot) 1
       in (seg, fst (step prover (fieldsRun (fromInteger n)) seg))

-- * Golden rows of @script-decode-v1-golden.test.ak@

{- | Each Walk reveals the frames the row says and must write the run whose
hash the row holds; the staker steps all of them as one withdrawal.
-}
goldenCases :: [Case]
goldenCases =
  [ stakeCase ("golden " <> name) Accept (stakeTx r (walkGolden name r fuel walks initial []))
  | G.Golden name lang b fuel walks <- G.goldenRows
  , let r = runOfScript lang b
  ]
  where
    walkGolden _ _ _ [] _ _ = []
    walkGolden name r fuel ((visible, expected) : rest) m frames =
      let seg = Seg m (take visible frames) (stackRoot (drop visible frames) emptyRoot) fuel
          (m', after) = step prover r seg
       in if mh (runDatum r m') /= expected
            then error ("golden " <> name <> ": a Walk writes another run")
            else (seg, m') : walkGolden name r fuel rest m' (after <> drop visible frames)
