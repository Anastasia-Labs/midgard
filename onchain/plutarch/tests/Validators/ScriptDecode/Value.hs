module Validators.ScriptDecode.Value (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Midgard.Lib.ScriptDecode.BulkSummary (trueSummary, unitSummary)
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, testCaseInfo)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx)
import Validators.ScriptDecode.ListFixtures
import Validators.ScriptDecode.StakeFixtures
import Validators.ScriptDecode.ValueFixtures
import Validators.ScriptDecode.ValueGolden qualified as G

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_value_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_value_v1.withdraw" withdrawCases
    , differentialPort ledger "script_decode_v1.script_decode_value_v1.else" purposeCases
    , differentialPort ledger "script_decode_v1.script_decode_list_v1.withdraw" listCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.spend" coordinatorCases
    , testCaseInfo "golden rows replayed" (pure goldenReport)
    , testCase "golden rows: every Walk replayed writes the row's run" goldenMismatches
    ]

withdrawCases :: [Case]
withdrawCases =
  concat
    [ [c | (c, _, _) <- scenarios]
    , [c | (_, _, c) <- scenarios]
    , returnCases
    , boundaryCases
    , shortCases
    , guardCases valueProver valueSample
    , otherClassCases
    , wrongCases
    , provenCases
    , transcribedCases
    , goldenValueCases
    , [Case "walk: the coordinator's walk of a held value, as the staker sees it" [] (snd (coordinatorWalk heldRun heldSegs)) Accept]
    ]

-- * Types

tExtra :: Data
tExtra = Constr 13 []

ascii :: String -> ByteString
ascii = BC.pack

-- * Walks from a constant's value

{- | A walk from @CValue { ty }@ at the first bit of the value's run, under
the constant's frame and @below@, a segment of @fuel@ ticks of one class at
a time, which must end at a control of index @endIdx@: the value staker's
case, and the list staker's when the walk crossed it. Beside them, the
walk's first value segment claiming its machine one bit further.
-}
type Scenario = (Case, Maybe Case, Case)

scenarioFrom :: String -> Integer -> Run -> Data -> [Data] -> Integer -> Scenario
scenarioFrom name fuel run m frames endIdx =
  let w = walk fuel run m frames
      checked
        | controlIndex w.end /= endIdx = error (name <> ": the walk ends at " <> show (controlOf w.end))
        | null w.valueSegs = error (name <> ": no value tick")
        | otherwise = w
   in ( stakeCase name Accept (stakeTx run checked.valueSegs)
      , if null w.listSegs then Nothing else Just (stakeCase name Accept (stakeTx run checked.listSegs))
      , stakeCase (name <> ", its first tick's machine one bit further") Reject $ case checked.valueSegs of
          (seg, m') : _ -> stakeTx run [(seg, bump m')]
          [] -> error name
      )

con :: String -> Data -> V -> Integer -> Scenario
con name ty v = scenarioFrom name 1 (valueRun 0 v) (valueAt 0 ty [constFrame]) [constFrame]

-- Control indices.
cNatI, cValueReturn, cListBit, cAssetOuter, cFiller, cConstFold, cData, cDone, cRefused :: Integer
cNatI = 0
cValueReturn = 9
cListBit = 10
cAssetOuter = 11
cFiller = 13
cConstFold = 15
cData = 16
cDone = 18
cRefused = 19

scenarios :: [Scenario]
scenarios =
  concat
    [ [con ("CValue: the integer " <> show n) tInt (VI n) cDone | n <- [0, 1, -1, 63, 64, -64, -65, 1_000_000, 2 ^ (64 :: Integer), -(2 ^ (64 :: Integer))]]
    , [ con "CValue: an integer of 20 groups, 2^139 - 1, in bulk" tInt (VI (2 ^ (139 :: Integer) - 1)) cDone
      , con "CValue: an integer of 20 groups, -2^139, in bulk" tInt (VI (-(2 ^ (139 :: Integer)))) cDone
      , con "CValue: an integer of 21 groups, 2^139, one node" tInt (VI (2 ^ (139 :: Integer))) cDone
      , con "CValue: an integer of 21 groups, -2^139 - 1, one node" tInt (VI (-(2 ^ (139 :: Integer)) - 1)) cDone
      , con "CValue: the integer 2^1000 - 1 through the magnitude" tInt (VI (2 ^ (1000 :: Integer) - 1)) cDone
      ]
    , [ con "CValue: the empty byte string" tBytes (VB "") cDone
      , con "CValue: a byte string of one byte" tBytes (VB "\x00") cDone
      , con "CValue: a byte string of 255 bytes, one chunk" tBytes (VB (bs 255 1)) cDone
      , con "CValue: a byte string of 256 bytes, two chunks" tBytes (VB (bs 256 2)) cDone
      , con "CValue: a byte string of 4,095 bytes in bulk" tBytes (VB (bs 4095 0x61)) cDone
      , con "CValue: a byte string of 4,096 bytes, one node" tBytes (VB (bs 4096 0x61)) cDone
      , con "CValue: a byte string in uneven chunks" tBytes (VChunks [bs 3 1, bs 200 2, bs 1 3]) cDone
      , con "CValue: a byte string whose filler ends past a byte, refused" tBytes VMisaligned cRefused
      ]
    , [ con "CValue: the empty string" tString (VB "") cDone
      , con "CValue: an ASCII string" tString (VB (ascii "abc")) cDone
      , con "CValue: a string of two-byte characters" tString (VB "\xc3\xa9\x48\x65\x6c\x6c\x6f") cDone
      , con "CValue: a string of 255 bytes ending in a three-byte character" tString (VB (bs 84 0 <> "\xe2\x82\xac")) cDone
      , con "CValue: a four-byte character" tString (VB "\xf0\x9f\x98\x80") cDone
      , con "CValue: a character across two chunks" tString (VB (bs 254 0x41 <> "\xe2\x82\xac")) cDone
      , con "CValue: a string of 501 bytes in bulk" tString (VB (bs 501 0x62)) cDone
      , con "CValue: a string of 502 bytes, one node" tString (VB (bs 502 0x62)) cDone
      , con "CValue: a string of ff, refused" tString (VB "\xff") cRefused
      , con "CValue: a string ending inside a character, refused" tString (VB "\xe2\x82") cRefused
      ]
    , [ con "CValue: the unit" tUnit VUnit cDone
      , con "CValue: True" tBool (VBool True) cDone
      , con "CValue: False" tBool (VBool False) cDone
      , con "CValue: Data, one node" tData (VB (BS.pack [0x01])) cData
      , con "CValue: a BLS G1 element, refused" tG1 (VBits (replicate 8 False)) cRefused
      , con "CValue: a type index past Value, refused" tExtra (VBits [True]) cRefused
      ]
    , [ con "CValue: the empty list" (tList tInt) (VL []) cDone
      , con "CValue: a list of three integers" (tList tInt) (VL [VI 1, VI (-2), VI 3]) cDone
      , con "CValue: an array of two integers" (tArray tInt) (VL [VI 1, VI 2]) cDone
      , con "CValue: 63 integers fill the units" (tList tInt) (VL [VI i | i <- [1 .. 63]]) cDone
      , con "CValue: 64 integers: a run, then the list class" (tList tInt) (VL [VI i | i <- [1 .. 64]]) cConstFold
      , con "CValue: 255 units fill the units" (tList tUnit) (VL (replicate 255 VUnit)) cDone
      , con "CValue: 256 units: a run, then the list class" (tList tUnit) (VL (replicate 256 VUnit)) cConstFold
      , con "CValue: 128 bools in bulk" (tList tBool) (VL (replicate 128 (VBool True))) cDone
      , con "CValue: 300 bools, in segments of one tick" (tList tBool) (VL [VBool (odd i) | i <- [1 .. 300 :: Integer]]) cConstFold
      , con "CValue: lists of lists of bools, three deep" (tList (tList (tList tBool))) (VL [VL [VL [VBool True, VBool False]], VL []]) cDone
      , con "CValue: lists of lists of bools, three deep, the innermost too long" (tList (tList (tList tBool))) (VL [VL [VL (replicate 700 (VBool True))]]) cConstFold
      , con "CValue: a list of pairs of an integer and a list of bools" (tList (tPair tInt (tList tBool))) (VL [VP (VI i) (VL [VBool True | _ <- [1 .. i]]) | i <- [0 .. 4]]) cDone
      , con "CValue: an array of lists of pairs of a byte string and a bool" (tArray (tList (tPair tBytes tBool))) (VL [VL [VP (VB "\xca\xfe") (VBool True)], VL []]) cDone
      , con "CValue: a list of Data: down to its first element" (tList tData) (VL [VB (BS.pack [0x01])]) cData
      , con "CValue: a list of Values" (tList tValue) (VL [VV [], VV value1]) cDone
      , con "CValue: a list of pairs whose second stops: the list class descends into a value" (tList (tPair tInt tBytes)) (VL ([VP (VI i) (VB "a") | i <- [1 .. 30]] <> [VP (VI 0) (VB (bs 4096 0x63))])) cConstFold
      ]
    , [ con "CValue: a pair of an integer and a byte string" (tPair tInt tBytes) (VP (VI 5) (VB "\xab")) cDone
      , con "CValue: a unit and an integer: a wrap" (tPair tUnit tInt) (VP VUnit (VI (-7))) cDone
      , con "CValue: an integer and a unit: a wrap, second" (tPair tInt tUnit) (VP (VI 9) VUnit) cDone
      , con "CValue: a pair of bools: a grafted table" (tPair tBool tBool) (VP (VBool True) (VBool False)) cDone
      , con "CValue: a bool and a pair of bools: by parts" (tPair tBool (tPair tBool tBool)) (VP (VBool False) (VP (VBool True) (VBool True))) cDone
      , con "CValue: a pair of units" (tPair tUnit tUnit) (VP VUnit VUnit) cDone
      , con "CValue: a unit chain of three over a list" (tPair tUnit (tPair tUnit (tPair tUnit (tList tInt)))) (VP VUnit (VP VUnit (VP VUnit (VL [VI 1, VI 2])))) cDone
      , con "CValue: a pair nested three deep" (tPair (tPair tInt (tPair tBool tUnit)) (tList tInt)) (VP (VP (VI 3) (VP (VBool True) VUnit)) (VL [VI 4])) cDone
      , con "CValue: a list in a pair, too long: down the first" (tPair (tList tInt) tInt) (VP (VL [VI i | i <- [1 .. 300]]) (VI 0)) cConstFold
      , con "CValue: a unit and Data: the Data as one node" (tPair tUnit tData) (VP VUnit (VB (BS.pack [0x03]))) cData
      , con "CValue: Data and an integer: down the first" (tPair tData tInt) (VP (VB (BS.pack [0x02])) (VI 2)) cData
      , con "CValue: an integer and a byte string of 4,096: the second as one node" (tPair tInt tBytes) (VP (VI 1) (VB (bs 4096 0x63))) cDone
      , con "CValue: a string, then a bool in bounds as one node" (tPair tString (tPair tBool tInt)) (VP (VB (bs 496 0x41)) (VP (VBool True) (VI 5))) cDone
      , con "CValue: a string, then a unit as one node" (tPair tString (tPair tUnit tData)) (VP (VB (bs 496 0x41)) (VP VUnit (VB (BS.pack [0x04])))) cData
      , con "CValue: a string of 499, then a pair: the string as one node" (tPair tString (tPair tBool tInt)) (VP (VB (bs 499 0x41)) (VP (VBool True) (VI 5))) cDone
      ]
    , [ con "CValue: the empty Value" tValue (VV []) cDone
      , con "CValue: a Value of one token" tValue (VV [("", [("", 1)])]) cDone
      , con "CValue: a Value of three currencies" tValue (VV [(ascii "\x01", [("", -5), (ascii "\xaa", 2 ^ (127 :: Integer) - 1)]), (ascii "\x01\x01", [(ascii "\x00", -(2 ^ (127 :: Integer)))]), (bs 32 255, [(bs 32 1, 7)])]) cDone
      , con "CValue: a Value of 29 tokens fills the units" tValue (VV [(bs 1 1, [(BS.pack [fromIntegral i], 1) | i <- [1 .. 29 :: Int]])]) cDone
      , con "CValue: a Value of 30 tokens: one node" tValue (VV [(bs 1 1, [(BS.pack [fromIntegral i], 1) | i <- [1 .. 30 :: Int]])]) cConstFold
      , con "CValue: keys of 32 bytes" tValue (VV [(bs 32 1, [(bs 32 2, 1)])]) cDone
      , con "CValue: a currency of 33 bytes: one node, refused" tValue (VV [(bs 33 1, [(bs 1 2, 1)])]) cRefused
      , con "CValue: a token of 33 bytes: one node, refused" tValue (VV [(bs 1 1, [(bs 33 2, 1)])]) cRefused
      , con "CValue: a currency over two chunks" tValue (VL [VP (VChunks [bs 14 1, bs 14 1]) (VL [VP (VB "t") (VI 1)])]) cDone
      , con "CValue: a quantity of 2^127: one node, refused" tValue (VV [(bs 1 1, [(bs 1 2, 2 ^ (127 :: Integer))])]) cRefused
      , con "CValue: a quantity of -2^127 - 1: one node, refused" tValue (VV [(bs 1 1, [(bs 1 2, -(2 ^ (127 :: Integer)) - 1)])]) cRefused
      , con "CValue: a zero quantity: one node at its fold" tValue (VV [(bs 1 1, [(bs 1 2, 0)])]) cConstFold
      , con "CValue: tokens out of order: one node at its fold" tValue (VV [(bs 1 1, [(bs 1 3, 1), (bs 1 2, 1)])]) cConstFold
      , con "CValue: a repeated token: one node at its fold" tValue (VV [(bs 1 1, [(bs 1 2, 1), (bs 1 2, 2)])]) cConstFold
      , con "CValue: currencies out of order: one node at its fold" tValue (VV [(bs 1 2, [("", 1)]), (bs 1 1, [("", 1)])]) cConstFold
      , con "CValue: a currency with no token: one node at its fold" tValue (VV [(bs 1 1, [])]) cConstFold
      , con "CValue: a quantity of 1 in 20 groups" tValue (quantityIn 20) cDone
      , con "CValue: a quantity of 1 in 21 groups: one node" tValue (quantityIn 21) cConstFold
      ]
    , [ heldScenario
      , scenarioFrom "CValue: a Value past the bits: one node, refused" 1 (runOf (pack (replicate 8 False))) (valueAt 8 tValue [constFrame]) [constFrame] cRefused
      , scenarioFrom "CValue: a bool past the bits: refused" 1 (runOf (pack (replicate 8 False))) (valueAt 8 tBool [constFrame]) [constFrame] cRefused
      , scenarioFrom "CValue: a list past the bits: one node, then refused" 1 (runOf (pack (replicate 8 False))) (valueAt 8 (tList tInt) [constFrame]) [constFrame] cRefused
      , scenarioFrom "CValue: the integer 5 in segments of three ticks" 3 (valueRun 3 (VI 5)) (valueAt 3 tInt [constFrame]) [constFrame] cDone
      , scenarioFrom "CValue: a pair of a string and a bool in segments of 40 ticks" 40 (valueRun 0 (VP (VB (bs 496 0x41)) (VP (VBool True) (VI 5)))) (valueAt 0 (tPair tString (tPair tBool tInt)) [constFrame]) [constFrame] cDone
      ]
    , closeScenarios
    ]

-- | A Value of one token whose quantity, -1 (the natural 1), is written in @groups@ groups.
quantityIn :: Int -> V
quantityIn groups = VL [VP (VB (bs 1 1)) (VL [VP (VB (bs 1 2)) (VBits (concatMap (bitsOf 8) (0x81 : replicate (groups - 2) 0x80 <> [0x00])))])]

value1 :: [(ByteString, [(ByteString, Integer)])]
value1 = [(ascii "\x01", [(ascii "\xaa", 3), (ascii "\xbb", -4)])]

{- | A string that leaves one unit returns to a pair's second frame: the pair
costs three, so the value is held (@CValueReturn@) for a tick of its own.
-}
heldRun :: Run
heldRun = valueRun 0 (VB (bs 500 0x41))

heldFrames :: [Data]
heldFrames = [pairSecond unitSummary 1, constFrame]

heldSegs :: [(Seg, Data)]
heldSegs = walkSegments valueProver heldRun 1 10 (valueAt 0 tString heldFrames) heldFrames

heldScenario :: Scenario
heldScenario = scenarioFrom "CValue: a string that runs out of units under a pair: held" 1 heldRun (valueAt 0 tString heldFrames) heldFrames cDone

{- | A value returned to a list's frame closes the list in the same tick when
32 units are left and the next bit is nil (`list_close_units`).
-}
closeScenarios :: [Scenario]
closeScenarios =
  [ close "CValue: a string leaving 32 units closes the list" 469 0 cDone
  , close "CValue: a string leaving 31 units holds the item" 470 0 cConstFold
  , close "CValue: a string leaving 32 units closes a list of two into its fold" 469 1 cConstFold
  ]
  where
    close name n count =
      let frames = [listFrame tString False count 2, constFrame]
       in scenarioFrom name 1 (valueRun 0 (VP (VB (bs n 0x41)) (VBits [False]))) (valueAt 0 tString frames) frames

-- * CValueReturn under each frame

returnCases :: [Case]
returnCases =
  [ ret "CValueReturn: to the constant's frame" [False] 0 [constFrame]
  , ret "CValueReturn: to a pair's first frame" [] 0 [pairFirst tInt, constFrame]
  , ret "CValueReturn: to a pair's second frame, then the constant's" [] 0 [pairSecond trueSummary 1, constFrame]
  , ret "CValueReturn: to a list frame at its nil bit: the list closes" [False] 0 [listFrame tBool False 0 0, constFrame]
  , ret "CValueReturn: to an array frame at its nil bit: the array closes" [False] 0 [listFrame tBool True 0 0, constFrame]
  , ret "CValueReturn: to a list frame of three at its nil bit: its fold" [False] 0 [listFrame tBool False 3 3, constFrame]
  , ret "CValueReturn: to a list frame at a cons bit: the item is held" [True] 0 [listFrame tBool False 0 0, constFrame]
  , ret "CValueReturn: to a list frame past the bits: the item is held" [] 8 [listFrame tBool False 0 0, constFrame]
  , ret "CValueReturn: through two pairs and a list" [False] 0 [pairSecond unitSummary 1, pairSecond trueSummary 1, listFrame (tPair tUnit (tPair tBool tBool)) False 0 0, constFrame]
  , stakeCase "CValueReturn: under a hidden frame the step waits" Accept $
      let r = runOf (padded [False])
          frames = [constFrame]
          seg = Seg (returnAt 0 unitSummary 1 frames) [] (stackRoot frames emptyRoot) 1
       in stakeTx r [(seg, fst (step valueProver r seg))]
  , stakeCase "CValueReturn: no fuel for the step its link claims" Reject $
      let r = runOf (padded [False])
          (seg, m') = ticks valueProver 1 r (returnAt 0 unitSummary 1 [constFrame]) [constFrame]
       in stakeTx r [(seg {fuel = 0}, m')]
  , stakeCase "CValueReturn: over no frame the machine stays" Accept $
      let r = runOf (padded [False]) in stakeTx r [ticks valueProver 5 r (returnAt 0 unitSummary 1 []) []]
  , -- `tick_value_return` reads the summary and memory only once a frame
    -- pops: a control without them waits under a hidden frame in both.
    stakeCase "CValueReturn: a memory that is not an integer waits under a hidden frame" Accept $
      let r = runOf (padded [False])
          m = at 0 [constFrame] (ctl 9 [unitSummary, B ""])
       in stakeTx r [(Seg m [] (stackRoot [constFrame] emptyRoot) 1, m)]
  , stakeCase "CValueReturn: no fields, waiting under a hidden frame" Accept $
      let r = runOf (padded [False])
          m = at 0 [constFrame] (ctl 9 [])
       in stakeTx r [(Seg m [] (stackRoot [constFrame] emptyRoot) 1, m)]
  , stakeCase "CValueReturn: a memory that is not an integer over the constant's frame" Reject $
      let r = runOf (padded [False])
          m = at 0 [constFrame] (ctl 9 [unitSummary, B ""])
       in stakeTx r [(Seg m [constFrame] emptyRoot 1, snd (ticks valueProver 1 r (returnAt 0 unitSummary 1 [constFrame]) [constFrame]))]
  , stakeCase "CValueReturn: under an asset frame is refused" Reject $
      let r = runOf (padded [False])
          frames = [outerFrame 1 none False 1]
       in stakeTx r [(Seg (returnAt 0 unitSummary 1 frames) frames emptyRoot 1, returnAt 0 unitSummary 1 frames)]
  , stakeCase "CValueReturn: a forged reveal of the constant's frame" Reject $
      let r = runOf (padded [False])
          m = returnAt 0 unitSummary 1 [constFrame]
          forged = frame 9 [B (bs 32 0x72)]
       in stakeTx r [(Seg m [forged] emptyRoot 1, snd (ticks valueProver 1 r m [constFrame]))]
  ]
  where
    ret name bits cursor frames =
      let r = runOf (padded bits)
       in stakeCase name Accept (stakeTx r [ticks valueProver 1 r (returnAt cursor unitSummary 1 frames) frames])

-- * Limits at both sides, as single ticks whose end is checked

boundaryCases :: [Case]
boundaryCases =
  [ tick "CValue: a list of units under a pair whose second has no bits" (tPair (tList tUnit) tUnit) (VP (VL (replicate 300 VUnit)) VUnit) cListBit
  , tick "CValue: a unit chain over a list of 300 integers: a run" (tPair tUnit (tPair tUnit (tList tInt))) (VP VUnit (VP VUnit (VL [VI i | i <- [1 .. 300]]))) cListBit
  , tick "CValue: a list of Values whose second stops: a run of one" (tList tValue) (VL [VV value1, VV [(bs 1 1, [(bs 1 2, 0)])]]) cListBit
  , tick "CValue: an integer of 21 groups: one node" tInt (VI (2 ^ (139 :: Integer))) cNatI
  , tick "CValue: a byte string of 4,096 bytes: one node" tBytes (VB (bs 4096 0x61)) cFiller
  , tick "CValue: a string of 502 bytes: one node" tString (VB (bs 502 0x62)) cFiller
  , tick "CValue: a Value of 30 tokens: one node" tValue (VV [(bs 1 1, [(BS.pack [fromIntegral i], 1) | i <- [1 .. 30 :: Int]])]) cAssetOuter
  , tick "CValue: a string, then a bool in bounds: held as one node" (tPair tString (tPair tBool tInt)) (VP (VB (bs 496 0x41)) (VP (VBool True) (VI 5))) cValueReturn
  , tick "CValue: a string, then a unit: held as one node" (tPair tString (tPair tUnit tData)) (VP (VB (bs 496 0x41)) (VP VUnit (VB (BS.pack [0x04])))) cValueReturn
  , tick "CValue: a string of 497, then a pair: the pair's first as a value" (tPair tString (tPair tBool tInt)) (VP (VB (bs 497 0x41)) (VP (VBool True) (VI 5))) cValueReturn
  , tick "CValue: a pair of Data first: its first value" (tPair tData tInt) (VP (VB (BS.pack [0x02])) (VI 2)) cFiller
  , tick "CValue: a pair of a pair of Data: its first's first" (tPair (tPair tData tInt) tInt) (VP (VP (VB (BS.pack [0x02])) (VI 2)) (VI 1)) cFiller
  , tick "CValue: a pair whose second is too long: its second's list" (tPair tInt (tList tInt)) (VP (VI 1) (VL [VI i | i <- [1 .. 300]])) cListBit
  ]
  where
    tick name ty v end =
      let r = valueRun 0 v
          (seg, m') = ticks valueProver 1 r (valueAt 0 ty [constFrame]) [constFrame]
       in stakeCase name Accept (if controlIndex m' /= end then error (name <> ": the tick ends at " <> show (controlOf m')) else stakeTx r [(seg, m')])

{- | Each value one bit short of its end, where the Flat bytes end: the
tick's honest machine, and the machine the whole value gives, claimed for
the short one.
-}
shortCases :: [Case]
shortCases =
  concat
    [ short "an integer of two groups" 1 tInt (VI 300)
    , short "a byte string" 8 tBytes (VB "\xab\xcd")
    , short "a string" 8 tString (VB (ascii "hi"))
    , short "a bool" 1 tBool (VBool True)
    , short "a list of bools" 1 (tList tBool) (VL [VBool True, VBool False])
    , short "a pair of an integer and a bool" 1 (tPair tInt tBool) (VP (VI 3) (VBool True))
    , short "a Value" 2 tValue (VV [(bs 1 1, [(bs 1 2, 1)])])
    ]
  where
    -- A byte string ends with its empty chunk, on a byte boundary: it is cut
    -- by that byte. A Value's bits end two past a key's last byte.
    short name by ty v =
      let full p = bitsOfValue p v
          p = head [q | q <- [0 .. 7], (q + length (full q) - by) `mod` 8 == 0]
          cut = runOf (pack (replicate p False <> take (length (full p) - by) (full p)))
          whole = runOf (padded (replicate p False <> full p))
          m = valueAt (toInteger p) ty [constFrame]
          (seg, honest) = ticks valueProver 1 cut m [constFrame]
          claimed = snd (ticks valueProver 1 whole m [constFrame])
          what = if by == 1 then " one bit short" else if by == 2 then " two bits short" else " one byte short"
       in [ stakeCase ("CValue: " <> name <> what) Accept (stakeTx cut [(seg, honest)])
          , stakeCase ("CValue: " <> name <> what <> ", claimed whole") Reject (stakeTx cut [(seg, claimed)])
          ]

-- * The withdrawal's own checks

{- | The honest segment is an integer over no frame, whose tick holds the
value; the tick that pops nothing is a Data value over its revealed frame;
the machine of another class is a term.
-}
valueSample :: Sample
valueSample =
  Sample
    { sampleRun = intRun
    , honest = ticks valueProver 1 intRun (valueAt 0 tInt []) []
    , popless = let r = valueRun 0 (VB (BS.pack [0x01])) in (r, ticks valueProver 1 r (valueAt 0 tData [constFrame]) [constFrame])
    , otherClass = at 0 [] (Constr 2 [])
    }
  where
    intRun = valueRun 0 (VI 5)

otherClassCases :: [Case]
otherClassCases =
  [ other "CListBit" (ctl 10 [tInt])
  , other "CAssetOuterBit" (ctl 11 [])
  , other "CFiller" (ctl 13 [Constr 0 []])
  , other "CConstFold" (ctl 15 [Constr 0 [false, I 0, Constr 0 [B (bs 32 0), I 0, I 0, I 0]], Constr 2 [false, I 0]])
  , other "CData" (ctl 16 [Constr 0 [I 0, I 0], Constr 0 []])
  , other "CReturn" (ctl 3 [B (bs 32 1)])
  , other "CRefused" (ctl 19 [I 3, I 0])
  ]
  where
    other name control =
      let r = valueRun 0 (VI 5)
          m = at 0 [] control
       in stakeCase ("a control of another class: " <> name) Reject (stakeTx r [(Seg m [] emptyRoot 1, m)])

-- | Each tick's honest machine with another cursor.
wrongCases :: [Case]
wrongCases =
  [ wrong "CValue: a bulk value's machine one bit further" (valueRun 0 (VI 5)) (valueAt 0 tInt [constFrame]) [constFrame]
  , wrong "CValue: a node's machine one bit further" (valueRun 0 (VB (bs 4096 1))) (valueAt 0 tBytes [constFrame]) [constFrame]
  , wrong "CValue: a descent's machine one bit further" (valueRun 0 (VL (replicate 300 VUnit))) (valueAt 0 (tList tUnit) [constFrame]) [constFrame]
  , wrong "CValueReturn: the machine one bit further" (runOf (padded [False])) (returnAt 0 unitSummary 1 [constFrame]) [constFrame]
  , wrong "CValueReturn: a list's close one bit further" (runOf (padded [False])) (returnAt 0 unitSummary 1 [listFrame tBool False 0 0, constFrame]) [listFrame tBool False 0 0, constFrame]
  , stakeCase "CValueReturn: a forged count in the revealed list frame" Reject $
      let r = runOf (padded [False])
          frames = [listFrame tBool False 0 0, constFrame]
          m = returnAt 0 unitSummary 1 frames
       in stakeTx r [(Seg m [listFrame tBool False 7 0, constFrame] emptyRoot 1, snd (ticks valueProver 1 r m frames))]
  , stakeCase "CValueReturn: another summary claimed" Reject $
      let r = runOf (padded [False]) in stakeTx r [(fst (ticks valueProver 1 r (returnAt 0 unitSummary 1 [constFrame]) [constFrame]), snd (ticks valueProver 1 r (returnAt 0 trueSummary 1 [constFrame]) [constFrame]))]
  ]
  where
    wrong name r m frames =
      let (seg, m') = ticks valueProver 1 r m frames
       in stakeCase name Reject (stakeTx r [(seg, bump m')])

c4 :: String -> Expect
c4 what = ProvenRedundant ("C4: " <> what)

provenCases :: [Case]
provenCases =
  [ stakeCase
      "CValueReturn: a constant frame whose type hash is 31 bytes"
      (c4 "every FConstant a staker pops in a Walk was pushed by tick_types with a blob-chunk hash; the port does not re-check its length (expect_hash in hash_constant_value_v1)")
      (single (returnAt 0 unitSummary 1 [frame 9 [B (bs 31 0x71)]]) [frame 9 [B (bs 31 0x71)]])
  , stakeCase
      "CValueReturn: a summary whose root is 31 bytes"
      (c4 "every summary in a CValueReturn a staker steps in a Walk was computed by a step, its root a blake2b_256 output; the port does not re-check its length (expect_hash in hash_constant_value_v1)")
      (single (returnAt 0 (Constr 0 [B (bs 31 2), I 3, I 4]) 1 [constFrame]) [constFrame])
  , stakeCase
      "CValueReturn: a list frame whose array flag is not a Bool, its item held"
      (c4 "every frame a staker pops in a Walk was pushed by a step, whose Bools are Constr 0 [] or Constr 1 []; the port carries the flag as given where Aiken reads and re-encodes it")
      (let fs = [frame 10 [tBool, Constr 2 [], I 0, I 0], constFrame] in singleBits [True] (returnAt 0 unitSummary 1 fs) fs)
  , stakeCase
      "CValueReturn: a list frame whose array flag is not a Bool, folded"
      (c4 "every frame a staker pops in a Walk was pushed by a step, whose Bools are Constr 0 [] or Constr 1 []; the port carries the flag as given where Aiken reads and re-encodes it")
      (let fs = [frame 10 [tBool, Constr 2 [], I 2, I 0], constFrame] in singleBits [False] (returnAt 0 unitSummary 1 fs) fs)
  , -- Closing an array of one, `ascend` uses the list frame's total on no
    -- path: the machine it writes is the one an integer total gives.
    stakeCase "CValueReturn: a list frame whose total is not an integer, closing an array" Reject $
      let r = runOf (padded [False])
          frames total = [frame 10 [tBool, true, I 0, total], constFrame]
          m total = returnAt 0 unitSummary 1 (frames total)
       in stakeTx r [(Seg (m (B "")) (frames (B "")) emptyRoot 1, snd (ticks valueProver 1 r (m (I 0)) (frames (I 0))))]
  ]
  where
    single m fs = let r = runOf (padded [False]) in stakeTx r [ticks valueProver 1 r m fs]

-- | One tick over these frames, all revealed, of a run of these bits.
singleBits :: [Bit] -> Data -> [Data] -> Tx
singleBits bits m fs = let r = runOf (padded bits) in stakeTx r [ticks valueProver 1 r m fs]

-- * Vectors of @script-decode-v1.test.ak@, walked from the initial machine

{- | Each program walked from @initial_run_v1@ a tick a segment through the
ported classes, to its record or to the first control of a class not yet
ported; every value tick is one withdrawal of this staker.
-}
transcribedCases :: [Case]
transcribedCases =
  [ program ("integer " <> show n) 0 [0] (VI n) cDone
  | n <- [0, 1, -1, 63, 64, -64, -65, 1_000_000, 2 ^ (64 :: Integer), -(2 ^ (64 :: Integer)), 2 ^ (139 :: Integer) - 1, 2 ^ (139 :: Integer), -(2 ^ (139 :: Integer)) - 1, 2 ^ (140 :: Integer), 2 ^ (200 :: Integer), -(2 ^ (200 :: Integer)), 2 ^ (511 :: Integer) + 12345, -(2 ^ (512 :: Integer)) - 1]
  ]
    <> [ program "bytes #\"\"" 0 [1] (VB "") cDone
       , program "bytes abcd" 0 [1] (VB "\xab\xcd") cDone
       , program "bytes of 700" 0 [1] (VB (bs 700 171)) cDone
       , program "string c3a9 Hello" 0 [2] (VB "\xc3\xa9Hello") cDone
       , program "string #\"\"" 0 [2] (VB "") cDone
       , program "string ff: class 15" 0 [2] (VB "\xff") cRefused
       , program "string e282: class 15" 0 [2] (VB "\xe2\x82") cRefused
       , program "unit" 0 [3] VUnit cDone
       , program "True" 0 [4] (VBool True) cDone
       , program "False" 0 [4] (VBool False) cDone
       , program "a misaligned byte string: class 4" 0 [1] VMisaligned cRefused
       , program "a misaligned string: class 4" 0 [2] VMisaligned cRefused
       , program "list of 1, -2, 3" 0 [7, 5, 0] (VL [VI 1, VI (-2), VI 3]) cDone
       , program "array of 1, 2" 0 [7, 12, 0] (VL [VI 1, VI 2]) cDone
       , program "pair of 5 and ab" 0 [7, 7, 6, 0, 1] (VP (VI 5) (VB "\xab")) cDone
       , program
           "a list of pairs of a byte string and a list of bools"
           0
           [7, 5, 7, 7, 6, 2, 7, 5, 4]
           (VL [VP (VB "A") (VL [VBool True, VBool False]), VP (VB "") (VL [])])
           cDone
       , program "the empty Value" 0 [13] (VV []) cDone
       , program "a Value of one empty token" 0 [13] (VV [("", [("", 1)])]) cDone
       , program "a Value of three currencies" 0 [13] (VV [(ascii "\x01", [("", -5), (ascii "\xaa", 2 ^ (127 :: Integer) - 1)]), (ascii "\x01\x01", [(ascii "\x00", -(2 ^ (127 :: Integer)))]), (bs 32 255, [(bs 32 1, 7)])]) cDone
       ]
    <> [ program ("Value refused " <> show i) 0 [13] (VV entries) end
       | (i, (entries, end)) <-
           zip
             [1 :: Int ..]
             $ zip
             [ [("", [("", 0)])]
             , [(ascii "\x02", [("", 1)]), (ascii "\x01", [("", 1)])]
             , [(ascii "\x01", [("", 1)]), (ascii "\x01", [(ascii "\xaa", 1)])]
             , [(ascii "\x01", [(ascii "\xbb", 1), (ascii "\xaa", 1)])]
             , [(ascii "\x01", [(ascii "\xaa", 1), (ascii "\xaa", 2)])]
             , [(ascii "\x01", [(ascii "\xaa", 1), (ascii "\xcc", 1), (ascii "\xbb", 1)])]
             , [(ascii "\x01", [("", 1)]), (ascii "\x03", [("", 1)]), (ascii "\x02", [("", 1)])]
             , [(ascii "\x01", [])]
             , [(bs 33 0, [("", 1)])]
             , [("", [(bs 33 0, 1)])]
             , [("", [("", 2 ^ (127 :: Integer))])]
             , [("", [("", -(2 ^ (127 :: Integer)) - 1)])]
             , [("", [("", 2 ^ (400 :: Integer))])]
             ]
               -- The order, the zero quantity and the empty currency are
               -- refused at the Value's fold; a key or quantity out of bounds
               -- where it is read.
               (replicate 8 cConstFold <> replicate 5 cRefused)
       ]
    <> [ program "currency order past the first currency: class 17 at its fold" 1 [13] (VV [(ascii "\x01", [("", 1)]), (ascii "\x03", [("", 1)]), (ascii "\x02", [("", 1)])]) cConstFold
       , program "a list of four ordered Values" 1 [7, 5, 13] (VL (replicate 4 (VV [(ascii "\x01", [(ascii "\xaa", 1), (ascii "\xbb", 1), (ascii "\xcc", 1)])]))) cDone
       , program "three ordered Values and one with tokens out of order" 1 [7, 5, 13] (VL (replicate 3 (VV [(ascii "\x01", [(ascii "\xaa", 1), (ascii "\xbb", 1), (ascii "\xcc", 1)])]) <> [VV [(ascii "\x01", [(ascii "\xaa", 1), (ascii "\xcc", 1), (ascii "\xbb", 1)])]])) cConstFold
       , program "three ordered Values and one with currencies out of order" 1 [7, 5, 13] (VL (replicate 3 (VV [(ascii "\x01", [("", 1)]), (ascii "\x02", [("", 1)]), (ascii "\x03", [("", 1)])]) <> [VV [(ascii "\x01", [("", 1)]), (ascii "\x03", [("", 1)]), (ascii "\x02", [("", 1)])]])) cConstFold
       , program "Values in a list, empty and not" 1 [7, 5, 13] (VL [VV [], VV value1, VV [], VV value1]) cDone
       , program "300 units" 1 [7, 5, 3] (VL (replicate 300 VUnit)) cConstFold
       , program "200 pairs of units in an array" 1 [7, 12, 7, 7, 6, 3, 3] (VL (replicate 200 (VP VUnit VUnit))) cDone
       , program "120 unit chains of seven over a bool" 1 (7 : 5 : unitChainTags 7 [4]) (VL [unitChain 7 (VBool (i `mod` 3 == 0)) | i <- [1 .. 120 :: Integer]]) cDone
       , program "120 lists of units" 1 [7, 5, 7, 5, 3] (VL [VL (replicate (i `mod` 4) VUnit) | i <- [1 .. 120]]) cConstFold
       , program "50 arrays of a bool in a list" 1 [7, 5, 7, 12, 4] (VL (replicate 50 (VL [VBool True]))) cDone
       , program "integers in a list" 1 [7, 5, 0] (VL [VI n | n <- [0, 1, -1, 63, -64, 1_000_000, 2 ^ (64 :: Integer), -(2 ^ (64 :: Integer)), 2 ^ (139 :: Integer) - 1, 2 ^ (139 :: Integer), -(2 ^ (139 :: Integer)) - 1, 2 ^ (200 :: Integer), 5]]) cConstFold
       , program "byte strings in a list" 1 [7, 5, 1] (VL [VB b | b <- ["", "\x00", bs 31 9, bs 255 1, bs 256 2, bs 600 3, "\xab"]]) cDone
       , program "strings in a list" 1 [7, 5, 2] (VL [VB b | b <- ["", ascii "abc", "\xc3\xa9", bs 255 97, bs 84 0 <> "\xe2\x82\xac", BS.concat (replicate 85 "\xe2\x82\xac"), "\xf0\x9f\x98\x80"]]) cConstFold
       , program "pairs of an integer, a byte string and a bool" 1 [7, 5, 7, 7, 6, 0, 7, 7, 6, 1, 4] (VL [VP (VI n) (VP (VB "\xca\xfe") (VBool (n > 0))) | i <- [1 .. 150], let n = i * 37 - 2000]) cConstFold
       , program "pairs of Data and an integer" 1 [7, 5, 7, 7, 6, 8, 0] (VL (replicate 20 (VP (VB (BS.pack [0x82, 0x01, 0x41, 0xaa])) (VI 2)))) cData
       ]
  where
    program name minor tags v end =
      let front = word 1 <> word minor <> word 0 <> bitsOf 4 4 <> typeBits tags
          r = runOf (padded (front <> bitsOfValue (length front) v))
       in let (c, _, _) = scenarioFrom ("program: " <> name) 1 r initialMachine [] end in c
    unitChainTags :: Int -> [Integer] -> [Integer]
    unitChainTags depth leaf = concat (replicate depth [7, 7, 6, 3]) <> leaf
    unitChain :: Int -> V -> V
    unitChain depth leaf = iterate (VP VUnit) leaf !! depth

-- * The list staker on the walks that cross it

listCases :: [Case]
listCases = [c | (_, mc, _) <- scenarios, Just (Just c) <- [settled mc]] <> goldenListCases

-- * The coordinator's Walk

coordinatorCases :: [Case]
coordinatorCases =
  [ Case "walk: the value staker's walk of a held value" [List (B <$> stakerHashes)] (fst (coordinatorWalk heldRun heldSegs)) Accept
  ]

-- * Golden rows

data Replayed = Replayed
  { values :: [(Seg, Data)]
  , lists :: [(Seg, Data)]
  , done :: Int
  , mismatch :: Maybe String
  }

{- | A row's Walks replayed from the initial machine by the ported classes.
A Walk of the row is @step_with_frames_v1@, which ticks every class: here it
is a tick a segment, each by the prover of its control's class, over the
frames the Walk reveals, until its fuel is spent or a tick takes no step.
Each Walk must write the run whose hash the row holds. The replay stops at
the first tick of a class not yet ported (fold, Data).
-}
replay :: G.Golden -> Run -> Replayed
replay g r = go initialMachine [] (0 :: Int) g.walks
  where
    go m frames n = \case
      [] -> Replayed [] [] n Nothing
      (visible, expected) : rest ->
        let hidden = drop visible frames
            base = stackRoot hidden emptyRoot
            ticked = ticksOf g.fuel m (take visible frames) base
         in case ticked of
              (segs, Nothing) -> let (vs, ls) = split segs in Replayed vs ls n Nothing
              (segs, Just (m', known)) ->
                let (vs, ls) = split segs
                 in if mh (runDatum r m') /= expected
                      then Replayed vs ls n (Just (g.label <> ": Walk " <> show (n + 1) <> " from control " <> show (controlOf m) <> " writes another run, at control " <> show (controlOf m')))
                      else
                        let next = go m' (known <> hidden) (n + 1) rest
                         in next {values = vs <> next.values, lists = ls <> next.lists}
    -- Up to @fuel@ ticks over the known frames: the segments taken, tagged by
    -- class, and the machine and known frames reached, or Nothing at a tick
    -- of a class not ported.
    ticksOf :: Integer -> Data -> [Data] -> ByteString -> ([(Int, (Seg, Data))], Maybe (Data, [Data]))
    ticksOf 0 m known _ = ([], Just (m, known))
    ticksOf fuel m known base =
      let idx = controlIndex m
          byClass
            | idx <= 7 || idx == 17 = Just (termProver, 0)
            | idx == 8 || idx == 9 = Just (valueProver, 1)
            | idx >= 10 && idx <= 12 = Just (listStepper, 2)
            | idx == 13 || idx == 14 = Just (bytesProver, 0)
            | otherwise = Nothing
       in case byClass of
            Nothing -> if terminal idx then ([], Just (m, known)) else ([], Nothing)
            Just (prover, tag) ->
              let seg = Seg m known base 1
                  (m', after) = step prover r seg
               in if mh m' == mh m
                    then ([], Just (m, known))
                    else let (segs, end) = ticksOf (fuel - 1) m' after base in ((tag, (seg, m')) : segs, end)
    terminal idx = idx == 18 || idx == 19
    split segs = ([s | (1, s) <- segs], [s | (2, s) <- segs])

replayed :: [(G.Golden, Run, Replayed)]
replayed = [(g, r, replay g r) | g <- G.goldenRows, let r = runOfScript g.language g.script]

goldenValueCases, goldenListCases :: [Case]
goldenValueCases = [stakeCase ("golden " <> g.label) Accept (stakeTx r p.values) | (g, r, p) <- replayed, settled (null p.values) == Just False]
goldenListCases = [stakeCase ("golden " <> g.label <> ", past its value ticks") Accept (stakeTx r p.lists) | (g, r, p) <- replayed, settled (null p.values) == Just False, settled (null p.lists) == Just False]

goldenReport :: String
goldenReport =
  unlines
    [ "rows with a value tick, replayed to their last Walk: " <> unwords [g.label | (g, _, p) <- replayed, not (null p.values), g.whole, p.done == length g.walks]
    , "rows with a value tick, stopped at a class not ported: " <> unwords [g.label <> " (" <> show p.done <> "/" <> (if g.whole then "" else ">") <> show (length g.walks) <> ")" | (g, _, p) <- replayed, not (null p.values), not (g.whole && p.done == length g.walks)]
    , "rows with no value tick in their replay: " <> unwords [g.label | (g, _, p) <- replayed, null p.values]
    ]

-- | Every Walk replayed wrote the row's run.
goldenMismatches :: Assertion
goldenMismatches = case [e | (_, _, p) <- replayed, Just e <- [p.mismatch]] of
  [] -> pure ()
  es -> assertFailure (unlines es)
