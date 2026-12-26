module Validators.ScriptDecode.Fold (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Midgard.Lib.Data (pcaseList, pconstrOf, punpair)
import Midgard.Lib.ScriptDecode.Bulk (emptyListSummary, emptyPairSummary)
import Midgard.Lib.ScriptDecode.BulkSummary (trueSummary, unitSummary)
import Midgard.Lib.ScriptDecode.Exec (Ex (..), penv, pmachineOfEx, prunTicks)
import Midgard.Lib.ScriptDecode.FoldStep (pfoldTick, pnoFolder)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import Plutarch.Script (Script)
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, testCaseInfo)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Unsafe.Coerce (unsafeCoerce)
import Validators.ScriptDecode.DataFixtures (dataProver)
import Validators.ScriptDecode.ListFixtures
import Validators.ScriptDecode.StakeFixtures
import Validators.ScriptDecode.ValueFixtures
import Validators.ScriptDecode.ValueGolden qualified as G

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_fold_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_fold_v1.withdraw" withdrawCases
    , differentialPort ledger "script_decode_v1.script_decode_fold_v1.else" purposeCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.spend" coordinatorCases
    , testCaseInfo "golden rows replayed across all six classes" (pure goldenReport)
    , testCase "golden rows: every Walk across all 91 rows matches its recorded run" goldenMismatches
    ]

-- * Fold prover (carrying FoldPart, matching ListFixtures.listStepper)

newtype FoldStepper = FoldStepper Script

foldStepper :: Stepper
foldStepper = unsafeCoerce (FoldStepper script)
  where
    script = compiled $ plam $ \bytes flatStart flatLength byteLength machine reveals base fuel ->
      penv (pasByteStr # bytes) (pasInt # flatStart) (pasInt # flatLength) (pasInt # byteLength) $ \env ->
        prunTicks pfoldTick done pnoFolder env machine (pasList # reveals) (pasByteStr # base) (pasInt # fuel)
    done ex = pconstrOf 0 [pmachineOfEx ex, punsafeBuiltin PLC.ListData # (pframes # ex.mem # ex.revealed)]
    pframes :: Term s (PBuiltinList PData :--> PBuiltinList (PBuiltinPair PData PData) :--> PBuiltinList PData)
    pframes = pfix $ \self -> plam $ \m r ->
      pcaseList m (pcaseList r (pcon PNil) (\p rest -> punpair p $ \f _ -> pconsBuiltin # f # (self # m # rest))) $ \f rest ->
        pconsBuiltin # f # (self # rest # r)

withdrawCases :: [Case]
withdrawCases =
  concat
    [ [c | (c, _) <- scenarios]
    , [c | (_, c) <- scenarios]
    , directCases
    , guardCases foldStepper foldSample
    , otherClassCases
    , wrongCases
    , provenCases
    , goldenFoldCases
    , [Case "walk: the coordinator's walk of a folded list, as the staker sees it" [] (snd (coordinatorWalk walkFoldRun walkFoldSegs)) Accept]
    ]

ascii :: String -> ByteString
ascii = BC.pack

-- * Machine & frame helpers for CConstFold

itemFrame :: Data -> Data
itemFrame s = frame 11 [s]

pairEntryFrame :: Data -> Data -> Data
pairEntryFrame k v = frame 16 [k, v]

runFrame :: Integer -> Integer -> Integer -> Data
runFrame start count units = frame 20 [I start, I count, I units]

nextList :: Data -> Bool -> Integer -> Integer -> Data
nextList el arr count mem = Constr 0 [el, bool arr, I count, I mem]

nextAssetInner :: ByteString -> Integer -> Bool -> Data
nextAssetInner cur count inv = Constr 1 [B cur, I count, bool inv]

nextAssetOuter :: Bool -> Integer -> Data
nextAssetOuter inv total = Constr 2 [bool inv, I total]

foldControl :: Bool -> Integer -> Data -> Data -> Data
foldControl pairs remaining seqS next = ctl 15 [Constr 0 [bool pairs, I remaining, seqS], next]

foldAt :: Integer -> [Data] -> Bool -> Integer -> Data -> Data -> Data
foldAt cursor frames pairs remaining seqS next = at cursor frames (foldControl pairs remaining seqS next)

cDone, cRefused :: Integer
cDone = 18
cRefused = 19

-- * Full six-class walks of constant values that enter CConstFold

data FullWalk = FullWalk
  { foldSegs :: [(Seg, Data)]
  , endMachine :: Data
  }

fullWalk :: Integer -> Run -> Data -> [Data] -> FullWalk
fullWalk fuel run = go (4000 :: Int)
  where
    go 0 m _ = FullWalk [] m
    go n m frames = case proverOf (controlIndex m) of
      Nothing -> FullWalk [] m
      Just (prover, isFold) ->
        let seg = Seg m frames emptyRoot fuel
            (m', frames') = step prover run seg
            rest = go (n - 1) m' frames'
         in if mh m' == mh m
              then FullWalk [] m
              else rest {foldSegs = [(seg, m') | isFold] <> rest.foldSegs}
    proverOf i
      | i <= 7 || i == 17 = Just (termProver, False)
      | i == 8 || i == 9 = Just (valueProver, False)
      | i >= 10 && i <= 12 = Just (listStepper, False)
      | i == 13 || i == 14 = Just (bytesProver, False)
      | i == 15 = Just (foldStepper, True)
      | i == 16 = Just (dataProver, False)
      | otherwise = Nothing

type Scenario = (Case, Case)

scenario :: String -> Integer -> Data -> V -> Integer -> Scenario
scenario name fuel ty v endIdx =
  let r = valueRun 0 v
      w = fullWalk fuel r (valueAt 0 ty [constFrame]) [constFrame]
      checked
        | controlIndex w.endMachine /= endIdx = error (name <> ": walk ended at " <> show (controlOf w.endMachine))
        | null w.foldSegs = error (name <> ": no fold segment")
        | otherwise = w
   in ( stakeCase name Accept (stakeTx r checked.foldSegs)
      , stakeCase (name <> ", first fold machine one bit further") Reject $ case checked.foldSegs of
          (seg, m') : _ -> stakeTx r [(seg, bump m')]
          [] -> error name
      )

scenarios :: [Scenario]
scenarios =
  [ scenario "List Int: 64 integers (single run fold)" 1 (tList tInt) (VL [VI i | i <- [1 .. 64]]) cDone
  , scenario "List Int: 160 integers (multi-tick fold, fuel 4)" 4 (tList tInt) (VL [VI (i * 17 - 1000) | i <- [1 .. 160]]) cDone
  , scenario "List Int: mix of runs and 21-group bignum items" 2 (tList tInt) (VL ([VI i | i <- [1 .. 70]] <> [VI (2 ^ (140 :: Integer)), VI (-(2 ^ (140 :: Integer))), VI 5])) cDone
  , scenario "List Unit: 256 units (fixed-leaf run fold)" 1 (tList tUnit) (VL (replicate 256 VUnit)) cDone
  , scenario "List Unit: 600 units across 3 runs (fuel 3)" 3 (tList tUnit) (VL (replicate 600 VUnit)) cDone
  , scenario "Array Unit: 300 units (array memory = count)" 2 (tArray tUnit) (VL (replicate 300 VUnit)) cDone
  , scenario "Array Int: 100 integers (array memory = count)" 2 (tArray tInt) (VL [VI i | i <- [1 .. 100]]) cDone
  , scenario "List Bool: 300 bools (fuel 1)" 1 (tList tBool) (VL [VBool (odd i) | i <- [1 .. 300 :: Integer]]) cDone
  , scenario "List Bool: 300 bools (fuel 3)" 3 (tList tBool) (VL [VBool (odd i) | i <- [1 .. 300 :: Integer]]) cDone
  , scenario "List (Pair Unit Unit): 260 fixed pairs" 2 (tList (tPair tUnit tUnit)) (VL (replicate 260 (VP VUnit VUnit))) cDone
  , scenario "List (Pair Unit Bool): 270 wrapped bools" 2 (tList (tPair tUnit tBool)) (VL [VP VUnit (VBool (even i)) | i <- [1 .. 270 :: Integer]]) cDone
  , scenario "List (Pair Bool Unit): 270 second-wrapped bools" 2 (tList (tPair tBool tUnit)) (VL [VP (VBool (even i)) VUnit | i <- [1 .. 270 :: Integer]]) cDone
  , scenario "List (Pair Bool Bool): 270 grafted bool pairs" 2 (tList (tPair tBool tBool)) (VL [VP (VBool (even i)) (VBool (i `mod` 3 == 0)) | i <- [1 .. 270 :: Integer]]) cDone
  , scenario "List Bytes: 70 byte strings (empty, 1B, 255B, 256B, 4096B mix)" 3 (tList tBytes) (VL ([VB "", VB "\x01", VB (bs 255 0xaa), VB (bs 256 0xbb)] <> replicate 55 (VB "\xca\xfe") <> [VB (bs 4096 0x61), VB "\x02"])) cDone
  , scenario "List String: UTF-8 multi-byte and 502B item mix" 3 (tList tString) (VL (replicate 40 (VB "\xc3\xa9\xe2\x82\xac") <> [VB (bs 502 0x61), VB ""])) cDone
  , scenario "List Value: 25 Values (empty + multi-currency)" 3 (tList tValue) (VL (concat (replicate 8 [VV [], VV [(ascii "\x01", [(ascii "\xaa", 3), (ascii "\xbb", -4)])], VV [(bs 28 1, [(bs 16 2, 1)])]]) <> [VV []])) cDone
  , scenario "List (Pair Int (Pair Bytes Bool)): 100 nested pairs" 3 (tList (tPair tInt (tPair tBytes tBool))) (VL [VP (VI (i * 37 - 1500)) (VP (VB "\xca\xfe") (VBool (i > 50))) | i <- [1 .. 100]]) cDone
  , scenario "List (List Unit): 120 nested unit lists" 3 (tList (tList tUnit)) (VL [VL (replicate (i `mod` 5) VUnit) | i <- [1 .. 120]]) cDone
  , scenario "List (List (List Bool)): 3-deep with 700 inner bools (climb into outer fold)" 4 (tList (tList (tList tBool))) (VL [VL [VL (replicate 350 (VBool True))], VL [VL (replicate 350 (VBool False))]]) cDone
  , scenario "List (List Int): climb from inner fold into outer fold in one segment" 6 (tList (tList tInt)) (VL [VL [VI i | i <- [1 .. 70]], VL [VI i | i <- [1 .. 70]]]) cDone
  , scenario "List Data: 5 Data items folded via FValueItem" 2 (tList tData) (VL (replicate 5 (VB (BS.pack [0x82, 0x01, 0x41, 0xaa])))) cDone
  , scenario "Value: 35 tokens (NextAssetInner + NextAssetOuter)" 2 tValue (VV [(bs 1 1, [(BS.pack [fromIntegral i], 1) | i <- [1 .. 35 :: Int]])]) cDone
  , scenario "Value: 3 currencies of 15 tokens each (multi-currency fold)" 3 tValue (VV [(BS.pack [c], [(BS.pack [fromIntegral t], toInteger t) | t <- [1 .. 15 :: Int]]) | c <- [1, 2, 3]]) cDone
  , scenario "Value: zero quantity refused at NextAssetOuter (class 17)" 2 tValue (VV [(bs 1 1, [(bs 1 2, 0)])]) cRefused
  , scenario "Value: empty currency refused at NextAssetOuter (class 17)" 2 tValue (VV [(bs 1 1, [])]) cRefused
  , scenario "Value: out-of-order tokens refused at NextAssetOuter (class 17)" 2 tValue (VV [(bs 1 1, [(bs 1 3, 1), (bs 1 2, 1)])]) cRefused
  , scenario "Value: out-of-order currencies refused at NextAssetOuter (class 17)" 2 tValue (VV [(bs 1 2, [("", 1)]), (bs 1 1, [("", 1)])]) cRefused
  ]

-- * Direct single-tick & boundary cases for CConstFold

directCases :: [Case]
directCases =
  [ -- Item folding unit boundaries (8 units per FValueItem; list_close_units = 32):
    -- 60 items = 480 units -> 32 units left -> closes in the same tick!
    direct "FValueItem: 60 items leave 32 units and close in one tick" 1 [False] (replicate 60 (itemFrame unitSummary) <> [constFrame]) False 60 emptyListSummary (nextList tUnit False 60 60)
  , -- 61 items = 488 units -> 24 units left (< 32) -> holds at remaining = 0!
    direct "FValueItem: 61 items leave 24 units and pause at remaining = 0" 1 [False] (replicate 61 (itemFrame unitSummary) <> [constFrame]) False 61 emptyListSummary (nextList tUnit False 61 61)
  , -- 64 items = 512 units -> folds all 64 and pauses at remaining = 0; 65th waits for tick 2
    direct "FValueItem: 65 items fold 64 in tick 1 and 1 in tick 2" 2 [False] (replicate 65 (itemFrame unitSummary) <> [constFrame]) False 65 emptyListSummary (nextList tUnit False 65 65)
  , -- Pair entry unit boundaries (12 units per FPairEntry): 42 pairs = 504 units (8 left -> 43rd waits)
    direct "FPairEntry: 43 pairs fold 42 in tick 1 and 1 in tick 2" 2 [False] (replicate 43 (pairEntryFrame unitSummary trueSummary) <> [outerFrame 0 none False 0]) True 43 emptyPairSummary (nextAssetInner "\x01" 43 False)
  , -- NextAssetInner / NextAssetOuter pause at remaining = 0 even with 500 units left
    direct "FPairEntry: NextAssetInner pauses at remaining = 0 with 500 units left" 1 [False] [pairEntryFrame unitSummary trueSummary, outerFrame 0 none False 0] True 1 emptyPairSummary (nextAssetInner "\x01" 1 False)
  , direct "FPairEntry: NextAssetOuter pauses at remaining = 0 with 500 units left" 1 [False] [pairEntryFrame unitSummary trueSummary, constFrame] True 1 emptyPairSummary (nextAssetOuter False 1)
  , -- FValueRun with units > 512 as first frame: STILL folded unconditionally!
    directRun "FValueRun: first frame with units = 600 (> 512) folds and pauses" 1 (valueRun 0 (VL (replicate 5 VUnit))) [runFrame 0 5 600, constFrame] False 5 emptyListSummary (nextList tUnit False 5 5)
  , -- Two FValueRuns fitting in one tick and closing (200 + 200 = 400, 112 >= 32)
    directRun "FValueRun: two runs (200 + 200 units) fold and close in one tick" 1 (valueRun 0 (VL (replicate 10 VUnit))) [runFrame 5 5 200, runFrame 0 5 200, constFrame] False 10 emptyListSummary (nextList tUnit False 10 10)
  , -- Two FValueRuns where second exceeds remaining units (300 + 300 > 512): second left unpopped
    directRun "FValueRun: two runs (300 + 300 units) leave second unpopped in tick 1" 1 (valueRun 0 (VL (replicate 10 VUnit))) [runFrame 5 5 300, runFrame 0 5 300, constFrame] False 10 emptyListSummary (nextList tUnit False 10 10)
  , -- Two FValueRuns across 2 ticks (reusing cached folder in FoldPart!)
    directRun "FValueRun: two runs (300 + 300 units) across 2 ticks reuse cached folder" 2 (valueRun 0 (VL (replicate 10 VUnit))) [runFrame 5 5 300, runFrame 0 5 300, constFrame] False 10 emptyListSummary (nextList tUnit False 10 10)
  , -- FValueRun with count == 0
    directRun "FValueRun: count = 0 prepends nothing and charges its units" 1 (valueRun 0 (VL [VUnit])) [runFrame 0 0 10, itemFrame unitSummary, constFrame] False 1 emptyListSummary (nextList tUnit False 1 1)
  , -- Hidden frame when remaining > 0 -> waits (unchanged machine)
    stakeCase "remaining > 0 under hidden frame waits" Accept $
      let r = runOf (padded [False])
          fs = [itemFrame unitSummary, constFrame]
          m = foldAt 0 fs False 1 emptyListSummary (nextList tUnit False 1 1)
          seg = Seg m [] (stackRoot fs emptyRoot) 1
       in stakeTx r [(seg, fst (step foldStepper r seg))]
  , -- Partial reveal: 1 frame revealed out of 2 remaining -> folds 1 then holds
    stakeCase "remaining = 2 with 1 frame revealed folds 1 and pauses" Accept $
      let r = runOf (padded [False])
          topF = itemFrame unitSummary
          hidden = [itemFrame trueSummary, constFrame]
          base = stackRoot hidden emptyRoot
          m = foldAt 0 (topF : hidden) False 2 emptyListSummary (nextList tBool False 2 2)
          seg = Seg m [topF] base 2
       in stakeTx r [(seg, fst (step foldStepper r seg))]
  , -- remaining == 0: NextList climbs through every frame kind
    direct "remaining = 0: NextList (empty) climbs to FConstant" 1 [False] [constFrame] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList climbs to FValuePairFirst" 1 [False] [pairFirst tInt, constFrame] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList climbs through FValuePairSecond to FConstant" 1 [False] [pairSecond trueSummary 1, constFrame] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList climbs through FValueList (count=0, nil bit) to FConstant" 1 [False] [listFrame (tList tUnit) False 0 0, constFrame] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList climbs into FValueList (count=1, nil bit) -> outer CConstFold (fuel 2)" 2 [False] [listFrame (tList tUnit) False 1 1, itemFrame unitSummary, constFrame] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList climbs into FValueList (cons bit) -> CListBit" 1 [True] [listFrame (tList tUnit) False 0 0, constFrame] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList climbs over empty stack -> CValueReturn" 1 [False] [] False 0 emptyListSummary (nextList tUnit False 0 0)
  , direct "remaining = 0: NextList array=True uses count as memory" 1 [False] [constFrame] False 0 emptyListSummary (nextList tUnit True 7 99)
  , direct "remaining = 0: NextList array=False uses memory" 1 [False] [constFrame] False 0 emptyListSummary (nextList tUnit False 7 99)
  , -- remaining == 0: NextAssetInner
    direct "remaining = 0: NextAssetInner (valid, count=2) over FAssetOuter" 1 [False] [outerFrame 1 (some (B "\x01")) False 3, constFrame] True 0 emptyPairSummary (nextAssetInner "\x02" 2 False)
  , direct "remaining = 0: NextAssetInner (count=0 sets invalid) over FAssetOuter" 1 [False] [outerFrame 0 none False 0, constFrame] True 0 emptyPairSummary (nextAssetInner "\x01" 0 False)
  , direct "remaining = 0: NextAssetInner (inner invalid) over FAssetOuter" 1 [False] [outerFrame 0 none False 0, constFrame] True 0 emptyPairSummary (nextAssetInner "\x01" 1 True)
  , direct "remaining = 0: NextAssetInner (outer invalid) over FAssetOuter" 1 [False] [outerFrame 1 (some (B "\x01")) True 1, constFrame] True 0 emptyPairSummary (nextAssetInner "\x02" 1 False)
  , stakeCase "remaining = 0: NextAssetInner under hidden frame waits" Accept $
      let r = runOf (padded [False])
          fs = [outerFrame 0 none False 0]
          m = foldAt 0 fs True 0 emptyPairSummary (nextAssetInner "\x01" 1 False)
          seg = Seg m [] (stackRoot fs emptyRoot) 1
       in stakeTx r [(seg, fst (step foldStepper r seg))]
  , -- remaining == 0: NextAssetOuter
    direct "remaining = 0: NextAssetOuter (valid) -> CValueReturn" 1 [False] [constFrame] True 0 emptyPairSummary (nextAssetOuter False 5)
  , direct "remaining = 0: NextAssetOuter (invalid) -> CRefused 17" 1 [False] [constFrame] True 0 emptyPairSummary (nextAssetOuter True 5)
  , -- Ordering check: FValueRun as 2nd frame under NextAssetOuter with cost > units pauses (does NOT fail)
    direct "FValueRun as 2nd frame under NextAssetOuter with cost > units pauses" 1 [False] [pairEntryFrame unitSummary trueSummary, runFrame 0 1 600] True 2 emptyPairSummary (nextAssetOuter False 2)
  , -- Negative frame checks (both builds refuse)
    rejectTick "FValueRun as 1st frame under NextAssetOuter refused" [runFrame 0 1 10] True 1 emptyPairSummary (nextAssetOuter False 1)
  , rejectTick "FValueRun as 2nd frame under NextAssetOuter with cost <= units refused" [pairEntryFrame unitSummary trueSummary, runFrame 0 1 10] True 2 emptyPairSummary (nextAssetOuter False 2)
  , rejectTick "non-entry frame (FConstant) as 1st frame under remaining > 0 refused" [constFrame] False 1 emptyListSummary (nextList tUnit False 1 1)
  , rejectTick "non-entry frame (FConstant) as 2nd frame even with units < 0 refused" [runFrame 0 1 600, constFrame] False 2 emptyListSummary (nextList tUnit False 2 2)
  , rejectTick "NextAssetInner over FConstant (not FAssetOuter) refused" [constFrame] True 0 emptyPairSummary (nextAssetInner "\x01" 1 False)
  , rejectTick "NextList climbing into FAssetOuter refused" [outerFrame 0 none False 0] False 0 emptyListSummary (nextList tUnit False 0 0)
  ]
  where
    direct name fuel bits frames pairs rem seqS next =
      let r = runOf (padded bits)
       in directRun name fuel r frames pairs rem seqS next
    directRun name fuel r frames pairs rem seqS next =
      let m = foldAt 0 frames pairs rem seqS next
       in stakeCase name Accept (stakeTx r [ticks foldStepper fuel r m frames])
    rejectTick name frames pairs rem seqS next =
      let r = valueRun 0 (VL [VUnit])
          m = foldAt 0 frames pairs rem seqS next
       in stakeCase name Reject (stakeTx r [(Seg m frames emptyRoot 1, m)])

-- * Withdrawal guards, other classes, wrong links

foldSample :: Sample
foldSample =
  Sample
    { sampleRun = r
    , honest = ticks foldStepper 1 r (foldAt 0 [itemFrame unitSummary, constFrame] False 1 emptyListSummary (nextList tUnit False 1 1)) [itemFrame unitSummary, constFrame]
    , popless = (r, ticks foldStepper 1 r (foldAt 0 [constFrame] True 0 emptyPairSummary (nextAssetOuter False 1)) [constFrame])
    , otherClass = at 0 [] (Constr 2 [])
    }
  where
    r = runOf (padded [False])

otherClassCases :: [Case]
otherClassCases =
  [ other "CTerm" (ctl 2 [])
  , other "CValue" (ctl 8 [tInt])
  , other "CValueReturn" (ctl 9 [unitSummary, I 1])
  , other "CListBit" (ctl 10 [tInt])
  , other "CAssetOuterBit" (ctl 11 [])
  , other "CAssetInnerBit" (ctl 12 [])
  , other "CFiller" (ctl 13 [Constr 0 []])
  , other "CData" (ctl 16 [Constr 0 [I 0, I 0], Constr 0 []])
  , other "CDone" (ctl 18 [B (bs 32 1)])
  , other "CRefused" (ctl 19 [I 17, I 0])
  ]
  where
    other name control =
      let r = runOf (padded [False])
          m = at 0 [] control
       in stakeCase ("a control of another class: " <> name) Reject (stakeTx r [(Seg m [] emptyRoot 1, m)])

wrongCases :: [Case]
wrongCases =
  [ wrong "NextList fold machine one bit further" (runOf (padded [False])) (foldAt 0 [itemFrame unitSummary, constFrame] False 1 emptyListSummary (nextList tUnit False 1 1)) [itemFrame unitSummary, constFrame]
  , wrong "NextAssetOuter machine one bit further" (runOf (padded [False])) (foldAt 0 [constFrame] True 0 emptyPairSummary (nextAssetOuter False 1)) [constFrame]
  , stakeCase "forged FValueItem reveal" Reject $
      let r = runOf (padded [False])
          fs = [itemFrame unitSummary, constFrame]
          m = foldAt 0 fs False 1 emptyListSummary (nextList tUnit False 1 1)
       in stakeTx r [(Seg m [itemFrame trueSummary, constFrame] emptyRoot 1, snd (ticks foldStepper 1 r m fs))]
  ]
  where
    wrong name r m fs =
      let (seg, m') = ticks foldStepper 1 r m fs
       in stakeCase name Reject (stakeTx r [(seg, bump m')])

-- * C4 ProvenRedundant cases

c4 :: String -> Expect
c4 what = ProvenRedundant ("C4: " <> what)

provenCases :: [Case]
provenCases =
  [ stakeCase
      "NextList climbing to FConstant with 31-byte type hash"
      (c4 "every FConstant a staker pops in a Walk was pushed by tick_types with a 32-byte hash; the port omits expect_hash in hash_constant_value_v1")
      (single (foldAt 0 [frame 9 [B (bs 31 0x71)]] False 0 emptyListSummary (nextList tUnit False 0 0)) [frame 9 [B (bs 31 0x71)]])
  , stakeCase
      "NextAssetOuter with 31-byte sequence root"
      (c4 "every DataSequenceSummaryV1 root in a reachable CConstFold is a blake2b_256 output; the port omits expect_hash in map_data_summary_v1")
      (single (foldAt 0 [constFrame] True 0 (Constr 0 [B (bs 31 0x22), I 0, I 0, I 0]) (nextAssetOuter False 0)) [constFrame])
  , stakeCase
      "FPairEntry with 31-byte key root"
      (c4 "every FPairEntry summary root in a reachable stack is a blake2b_256 output; the port omits expect_hash in prepend_data_pair_summary_v1")
      ( let badPair = pairEntryFrame (Constr 0 [B (bs 31 0x33), I 3, I 4]) trueSummary
         in single (foldAt 0 [badPair, outerFrame 0 none False 0] True 1 emptyPairSummary (nextAssetInner "\x01" 1 False)) [badPair, outerFrame 0 none False 0]
      )
  , stakeCase
      "Fold.pairs not a canonical Bool carried as given when pausing (both accept)"
      Accept
      ( let m = at 0 [pairEntryFrame unitSummary trueSummary] (ctl 15 [Constr 0 [Constr 2 [], I 1, emptyPairSummary], nextAssetOuter False 1])
         in single m [pairEntryFrame unitSummary trueSummary]
      )
  , stakeCase
      "NextAssetOuter.total not an integer carried as given into CValueReturn (both accept)"
      Accept
      ( let m = at 0 [constFrame] (ctl 15 [Constr 0 [true, I 0, emptyPairSummary], Constr 2 [false, B ""]])
         in single m [constFrame]
      )
  , stakeCase
      "NextList with malformed element type when remaining = 0"
      (c4 "every NextList.element in a Walk was built by parse_type; the port compiles the run folder lazily on FValueRun rather than on run_fold entry")
      ( let m = at 0 [constFrame] (ctl 15 [Constr 0 [false, I 0, emptyListSummary], Constr 0 [I 99, false, I 0, I 0]])
         in single m [constFrame]
      )
  ]
  where
    single m fs = let r = runOf (padded [False]) in stakeTx r [ticks foldStepper 1 r m fs]

-- * Coordinator Walk involving script_decode_fold_v1

walkFoldRun :: Run
walkFoldRun = valueRun 0 (VL (replicate 10 VUnit))

walkFoldFrames :: [Data]
walkFoldFrames = [runFrame 5 5 200, runFrame 0 5 200, constFrame]

walkFoldSegs :: [(Seg, Data)]
walkFoldSegs = walkSegments foldStepper walkFoldRun 1 10 (foldAt 0 walkFoldFrames False 10 emptyListSummary (nextList tUnit False 10 10)) walkFoldFrames

coordinatorCases :: [Case]
coordinatorCases =
  [ Case "walk: the fold staker's walk of a run-folded list" [List (B <$> stakerHashes)] (fst (coordinatorWalk walkFoldRun walkFoldSegs)) Accept
  ]

-- * All 91 golden rows replayed end-to-end across all six ported classes

data Replayed = Replayed
  { folds :: [(Seg, Data)]
  , done :: Int
  , mismatch :: Maybe String
  }

replay :: G.Golden -> Run -> Replayed
replay g r = go initialMachine [] (0 :: Int) g.walks
  where
    go m frames n = \case
      [] -> Replayed [] n Nothing
      (visible, expected) : rest ->
        let hidden = drop visible frames
            base = stackRoot hidden emptyRoot
            (segs, (m', known)) = ticksOf g.fuel m (take visible frames) base
         in if mh (runDatum r m') /= expected
              then Replayed segs n (Just (g.label <> ": Walk " <> show (n + 1) <> " from control " <> show (controlOf m) <> " writes another run, at control " <> show (controlOf m')))
              else
                let next = go m' (known <> hidden) (n + 1) rest
                 in next {folds = segs <> next.folds}
    ticksOf :: Integer -> Data -> [Data] -> ByteString -> ([(Seg, Data)], (Data, [Data]))
    ticksOf 0 m known _ = ([], (m, known))
    ticksOf fuel m known base =
      let idx = controlIndex m
          byClass
            | idx <= 7 || idx == 17 = Just (termProver, False)
            | idx == 8 || idx == 9 = Just (valueProver, False)
            | idx >= 10 && idx <= 12 = Just (listStepper, False)
            | idx == 13 || idx == 14 = Just (bytesProver, False)
            | idx == 15 = Just (foldStepper, True)
            | idx == 16 = Just (dataProver, False)
            | otherwise = Nothing
       in case byClass of
            Nothing -> ([], (m, known))
            Just (prover, isFold) ->
              let seg = Seg m known base 1
                  (m', after) = step prover r seg
               in if mh m' == mh m
                    then ([], (m, known))
                    else
                      let (segs, end) = ticksOf (fuel - 1) m' after base
                       in ([(seg, m') | isFold] <> segs, end)

replayed :: [(G.Golden, Run, Replayed)]
replayed = [(g, r, replay g r) | g <- G.goldenRows, let r = runOfScript g.language g.script]

goldenFoldCases :: [Case]
goldenFoldCases =
  [ stakeCase ("golden " <> g.label) Accept (stakeTx r p.folds)
  | (g, r, p) <- replayed
  , settled (null p.folds) == Just False
  ]

goldenReport :: String
goldenReport =
  unlines
    [ "rows replayed across all six classes: " <> show (length replayed) <> " (all " <> show (sum [p.done | (_, _, p) <- replayed]) <> " recorded Walks)"
    , "rows exercising script_decode_fold_v1: " <> show (length [() | (_, _, p) <- replayed, not (null p.folds)])
    ]

goldenMismatches :: Assertion
goldenMismatches = case [e | (_, _, p) <- replayed, Just e <- [p.mismatch]] of
  [] -> pure ()
  es -> assertFailure (unlines es)
