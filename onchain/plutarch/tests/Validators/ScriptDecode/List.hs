module Validators.ScriptDecode.List (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Midgard.Lib.Data (pconstrOf)
import Midgard.Lib.ScriptDecode.Bulk (emptyListSummary, emptyPairSummary, pcompile, pshapeOf)
import Midgard.Lib.ScriptDecode.BytesStep (pbytesTick)
import Midgard.Lib.ScriptDecode.Exec (Env (..), penv)
import Midgard.Lib.ScriptDecode.TermStep (ptermTick)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude (PData, PInteger, Term, pasByteStr, pasInt, pconstant, plam, (#))
import Plutarch.Script (Script (Script))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import PlutusLedgerApi.V3
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import UntypedPlutusCore qualified as UPLC
import Validators.ScriptDecode.ListFixtures
import Validators.ScriptDecode.ListGolden qualified as G
import Validators.ScriptDecode.StakeFixtures

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "script_decode_list_v1"
    [ differentialPort ledger "script_decode_v1.script_decode_list_v1.withdraw" withdrawCases
    , differentialPort ledger "script_decode_v1.script_decode_list_v1.else" purposeCases
    , differentialPort ledger "script_decode_v1.script_decode_v1.spend" coordinatorCases
    ]

prover :: Stepper
prover = listStepper

-- * Runs and segments

-- | A run whose Flat bytes are @prefix@ zero bits, the value's bits and the final padding.
valueRun :: Int -> V -> Run
valueRun prefix v = runOf (padded (replicate prefix False <> bitsOfValue prefix v))

-- | One segment of up to @fuel@ ticks from a machine whose stack is @frames@, all revealed.
ticks :: Integer -> Run -> Data -> [Data] -> (Seg, Data)
ticks fuel run m frames = let seg = Seg m frames emptyRoot fuel in (seg, fst (step prover run seg))

-- | The control's constructor index.
controlIndex :: Data -> Integer
controlIndex m = case controlOf m of
  Constr i _ -> i
  _ -> -1

-- | Segments must end at a control of this index; anything else is an error in the fixture.
ending :: String -> Integer -> [(Seg, Data)] -> [(Seg, Data)]
ending name wanted segs = case segs of
  [] -> error (name <> ": no segment")
  _
    | controlIndex (snd (last segs)) == wanted -> segs
    | otherwise -> error (name <> ": the walk ends at " <> show (controlOf (snd (last segs))))

{- | A list of element type @e@ at bit @prefix@ walked from its first cons bit
in segments of @fuel@ ticks, until the class stops at a control of index
@end@.
-}
walkList :: String -> Integer -> Int -> Data -> [V] -> Integer -> Case
walkList = walkListOf False

-- | 'walkList' of a list or, with @array@, an array.
walkListOf :: Bool -> String -> Integer -> Int -> Data -> [V] -> Integer -> Case
walkListOf array name fuel prefix e vs end =
  let r = valueRun prefix (VL vs)
      start = listAt (toInteger prefix) e array []
   in stakeCase name Accept (stakeTx r (ending name end (walkSegments prover r fuel 4000 start [listFrame e array 0 0])))

-- | One tick from a list's first cons bit, which must end at a control of index @end@.
listTick :: String -> Int -> Data -> [V] -> Integer -> Case
listTick name prefix e vs end =
  let r = valueRun prefix (VL vs)
   in stakeCase name Accept (stakeTx r (ending name end [ticks 1 r (listAt (toInteger prefix) e False []) [listFrame e False 0 0]]))

-- Control indices.
cNat, cValue, cListBit, cAssetOuter, cFiller, cConstFold, cRefused :: Integer
cNat = 0
cValue = 8
cListBit = 10
cAssetOuter = 11
cFiller = 13
cConstFold = 15
cRefused = 19

ascii :: String -> ByteString
ascii = BC.pack

-- * Lists of every element type, long and at several alignments

longCases :: [Case]
longCases =
  concat
    [ both "units" tUnit (replicate 400 VUnit) cConstFold [0, 5]
    , both "bools" tBool [VBool (i `mod` 3 == 0) | i <- [0 .. 299 :: Integer]] cConstFold [0, 3]
    , both "integers" tInt [VI (if even i then i * 977 - 50_000 else -i) | i <- [0 .. 199]] cConstFold [0, 7]
    , both "byte strings" tBytes [VB (bs (if i == 45 then 300 else i `mod` 9) (fromIntegral i)) | i <- [0 .. 89 :: Int]] cConstFold [0, 1]
    , both "strings" tString [VB (if i `mod` 5 == 0 then "" else ascii ("e" <> show i) <> "\xe2\x82\xac") | i <- [0 .. 69 :: Int]] cConstFold [0, 6]
    , both "pairs of an integer and a unit" (tPair tInt tUnit) [VP (VI (i * 31 - 900)) VUnit | i <- [0 .. 149]] cConstFold [0, 2]
    , both
        "a unit pair chain over a bool and an integer"
        (tPair tUnit (tPair tUnit (tPair tBool tInt)))
        [VP VUnit (VP VUnit (VP (VBool (odd i)) (VI i))) | i <- [0 .. 59]]
        cConstFold
        [0, 4]
    , both "nested lists of bools" (tList tBool) [VL [VBool (even j) | j <- [0 .. i `mod` 7 - 1]] | i <- [0 .. 49 :: Integer]] cConstFold [0, 1]
    , [walkListOf True "an array of integers, aligned" 1 0 tInt [VI (i * 37 - 2000) | i <- [1 .. 150]] cConstFold]
    , [walkList "Values, aligned" 1 0 tValue [VV [], VV value1, VV [], VV value1] cConstFold]
    , [walkList "integers, aligned, in one segment" 50 0 tInt [VI (i * 977) | i <- [0 .. 199]] cConstFold]
    , [walkList "units, unaligned, in segments of 2 ticks" 2 3 tUnit (replicate 700 VUnit) cConstFold]
    ]
  where
    both name e vs end prefixes =
      [ walkList (name <> " from bit " <> show p <> ", a tick a segment") 1 p e vs end
      | p <- prefixes
      ]

-- | A Value of one token whose quantity, -1 (the natural 1), is written in @groups@ groups.
quantityIn :: Int -> V
quantityIn groups = VL [VP (VB (bs 1 1)) (VL [VP (VB (bs 1 2)) (VBits (concatMap (bitsOf 8) (0x81 : replicate (groups - 2) 0x80 <> [0x00])))])]

value1 :: [(ByteString, [(ByteString, Integer)])]
value1 = [(ascii "\x01", [(ascii "\xaa", 3), (ascii "\xbb", -4)])]

-- * Shapes: bit tables, grafts, wraps and pairs decoded part by part

shapeCases :: [Case]
shapeCases =
  [ walkList "a pair of bools: a grafted table of four leaves" 1 0 (tPair tBool tBool) [VP (VBool (odd i)) (VBool (i `mod` 3 == 0)) | i <- [0 .. 299 :: Integer]] cConstFold
  , walkList "a bool and a pair of bools: eight leaves, by parts" 1 0 (tPair tBool (tPair tBool tBool)) [VP (VBool (odd i)) (VP (VBool True) (VBool (even i))) | i <- [0 .. 149 :: Integer]] cConstFold
  , walkList "a unit and a bool: a wrapped table" 1 0 (tPair tUnit tBool) [VP VUnit (VBool (odd i)) | i <- [0 .. 299 :: Integer]] cConstFold
  , walkList "a list of units and a bool: a graft with a general leaf" 1 0 (tPair (tList tUnit) tBool) [VP (VL (replicate (fromInteger (i `mod` 3)) VUnit)) (VBool (even i)) | i <- [0 .. 199]] cConstFold
  , walkListOf True "an array of pairs of units: no bits" 1 0 (tPair tUnit tUnit) (replicate 200 (VP VUnit VUnit)) cConstFold
  , walkList "a unit chain of seven over a bool" 1 0 (chain 7 tBool) [chainV 7 (VBool (i `mod` 3 == 0)) | i <- [1 .. 120 :: Integer]] cConstFold
  , walkList "a unit chain of six over a list of units" 1 0 (chain 6 (tList tUnit)) [chainV 6 (VL (replicate (i `mod` 4) VUnit)) | i <- [1 .. 120]] cConstFold
  , walkList "lists of units, by size" 1 0 (tList tUnit) [VL (replicate (i `mod` 4) VUnit) | i <- [1 .. 120]] cConstFold
  , walkList "arrays of a bool in a list" 1 0 (tArray tBool) (replicate 50 (VL [VBool True])) cConstFold
  , walkList
      "an integer with a byte string and a bool"
      1
      0
      (tPair tInt (tPair tBytes tBool))
      [VP (VI n) (VP (VB (ascii "\xca\xfe")) (VBool (n > 0))) | i <- [1 .. 150], let n = i * 37 - 2000]
      cConstFold
  , walkList "a wrap of an integer under a unit, second" 1 3 (tPair tInt tUnit) [VP (VI (i * 1013)) VUnit | i <- [0 .. 99]] cConstFold
  ]

-- | @unit_chain_tags@: @depth@ pairs, each with a unit first, over @leaf@.
chain :: Int -> Data -> Data
chain depth leaf = iterate (tPair tUnit) leaf !! depth

chainV :: Int -> V -> V
chainV depth leaf = iterate (VP VUnit) leaf !! depth

-- * Elements the scan stops at, and where the walk goes on

{- | Each from a list's first cons bit: the element the scan stops at is
descended into, or decoded as one node by another class.
-}
stopCases :: [Case]
stopCases =
  [ listTick "Data elements: a node of the Data class" 0 tData [VB (BS.pack [0x01]), VB (BS.pack [0x02])] cFiller
  , listTick "a pair of Data and an integer: the pair's first value" 0 (tPair tData tInt) [VP (VB (BS.pack [0x02])) (VI 2)] cValue
  , listTick "a unit and Data: a fixed first, then the Data" 0 (tPair tUnit tData) [VP VUnit (VB (BS.pack [0x03]))] cFiller
  , listTick "a unit chain of seven over Data" 0 (chain 7 tData) [chainV 7 (VB (BS.pack [0x04]))] cFiller
  , listTick "Data and a unit: a fixed second" 0 (tPair tData tUnit) [VP (VB (BS.pack [0x05])) VUnit] cFiller
  , listTick "BLS elements are refused" 0 tG1 [VBits (replicate 48 False)] cRefused
  , listTick "an integer of 21 groups: the term class" 0 tInt [VI (2 ^ (139 :: Integer))] cNat
  , walkList "integers of 20 groups decode in bulk" 1 0 tInt [VI (2 ^ (139 :: Integer) - 1), VI (-(2 ^ (139 :: Integer)))] cConstFold
  , listTick "an integer of -2^139 - 1: 21 groups" 0 tInt [VI (-(2 ^ (139 :: Integer)) - 1)] cNat
  , walkList "integers of 10 to 20 groups: their memory" 1 0 tInt [VI n | n <- [2 ^ (62 :: Integer), 2 ^ (64 :: Integer), -(2 ^ (64 :: Integer)), 2 ^ (128 :: Integer), -(2 ^ (127 :: Integer)), 2 ^ (138 :: Integer)]] cConstFold
  , walkList "a byte string of 4,095 bytes decodes in bulk" 1 0 tBytes [VB (bs 4095 0x61)] cConstFold
  , listTick "a byte string of 4,096 bytes: the bytes class" 0 tBytes [VB (bs 4096 0x61)] cFiller
  , walkList "a string of 499 bytes fills the tick's units" 1 0 tString [VB (bs 499 0x62)] cConstFold
  , listTick "a string of 500 bytes: the bytes class" 0 tString [VB (bs 500 0x62)] cFiller
  , listTick "a string of invalid UTF-8 after a valid one: a run of one" 0 tString [VB (ascii "a"), VB (ascii "\xff")] cListBit
  , listTick "a string ending inside a character" 0 tString [VB (ascii "\xe2\x82")] cFiller
  , walkList "a string with a character over two chunks" 1 0 tString [VB (bs 254 0x41 <> ascii "\xe2\x82\xac")] cConstFold
  , walkList "the empty byte string and string" 1 0 (tPair tBytes tString) [VP (VB "") (VB "")] cConstFold
  , listTick "a pair whose second stops: decoded again from its first" 0 (tPair tInt tBytes) [VP (VI 1) (VB (bs 4096 0x63))] cValue
  , listTick "a list in a pair, too long for the tick: down the first" 0 (tPair (tList tInt) tInt) [VP (VL [VI i | i <- [1 .. 300]]) (VI 0)] cListBit
  , listTick "a nested list too long for the tick: down into it" 0 (tList tUnit) [VL (replicate 600 VUnit)] cListBit
  , listTick "integers, the 21-group one after a run" 0 tInt [VI 1, VI 2, VI (2 ^ (200 :: Integer))] cListBit
  , walkList "integers, the 21-group one after a run, to the term class" 1 0 tInt [VI 1, VI 2, VI (2 ^ (200 :: Integer))] cNat
  , walkList "a nested list too long for the tick, in one segment" 30 0 (tList tUnit) [VL (replicate 600 VUnit), VL [VUnit]] cConstFold
  , walkList "a list in a pair too long for the tick, in one segment" 30 0 (tPair (tList tInt) tInt) [VP (VL [VI i | i <- [1 .. 300]]) (VI 0)] cConstFold
  , walkList "lists of lists of lists, down three levels in one segment" 30 0 (tList (tList tBool)) [VL [VL (replicate 700 (VBool True))]] cConstFold
  , -- The first tick's run hands its decoder on; the descent must not.
    walkList "a short list, then one too long for the tick, in one segment" 30 0 (tList tUnit) [VL [VUnit], VL (replicate 600 VUnit)] cConstFold
  , walkList "an array too long for the tick, in one segment" 30 0 (tArray tUnit) [VL [VUnit], VL (replicate 600 VUnit)] cConstFold
  , walkList "a unit and a list too long for the tick, in one segment" 30 0 (tPair tUnit (tList tInt)) [VP VUnit (VL [VI i | i <- [1 .. 300]])] cConstFold
  , listTick "a pair of units first: its summary, then the Data" 0 (tPair (tPair tUnit tUnit) tData) [VP (VP VUnit VUnit) (VB (BS.pack [0x06]))] cFiller
  , listTick "a nested pair of units first: its summary, then the Data" 0 (tPair (tPair tUnit (tPair tUnit tUnit)) tData) [VP (VP VUnit (VP VUnit VUnit)) (VB (BS.pack [0x07]))] cFiller
  , listTick "Data, then a pair of units second" 0 (tPair tData (tPair tUnit tUnit)) [VP (VB (BS.pack [0x08])) (VP VUnit VUnit)] cFiller
  , listTick "a type index past Value: refused as a BLS constant" 0 (Constr 13 []) [VBits [True]] cRefused
  , walkList "pairs of integers: the tick's last units stop a pair" 1 0 (tPair tInt tInt) [VP (VI i) (VI (-i)) | i <- [1 .. 40]] cConstFold
  ]

-- * Values in a list

valueCases :: [Case]
valueCases =
  [ walkList "a Value of 29 tokens fills the units" 1 0 tValue [VV [(bs 28 1, [(BS.pack [fromIntegral i], 1) | i <- [1 .. 29 :: Int]])]] cConstFold
  , -- 16 for the currency, 1 for its second chunk, 17 a token: the 510 units left exactly.
    walkList "a Value of 29 tokens, its currency in two chunks, fills the units" 1 0 tValue [VL [VP (VChunks [bs 14 1, bs 14 1]) (VL [VP (VB (BS.pack [fromIntegral i])) (VI 1) | i <- [1 .. 29 :: Int]])]] cConstFold
  , walkList "a quantity of 1 in 20 groups decodes in bulk" 1 0 tValue [quantityIn 20] cConstFold
  , listTick "a quantity of 1 in 21 groups: one node" 0 tValue [quantityIn 21] cAssetOuter
  , listTick "a Value of 30 tokens: one node" 0 tValue [VV [(bs 28 1, [(BS.pack [fromIntegral i], 1) | i <- [1 .. 30 :: Int]])]] cAssetOuter
  , walkList "keys of 32 bytes" 1 0 tValue [VV [(bs 32 1, [(bs 32 2, 1)])]] cConstFold
  , listTick "a currency of 33 bytes: one node" 0 tValue [VV [(bs 33 1, [(bs 1 2, 1)])]] cAssetOuter
  , listTick "a token of 33 bytes: one node" 0 tValue [VV [(bs 3 1, [(bs 33 2, 1)])]] cAssetOuter
  , walkList "quantities of 2^127 - 1 and -2^127" 1 0 tValue [VV [(bs 1 1, [(bs 1 2, 2 ^ (127 :: Integer) - 1), (bs 1 3, -(2 ^ (127 :: Integer)))])]] cConstFold
  , listTick "a quantity of 2^127: one node" 0 tValue [VV [(bs 1 1, [(bs 1 2, 2 ^ (127 :: Integer))])]] cAssetOuter
  , listTick "a quantity of -2^127 - 1: one node" 0 tValue [VV [(bs 1 1, [(bs 1 2, -(2 ^ (127 :: Integer)) - 1)])]] cAssetOuter
  , listTick "a zero quantity: one node" 0 tValue [VV [(bs 1 1, [(bs 1 2, 0)])]] cAssetOuter
  , listTick "tokens out of order: one node" 0 tValue [VV [(bs 1 1, [(bs 1 3, 1), (bs 1 2, 1)])]] cAssetOuter
  , listTick "a repeated currency: one node" 0 tValue [VV [(bs 1 1, [(bs 1 2, 1)]), (bs 1 1, [(bs 1 3, 1)])]] cAssetOuter
  , listTick "a currency with no token: one node" 0 tValue [VV [(bs 1 1, [])]] cAssetOuter
  , walkList "an empty currency and token" 1 0 tValue [VV [("", [("", 5)]), (bs 1 0, [(bs 1 0, 6)])]] cConstFold
  , walkList "a Value refused mid-list, to the bytes class" 3 0 tValue [VV value1, VV [(bs 1 1, [(bs 1 2, 0)])]] cFiller
  ]

-- * Ill-formed elements and the end of the bits

truncatedCases :: [Case]
truncatedCases =
  [ cut "a list of bools cut after a cons bit" tBool (replicate 50 (VBool True)) (const [True]) cRefused
  , cut "a list of units that never ends" tUnit (replicate 101 VUnit) (const []) cRefused
  , cut "an integer cut inside a group" tInt [VI 5] (const ([True] <> bitsOf 8 255)) cNat
  , cut "a byte string whose chunk runs past the bits" tBytes [VB (bs 3 7)] (\q -> [True] <> replicate (7 - (q + 1) `mod` 8) False <> [True] <> bitsOf 8 9 <> bitsOf 8 1) cFiller
  , listTick "a byte string whose filler ends past a byte" 1 tBytes [VB (bs 1 0xaa), VMisaligned] cListBit
  , walkList "a byte string whose filler ends past a byte, to the bytes class" 1 1 tBytes [VB (bs 1 0xaa), VMisaligned] cFiller
  , cut "a Value cut inside its first token" tValue [] (\q -> take 50 (bitsOfValue q (VL [VV value1]))) cFiller
  ]
  where
    {- A list of the elements, then the bits of @rest@, where the Flat bytes
    end, with no padding: the list starts at the first bit that makes the
    whole a number of bytes. -}
    cut name e vs rest end =
      let body p = let front = init (bitsOfValue p (VL vs)) in front <> rest (p + length front)
          p = head [q | q <- [0 .. 7], (q + length (body q)) `mod` 8 == 0]
          r = runOf (pack (replicate p False <> body p))
          start = listAt (toInteger p) e False []
       in stakeCase name Accept (stakeTx r (ending name end (walkSegments prover r 1 4000 start [listFrame e False 0 0])))

-- * The asset bits

assetCases :: [Case]
assetCases =
  [ one "CAssetOuterBit: a set bit starts a currency" [True] 0 [outer] (Constr 11 []) cFiller
  , one "CAssetOuterBit: a clear bit folds the currencies" [False] 0 [outer] (Constr 11 []) cConstFold
  , one "CAssetOuterBit: the first currency's clear bit" [False] 0 [outerFrame 0 none False 0] (Constr 11 []) cConstFold
  , one "CAssetOuterBit: a clear bit from bit 5 over an invalid Value" [False, False, False, False, False, False] 5 [outerFrame 300 (some (B (bs 28 0xff))) True 70_000] (Constr 11 []) cConstFold
  , one "CAssetOuterBit: past the bits is refused" [] 8 [outer] (Constr 11 []) cRefused
  , one "CAssetInnerBit: a set bit starts a token" [True] 0 [inner, outer] (Constr 12 []) cFiller
  , one "CAssetInnerBit: a clear bit folds the tokens" [False] 0 [inner, outer] (Constr 12 []) cConstFold
  , one "CAssetInnerBit: a clear bit over an invalid currency of many tokens" [True, False] 1 [innerFrame (bs 28 3) 40 (some (B (bs 32 0xee))) True, outer] (Constr 12 []) cConstFold
  , one "CAssetInnerBit: past the bits is refused" [] 8 [inner] (Constr 12 []) cRefused
  , waits "CAssetOuterBit: under a hidden frame the step waits" [False] [outer] (Constr 11 [])
  , waits "CAssetInnerBit: under a hidden frame the step waits" [False] [inner] (Constr 12 [])
  , waits "CListBit: a run under a hidden frame waits" (bitsOfValue 0 (VL [VUnit, VUnit])) [listFrame tUnit False 0 0] (Constr 10 [tUnit])
  , waits "CListBit: a nil bit under a hidden frame waits" [False] [listFrame tUnit False 0 0] (Constr 10 [tUnit])
  , -- The links claim the machine a tick that took any frame for its own would write.
    stakeCase "CAssetOuterBit: a clear bit over an inner frame is refused" Reject $
      let r = runOf (padded [False])
          read = at 1 [] (Constr 15 [Constr 0 [true, B (bs 28 2), emptyPairSummary], Constr 2 [some (B "tok"), false]])
       in stakeTx r [(Seg (at 0 [inner] (Constr 11 [])) [inner] emptyRoot 1, read)]
  , stakeCase "CListBit: a nil bit over an asset frame is refused" Reject $
      let r = runOf (padded [False])
          read = at 1 [] (Constr 15 [Constr 0 [false, false, emptyListSummary], Constr 0 [tUnit, some (B (bs 28 1)), false, I 5]])
       in stakeTx r [(Seg (at 0 [outer] (Constr 10 [tUnit])) [outer] emptyRoot 1, read)]
  , stakeCase "CListBit: a run over an asset frame is refused" Reject $
      let r = valueRun 0 (VL [VUnit]) in stakeTx r [(Seg (at 0 [outer] (Constr 10 [tUnit])) [outer] emptyRoot 1, at 0 [outer] (Constr 10 [tUnit]))]
  ]
  where
    outer = outerFrame 2 (some (B (bs 28 1))) False 5
    inner = innerFrame (bs 28 2) 1 (some (B "tok")) False
    one name bits cursor frames control end =
      let r = runOf (padded bits)
       in stakeCase name Accept (stakeTx r (ending name end [ticks 1 r (at cursor frames control) frames]))
    -- The frames stay hidden: the segment reveals none over their root.
    waits name bits frames control =
      let r = runOf (padded bits)
          seg = Seg (at 0 frames control) [] (stackRoot frames emptyRoot) 1
       in stakeCase name Accept (stakeTx r [(seg, fst (step prover r seg))])

-- | A machine at bit @cursor@ of the Flat bytes over the given frames.
at :: Integer -> [Data] -> Data -> Data
at cursor = machineAt cursor 12 0 0 False

-- * The withdrawal's own checks

{- | The stake-level guards on the list staker: the honest segment is a list
of Data, whose first element stops the scan at once and is a node of the
Data class; the tick that pops nothing is an outer asset bit over its
revealed frame; the machine of another class is a term.
-}
listSample :: Sample
listSample =
  Sample
    { sampleRun = dataRun
    , honest = ticks 1 dataRun (at 0 [] (Constr 10 [tData])) []
    , popless = let r = runOf (padded [True]) in (r, ticks 1 r (at 0 [outerFrame 1 none False 1] (Constr 11 [])) [outerFrame 1 none False 1])
    , otherClass = at 0 [] (Constr 2 [])
    }
  where
    dataRun = valueRun 0 (VL [VB (BS.pack [0x01])])

-- | Each tick's honest machine with another cursor.
wrongCases :: [Case]
wrongCases =
  [ wrong "CListBit: a run's machine one bit further" (valueRun 0 (VL (replicate 10 (VI 3)))) (listAt 0 tInt False []) [listFrame tInt False 0 0]
  , wrong "CListBit: a descent's machine one bit further" (valueRun 0 (VL [VI (2 ^ (200 :: Integer))])) (listAt 0 tInt False []) [listFrame tInt False 0 0]
  , wrong "CListBit: a nil bit's machine one bit further" (valueRun 0 (VL [])) (listAt 0 tInt False []) [listFrame tInt False 0 0]
  , wrong "CAssetOuterBit: the machine one bit further" (runOf (padded [True])) (at 0 [] (Constr 11 [])) []
  , wrong "CAssetInnerBit: the machine one bit further" (runOf (padded [False])) (at 0 [innerFrame "c" 1 none False] (Constr 12 [])) [innerFrame "c" 1 none False]
  , stakeCase "CListBit: a forged count in the revealed list frame" Reject $
      let r = valueRun 0 (VL [VUnit, VUnit])
          m = listAt 0 tUnit False []
          seg = Seg m [listFrame tUnit False 7 0] emptyRoot 1
       in stakeTx r [(seg, fst (step prover r (Seg m [listFrame tUnit False 0 0] emptyRoot 1)))]
  ]
  where
    wrong name r m frames =
      let (seg, m') = ticks 1 r m frames
       in stakeCase name Reject (stakeTx r [(seg, bump m')])
    bump = \case
      Constr 0 (I c : rest) -> Constr 0 (I (c + 1) : rest)
      d -> d

provenCases :: [Case]
provenCases =
  [ stakeCase
      "a list frame whose array flag is not a Bool"
      (ProvenRedundant "C4: every frame a staker pops in a Walk was pushed by a step, whose Bools are Constr 0 [] or Constr 1 []; the port carries the flag as given where Aiken reads and re-encodes it")
      (let r = valueRun 0 (VL []) in stakeTx r [ticks 1 r (at 0 [forged] (Constr 10 [tInt])) [forged]])
  , stakeCase
      "an inner asset frame whose invalid flag is not a Bool"
      (ProvenRedundant "C4: every frame a staker pops in a Walk was pushed by a step, whose Bools are Constr 0 [] or Constr 1 []; the port carries the flag as given where Aiken reads and re-encodes it")
      (let r = runOf (padded [False]) in stakeTx r [ticks 1 r (at 0 [forgedInner] (Constr 12 [])) [forgedInner]])
  , stakeCase
      "an outer asset frame whose invalid flag is not a Bool"
      (ProvenRedundant "C4: every frame a staker pops in a Walk was pushed by a step, whose Bools are Constr 0 [] or Constr 1 []; the port carries the flag as given where Aiken reads and re-encodes it")
      (let r = runOf (padded [False]) in stakeTx r [ticks 1 r (at 0 [forgedOuter] (Constr 11 [])) [forgedOuter]])
  , -- Aiken carries a frame's byte-string field as given too: no difference.
    stakeCase "an inner asset frame whose currency is not bytes" Accept $
      let r = runOf (padded [False]) in stakeTx r [ticks 1 r (at 0 [notBytes] (Constr 12 [])) [notBytes]]
  ]
  where
    forged = frame 10 [tInt, Constr 2 [], I 0, I 0]
    forgedInner = frame 15 [B "c", I 1, none, Constr 7 []]
    forgedOuter = frame 14 [I 1, none, Constr 7 [], I 1]
    notBytes = frame 15 [I 5, I 1, none, false]

withdrawCases :: [Case]
withdrawCases =
  longCases
    <> shapeCases
    <> stopCases
    <> valueCases
    <> truncatedCases
    <> assetCases
    <> guardCases prover listSample
    <> wrongCases
    <> provenCases
    <> transcribedCases
    <> goldenCases
    <> [Case "walk: the coordinator's walk of a list of integers, as the staker sees it" [] (snd (coordinatorWalk walkRun walkSegs)) Accept]

-- * The same Walk through the coordinator

walkRun :: Run
walkRun = valueRun 3 (VL [VI (i * 4_099 - 77) | i <- [0 .. 299]])

walkSegs :: [(Seg, Data)]
walkSegs = walkSegments prover walkRun 2 100 (listAt 3 tInt False []) [listFrame tInt False 0 0]

coordinatorCases :: [Case]
coordinatorCases =
  [ Case "walk: the list staker's walk of a list of integers" [List (B <$> stakerHashes)] (fst (coordinatorWalk walkRun walkSegs)) Accept
  ]

-- * Vectors of @script_decode_bulk_refusals_keep_their_offsets@ in @script-decode-v1.test.ak@

{- | Each list starts at bit 59, where @list_head@ leaves it, and is walked a
tick a segment until the class stops.
-}
transcribedCases :: [Case]
transcribedCases =
  [ exact "59 bits of head, 50 bools, then a cons bit with no bool after it" tBool (concat (replicate 50 [True, True]) <> [True]) cRefused
  , exact "59 bits of head and 101 unit elements: the list never ends" tUnit (replicate 101 True) cRefused
  , exact "44 integers, then a truncated integer" tInt (concat [True : word (2 * i) | i <- [1 .. 44]] <> [True] <> bitsOf 8 255) cNat
  , finished "a string of ff after three strings" tString (strings (ascii "\xff")) cFiller
  , finished "a string ending inside a character after three strings" tString (strings (ascii "a\xe2\x82")) cFiller
  , finished "30 byte strings, then a filler ending past the byte boundary" tBytes (VL (replicate 30 (VB (ascii "\xaa")) <> [VMisaligned])) cFiller
  ]
  where
    -- Bits whose end is the end of the Flat bytes: 59 + their length is a number of bytes.
    exact name e bits end = walkFrom name e (runOf (pack (replicate 59 False <> bits))) end
    finished name e v end = walkFrom name e (runOf (padded (replicate 59 False <> bitsOfValue 59 v))) end
    walkFrom name e r end = stakeCase name Accept (stakeTx r (ending name end (walkSegments prover r 1 4000 (listAt 59 e False []) [listFrame e False 0 0])))
    strings bad = VL [VB (ascii "a"), VB (ascii "\xc3\xa9"), VB "", VB bad, VB (ascii "b")]

-- * Golden rows of @script-decode-v1-golden.test.ak@

{- | Each row's Walks, a tick each, are replayed from the initial machine: the
term and bytes ticks by those classes' ports, the value tick that opens the
list (CValue of a list or array type, whose bulk decode stopped) by
'valueTick', and the list ticks by this staker's. Every Walk must write the
run whose hash the row holds; the replay stops at the first Walk of another
class. The list ticks are one withdrawal of the staker.
-}
goldenCases :: [Case]
goldenCases =
  [ stakeCase ("golden " <> g.label) Accept (stakeTx r (nonEmpty (replay g r)))
  | g <- G.goldenRows
  , let r = runOfScript g.language g.script
        nonEmpty segs = if null segs then error ("golden " <> g.label <> ": no list tick") else segs
  ]

replay :: G.Golden -> Run -> [(Seg, Data)]
replay g r = go initialMachine [] g.walks
  where
    go m frames = \case
      [] -> []
      (visible, expected) : rest ->
        let seg = Seg m (take visible frames) (stackRoot (drop visible frames) emptyRoot) g.fuel
            stepped stepr = let (m', after) = step stepr r seg in (m', after <> drop visible frames)
            checked (m', frames') k
              | mh (runDatum r m') == expected = k m' frames'
              | otherwise = error ("golden " <> g.label <> ": Walk " <> show (length g.walks - length rest) <> " writes another run")
            idx = controlIndex m
         in if idx `elem` [cListBit, 11, 12]
              then checked (stepped prover) $ \m' frames' -> (seg, m') : go m' frames' rest
              else
                if idx <= 7 || idx == 17
                  then checked (stepped termProver) $ \m' frames' -> go m' frames' rest
                  else
                    if idx == 13 || idx == 14
                      then checked (stepped bytesProver) $ \m' frames' -> go m' frames' rest
                      else case valueTick r m frames of
                        Just next -> checked next $ \m' frames' -> go m' frames' rest
                        Nothing -> []
    initialMachine = machineAt 0 0 0 0 False [] (Constr 0 [Constr 0 [I 0], I 0, I 0, I 0, I 1, false])

termProver, bytesProver :: Stepper
termProver = stepper ptermTick
bytesProver = stepper pbytesTick

{- | The value tick at a list or array constant whose bulk decode stops:
@tick_value@ with @piece@ and @descend@, for a path of lists alone. Its
path is the stop of this port's scan decoder of the list type, whose
metering is the once decoder's (@once_list@ and @scan_list@ charge alike).
The Walk's hash checks it.
-}
valueTick :: Run -> Data -> [Data] -> Maybe (Data, [Data])
valueTick r m frames = case (m, controlOf m) of
  (Constr 0 [I cursor, I version, I binders, I depth, open, _, _], Constr 8 [ty]) ->
    case pathOf r ty cursor of
      Just path -> do
        (at', frames', control) <- descendLists cursor frames ty path
        Just (machineAt at' version binders depth (open == true) frames' control, frames')
      Nothing -> Nothing
  _ -> Nothing
  where
    descendLists c fs ty path = case (ty, path) of
      (Constr t [e], Constr 0 [I count, I memory, I units, I at'] : rest)
        | t == 5 || t == 11 ->
            let held = listFrame e (t == 11) count memory : (if count > 0 then frame 20 [I c, I count, I units] : fs else fs)
             in if null rest then Just (at', held, Constr 10 [e]) else descendLists (at' + 1) held e rest
      _ -> Nothing

-- | The stop path of the port's scan decoder of a type at a bit, with a tick's units.
pathOf :: Run -> Data -> Integer -> Maybe [Data]
pathOf r ty origin =
  case evalScript' limit (applyArguments pathScript [B r.script, I r.flatStart, I r.flatLength, I (toInteger (BS.length r.script)), ty, I origin]) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ (PLC.Some (PLC.ValueOf PLC.DefaultUniData d))))), _, _) -> case d of
      Constr 1 [List path] -> Just path
      _ -> Nothing
    _ -> Nothing
  where
    limit = ExBudget (ExCPU 10_000_000_000) (ExMemory 10_000_000_000)

pathScript :: Script
pathScript = compiled $ plam $ \bytes flatStart flatLength byteLength ty origin ->
  penv (pasByteStr # bytes) (pasInt # flatStart) (pasInt # flatLength) (pasInt # byteLength) $ \env ->
    pcompile
      # env.window
      # env.flatBits
      # env.flatLength
      # (pshapeOf # ty)
      # (pasInt # origin)
      # (pasInt # origin)
      # (512 :: Term s PInteger)
      # plam (\_ _ _ -> pconstant (Constr 0 []) :: Term s PData)
      # plam (\path -> pconstrOf 1 [punsafeBuiltin PLC.ListData # path])
