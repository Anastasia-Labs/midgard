{- | "Midgard.Lib.DataWalk.Summary", "Midgard.Lib.DataWalk.Serialise" and
"Midgard.Lib.CekStagedBlob" against @midgard/data_summary_walk_v1@,
@midgard/data_serialise_walk_v1@ and @midgard/cek_staged_blob_v1@, through the
probes of @tests/fixtures/aiken-kernel-probes@.

Expected values come from "Kernels.DataWalk.Model": the summary of a value
(the model of @tests/Kernels/CekData.hs@, whose lengths are the
@serialiseData@ builtin's) and the states of a walk, derived from the value.
A value with a leaf of over 64 bytes is streamed by the windowed walk through
@Leaf@ frames the model does not hold: there the port's own steps are handed
to the Aiken probe one by one, and only the summary they end in is the
model's.

Every value is walked in one call, one step at a time from every state on the
way, and (the windowed walk) through windows of several sizes.
-}
module Kernels.DataWalk (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.Cbor.Batch (Family, probes)
import Kernels.DataWalk.Model
import Midgard.Lib.CekStagedBlob (pchunkRoot, pconcatBalanced)
import Midgard.Lib.Data (pat, pats, pconstrFields, pconstrOf)
import Midgard.Lib.DataWalk.Serialise (emptyFrontier, pappendChunk, pappendChunks, pbytesLeaf, pfrontierRoot, prun)
import Midgard.Lib.DataWalk.Summary (emptyStackRoot, pcborHeadAt, pchain, presume, rootFrame)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Midgard.Lib.ScriptDecode.Summary (phashBlobBranch)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude
import Plutarch.Script (Script (Script))
import PlutusCore qualified as PLC
import PlutusCore.Evaluation.Machine.ExBudget (ExBudget (ExBudget))
import PlutusCore.Evaluation.Machine.ExMemory (ExCPU (ExCPU), ExMemory (ExMemory))
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))
import UntypedPlutusCore qualified as UPLC

-- Ports as the probes see them --------------------------------------------------

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n a = pasByteStr # pat n a

num :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
num n a = pasInt # pat n a

arg :: Integer -> Term s (PBuiltinList PData) -> Term s PData
arg = pat

items :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
items n a = pasList # pat n a

listOf :: Term s (PBuiltinList PData) -> Term s PData
listOf = pforgetData . pdata

-- | @head@: @Some((major, argument, next))@ or @None@.
headPort :: Term s (PBuiltinList PData :--> PData)
headPort = plam $ \a ->
  pcborHeadAt (str 0 a) (num 1 a) (num 2 a) (pconstant (Constr 1 [])) $ \major value next ->
    pconstrOf 0 [listOf (pconsBuiltin # pI major # (pconsBuiltin # pI value # (pconsBuiltin # pI next # pcon PNil)))]

chainPort :: Term s (PBuiltinList PData :--> PData)
chainPort = plam $ \a -> pB (pchain # items 0 a # str 1 a)

-- | @resume@ with what each result gives: the whole @Outcome@, or a number that reads only the offset.
resumeWith ::
  (Term s PInteger -> Term s PData -> Term s PByteString -> Term s PData) ->
  (Term s PData -> Term s PData) ->
  Term s PData ->
  Term s (PBuiltinList PData :--> PData)
resumeWith walking summarised unreadable = plam $ \a ->
  pats [0, 1, 2] (pconstrFields (arg 0 a)) $ \case
    [offset, frame, root] ->
      presume (str 1 a) (num 2 a) (pasInt # offset) frame (pasByteStr # root) (items 3 a) (str 4 a) (num 5 a) walking summarised unreadable
    _ -> perror

resumePort, resumeOffsetPort :: Term s (PBuiltinList PData :--> PData)
resumePort = resumeWith (\at frame root -> pconstrOf 0 [pconstrOf 0 [pI at, frame, pB root]]) (\s -> pconstrOf 1 [s]) (pconstant unreadableD)
resumeOffsetPort = resumeWith (\at _ _ -> pI at) (\_ -> pconstant (I (-1))) (pconstant (I (-2)))

runWith ::
  (Term s PInteger -> Term s PData -> Term s (PBuiltinList PData) -> Term s PData) ->
  (Term s PData -> Term s PData) ->
  Term s PData ->
  Term s (PBuiltinList PData :--> PData)
runWith advanced finished refused = plam $ \a ->
  prun (str 0 a) (num 1 a) (arg 2 a) (items 3 a) (num 4 a) (num 5 a) advanced finished refused

runPort, runOffsetPort :: Term s (PBuiltinList PData :--> PData)
runPort = runWith (\at frame stack -> pconstrOf 0 [pI at, frame, listOf stack]) (\s -> pconstrOf 1 [s]) (pconstant refusedD)
runOffsetPort = runWith (\at _ _ -> pI at) (\_ -> pconstant (I (-1))) (pconstant (I (-2)))

-- Running a script here ----------------------------------------------------------

evaluate :: Script -> [Data] -> Maybe (PLC.Some (PLC.ValueOf PLC.DefaultUni))
evaluate script arguments =
  case evalScript' (ExBudget (ExCPU 1_000_000_000_000) (ExMemory 1_000_000_000_000)) (applyArguments script arguments) of
    (Right (Script (UPLC.Program _ _ (UPLC.Constant _ value))), _, _) -> Just value
    _ -> Nothing

-- | A port alone on its arguments: its result, or nothing when it fails.
alone :: (forall s. Term s (PBuiltinList PData :--> PData)) -> [Data] -> Maybe Data
alone port = \arguments -> case evaluate script [List arguments] of
  Just (PLC.Some (PLC.ValueOf PLC.DefaultUniData value)) -> Just value
  _ -> Nothing
  where
    script = compiled (plam $ \a -> port # (pasList # a))

runAlone :: [Data] -> Maybe Data
runAlone = alone runPort

-- Cases -------------------------------------------------------------------------

returns :: String -> [Data] -> Data -> ProbeCase
returns label arguments = ProbeCase label arguments . Returns

fails :: String -> [Data] -> ProbeCase
fails label arguments = ProbeCase label arguments Fails

agrees :: String -> [Data] -> ProbeCase
agrees label arguments = ProbeCase label arguments Succeeds

costed :: ProbeCase -> ProbeCase
costed c = c {name = "cost: " <> c.name}

-- | The first case of a family also gives a cost row.
costFirst :: [ProbeCase] -> [ProbeCase]
costFirst = \case
  c : rest -> costed c : rest
  [] -> []

hA, short :: ByteString
hA = BS.replicate 32 0xaa
short = BS.replicate 31 0xaa

steps :: Data -> Int
steps d = length (trace 0 d) - 1

everything :: Integer
everything = 1_000_000

-- | The values the walks read: the shapes, labelled, and the sweep.
readable, swept :: [(String, Data)]
readable = labelled shapes
swept = [("sweep value " <> show k, d) | (k, d) <- zip [0 :: Int ..] sweep]

-- | Values a context holds, for the cost rows.
costValues :: [(String, Data)]
costValues =
  [ ("a record of 3 fields", Constr 0 [I 1, B (block 28), List []])
  , ("a list of 30 integers", List (replicate 30 (I 0)))
  , ("a map of 24 entries", Map [(I k, B (block (fromInteger k))) | k <- [1 .. 24]])
  , ("bytes of 4096", B (block 4096))
  , ("a negative integer of 2000 bits", I (-(2 ^ (2000 :: Int))))
  ]

{- | Bytes @serialiseData@ does not write (the vectors of the two Aiken unit
tests, and a few more).
-}
malformed :: [(String, ByteString)]
malformed =
  [ (name, hex h)
  | (name, h) <-
      [ ("9f ff", "9fff")
      , ("a constructor over 9f ff", "d8799fff")
      , ("a large constructor over 9f ff", "d8668218c89fff")
      , ("a one-byte magnitude", "c24105")
      , ("an empty magnitude", "c240")
      , ("an eight-byte magnitude", "c248ffffffffffffffff")
      , ("a magnitude with a leading zero", "c2490000000000000000ff")
      , ("an indefinite string of one byte", "5f416aff")
      , ("an indefinite string of no chunk", "5fff")
      , ("tag 102 over index 5", "d866820580")
      , ("tag 102 over a non-minimal index", "d866821900c880")
      , ("tag 102 over a bignum index", "d86682c24901000000000000000080")
      , ("tag 102 over a negative index", "d866822080")
      , ("tag 102 over a short bignum index", "d86682c2410180")
      , ("tag 102 over three items", "d8668318c88080")
      , ("a bignum tag behind a long tag head", "d80249010000000000000000")
      , ("a definite list of one", "8100")
      , ("a constructor over a definite list", "d8798100")
      , ("an indefinite map", "bfff")
      , ("1800", "1800")
      , ("1817", "1817")
      , ("190017", "190017")
      , ("3817", "3817")
      , ("a 23-byte string under 58", "58170102030405060708090a0b0c0d0e0f1011121314151617")
      , ("a list head of two bytes", "98020000")
      , ("a map head of three bytes", "b900010000")
      , ("tag 122 under d9", "d9007a80")
      , ("a text string", "60")
      , ("null", "f6")
      , ("tag 120", "d87880")
      , ("tag 128", "d8808080")
      , ("tag 1279", "d904ff80")
      , ("tag 1401", "d9057980")
      , ("tag 0", "c0")
      , ("two items", "0000")
      , ("an open list", "9f00")
      , ("a tag alone", "d87a")
      , ("a short argument", "1b00000001")
      , ("a map of one with a key only", "a100")
      , ("a map of two with one entry", "a20000")
      , ("no bytes", "")
      , ("a break alone", "ff")
      , ("an indefinite unsigned integer", "1f")
      , ("an indefinite negative integer", "3f")
      , ("tag 102 over index 127", "d86682187f80")
      ]
  ]
    <> [ ("a definite string of 65", hex "5841" <> block 65)
       , ("a definite string of 256", hex "590100" <> block 256)
       , ("one full chunk only", hex "5f" <> chunk 64 <> hex "ff")
       , ("a short chunk before the last", hex "5f" <> chunk 1 <> chunk 64 <> hex "ff")
       , ("a short chunk between full ones", hex "5f" <> chunk 64 <> chunk 63 <> chunk 64 <> hex "ff")
       , ("an empty last chunk", hex "5f" <> chunk 64 <> hex "40ff")
       , ("a missing break", hex "5f" <> chunk 64 <> chunk 1)
       , ("a nested indefinite chunk", hex "5f5f" <> chunk 64 <> hex "ffff")
       , ("a text chunk", hex "5f" <> chunk 64 <> hex "6161ff")
       , ("a full chunk under 59", hex "5f590040" <> block 64 <> chunk 1 <> hex "ff")
       , ("an indefinite magnitude of 64", hex "c25f" <> chunk 64 <> hex "ff")
       , ("a last chunk of 65", hex "5f" <> chunk 64 <> hex "5841" <> block 65 <> hex "ff")
       , ("a definite magnitude of 65", hex "c25841" <> magnitude 65)
       , ("an indefinite magnitude with a leading zero", hex "c25f5840" <> hex "00" <> block 63 <> chunk 1 <> hex "ff")
       , ("a magnitude with a short chunk first", hex "c35f4101" <> chunk 64 <> hex "ff")
       , ("constructor 2^64", serialise (Constr (u64 + 1) []))
       , ("constructor 2^512", serialise (Constr (2 ^ (512 :: Int)) []))
       ]
  where
    chunk n = serialise (B (block n))
    magnitude n = hex "01" <> block (n - 1)

-- | Every proper prefix of a value's bytes (sampled past 300 bytes), and the bytes with one more.
damaged :: [(String, ByteString)]
damaged =
  concat
    [ [(label <> ", cut at " <> show k, BS.take k bytes) | k <- cuts (BS.length bytes)] <> [(label <> ", one byte more", bytes <> "\x00")]
    | (label, d) <- readable
    , let bytes = serialise d
    ]
  where
    cuts n = if n <= 300 then [0 .. n - 1] else [0, 1, 2, 3, 64, 65, 66, 67, 68, 133, 134, n - 67, n - 3, n - 2, n - 1]

-- The summary walk ---------------------------------------------------------------

resumeArgs :: Data -> ByteString -> Integer -> [Data] -> ByteString -> Integer -> [Data]
resumeArgs walk bytes end restore base count = [walk, B bytes, I end, List restore, B base, I count]

-- | A resume from a state with its whole stack restored above an empty base.
fromState :: State -> ByteString -> Integer -> Integer -> [Data]
fromState state bytes end count = case state of
  Advanced at frame stack -> resumeArgs (walkD at frame (chainOf (entryD <$> stack) "")) bytes end (entryD <$> stack) "" count
  Finished _ -> error "a finished walk is not resumed"

summarised :: Data -> Data
summarised d = Constr 1 [summD (summary d)]

summaryFamilies :: [Family]
summaryFamilies =
  [
    ( "cost rows: a value in one call"
    , [costed (returns label (fromState (Advanced 0 Root []) (serialise d) (len (serialise d)) everything) (summarised d)) | (label, d) <- costValues]
    )
  ,
    ( "every shape in one call, with exactly enough steps"
    , [returns label (fromState (Advanced 0 Root []) (serialise d) (len (serialise d)) (toInteger (steps d))) (summarised d) | (label, d) <- readable]
    )
  ,
    ( "budgets of 0, 1, one too few, one too many and no bound"
    , concat
        [ [ returns (label <> ", " <> show count <> " steps") (fromState (Advanced 0 Root []) bytes (len bytes) count) (outcomeD (states !! min n (fromInteger (count `mod` 1_000_000_007))))
          | count <- [0, 1, toInteger n - 1, toInteger n + 1, -1]
          ]
        | (label, d) <- readable
        , let bytes = serialise d; states = trace 0 d; n = steps d
        ]
    )
  ,
    ( "every state of every shape, resumed for one step and to the end"
    , concat
        [ [ returns (label <> ", step " <> show k) (fromState state bytes (len bytes) 1) (outcomeD (states !! (k + 1)))
          , returns (label <> ", from step " <> show k <> " on") (fromState state bytes (len bytes) (toInteger (n - k))) (summarised d)
          ]
        | (label, d) <- readable
        , let bytes = serialise d; states = trace 0 d; n = steps d
        , (k, state) <- zip [0 .. n - 1] states
        ]
    )
  ,
    ( "a span inside other bytes"
    , concat
        [ [ returns (label <> ", whole") (fromState (Advanced 7 Root []) bytes end everything) (summarised d)
          , returns (label <> ", two steps") (fromState (Advanced 7 Root []) bytes end 2) (outcomeD (trace 7 d !! min 2 (steps d)))
          , returns (label <> ", an end one short") (fromState (Advanced 7 Root []) bytes (end - 1) everything) unreadableD
          , returns (label <> ", an end one over") (fromState (Advanced 7 Root []) bytes (end + 1) everything) unreadableD
          ]
        | (label, d) <- readable
        , let bytes = "\x9f\x01\x02\x03\x04\x05\xff" <> serialise d <> "\xff\x00\x9f"; end = 7 + len (serialise d)
        ]
    )
  ,
    ( "the sweep: in one call, and one step at a time"
    , concat
        [ returns (label <> ", whole") (fromState (Advanced 0 Root []) bytes (len bytes) everything) (summarised d)
          : [returns (label <> ", step " <> show k) (fromState state bytes (len bytes) 1) (outcomeD (states !! (k + 1))) | (k, state) <- zip [0 .. n - 1] states]
        | (label, d) <- swept
        , let bytes = serialise d; states = trace 0 d; n = steps d
        ]
    )
  ,
    ( "bytes serialiseData does not write are unreadable"
    , [returns label (fromState (Advanced 0 Root []) bytes (len bytes) everything) unreadableD | (label, bytes) <- malformed <> damaged]
    )
  ,
    ( "a short last chunk under a 58 head is unreadable"
    , let content = block 69
          tailOf = serialise (B (BS.take 64 content)) <> hex "5805" <> BS.drop 64 content <> hex "ff"
       in [ returns label (fromState (Advanced 0 Root []) bytes (len bytes) everything) unreadableD
          | (label, bytes) <- [("a byte string", hex "5f" <> tailOf), ("a magnitude", hex "c25f" <> tailOf)]
          ]
    )
  ,
    ( "the restored entries"
    , let d = List [I 1, I 2]
          bytes = serialise d
          end = len bytes
          (at, frame, stack) = case trace 0 d !! 4 of
            Advanced o f st -> (o, f, st)
            Finished _ -> error "a list of two is folded after four steps"
          entries = entryD <$> stack
          under n = chainOf (drop n entries) ""
          walk = walkD at frame (chainOf entries "")
       in [ returns "the top entry above the chain of the rest, one step" (resumeArgs walk bytes end (take 1 entries) (under 1) 1) (Constr 0 [walkD at (Folding ListItems (commit [I 2])) (under 1)])
          , fails "the top entry, two steps: the stack runs out" (resumeArgs walk bytes end (take 1 entries) (under 1) 2)
          , returns "two entries, two steps" (resumeArgs walk bytes end (take 2 entries) (under 2) 2) (Constr 0 [walkD at (Folding ListItems (commit [I 1, I 2])) (under 2)])
          , fails "two entries, three steps" (resumeArgs walk bytes end (take 2 entries) (under 2) 3)
          , returns "all three, three steps" (resumeArgs walk bytes end entries "" 3) (summarised d)
          , returns "no entry and no step" (resumeArgs walk bytes end [] (under 0) 0) (Constr 0 [walkD at frame (under 0)])
          , fails "no entry, one step" (resumeArgs walk bytes end [] (under 0) 1)
          , fails "entries in another order" (resumeArgs walk bytes end (reverse entries) "" 0)
          , fails "another base" (resumeArgs walk bytes end (take 1 entries) hA 0)
          , fails "one entry missing" (resumeArgs walk bytes end (take 2 entries) "" 0)
          ]
    )
  , ("what fails", summaryFailures)
  ,
    ( "frames a walk does not write, where the Aiken walk answers within range"
    , let one = summary (I 1)
          root = chainOf
          from at frame stack = resumeArgs (walkD at frame (root (entryD <$> stack) "")) "\x00" 1 (entryD <$> stack) ""
          walking at frame stack = Constr 0 [walkD at frame (root (entryD <$> stack) "")]
       in [ returns "a parent under no folded item is unreadable" (from 1 (Folding ListItems noSeq) [Parent Root] 1) unreadableD
          , returns "the same with a frame that holds no items: refused before it is summarised" (from 1 (Folding Root noSeq) [Parent Root] 1) unreadableD
          , returns "an item folds into a frame that holds none" (from 1 (Folding Root (commit [I 2])) [Item one, Parent Root] 1) (walking 1 (Folding Root (commit [I 1, I 2])) [Parent Root])
          , returns "a list completes into a folding parent" (from 1 (Folding ListItems (commit [I 2])) [Parent (Folding ListItems noSeq)] 1) (walking 1 (Folding ListItems noSeq) [Item (summary (List [I 2]))])
          , returns "a map frame with nothing remaining counts down" (from 0 (MapEntries 0) [] 1) (walking 1 (MapEntries (-1)) [Item (summary (I 0))])
          , returns "a map frame with one remaining folds" (from 0 (MapEntries 1) [] 1) (walking 1 (Folding (MapEntries 0) noPairs) [Item (summary (I 0))])
          , returns "the root ignores the stack" (from 0 Root [Item one, Parent ListItems] 1) (summarised (I 0))
          , returns "a break closes a large constructor" (resumeArgs (walkD 0 (LargeConstrFields hA 2 5) "") "\xff" 1 [] "" 1) (walking 1 (Folding (LargeConstrFields hA 2 5) noSeq) [])
          , returns "a break under a map frame is unreadable" (resumeArgs (walkD 0 (MapEntries 2) "") "\xff" 1 [] "" 1) unreadableD
          , returns "a break at the root is unreadable" (resumeArgs (walkD 0 Root "") "\xff" 1 [] "" 1) unreadableD
          ]
    )
  ,
    ( "a map's entries must fit the bytes left, one byte each"
    , [ returns "a map of two over two bytes, one step" (fromState (Advanced 0 Root []) (hex "a20000") 3 1) unreadableD
      , returns "a map of one over two bytes, one step" (fromState (Advanced 0 Root []) (hex "a10001") 3 1) (outcomeD (Advanced 1 (MapEntries 2) [Parent Root]))
      , returns "a map of 2^32 over two bytes, one step" (fromState (Advanced 0 Root []) (hex "bb00000001000000000001") 11 1) unreadableD
      ]
    )
  ]

-- | Where @resume@ fails, in both builds, whatever of its result is read.
summaryFailures :: [ProbeCase]
summaryFailures =
  [ fails "a fold over an empty stack" (from 1 (Folding ListItems noSeq) [] 1)
  , fails "a map's fold over a value alone" (from 1 (Folding (MapEntries 0) noPairs) [Item one] 1)
  , fails "a map's fold over a value and a parent" (from 1 (Folding (MapEntries 0) noPairs) [Item one, Parent Root] 1)
  , fails "a closed root, where the value ends" (from 1 (Folding Root (commit [I 2])) [Parent Root] 1)
  , -- The summary is computed before the parent refuses it.
    fails "a closed root, where the value does not end" (from 0 (Folding Root (commit [I 2])) [Parent Root] 1)
  , fails "a closed fold" (from 1 (Folding (Folding ListItems noSeq) (commit [I 2])) [Parent ListItems] 1)
  , fails "an end past the bytes" (resumeArgs (walkD 1 Root "") "\x00" 2 [] "" 1)
  , fails "a negative offset" (resumeArgs (walkD (-1) Root "") "\x00" 1 [] "" 1)
  , fails "a byte string of 16,385 bytes" (whole (serialise (B (block 16385))))
  , fails "an integer whose CBOR is 16,385 bytes" (whole (serialise overLong))
  ]
    <> [returns "a byte string of 16,384 bytes" (whole (serialise (B (block 16384)))) (summarised (B (block 16384)))]
    <> [returns "an integer whose CBOR is 16,384 bytes" (whole (serialise longest)) (summarised longest)]
  where
    one = summary (I 1)
    from at frame stack = resumeArgs (walkD at frame (chainOf (entryD <$> stack) "")) "\x00" 1 (entryD <$> stack) ""
    whole bytes = fromState (Advanced 0 Root []) bytes (len bytes) everything

{- | The integers whose CBOR is 16,384 bytes, the most @bounded_blob_root_v1@
takes, and one byte more: the tag, @5f@, 248 chunks of 66 bytes, a last chunk
of 12 or 13 bytes under one head byte, and the break.
-}
longest, overLong :: Data
longest = I (2 ^ (8 * (248 * 64 + 12) - 1 :: Int))
overLong = I (2 ^ (8 * (248 * 64 + 13) - 1 :: Int))

-- The windowed walk ---------------------------------------------------------------

runArgs :: ByteString -> Integer -> Data -> [Data] -> Integer -> [Data]
runArgs window at frame stack count = [B window, I at, frame, List stack, I (len window), I count]

fromRoot :: ByteString -> Integer -> [Data]
fromRoot bytes = runArgs bytes 0 (frameD Root) []

runState :: ByteString -> State -> Integer -> [Data]
runState bytes state count = case state of
  Advanced at frame stack -> runArgs bytes at (frameD frame) (entryD <$> stack) count
  Finished _ -> error "a finished walk is not run"

finished :: Data -> Data
finished d = progressD (Finished (summary d))

-- | One step of the port over a window.
data Stepped = Moved (Integer, Data, [Data]) | Ended Data | Stuck

stepAlone :: ByteString -> (Integer, Data, [Data]) -> Stepped
stepAlone window (at, frame, stack) = case runAlone (runArgs window at frame stack 1) of
  Just (Constr 0 [I next, frame', List stack']) -> Moved (next, frame', stack')
  Just end@(Constr 1 _) -> Ended end
  Just (Constr 2 []) -> Stuck
  other -> error ("the port's step gives " <> show other)

-- | Steps of the port over a window until one is refused or the walk ends: how many, and where they end.
greedy :: ByteString -> (Integer, Data, [Data]) -> (Integer, Either (Integer, Data, [Data]) Data)
greedy window = go 0
  where
    go k state = case stepAlone window state of
      Moved next -> go (k + 1) next
      Ended end -> (k + 1, Right end)
      Stuck -> (k, Left state)

{- | The steps of the port over a value's whole bytes, one at a time: each
step's arguments, checked against the Aiken step, and the last one's result
held to the model.
-}
singles :: String -> Data -> [ProbeCase]
singles label d = go (0 :: Int) (0, frameD Root, [])
  where
    bytes = serialise d
    go k state@(at, frame, stack) =
      let arguments = runArgs bytes at frame stack 1
       in case stepAlone bytes state of
            Moved next -> agrees (label <> ", step " <> show k) arguments : go (k + 1) next
            _ -> [returns (label <> ", the last step") arguments (finished d)]

{- | The hops of a walk that reads a value through windows of @fresh@ more
bytes each, as the serialise loop does: a hop runs every step its window
holds, the next window starts where it stopped. Each hop agrees with the
Aiken run, the step after it is refused in its window, and the last hop gives
the model's summary.
-}
hops :: String -> Int -> Data -> [ProbeCase]
hops label fresh d = go (0 :: Int) 0 (min fresh total) (frameD Root, [])
  where
    bytes = serialise d
    total = BS.length bytes
    go n from to (frame, stack) =
      let window = BS.take (to - from) (BS.drop from bytes)
          name = label <> ", windows of " <> show fresh <> ", hop " <> show n
       in case greedy window (0, frame, stack) of
            (k, Left (at, frame', stack'))
              | to == total -> [returns (name <> ", the last") (runArgs window 0 frame stack everything) (finished d)]
              | k == 0 -> go n from (min total (to + fresh)) (frame, stack)
              | otherwise ->
                  agrees name (runArgs window 0 frame stack k)
                    : returns (name <> ", one step more is refused") (runArgs window 0 frame stack (k + 1)) refusedD
                    : go (n + 1) (from + fromInteger at) (min total (max to (from + fromInteger at) + fresh)) (frame', stack')
            (_, Right _) -> [returns (name <> ", the last") (runArgs window 0 frame stack everything) (finished d)]

-- | Values whose leaves the windowed walk streams, past what the summary walk reads.
streamed :: [(String, Data)]
streamed =
  labelled
    ( [B (block n) | n <- [20000, 4095 * 4 + 1, 4095 * 8]]
        <> [I (2 ^ (8 * 4100 :: Int)), I (-(2 ^ (8 * 8190 :: Int))), I (-(2 ^ (8 * 4096 :: Int)) + 5)]
        <> [List [B (block 5000), I (2 ^ (600 :: Int)), Map [(B (block 65), I (-(2 ^ (520 :: Int))))]]]
    )

serialiseFamilies :: [Family]
serialiseFamilies =
  [
    ( "cost rows: a value in one call"
    , [costed (returns label (fromRoot (serialise d) everything) (finished d)) | (label, d) <- costValues]
    )
  ,
    ( "every shape in one call"
    , [returns label (fromRoot (serialise d) everything) (finished d) | (label, d) <- readable <> streamed]
    )
  ,
    ( "every state of every shape without a streamed leaf, for one step"
    , concat
        [ [returns (label <> ", step " <> show k) (runState bytes state 1) (progressD (states !! (k + 1))) | (k, state) <- zip [0 .. n - 1] states]
        | (label, d) <- readable
        , not (hasLongLeaf d)
        , let bytes = serialise d; states = trace 0 d; n = steps d
        ]
    )
  ,
    ( "budgets of 0, 1, one too few and exactly enough"
    , concat
        [ [ returns (label <> ", " <> show count <> " steps") (fromRoot bytes count) (progressD (states !! fromInteger count))
          | count <- [0, 1, toInteger n - 1, toInteger n]
          ]
        | (label, d) <- readable
        , not (hasLongLeaf d)
        , let bytes = serialise d; states = trace 0 d; n = steps d
        ]
    )
  ,
    ( "every step of every shape with a streamed leaf"
    , concat [singles label d | (label, d) <- readable <> streamed, hasLongLeaf d]
    )
  ,
    ( "every shape through windows"
    , concat
        [ hops label fresh d
        | (label, d) <- readable <> streamed
        , let size = BS.length (serialise d)
        , fresh <- (if size <= 300 then [1, 2, 3] else []) <> [7, 100] <> (if size > 4095 then [4095, 5000] else [])
        ]
    )
  ,
    ( "the sweep: in one call, one step at a time, and through windows"
    , concat
        [ returns (label <> ", whole") (fromRoot (serialise d) everything) (finished d)
          : (if hasLongLeaf d then singles label d else [returns (label <> ", step " <> show k) (runState (serialise d) state 1) (progressD (trace 0 d !! (k + 1))) | (k, state) <- zip [0 .. steps d - 1] (trace 0 d)])
            <> hops label 64 d
        | (label, d) <- swept
        ]
    )
  ,
    ( "bytes serialiseData does not write are refused"
    , [returns label (fromRoot bytes everything) refusedD | (label, bytes) <- malformed <> damaged]
    )
  ,
    ( "a short chunk under a 58 head is read, and counted"
    , let content = block 69
          bytes = hex "5f" <> serialise (B (block 64)) <> hex "5805" <> BS.drop 64 content <> hex "ff"
          bignum = hex "c25f" <> serialise (B (BS.take 64 content)) <> hex "5805" <> BS.drop 64 content <> hex "ff"
       in [ returns "69 bytes, the last 5 under 58 05" (fromRoot bytes everything) (progressD (Finished (bytesSummary (blobRoot content) 69 (len bytes))))
          , returns "a magnitude of 69 bytes, the last 5 under 58 05" (fromRoot bignum everything) (progressD (Finished (integerSummary (blobRoot bignum) (len bignum) 13)))
          ]
    )
  ,
    ( "a map's entries are not held to the window"
    , [ returns "a map of two over two bytes, one step" (fromRoot (hex "a20000") 1) (progressD (Advanced 1 (MapEntries 4) [Parent Root]))
      , returns "a map of 2^32 over two bytes, one step" (fromRoot (hex "bb00000001000000000001") 1) (progressD (Advanced 9 (MapEntries (2 * (u32 + 1))) [Parent Root]))
      ]
    )
  , ("leaf frames", leafCases)
  , ("what fails", serialiseFailures)
  ]

-- | A @Leaf@ frame: parent, tag, leaf, pending, length, CBOR length, all ff.
leafD :: Data -> Integer -> Data -> ByteString -> Integer -> Integer -> Bool -> Data
leafD parent tag leaf pending size cbor ones = Constr 6 [parent, I tag, leaf, B pending, I size, I cbor, Constr (if ones then 1 else 0) []]

-- | A frontier whose length is not that of its full chunks.
uneven :: Data
uneven = Constr 0 [I 1, I 5, List [Constr 0 [I 0, B hA, I 5]]]

leafCases :: [ProbeCase]
leafCases =
  [ returns "a leaf step at the window's end is refused" (runArgs "" 0 (leafD root 0 (frontierD []) "" 0 1 True) [] 1) refusedD
  , returns "a leaf step before half a chunk is refused" (runArgs (BS.take 40 full) 0 (leafD root 0 (frontierD []) "" 0 1 True) [] 1) refusedD
  , returns "a leaf step before a short chunk without its break is refused" (runArgs (hex "4101") 0 (leafD root 0 (frontierD []) (block 70) 70 73 False) [] 1) refusedD
  , returns "a leaf step before the second byte of a head is refused" (runArgs (hex "58") 0 (leafD root 0 (frontierD []) (block 70) 70 73 False) [] 1) refusedD
  , agrees "a leaf step takes a full chunk the window holds" (runArgs (full <> BS.take 40 full) 0 (leafD root 0 (frontierD []) "" 0 1 True) [] 1)
  , returns
      "a leaf ends over its pending bytes"
      (runArgs (hex "4146ff") 0 (leafD root 0 (frontierD []) (block 70) 70 73 False) [] 1)
      (progressD (Finished (bytesSummary (blobRoot (block 70 <> "F")) 71 76)))
  , returns "a leaf that ends with 64 bytes is refused" (runArgs (hex "4146ff") 0 (leafD root 0 (frontierD []) (block 63) 63 66 False) [] 1) refusedD
  , returns "a magnitude that starts with a zero byte is refused" (runArgs (hex "5840" <> BS.replicate 64 0 <> hex "4101ff") 0 (leafD root 2 (frontierD []) (hex "c25f") 0 2 False) [] 1) refusedD
  , returns "a magnitude of a break alone is refused" (runArgs (hex "ff") 0 (leafD root 2 (frontierD []) (hex "c25f") 0 2 False) [] 1) refusedD
  , returns "an empty chunk is refused" (runArgs (hex "40ff") 0 (leafD root 0 (frontierD []) (block 70) 70 73 False) [] 1) refusedD
  , returns "a chunk of 65 is refused" (runArgs (hex "5841" <> block 65 <> hex "ff") 0 (leafD root 0 (frontierD []) (block 70) 70 73 False) [] 1) refusedD
  , returns "a short chunk without a break after it is refused" (runArgs (hex "410100") 0 (leafD root 0 (frontierD []) (block 70) 70 73 False) [] 1) refusedD
  ]
  where
    root = frameD Root
    full = serialise (B (block 64))

-- | Where @run@ fails, in both builds, whatever of its result is read.
serialiseFailures :: [ProbeCase]
serialiseFailures =
  [ fails "a fold over an empty stack" (runArgs "\x00" 1 (frameD (Folding ListItems noSeq)) [] 1)
  , fails "a map's fold over a value alone" (runArgs "\x00" 1 (frameD (Folding (MapEntries 0) noPairs)) [entryD (Item (summary (I 1)))] 1)
  , fails "a closed root, where the value does not end" (runArgs "\x00" 0 (frameD (Folding Root (commit [I 2]))) [entryD (Parent Root)] 1)
  , fails "a closed leaf" (runArgs "\x00" 1 (Constr 5 [leafD root 0 (frontierD []) "" 0 1 True, seqD (commit [I 2])]) [entryD (Parent Root)] 1)
  , fails "a leaf over an uneven frontier takes a chunk" (runArgs (full <> full) 0 (leafD root 0 uneven (block 4095) 4100 4200 False) [] 1)
  , -- The leaf is flushed before the magnitude's first byte refuses it.
    fails "a magnitude with a leading zero over an uneven frontier" (runArgs (hex "5840" <> BS.replicate 64 0 <> full) 0 (leafD root 2 uneven (block 4095) 0 4095 False) [] 1)
  , -- And before a leaf of at most 64 bytes is refused.
    fails "a leaf that ends with 11 bytes over an uneven frontier" (runArgs (hex "4101ff") 0 (leafD root 0 uneven (block 4095) 10 4200 False) [] 1)
  , fails "a leaf that ends over a frontier of no chunk" (runArgs (hex "ff") 0 (leafD root 0 (frontierD []) "" 100 104 False) [] 1)
  , fails "an end past the window" (runArgs' "\x00" 1 2)
  , fails "a negative offset" (runArgs' "\x00" (-1) 1)
  ]
  where
    root = frameD Root
    full = serialise (B (block 64))
    runArgs' window at end = [B window, I at, root, List [], I end, I 1]

-- Frontiers, leaves and blobs ---------------------------------------------------

frontierLengths :: [Int]
frontierLengths = [1, 4094, 4095, 4096, 8190, 8191, 12285, 16380, 16381, 20475, 28665, 32760, 40000]

appendChunkCases :: [ProbeCase]
appendChunkCases =
  [ returns (show (length before) <> " full chunks and one of " <> show size) [frontierD before, B (block size)] (frontierD (before <> [block size]))
  | count <- [0, 1, 2, 3, 4, 7, 8]
  , size <- [1, 4094, 4095]
  , let before = replicate count (block 4095)
  ]
    <> [ fails "an empty chunk" [frontierD [], B ""]
       , fails "a chunk of 4,096 bytes" [frontierD [], B (block 4096)]
       , fails "a chunk after a short one" [frontierD [block 100], B (block 4095)]
       , fails "a chunk onto a length that is not its count of full chunks" [uneven, B (block 10)]
       ]

appendChunksCases :: [ProbeCase]
appendChunksCases =
  [returns (show n <> " bytes") [frontierD [], List (B <$> chunksOf (block n))] (frontierD (chunksOf (block n))) | n <- frontierLengths]
    <> [ returns "no chunks" [frontierD [block 4095], List []] (frontierD [block 4095])
       , returns "two more chunks" [frontierD [block 4095], List [B (block 4095), B (block 7)]] (frontierD [block 4095, block 4095, block 7])
       , fails "a chunk after a short one" [frontierD [], List [B (block 100), B (block 4095)]]
       , fails "an empty chunk" [frontierD [], List [B ""]]
       ]

frontierRootCases :: [ProbeCase]
frontierRootCases =
  [returns (show n <> " bytes") [frontierD (chunksOf (block n))] (B (blobRoot (block n))) | n <- frontierLengths]
    <> [fails "no chunk" [frontierD []]]

bytesLeafCases :: [ProbeCase]
bytesLeafCases =
  [ returns (show n <> " bytes") [B (blobRoot (block n)), I (toInteger n), I cl] (summD (bytesSummary (blobRoot (block n)) (toInteger n) cl))
  | n <- [0, 1, 8, 9, 64, 65, 4096, 20000]
  , let cl = len (serialise (B (block n)))
  ]
    <> [ returns "any CBOR length" [B hA, I 70, I 99] (summD (bytesSummary hA 70 99))
       , returns "the widest lengths" [B hA, I u64, I u64] (summD (bytesSummary hA u64 u64))
       ]

blobTests :: TestTree
blobTests =
  testGroup
    "cek_staged_blob_v1"
    [ probes
        "cek_staged_blob_v1.chunk_root_v1.mint"
        (plam $ \a -> pB (pchunkRoot # str 0 a))
        [("chunks", costed (returns "4,095 bytes" [B (block 4095)] (B (chunkHash (block 4095)))) : [returns (show n <> " bytes") [B (block n)] (B (chunkHash (block n))) | n <- [0, 1, 23, 24, 255, 256, 4094]] <> [fails "4,096 bytes" [B (block 4096)]])]
    , probes
        "cek_staged_blob_v1.branch_root_v1.mint"
        (plam $ \a -> pB (phashBlobBranch # str 0 a # str 1 a # num 2 a))
        [
          ( "branches"
          , costed (returns "a length of 8,190" [B hA, B (blake "\x02"), I 8190] (B (branchHash hA (blake "\x02") 8190)))
              : [returns ("a length of " <> show n) [B (blake "\x01"), B (blake "\x02"), I n] (B (branchHash (blake "\x01") (blake "\x02") n)) | n <- [0, 23, 24, 255, 256, 4096, 65535, 65536, u32, u32 + 1, u64]]
                <> [agrees "children that are not hashes" [B short, B "", I 5], fails "a length of -1" [B hA, B hA, I (-1)], fails "a length of 2^64" [B hA, B hA, I (u64 + 1)]]
          )
        ]
    , probes
        "cek_staged_blob_v1.concat_balanced_v1.mint"
        (plam $ \a -> pB (pconcatBalanced # items 0 a))
        [
          ( "pieces"
          , costed (returns "ten chunks of 4,095" [List (replicate 10 (B (block 4095)))] (B (BS.concat (replicate 10 (block 4095)))))
              : [returns (show count <> " pieces") [List (B <$> take count pieces)] (B (BS.concat (take count pieces))) | count <- [0 .. 9]]
                <> [returns "empty pieces among others" [List (B <$> ["", "a", "", "", "bc", ""])] (B "abc")]
          )
        ]
    ]
  where
    pieces = [BS.replicate (k * 37 + 1) (fromIntegral k) | k <- [0 :: Int .. 8]]

-- Heads -------------------------------------------------------------------------

headCases :: [Family]
headCases =
  [
    ( "cost rows"
    , [ costed (returns "a one-byte head" [B (hex "17"), I 0, I 1] (Constr 0 [List [I 0, I 23, I 1]]))
      , costed (returns "a nine-byte head" [B (hex "1b0000000100000000"), I 0, I 9] (Constr 0 [List [I 0, I (u32 + 1), I 9]]))
      ]
    )
  ,
    ( "every first byte over every argument at the edge of its width, at every end"
    , [ returns (show first <> " then " <> show (BS.unpack rest) <> " at " <> show at <> " to " <> show end) [B bytes, I at, I end] (maybe (Constr 1 []) (\(major, value, next) -> Constr 0 [List [I major, I value, I next]]) (headOf bytes at end))
      | first <- [0 .. 255]
      , rest <- tails
      , (bytes, at) <- [(BS.cons first rest, 0), ("\xff\x18" <> BS.cons first rest, 2)]
      , end <- [e | e <- [at, at + 1, at + 2, at + 3, at + 5, at + 9], e <= len bytes]
      ]
    )
  ,
    ( "offsets outside the bytes"
    , [ fails "a negative offset" [B "\x00", I (-1), I 1]
      , fails "an offset past the bytes under an end past them" [B "\x00", I 1, I 2]
      , returns "an offset past the end" [B "\x00\x00", I 2, I 1] (Constr 1 [])
      , agrees "an argument cut by the bytes under an end past them" [B "\x19\x01", I 0, I 3]
      ]
    )
  ]
  where
    tails =
      [ ""
      , BS.replicate 8 0
      , BS.replicate 8 0xff
      , hex "17"
      , hex "18"
      , hex "00ff"
      , hex "0100"
      , hex "0000ffff"
      , hex "00010000"
      , hex "00000000ffffffff"
      , hex "0000000100000000"
      ]

-- Chains ------------------------------------------------------------------------

chainCases :: [Data] -> [ProbeCase]
chainCases extra =
  [ returns (show (length entries) <> " entries above " <> show (BS.length base) <> " bytes") [List entries, B base] (B (chainOf entries base))
  | entries <- [[], take 1 stack, stack, stack <> extra]
  , base <- ["", hA]
  ]
  where
    stack = entryD <$> [Item (summary (I 1)), Parent (Folding (MapEntries 0) noPairs), Parent (LargeConstrFields hA 2 5), Parent Root]

-- What the port refuses and the Aiken walks do not ------------------------------

{- | State no walk writes, on which the Aiken walk hashes what it is given
and the port fails (the checks of "Midgard.Lib.CekData").
-}
refusedByThePortOnly :: TestTree
refusedByThePortOnly =
  testGroup
    "state no walk writes: the port refuses"
    [ refuses "resume folds an item whose root is 31 bytes" resumePort (resumeFrom (Folding ListItems noSeq) [Item (Summ short 1 5), Parent Root])
    , refuses "resume closes a small constructor of index 200" resumePort (resumeFrom (Folding (ConstrFields 200) (commit [I 2])) [Parent Root])
    , refuses "resume folds onto a payload of 2^64" resumePort (resumeFrom (Folding ListItems (Seqn hA 1 (u64 + 1) 5)) [Item (summary (I 1)), Parent Root])
    , refuses "run folds an item whose root is 31 bytes" runPort (runArgs "\x00" 1 (frameD (Folding ListItems noSeq)) (entryD <$> [Item (Summ short 1 5), Parent Root]) 1)
    , refuses "bytes_leaf of a 31-byte root" bytesLeafPort [B short, I 1, I 2]
    , refuses "bytes_leaf of a negative length" bytesLeafPort [B hA, I (-1), I 2]
    ]
  where
    resumeFrom frame stack = resumeArgs (walkD 1 frame (chainOf (entryD <$> stack) "")) "\x00" 1 (entryD <$> stack) "" 1
    refuses :: String -> (forall s. Term s (PBuiltinList PData :--> PData)) -> [Data] -> TestTree
    refuses label port arguments = testCase label $
      alone port arguments @?= Nothing

bytesLeafPort :: Term s (PBuiltinList PData :--> PData)
bytesLeafPort = plam $ \a -> pbytesLeaf # str 0 a # num 1 a # num 2 a

-- The suite ---------------------------------------------------------------------

modelChecks :: TestTree
modelChecks =
  testGroup
    "the model"
    [ testCase "the map goldens of cek-data-v1.test.ak" $ do
        summary (Map [(I 1, I 2), (I 1, I 3)]) @?= Summ (hex "aef1afbc4af14bed532f136ec0e9db7d1f297752cbe935c6af79d0f49b0817e5") 5 24
        summary (Map [(B "\x11", I 1), (B "", I 2)]) @?= Summ (hex "96cf66f3acdee22a9661894a6fdae1deb78e5b434338a19cdc23df2d73fabb51") 6 24
    , testCase "the chunk golden of cek-proof-v1.test.ak" $
        chunkHash "\x01\x02\x03" @?= hex "0bb4f6f24cd0080e59e98d57a13c6453e07991452b80f14ff1d9791c02db1fc9"
    , testCase "a walk of a list of two: open, two items, close, two folds, complete" $
        trace 0 (List [I 1, I 2])
          @?= [ Advanced 0 Root []
              , Advanced 1 ListItems [Parent Root]
              , Advanced 2 ListItems [Item (summary (I 1)), Parent Root]
              , Advanced 3 ListItems [Item (summary (I 2)), Item (summary (I 1)), Parent Root]
              , Advanced 4 (Folding ListItems noSeq) [Item (summary (I 2)), Item (summary (I 1)), Parent Root]
              , Advanced 4 (Folding ListItems (commit [I 2])) [Item (summary (I 1)), Parent Root]
              , Advanced 4 (Folding ListItems (commit [I 1, I 2])) [Parent Root]
              , Finished (summary (List [I 1, I 2]))
              ]
    , testCase "the integer at the CBOR bound encodes to 16,384 bytes" $
        (len (serialise longest), len (serialise overLong)) @?= (16384, 16385)
    , testCase "a last chunk of 5 under a 58 head is one byte over the builtin's" $
        len (hex "5f" <> serialise (B (block 64)) <> hex "5805" <> BS.drop 64 (block 69) <> hex "ff") @?= len (serialise (B (block 69))) + 1
    , testCase "the sweep holds 300 values, of every kind" $
        (length sweep, length [() | I _ <- sweep] > 0, length [() | Map _ <- sweep] > 0, any hasLongLeaf sweep) @?= (300, True, True, True)
    , testCase "the empty stack root is no bytes" $ emptyStackRoot @?= ""
    , testCase "the root frame and the empty frontier are the Aiken constants" $ do
        plift rootFrame @?= frameD Root
        plift emptyFrontier @?= frontierD []
    ]

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "the data walks"
    [ modelChecks
    , blobTests
    , testGroup
        "data_summary_walk_v1"
        [ probes "data_summary_walk_v1.head.mint" headPort headCases
        , probes "data_summary_walk_v1.chain.mint" chainPort [("stacks", costFirst (reverse (chainCases [])))]
        , probes "data_summary_walk_v1.resume.mint" resumePort summaryFamilies
        , testGroup "a result of which only the offset is read" [probes "data_summary_walk_v1.resume.mint" resumeOffsetPort [("what fails", [c | c@(ProbeCase _ _ Fails) <- summaryFailures])]]
        ]
    , testGroup
        "data_serialise_walk_v1"
        [ probes "data_serialise_walk_v1.chain.mint" chainPort [("stacks", chainCases [Constr 1 [leafD (frameD Root) 2 (frontierD [block 4095]) (block 5) 4100 4170 False]])]
        , probes "data_serialise_walk_v1.append_chunk.mint" (plam $ \a -> pappendChunk # arg 0 a # str 1 a) [("chunks", costFirst (drop 17 appendChunkCases) <> take 17 appendChunkCases)]
        , probes "data_serialise_walk_v1.append_chunks.mint" (plam $ \a -> pappendChunks # arg 0 a # items 1 a) [("chunks", costFirst (drop 12 appendChunksCases) <> take 12 appendChunksCases)]
        , probes "data_serialise_walk_v1.frontier_root.mint" (plam $ \a -> pB (pfrontierRoot # arg 0 a)) [("frontiers", costFirst (drop 12 frontierRootCases) <> take 12 frontierRootCases)]
        , probes "data_serialise_walk_v1.bytes_leaf.mint" bytesLeafPort [("leaves", costFirst bytesLeafCases)]
        , probes "data_serialise_walk_v1.run.mint" runPort serialiseFamilies
        , testGroup "a result of which only the offset is read" [probes "data_serialise_walk_v1.run.mint" runOffsetPort [("what fails", [c | c@(ProbeCase _ _ Fails) <- serialiseFailures])]]
        ]
    , refusedByThePortOnly
    ]
