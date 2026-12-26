{- | What the Data staker's cases need beside
"Validators.ScriptDecode.StakeFixtures": the prover of the Data class, a
model of the summaries @cek_data_v1@ commits to a @Data@ value, CBOR and
Flat builders for Data constants, walks that reveal only the frames a
segment can pop, and the replay of golden rows walk by walk.

Owed after landing: 'walkData' folds into @StakeFixtures.walkSegments@ (it
reveals only the frames a segment can pop). The model (from 'Summ' to
'summary') is copied from @tests/Kernels/CekData.hs@,
where it is checked against the goldens of @cek-data-v1.test.ak@ and the
@serialiseData@ builtin; it shares nothing with the port but the record
layouts, the domains and the hash.
-}
module Validators.ScriptDecode.DataFixtures (
  -- * The prover
  dataProver,

  -- * The model
  serialise,
  dataMemory,
  summaryD,
  valueReturn,
  mapSequence,

  -- * CBOR
  cborHead,
  headW,
  indefinite,
  cborBreak,

  -- * Flat and runs
  chunked,
  splitAt255,
  dataFlat,
  dataRun,
  zeroAt,
  rootFrame,
  itemSource,
  dataMachine,
  dataStart,
  refusedAt,

  -- * Walks
  walkData,
  ending,

  -- * Golden replay
  replayGolden,
  replayProgram,
) where

import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (listToMaybe)
import Midgard.Lib.Data (pconstrOf)
import Midgard.Lib.ScriptDecode.Bulk (pcompile, pshapeOf)
import Midgard.Lib.ScriptDecode.Exec (Env (..), penv)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript')
import Plutarch.Prelude (PData, PInteger, Term, pasByteStr, pasInt, pconstant, plam, (#))
import Plutarch.Script (Script (Script))
import Plutarch.Unsafe (punsafeBuiltin)
import PlutusCore qualified as PLC
import Midgard.Lib.ScriptDecode.BytesStep (pbytesTick)
import Midgard.Lib.ScriptDecode.DataStep (pdataTick)
import Midgard.Lib.ScriptDecode.TermStep (ptermTick)
import PlutusLedgerApi.V3 (Data (..), ExBudget (..), ExCPU (..), ExMemory (..))
import UntypedPlutusCore qualified as UPLC
import PlutusTx.Builtins qualified as Builtins
import Validators.ScriptDecode.DataGolden qualified as G
import Validators.ScriptDecode.ListFixtures (listStepper)
import Validators.ScriptDecode.StakeFixtures

dataProver :: Stepper
dataProver = stepper pdataTick

-- The model (copied from tests/Kernels/CekData.hs) -----------------------------

blake :: ByteString -> ByteString
blake = blake256

-- | The @serialiseData@ builtin.
serialise :: Data -> ByteString
serialise = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

len :: ByteString -> Integer
len = toInteger . BS.length

-- | A CBOR head of a major type with its argument in the shortest form.
cborHead :: Integer -> Integer -> ByteString
cborHead major n
  | n < 24 = BS.singleton (fromInteger (32 * major + n))
  | n < 256 = headW major 1 n
  | n < 65536 = headW major 2 n
  | n < 2 ^ (32 :: Int) = headW major 4 n
  | otherwise = headW major 8 n

uint :: Integer -> ByteString
uint = cborHead 0

item :: ByteString -> ByteString
item b = cborHead 2 (len b) <> b

bitLength :: Integer -> Integer
bitLength = toInteger . length . takeWhile (> 0) . iterate (`shiftR` 1)

-- | The cost model's memory of an integer, a byte string and a @Data@ value.
integerMemory, bytesMemory :: Integer -> Integer
integerMemory n = if n == 0 then 1 else (bitLength (abs n) - 1) `div` 64 + 1
bytesMemory n = (n - 1) `quot` 8 + 1

dataMemory :: Data -> Integer
dataMemory = \case
  Constr _ fs -> 4 + sum (dataMemory <$> fs)
  Map ps -> 4 + sum [dataMemory k + dataMemory v | (k, v) <- ps]
  List xs -> 4 + sum (dataMemory <$> xs)
  I n -> 4 + integerMemory n
  B b -> 4 + bytesMemory (len b)

chunkHash :: ByteString -> ByteString
chunkHash c = blake ("MidgardCekBlobChunkV1" <> item c)

blobRoot :: ByteString -> ByteString
blobRoot b
  | n <= 4095 = chunkHash b
  | otherwise =
      blake ("MidgardCekBlobBranchV1" <> "\x83" <> item (blobRoot l) <> item (blobRoot r) <> uint (len b))
  where
    n = BS.length b
    chunks = (n + 4094) `div` 4095
    left = last (takeWhile (< chunks) (iterate (* 2) 1))
    (l, r) = BS.splitAt (left * 4095) b

data Node
  = Small Integer Integer ByteString Integer Integer
  | Large ByteString Integer Integer Integer ByteString Integer Integer
  | MapN Integer ByteString Integer Integer
  | ListN Integer ByteString Integer Integer
  | IntN ByteString Integer Integer
  | BytesN ByteString Integer Integer Integer

nodeHash :: Node -> ByteString
nodeHash nd = blake ("MidgardCekDataNodeV1" <> preimage)
  where
    preimage = case nd of
      Small c n r cl m -> "\x86" <> uint 0 <> uint c <> uint n <> item r <> uint cl <> uint m
      Large cr ccl cm n r cl m -> "\x88" <> uint 1 <> item cr <> uint ccl <> uint cm <> uint n <> item r <> uint cl <> uint m
      MapN n r cl m -> "\x85" <> uint 2 <> uint n <> item r <> uint cl <> uint m
      ListN n r cl m -> "\x85" <> uint 3 <> uint n <> item r <> uint cl <> uint m
      IntN r cl m -> "\x84" <> uint 4 <> item r <> uint cl <> uint m
      BytesN r n cl m -> "\x85" <> uint 5 <> item r <> uint n <> uint cl <> uint m

nodeCbor, nodeMemory :: Node -> Integer
nodeCbor = \case
  Small _ _ _ cl _ -> cl
  Large _ _ _ _ _ cl _ -> cl
  MapN _ _ cl _ -> cl
  ListN _ _ cl _ -> cl
  IntN _ cl _ -> cl
  BytesN _ _ cl _ -> cl
nodeMemory = \case
  Small _ _ _ _ m -> m
  Large _ _ _ _ _ _ m -> m
  MapN _ _ _ m -> m
  ListN _ _ _ m -> m
  IntN _ _ m -> m
  BytesN _ _ _ m -> m

linkHash :: Integer -> Integer -> ByteString -> ByteString -> Integer -> Integer -> Integer -> ByteString
linkHash hl hm h t n p m =
  blake ("MidgardCekDataListNodeV1" <> "\x87" <> item h <> uint hl <> uint hm <> item t <> uint n <> uint p <> uint m)

pairLinkHash :: Summ -> Summ -> ByteString -> Integer -> Integer -> Integer -> ByteString
pairLinkHash (Summ k kl km) (Summ v vl vm) t n p m =
  blake ("MidgardCekDataPairNodeV1" <> "\x8a" <> item k <> uint kl <> uint km <> item v <> uint vl <> uint vm <> item t <> uint n <> uint p <> uint m)

emptyList, emptyPairs :: ByteString
emptyList = blake ("MidgardCekDataListNodeV1" <> "\x80")
emptyPairs = blake ("MidgardCekDataPairNodeV1" <> "\x80")

-- | @DataSummaryV1@ and @DataSequenceSummaryV1@.
data Summ = Summ ByteString Integer Integer

data Seqn = Seqn ByteString Integer Integer Integer

summD :: Summ -> Data
summD (Summ r c m) = Constr 0 [B r, I c, I m]

prepend :: Summ -> Seqn -> Seqn
prepend (Summ h hl hm) (Seqn t n p m) = Seqn (linkHash hl hm h t (n + 1) (hl + p) (hm + m)) (n + 1) (hl + p) (hm + m)

prependPair :: Summ -> Summ -> Seqn -> Seqn
prependPair k@(Summ _ kl km) v@(Summ _ vl vm) (Seqn t n p m) =
  Seqn (pairLinkHash k v t (n + 1) (kl + vl + p) (km + vm + m)) (n + 1) (kl + vl + p) (km + vm + m)

commit :: [Data] -> Seqn
commit = foldr (prepend . summary) (Seqn emptyList 0 0 0)

commitPairs :: [(Data, Data)] -> Seqn
commitPairs = foldr (\(k, v) -> prependPair (summary k) (summary v)) (Seqn emptyPairs 0 0 0)

-- | The node of a value: its CBOR length and memory are the builtin's and the cost model's.
node :: Data -> Node
node d = case d of
  Constr c fs
    | c <= 127 -> Small c n r cl m
    | otherwise -> let enc = serialise (I c) in Large (blobRoot enc) (len enc) (4 + integerMemory c) n r cl m
    where
      Seqn r n _ _ = commit fs
  Map ps -> let Seqn r n _ _ = commitPairs ps in MapN n r cl m
  List xs -> let Seqn r n _ _ = commit xs in ListN n r cl m
  I _ -> IntN (blobRoot (serialise d)) cl m
  B b -> BytesN (blobRoot b) (len b) cl m
  where
    cl = len (serialise d)
    m = dataMemory d

summary :: Data -> Summ
summary d = let nd = node d in Summ (nodeHash nd) (nodeCbor nd) (nodeMemory nd)

-- | The model's @DataSequenceSummaryV1@ of a map's entries.
mapSequence :: [(Data, Data)] -> Data
mapSequence ps = let Seqn r n p m = commitPairs ps in Constr 0 [B r, I n, I p, I m]

-- | The model's @DataSummaryV1@ of a value.
summaryD :: Data -> Data
summaryD = summD . summary

-- | @CValueReturn { summary, memory }@ of a Data constant.
valueReturn :: Data -> Data
valueReturn d = ctl 9 [summaryD d, I (dataMemory d)]

-- CBOR ---------------------------------------------------------------------------

-- | A head of a major type with its argument in exactly @width@ bytes (1, 2, 4 or 8).
headW :: Integer -> Integer -> Integer -> ByteString
headW major width n =
  BS.pack (fromInteger (32 * major + additional) : [fromInteger (n `div` (256 ^ k) `mod` 256) | k <- reverse [0 .. width - 1]])
  where
    additional = case width of
      1 -> 24
      2 -> 25
      4 -> 26
      _ -> 27

-- | The indefinite head of a major type.
indefinite :: Integer -> ByteString
indefinite major = BS.singleton (fromInteger (32 * major + 31))

cborBreak :: ByteString
cborBreak = BS.singleton 0xff

-- Flat and runs ------------------------------------------------------------------

-- | Flat chunks of the given pieces (each 1 to 255 bytes), then the zero byte.
chunked :: [ByteString] -> ByteString
chunked cs = BS.concat [BS.cons (fromIntegral (BS.length c)) c | c <- cs] <> BS.singleton 0

-- | Pieces of at most 255 bytes, as the Flat writer cuts them.
splitAt255 :: ByteString -> [ByteString]
splitAt255 b
  | BS.null b = []
  | otherwise = let (h, t) = BS.splitAt 255 b in h : splitAt255 t

{- | The Flat bytes of a Data constant's byte string after a filler of one
byte (@01@, so the bytes start at byte 1), in the given pieces, then a
final pad.
-}
dataFlat :: [ByteString] -> ByteString
dataFlat pieces = BS.singleton 0x01 <> chunked pieces <> BS.singleton 0x01

dataRun :: [ByteString] -> Run
dataRun = runOf . dataFlat

-- | The byte of the zero chunk byte that ends the pieces.
zeroAt :: [ByteString] -> Integer
zeroAt pieces = 1 + sum [1 + len c | c <- pieces]

-- | @FDataRoot@.
rootFrame :: Data
rootFrame = frame 17 []

-- | @CData { Source { position, left }, mode }@.
itemSource :: Integer -> Integer -> Data -> Data
itemSource position left mode = ctl 16 [Constr 0 [I position, I left], mode]

-- | A machine at bit 8 over the given frames with a control.
dataMachine :: [Data] -> Data -> Data
dataMachine frames = machineAt 8 12 0 0 False frames

-- | The machine the filler leaves for a constant whose bytes start at byte 1.
dataStart :: Data
dataStart = dataMachine [rootFrame] (itemSource 1 0 (Constr 0 []))

-- | @CRefused { class, offset }@ at a bit of the Flat bytes of a run.
refusedAt :: Run -> Integer -> Integer -> Data
refusedAt r cls bit = ctl 19 [I cls, I (8 * r.flatStart + bit)]

-- Walks --------------------------------------------------------------------------

{- | Segments of up to @fuel@ ticks from a machine whose stack is @frames@,
each revealing the top @fuel + 1@ frames (a tick pops at most one) over the
root of the rest, until the class stops.
-}
walkData :: Run -> Integer -> Data -> [Data] -> [(Seg, Data)]
walkData r fuel = go (100_000 :: Int)
  where
    go 0 _ _ = error "walkData: no end"
    go n m frames =
      let (shown, hidden) = splitAt (fromInteger fuel + 1) frames
          seg = Seg m shown (stackRoot hidden emptyRoot) fuel
          (m', after) = step dataProver r seg
       in if mh m' == mh m then [] else (seg, m') : go (n - 1) m' (after <> hidden)

-- | The segments, whose last one must end at this control; anything else is an error in the fixture.
ending :: String -> Data -> [(Seg, Data)] -> [(Seg, Data)]
ending name wanted segs = case segs of
  [] -> error (name <> ": no segment")
  _
    | controlOf (snd (last segs)) == wanted -> segs
    | otherwise -> error (name <> ": the walk ends at " <> show (controlOf (snd (last segs))) <> ", not " <> show wanted)

-- Replay -------------------------------------------------------------------------

-- | A machine, the frames revealed above the Walk's base, and the frames under it.
type St = (Data, [Data], [Data])

controlIndex :: Data -> Integer
controlIndex m = case controlOf m of
  Constr i _ -> i
  _ -> -1

-- | The machine with another cursor, stack and control.
reset :: Data -> Integer -> [Data] -> Data -> Data
reset m cursor frames control = case m of
  Constr 0 [_, v, b, d, o, _, _] -> Constr 0 [I cursor, v, b, d, o, B (stackRoot frames emptyRoot), control]
  _ -> error "reset: not a machine"

cursorOf :: Data -> Integer
cursorOf = \case
  Constr 0 (I c : _) -> c
  _ -> error "cursorOf: not a machine"

{- | The states one tick can reach, each with the Data segment it is: one for
the ported classes (term, bytes, list, Data); for the value class the
candidates below, which only a golden hash confirms; none for the fold class.

* @CValue@ of type Data: @node_value@ goes to the Data filler.
* @CValue@ of a list or array type: the scan of a Data element stops at once,
  and @descend@ leaves the list's frame and its cons bit, or the element's
  filler one bit on.
* @CValueReturn@ under a list's frame: @ascend@ pushes the item and goes to
  the next cons bit.
-}
tickOnce :: Run -> St -> [(St, Maybe (Seg, Data), Bool)]
tickOnce r st@(m, above, hidden)
  | i `elem` [18, 19] = [(st, Nothing, True)]
  | i <= 7 || i == 17 = ported ptermStepper False
  | i == 13 || i == 14 = ported pbytesStepper False
  | i `elem` [10, 11, 12] = ported listStepper False
  | i == 16 = ported dataProver True
  | i == 8 = case controlOf m of
      Constr 8 [Constr 7 []] -> [((reset m c (above <> hidden) filler, above, hidden), Nothing, False)]
      Constr 8 [ty@(Constr t [e])]
        | t == 5 || t == 11 ->
            let lf = frame 10 [e, bool (t == 11), I 0, I 0]
             in [((reset m c (lf : above <> hidden) (ctl 10 [e]), lf : above, hidden), Nothing, False)]
                  <> [((reset m (c + 1) (lf : above <> hidden) filler, lf : above, hidden), Nothing, False) | e == Constr 7 []]
                  <> [ ((reset m c' (above' <> hidden) control, above', hidden), Nothing, False)
                     | Just path <- [pathOf r ty c]
                     , Just (c', above', control) <- [descendLists c above ty path]
                     ]
      _ -> []
  | i == 9 = case (controlOf m, above) of
      (Constr 9 [s, I memory], Constr 10 [e, a, I count, I total] : rest) ->
        let above' = frame 10 [e, a, I (count + 1), I (total + memory)] : frame 11 [s] : rest
         in [((reset m c (above' <> hidden) (ctl 10 [e]), above', hidden), Nothing, False)]
      _ -> []
  | otherwise = []
  where
    i = controlIndex m
    c = cursorOf m
    filler = ctl 13 [Constr 4 []]
    ported p isData =
      let seg = Seg m above (stackRoot hidden emptyRoot) 1
          (m', above') = step p r seg
       in [((m', above', hidden), if isData then Just (seg, m') else Nothing, True)]

ptermStepper, pbytesStepper :: Stepper
ptermStepper = stepper ptermTick
pbytesStepper = stepper pbytesTick

{- | The ends of one Walk of up to @fuel@ ticks, a tick at a time, with the
Data segments on the way and whether every tick was a ported class's.
-}
walkOnce :: Run -> Integer -> St -> [(St, [(Seg, Data)], Bool)]
walkOnce _ 0 st = [(st, [], True)]
walkOnce r n st =
  [ (end, maybe id (:) seg rest, here && after)
  | (next, seg, here) <- tickOnce r st
  , (end, rest, after) <- walkOnce r (n - 1) next
  ]

{- | A golden row replayed from its initial machine: each Walk reveals the
frames the row says, runs the fuel's ticks one by one, and must write the run
whose hash the row holds. The replay stops at the first Walk no candidate of
the emulated classes reaches; a Walk of the ported classes alone that writes
another run is an error. The Data segments on the way, and the number of
Walks replayed.
-}
replayGolden :: G.Golden -> Run -> ([(Seg, Data)], Int)
replayGolden g r = go initialMachine [] g.walks 0
  where
    go _ _ [] n = ([], n)
    go m frames ((visible, expected) : rest) n =
      let start = (m, take visible frames, drop visible frames)
          ends = walkOnce r g.fuel start
          matches = [(e, segs) | (e@(m', _, _), segs, _) <- ends, mh (runDatum r m') == expected]
       in case listToMaybe matches of
            Nothing
              | or [ported | (_, _, ported) <- ends] -> error ("golden " <> g.label <> ": Walk " <> show (n + 1) <> " of the ported classes writes another run")
              | otherwise -> ([], n)
            Just ((m', above, hidden), segs) ->
              let (more, n') = go m' (above <> hidden) rest (n + 1)
               in (segs <> more, n')

initialMachine :: Data
initialMachine = machineAt 0 0 0 0 False [] (Constr 0 [Constr 0 [I 0], I 0, I 0, I 0, I 1, false])

{- | A whole program walked a tick at a time, through the first Data constant
to its end: the Data segments. Value ticks take the first candidate, which
no hash confirms here; the Data ticks are checked by the staker's cases.
-}
replayProgram :: Run -> [(Seg, Data)]
replayProgram r = go (5_000 :: Int) (initialMachine, [], []) False
  where
    go 0 _ _ = []
    go n st@(m, _, _) seen = case tickOnce r st of
      ((next@(m', _, _), seg, _) : _)
        | mh m' == mh m -> []
        | otherwise -> case seg of
            Just s -> s : go (n - 1) next True
            Nothing -> if seen then [] else go (n - 1) next False
      [] -> []

-- Copied from @tests/Validators/ScriptDecode/List.hs@ ('valueTick'); owed:
-- move to "Validators.ScriptDecode.ListFixtures" and share. The value tick at
-- a list constant whose bulk decode stops, for a path of lists alone.

-- | @descend@ along the stop path of lists: the cursor, the frames above the base and the control.
descendLists :: Integer -> [Data] -> Data -> [Data] -> Maybe (Integer, [Data], Data)
descendLists c fs ty path = case (ty, path) of
  (Constr t [e], Constr 0 [I count, I memory, I units, I at'] : rest)
    | t == 5 || t == 11 ->
        let held = frame 10 [e, bool (t == 11), I count, I memory] : (if count > 0 then frame 20 [I c, I count, I units] : fs else fs)
         in if null rest then Just (at', held, ctl 10 [e]) else descendLists (at' + 1) held e rest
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
