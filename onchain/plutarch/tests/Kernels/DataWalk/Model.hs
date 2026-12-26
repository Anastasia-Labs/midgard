{- | The model the data-walk suite takes its expected values from. It shares
nothing with the port or the Aiken walks but the record layouts, the domains
and the hash.

The summary of a value is the model of @tests/Kernels/CekData.hs@, copied
here (bytes, lengths and memory, blobs, nodes, summaries): CBOR lengths are
those of the @serialiseData@ builtin and memory sizes the cost model's.

The states of a walk are derived from the value itself, not from its bytes:
which frame is open after each step, what is on the stack and how far the
offset has moved follow from the value's shape and the builtin's encoding of
its parts.
-}
module Kernels.DataWalk.Model (
  -- * Bytes
  hex,
  blake,
  serialise,
  len,
  cborHead,
  uint,
  block,

  -- * Summaries
  Summ (..),
  Seqn (..),
  summD,
  seqD,
  noSeq,
  noPairs,
  summary,
  bytesSummary,
  integerSummary,
  chunkHash,
  branchHash,
  blobRoot,
  commit,
  commitPairs,

  -- * Walk states
  Frame (..),
  Entry (..),
  State (..),
  frameD,
  entryD,
  chainOf,
  progressD,
  outcomeD,
  walkD,
  refusedD,
  unreadableD,
  trace,
  hasLongLeaf,

  -- * Frontiers
  frontierD,
  chunksOf,

  -- * Heads
  headOf,

  -- * Values
  u32,
  u64,
  integers,
  byteLengths,
  shapes,
  labelled,
  sweep,
) where

import Data.Bits (shiftR, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Data.List (unfoldr)
import Data.Word (Word64)
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins

-- Bytes (copied from tests/Kernels/CekData.hs) ------------------------------------

hex :: String -> ByteString
hex = either error id . Base16.decode . Char8.pack

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | The @serialiseData@ builtin.
serialise :: Data -> ByteString
serialise = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

len :: ByteString -> Integer
len = toInteger . BS.length

-- | A CBOR head of a major type with its argument in the shortest form.
cborHead :: Integer -> Integer -> ByteString
cborHead major n
  | n < 24 = BS.singleton (fromInteger (32 * major + n))
  | n < 256 = BS.singleton (fromInteger (32 * major + 24)) <> be 1
  | n < 65536 = BS.singleton (fromInteger (32 * major + 25)) <> be 2
  | n < 2 ^ (32 :: Int) = BS.singleton (fromInteger (32 * major + 26)) <> be 4
  | otherwise = BS.singleton (fromInteger (32 * major + 27)) <> be 8
  where
    be :: Int -> ByteString
    be w = BS.pack [fromInteger (n `div` (256 ^ k) `mod` 256) | k <- reverse [0 .. w - 1]]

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

-- Blobs (copied) ------------------------------------------------------------------

chunkHash :: ByteString -> ByteString
chunkHash c = blake ("MidgardCekBlobChunkV1" <> item c)

branchHash :: ByteString -> ByteString -> Integer -> ByteString
branchHash l r n = blake ("MidgardCekBlobBranchV1" <> "\x83" <> item l <> item r <> uint n)

-- | The flat root: the left subtree holds the largest power of two of chunks below the count.
blobRoot :: ByteString -> ByteString
blobRoot b
  | n <= 4095 = chunkHash b
  | otherwise = branchHash (blobRoot l) (blobRoot r) (len b)
  where
    n = BS.length b
    chunks = (n + 4094) `div` 4095
    left = last (takeWhile (< chunks) (iterate (* 2) 1))
    (l, r) = BS.splitAt (left * 4095) b

-- Summaries (copied) --------------------------------------------------------------

-- | @DataSummaryV1@ and @DataSequenceSummaryV1@.
data Summ = Summ ByteString Integer Integer
  deriving stock (Eq, Show)

data Seqn = Seqn ByteString Integer Integer Integer
  deriving stock (Eq, Show)

summD :: Summ -> Data
summD (Summ r c m) = Constr 0 [B r, I c, I m]

seqD :: Seqn -> Data
seqD (Seqn r n p m) = Constr 0 [B r, I n, I p, I m]

noSeq, noPairs :: Seqn
noSeq = Seqn (blake ("MidgardCekDataListNodeV1" <> "\x80")) 0 0 0
noPairs = Seqn (blake ("MidgardCekDataPairNodeV1" <> "\x80")) 0 0 0

nodeSumm :: ByteString -> Integer -> Integer -> Summ
nodeSumm preimage = Summ (blake ("MidgardCekDataNodeV1" <> preimage))

prepend :: Summ -> Seqn -> Seqn
prepend (Summ h hl hm) (Seqn t n p m) =
  Seqn (blake ("MidgardCekDataListNodeV1" <> "\x87" <> item h <> uint hl <> uint hm <> item t <> uint (n + 1) <> uint (hl + p) <> uint (hm + m))) (n + 1) (hl + p) (hm + m)

prependPair :: Summ -> Summ -> Seqn -> Seqn
prependPair (Summ k kl km) (Summ v vl vm) (Seqn t n p m) =
  Seqn
    ( blake
        ( "MidgardCekDataPairNodeV1"
            <> "\x8a"
            <> item k
            <> uint kl
            <> uint km
            <> item v
            <> uint vl
            <> uint vm
            <> item t
            <> uint (n + 1)
            <> uint (kl + vl + p)
            <> uint (km + vm + m)
        )
    )
    (n + 1)
    (kl + vl + p)
    (km + vm + m)

commit :: [Data] -> Seqn
commit = foldr (prepend . summary) noSeq

commitPairs :: [(Data, Data)] -> Seqn
commitPairs = foldr (\(k, v) -> prependPair (summary k) (summary v)) noPairs

-- | A @BytesData@ summary of a content root, a length and a CBOR length.
bytesSummary :: ByteString -> Integer -> Integer -> Summ
bytesSummary root n cl = nodeSumm ("\x85" <> uint 5 <> item root <> uint n <> uint cl <> uint m) cl m
  where
    m = 4 + bytesMemory n

-- | An @IntegerData@ summary of a CBOR root, a CBOR length and a memory.
integerSummary :: ByteString -> Integer -> Integer -> Summ
integerSummary root cl m = nodeSumm ("\x84" <> uint 4 <> item root <> uint cl <> uint m) cl m

-- | The summary of a value: its CBOR length and memory are the builtin's and the cost model's.
summary :: Data -> Summ
summary d = case d of
  Constr c fs
    | c <= 127 -> nodeSumm ("\x86" <> uint 0 <> uint c <> sequenceOf (commit fs)) cl m
    | otherwise ->
        let enc = serialise (I c)
         in nodeSumm ("\x88" <> uint 1 <> item (blobRoot enc) <> uint (len enc) <> uint (4 + integerMemory c) <> sequenceOf (commit fs)) cl m
  Map ps -> nodeSumm ("\x85" <> uint 2 <> sequenceOf (commitPairs ps)) cl m
  List xs -> nodeSumm ("\x85" <> uint 3 <> sequenceOf (commit xs)) cl m
  I _ -> nodeSumm ("\x84" <> uint 4 <> item (blobRoot (serialise d)) <> uint cl <> uint m) cl m
  B b -> bytesSummary (blobRoot b) (len b) cl
  where
    cl = len (serialise d)
    m = dataMemory d
    sequenceOf (Seqn r n _ _) = uint n <> item r <> uint cl <> uint m

-- Walk states ---------------------------------------------------------------------

data Frame
  = Root
  | ListItems
  | ConstrFields Integer
  | LargeConstrFields ByteString Integer Integer
  | MapEntries Integer
  | Folding Frame Seqn
  deriving stock (Eq, Show)

data Entry = Item Summ | Parent Frame
  deriving stock (Eq, Show)

-- | Where a walk is after some steps: the offset, the frame and the stack, top first.
data State = Advanced Integer Frame [Entry] | Finished Summ
  deriving stock (Eq, Show)

frameD :: Frame -> Data
frameD = \case
  Root -> Constr 0 []
  ListItems -> Constr 1 []
  ConstrFields c -> Constr 2 [I c]
  LargeConstrFields r l m -> Constr 3 [B r, I l, I m]
  MapEntries r -> Constr 4 [I r]
  Folding open folded -> Constr 5 [frameD open, seqD folded]

entryD :: Entry -> Data
entryD = \case
  Item s -> Constr 0 [summD s]
  Parent f -> Constr 1 [frameD f]

-- | The hash chain of entries as @Data@, top first, above a base.
chainOf :: [Data] -> ByteString -> ByteString
chainOf entries base = foldr (\e rest -> blake (serialise e <> rest)) base entries

-- | A state as the @Progress@ of a run.
progressD :: State -> Data
progressD = \case
  Advanced at frame stack -> Constr 0 [I at, frameD frame, List (entryD <$> stack)]
  Finished s -> Constr 1 [summD s]

refusedD, unreadableD :: Data
refusedD = Constr 2 []
unreadableD = Constr 2 []

-- | A @Walk@: an offset, a frame and the chain of a stack above a base.
walkD :: Integer -> Frame -> ByteString -> Data
walkD at frame root = Constr 0 [I at, frameD frame, B root]

-- | A state as the @Outcome@ of a resume whose stack is whole above an empty base.
outcomeD :: State -> Data
outcomeD = \case
  Advanced at frame stack -> Constr 0 [walkD at frame (chainOf (entryD <$> stack) "")]
  Finished s -> Constr 1 [summD s]

-- | Whether a value holds a byte string or a magnitude of over 64 bytes, which a window streams.
hasLongLeaf :: Data -> Bool
hasLongLeaf = \case
  Constr _ fs -> any hasLongLeaf fs
  Map ps -> or [hasLongLeaf k || hasLongLeaf v | (k, v) <- ps]
  List xs -> any hasLongLeaf xs
  I n -> abs n >= 2 ^ (512 :: Int) && n /= -(2 ^ (512 :: Int))
  B b -> BS.length b > 64

{- | The states of a walk of a value's bytes that start at an offset, from the
@Root@ frame over an empty stack: before any step, then after each. A leaf, an
empty list or map and a constructor of no fields take one step; a container
takes one to open, its items, one to close (a map closes with its last
value), one per item or entry to fold and one to complete.
-}
trace :: Integer -> Data -> [State]
trace start value = Advanced start Root [] : visit value start Root []
  where
    complete s after frame stack = case frame of
      Root -> Finished s
      MapEntries 1 -> Advanced after (Folding (MapEntries 0) noPairs) (Item s : stack)
      MapEntries r -> Advanced after (MapEntries (r - 1)) (Item s : stack)
      _ -> Advanced after frame (Item s : stack)
    visit d at frame stack = case d of
      List xs@(_ : _) -> container d ListItems 0 xs at frame stack
      Constr c fs@(_ : _)
        | c <= 6 -> container d (ConstrFields c) 2 fs at frame stack
        | c <= 127 -> container d (ConstrFields c) 3 fs at frame stack
        | otherwise -> container d (LargeConstrFields (chunkHash (uint c)) (len (uint c)) 5) (3 + len (uint c)) fs at frame stack
      Map ps@(_ : _) ->
        let opened = Advanced (at + len (cborHead 5 (toInteger (length ps)))) (MapEntries (2 * toInteger (length ps))) (Parent frame : stack)
            read = items (concat [[k, v] | (k, v) <- ps]) opened
            (after, _) = position (last (opened : read))
            folds = [Advanced after (Folding (MapEntries 0) (commitPairs (drop (length ps - j) ps))) (keep (2 * (length ps - j))) | j <- [1 .. length ps]]
            keep n = reverse (take n (concat [[Item (summary k), Item (summary v)] | (k, v) <- ps])) <> (Parent frame : stack)
         in opened : read <> folds <> [complete (summary d) after frame stack]
      _ -> [complete (summary d) (at + len (serialise d)) frame stack]
    container d opened header xs at frame stack =
      let begun = Advanced (at + header + 1) opened (Parent frame : stack)
          read = items xs begun
          (before, kept) = position (last (begun : read))
          after = before + 1
          folds = [Advanced after (Folding opened (commit (drop (length xs - j) xs))) (drop j kept) | j <- [0 .. length xs]]
       in begun : read <> folds <> [complete (summary d) after frame stack]
    position = \case
      Advanced at _ stack -> (at, stack)
      Finished _ -> error "an item completes the root"
    items xs from = drop 1 (scanl' xs from)
    scanl' [] from = [from]
    scanl' (x : xs) from = case from of
      Advanced at frame stack -> let steps = visit x at frame stack in from : init steps <> scanl' xs (last steps)
      Finished _ -> error "an item completes the root"

-- Frontiers -----------------------------------------------------------------------

-- | A byte string cut into the flat tree's chunks.
chunksOf :: ByteString -> [ByteString]
chunksOf b
  | BS.length b <= 4095 = [b]
  | otherwise = BS.take 4095 b : chunksOf (BS.drop 4095 b)

{- | The frontier of chunks appended in order: a peak per set bit of their
count, smallest first, each the flat root of the chunks it covers.
-}
frontierD :: [ByteString] -> Data
frontierD chunks = Constr 0 [I (toInteger count), I (sum (len <$> chunks)), List (peaks 0 (reverse chunks))]
  where
    count = length chunks
    peaks :: Int -> [ByteString] -> [Data]
    peaks height rest
      | height > 20 = []
      | testBit count height =
          let (mine, others) = splitAt (2 ^ height) rest
              covered = BS.concat (reverse mine)
           in Constr 0 [I (toInteger height), B (blobRoot covered), I (len covered)] : peaks (height + 1) others
      | otherwise = peaks (height + 1) rest

-- Heads ---------------------------------------------------------------------------

-- | The minimal head at an offset of bytes cut at @end@: major type, argument (-1 when indefinite), next offset.
headOf :: ByteString -> Integer -> Integer -> Maybe (Integer, Integer, Integer)
headOf bytes at end
  | at >= end = Nothing
  | info < 24 = Just (major, info, at + 1)
  | info == 31 = Just (major, -1, at + 1)
  | info > 27 = Nothing
  | at + 1 + width > end = Nothing
  | value < least = Nothing
  | otherwise = Just (major, value, at + 1 + width)
  where
    first = toInteger (BS.index bytes (fromInteger at))
    (major, info) = first `divMod` 32
    width = 2 ^ (info - 24)
    least = [24, 256, 65536, 2 ^ (32 :: Int)] !! fromInteger (info - 24)
    value = BS.foldl' (\acc w -> acc * 256 + toInteger w) 0 (BS.take (fromInteger width) (BS.drop (fromInteger at + 1) bytes))

-- Values --------------------------------------------------------------------------

u32, u64 :: Integer
u32 = 2 ^ (32 :: Int) - 1
u64 = 2 ^ (64 :: Int) - 1

-- | @block@ of the Aiken tests: the bytes 1, 2, ... of a length.
block :: Int -> ByteString
block n = BS.pack [fromIntegral i | i <- [1 .. n]]

{- | Integers at every CBOR width and both signs; bignums on both sides of the
64-byte magnitude; negative ones whose magnitude is all @ff@ (one word more
when the bytes fill their words) and one off.
-}
integers :: [Integer]
integers =
  [0, 1, -1, 23, -24, 24, -25, 255, -256, 256, -257, 65535, 65536, -65537, u32, u32 + 1, -u32 - 2, u64, -u64 - 1, u64 + 1, -u64 - 2]
    <> [2 ^ (8 * k :: Int) | k <- [9, 32, 63, 64, 65, 200]]
    <> [-(2 ^ (8 * k :: Int)) - 1 | k <- [9, 64, 65, 500]]
    <> [-(2 ^ (8 * k :: Int)) | k <- [9, 16, 63, 64, 65, 72, 128, 130]]
    <> [-(2 ^ (8 * k :: Int)) + 1 | k <- [16, 64, 72, 128]]
    <> [2 ^ (512 :: Int) - 1, 2 ^ (1000 :: Int), -(2 ^ (2000 :: Int))]

-- | Byte strings at the chunk edges of the CBOR and of the flat tree.
byteLengths :: [Int]
byteLengths = [0, 1, 23, 24, 63, 64, 65, 87, 88, 127, 128, 129, 191, 192, 193, 200, 4095, 4096, 4097, 5000, 8190, 8191, 12285, 16380, 16381, 16384]

-- | One value of each shape and nesting; the vectors of the Aiken unit tests are among them.
shapes :: [Data]
shapes =
  [Constr c fs | c <- [0, 6, 7, 23, 24, 127, 128, 255, 256, 1280, 65536, u32, u32 + 1, u64], fs <- [[], fields]]
    <> [ Constr 121 [List [], Map []]
       , Constr 3 [Constr 0 [Constr 1 [I (-5)]], B (block 70)]
       , Map []
       , Map [(I 0, I 1)]
       , Map [(I 1, I 2), (I 1, I 3)]
       , Map [(B "\x11", I 1), (B "", I 2)]
       , Map [(I k, B (block (fromInteger k))) | k <- [1 .. 24]]
       , Map [(I k, I k) | k <- [0 .. 22]]
       , Map [(I k, I k) | k <- [0 .. 24]]
       , Map [(List [I 1], Map []), (I 0, Map [(I 2, flat 3)])]
       , List []
       , List [I 1]
       , List [List [List []], Map [(List [], Constr 0 [])]]
       , flat 30
       , nested 1
       , nested 25
       , mixed
       ]
    <> (I <$> integers)
    <> [B (block n) | n <- byteLengths]
  where
    fields = [I 1, B (block 3), List []]
    flat n = List (replicate n (I 0))
    nested :: Int -> Data
    nested depth = if depth == 0 then I 0 else List [nested (depth - 1)]
    mixed =
      Constr
        1280
        [ Map [(B (block 70), nested 4), (I (2 ^ (64 :: Int)), Constr 2 [flat 5])]
        , I (-(2 ^ (512 :: Int)))
        , Constr u64 [nested 3]
        ]

-- | Values with a label each: their shape, and their place in the list.
labelled :: [Data] -> [(String, Data)]
labelled ds = [("shape " <> show k <> ", " <> describe d, d) | (k, d) <- zip [0 :: Int ..] ds]
  where
    describe = \case
      Constr c fs -> "constructor " <> intLabel c <> " of " <> show (length fs) <> " fields"
      Map ps -> "map of " <> show (length ps)
      List xs -> "list of " <> show (length xs)
      I n -> "integer " <> intLabel n
      B b -> "bytes of " <> show (BS.length b)
    intLabel n = if abs n < 2 ^ (70 :: Int) then show n else (if n < 0 then "-" else "") <> "2^" <> show (bitLength (abs n) - 1) <> "+"

{- | A deterministic sweep of generated values (the generator of
@tests/Kernels/CekData.hs@, its constructor indices kept within 64 bits, which
is what the walks read).
-}
sweep :: [Data]
sweep = take 300 (unfoldr (Just . value 3) 0x5eed)
  where
    next :: Word64 -> Word64
    next s = s * 6364136223846793005 + 1442695040888963407
    pick :: Word64 -> Int -> Int
    pick s n = fromIntegral ((s `shiftR` 33) `mod` fromIntegral n)
    value :: Int -> Word64 -> (Data, Word64)
    value depth s0 =
      let s = next s0
       in case pick s (if depth == 0 then 2 else 5) of
            0 -> (I (signed s (magnitude s)), next s)
            1 -> (B (BS.take (sizes !! pick (next s) (length sizes)) (BS.pack [fromIntegral (i * 7 + 3) | i <- [0 :: Int .. 4199]])), next (next s))
            2 -> let (fs, s') = many (depth - 1) s in (Constr (tags !! pick (next s) (length tags)) fs, s')
            3 -> let (xs, s') = many (depth - 1) s in (List xs, s')
            _ ->
              let (ks, s1) = many (depth - 1) s
                  (vs, s2) = manyN (length ks) (depth - 1) s1
               in (Map (zip ks vs), s2)
    many depth s = manyN (pick (next (next s)) 4) depth (next (next (next s)))
    manyN :: Int -> Int -> Word64 -> ([Data], Word64)
    manyN 0 _ s = ([], s)
    manyN k depth s = let (x, s') = value depth s; (xs, s'') = manyN (k - 1) depth s' in (x : xs, s'')
    magnitude s = [0, 23, 24, 255, 256, 65535, 65536, u32, u32 + 1, u64, u64 + 1, 2 ^ (300 :: Int), 2 ^ (520 :: Int) + 12345] !! pick (next s) 13
    signed s m = if pick (next (next s)) 2 == 0 then m else -m - 1
    sizes = [0, 1, 23, 24, 63, 64, 65, 100, 128, 200, 4095, 4096]
    tags = [0, 1, 6, 7, 100, 127, 128, 1000, 2 ^ (32 :: Int), u64]
