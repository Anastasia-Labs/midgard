{-# LANGUAGE MultiWayIf #-}

{- | 'Midgard.Lib.CanonicalPlutusData' against
@midgard/canonical_plutus_data_stream_v1@, through the probes of
@tests/fixtures/aiken-kernel-probes@.

Two things here fix expected values apart from the port and the Aiken code:

* 'canonical', the definition itself: a lenient CBOR reader of Plutus data
  (any head width, definite or indefinite strings, lists and maps), then
  @serialiseData@ of what it read must give the same bytes back. It decides
  every verdict on a whole span.
* 'model', a plain reading of the stream's rules as a Haskell function, which
  gives the paused states. It is held to 'canonical' on several thousand
  spans, whole and resumed, before any probe case relies on it.

The vectors with a fixed verdict are those of
@canonical-plutus-data-stream-v1.test.ak@ and
@canonical-plutus-data-v1.test.ak@, and hand-made ones at each boundary.
-}
module Kernels.CanonicalPlutusData (tests) where

import Control.Monad (forM_, unless)
import Data.Bits (complementBit, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Char8 qualified as Char8
import Midgard.Lib.CanonicalPlutusData
import Midgard.Lib.Data (pat, pconstr, pconstrOf)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List, Map))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase)
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..), probe)

-- Bytes -------------------------------------------------------------------------

-- | Bytes from hex, spaces ignored.
h :: String -> ByteString
h = either error id . Base16.decode . Char8.pack . filter (/= ' ')

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

-- | The @serialiseData@ builtin.
serialise :: Data -> ByteString
serialise = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

bigEndian :: ByteString -> Integer
bigEndian = BS.foldl' (\acc b -> acc * 256 + toInteger b) 0

len :: ByteString -> Integer
len = toInteger . BS.length

-- The definition -----------------------------------------------------------------

-- | A head: the major type, its argument (none for the indefinite form), the rest.
headOf :: ByteString -> Maybe (Integer, Maybe Integer, ByteString)
headOf bs = do
  (b, rest) <- BS.uncons bs
  let major = toInteger (b `shiftR` 5)
      info = b .&. 31
  if
    | info < 24 -> Just (major, Just (toInteger info), rest)
    | info < 28 -> do
        let width = 2 ^ (info - 24)
        if BS.length rest < width then Nothing else Just (major, Just (bigEndian (BS.take width rest)), BS.drop width rest)
    | info == 31 -> Just (major, Nothing, rest)
    | otherwise -> Nothing

-- | Items up to a break.
toBreak :: (ByteString -> Maybe (a, ByteString)) -> ByteString -> Maybe ([a], ByteString)
toBreak one bs = case BS.uncons bs of
  Just (0xff, rest) -> Just ([], rest)
  _ -> do
    (x, rest) <- one bs
    (xs, rest') <- toBreak one rest
    Just (x : xs, rest')

-- | A number of items. The count may be absurd; the input runs out first.
counted :: Integer -> (ByteString -> Maybe (a, ByteString)) -> ByteString -> Maybe ([a], ByteString)
counted 0 _ bs = Just ([], bs)
counted n one bs = do
  (x, rest) <- one bs
  (xs, rest') <- counted (n - 1) one rest
  Just (x : xs, rest')

byteString :: ByteString -> Maybe (ByteString, ByteString)
byteString bs = do
  (major, argument, rest) <- headOf bs
  case (major, argument) of
    (2, Just n) | n <= len rest -> Just (BS.splitAt (fromInteger n) rest)
    (2, Nothing) -> do
      (chunks, rest') <- toBreak definite rest
      Just (BS.concat chunks, rest')
    _ -> Nothing
  where
    definite chunk = do
      (2, Just n, rest) <- headOf chunk
      if n <= len rest then Just (BS.splitAt (fromInteger n) rest) else Nothing

listOf :: ByteString -> Maybe ([Data], ByteString)
listOf bs = do
  (major, argument, rest) <- headOf bs
  case (major, argument) of
    (4, Just n) -> counted n dataItem rest
    (4, Nothing) -> toBreak dataItem rest
    _ -> Nothing

{- | One item of Plutus data in any spelling the ledger's decoder could be
asked to read, and the rest. A constructor's alternative under tag 102 is an
unsigned integer below @2^64@, as that decoder insists.
-}
dataItem :: ByteString -> Maybe (Data, ByteString)
dataItem bs = do
  (major, argument, rest) <- headOf bs
  case (major, argument) of
    (0, Just n) -> Just (I n, rest)
    (1, Just n) -> Just (I (-1 - n), rest)
    (2, _) -> wrap B (byteString bs)
    (4, _) -> wrap List (listOf bs)
    (5, Just n) -> wrap Map (counted n pair rest)
    (5, Nothing) -> wrap Map (toBreak pair rest)
    (6, Just tag)
      | tag == 2 -> wrap (I . bigEndian) (byteString rest)
      | tag == 3 -> wrap (\m -> I (-1 - bigEndian m)) (byteString rest)
      | 121 <= tag && tag <= 127 -> wrap (Constr (tag - 121)) (listOf rest)
      | 1280 <= tag && tag <= 1400 -> wrap (Constr (tag - 1280 + 7)) (listOf rest)
      | tag == 102 -> do
          (4, pair', afterPair) <- headOf rest
          (0, Just alternative, afterAlternative) <- headOf afterPair
          (fields, afterFields) <- listOf afterAlternative
          case pair' of
            Just 2 -> Just (Constr alternative fields, afterFields)
            Nothing -> do
              (0xff, afterBreak) <- BS.uncons afterFields
              Just (Constr alternative fields, afterBreak)
            _ -> Nothing
    _ -> Nothing
  where
    wrap f = fmap (\(x, rest) -> (f x, rest))
    pair entry = do
      (k, rest) <- dataItem entry
      (v, rest') <- dataItem rest
      Just ((k, v), rest')

-- | Whether the bytes are exactly what @serialiseData@ writes for a value.
canonical :: ByteString -> Bool
canonical bs = case dataItem bs of
  Just (d, rest) -> BS.null rest && serialise d == bs
  Nothing -> False

-- The stream, read plainly --------------------------------------------------------

data Frame = ListF Bool | MapF Integer | ChunksF Integer Bool
  deriving stock (Eq, Show)

data Outcome = Canonical | NonCanonical | Paused Integer [Frame] Integer
  deriving stock (Eq, Show)

-- | The arguments of @run_v1@.
data Run = Run
  { bytes :: ByteString
  , full :: Bool
  , rootStart :: Integer
  , offset :: Integer
  , frames :: [Frame]
  , tailRoot :: ByteString
  , budget :: Integer
  }

stackRoot :: [Frame] -> ByteString -> ByteString
stackRoot fs root = foldr (\f rest -> blake (serialise (frameD f) <> rest)) root fs

-- | @run_v1@; 'Nothing' where a byte is read outside the window, which fails.
model :: Run -> Maybe Outcome
model r = go r.offset r.frames 0
  where
    limit = len r.bytes
    lastStart = if r.full then limit else limit - 67
    at i
      | 0 <= i && i < limit = Just (toInteger (BS.index r.bytes (fromInteger i)))
      | otherwise = Nothing
    no = Just NonCanonical
    go o fs nodes
      | null fs && r.tailRoot /= "" = pause
      | null fs && o > r.rootStart = Just (if r.full && o == limit then Canonical else NonCanonical)
      | nodes >= r.budget || o > lastStart = pause
      | otherwise = case fs of
          [] -> item o fs next
          MapF 0 : rest -> next o rest
          MapF n : rest -> item o (MapF (n - 1) : rest) next
          ListF started : rest
            | o >= limit -> no
            | otherwise -> do
                b <- at o
                if
                  | b == 0xff -> if started then next (o + 1) rest else no
                  | otherwise -> item o (ListF True : rest) next
          ChunksF seen leading : rest
            | o >= limit -> no
            | otherwise -> do
                first <- at o
                if
                  | first == 0xff -> if seen >= 2 then next (o + 1) rest else no
                  | first `div` 32 /= 2 -> no
                  | otherwise -> hd o first $ \past n ->
                      if
                        | n == 64 -> do
                            ok <- if past + n <= limit then (\b -> not leading || b /= 0) <$> at past else Just False
                            if ok then next (past + n) (ChunksF (seen + 1) False : rest) else no
                        | n > 0 && n < 64 && seen >= 1 && past + n < limit -> do
                            b <- at (past + n)
                            if b == 0xff then next (past + n + 1) rest else no
                        | otherwise -> no
      where
        pause = Just (Paused o fs nodes)
        next o' fs' = go o' fs' (nodes + 1)
    hd o first k
      | info <= 23 = k (o + 1) info
      | info == 24 = if o + 1 >= limit then no else at (o + 1) >>= \v -> if v >= 24 then k (o + 2) v else no
      | info == 25 = wide 2 0x100
      | info == 26 = wide 4 0x10000
      | info == 27 = wide 8 0x100000000
      | otherwise = no
      where
        info = first `mod` 32
        wide width least
          | o + width >= limit = no
          | otherwise =
              let v = bigEndian (BS.take (fromInteger width) (BS.drop (fromInteger o + 1) r.bytes))
               in if v >= least then k (o + width + 1) v else no
    listOpen o fs next
      | o >= limit = no
      | otherwise =
          at o >>= \case
            0x80 -> next (o + 1) fs
            0x9f -> next (o + 1) (ListF False : fs)
            _ -> no
    item o fs next
      | o >= limit = no
      | otherwise = do
          first <- at o
          case first `div` 32 of
            major | major <= 1 -> hd o first $ \past _ -> next past fs
            2
              | first == 0x5f -> next (o + 1) (ChunksF 0 False : fs)
              | otherwise -> hd o first $ \past n -> if n <= 64 && past + n <= limit then next (past + n) fs else no
            4 -> listOpen o fs next
            5 -> hd o first $ \past n -> next past (if n == 0 then fs else MapF (2 * n) : fs)
            6 -> hd o first $ \past tag ->
              if
                | (121 <= tag && tag <= 127) || (1280 <= tag && tag <= 1400) -> listOpen past fs next
                | tag == 102 ->
                    if past + 1 >= limit
                      then no
                      else do
                        pair <- at past
                        alternativeHead <- at (past + 1)
                        if pair /= 0x82 || alternativeHead `div` 32 /= 0
                          then no
                          else hd (past + 1) alternativeHead $ \past' alternative ->
                            if alternative >= 128 then listOpen past' fs next else no
                | tag == 2 || tag == 3 ->
                    if past >= limit
                      then no
                      else do
                        m <- at past
                        if
                          | m `div` 32 /= 2 -> no
                          | m == 0x5f -> next (past + 1) (ChunksF 0 True : fs)
                          | otherwise -> hd past m $ \start n ->
                              if n >= 9 && n <= 64 && start + n <= limit
                                then at start >>= \b -> if b /= 0 then next (start + n) fs else no
                                else no
                | otherwise -> no
            _ -> no

-- | The whole span in one window with budget to spare.
whole :: ByteString -> Run
whole bs = Run bs True 0 0 [] "" 1_000_000

{- | A span read as a resumable proof reads it (@data-stream-driver.ak@): it
sits at @start@ in a carrier, each call sees two @chunk@-byte chunks from the
one holding the cursor, runs @budget@ nodes and reveals @reveal@ frames. Every
call with its outcome, the last being the verdict.
-}
drive :: ByteString -> Integer -> Integer -> Integer -> Integer -> Int -> [(Run, Outcome)]
drive carrier start spanLength chunk nodeBudget reveal = go start []
  where
    end = start + spanLength
    go cursor stack =
      let base = min cursor (len carrier - 1) `div` chunk * chunk
          windowEnd = min (base + 2 * chunk) (len carrier)
          isFull = windowEnd >= end
          window = BS.take (fromInteger ((if isFull then end else windowEnd) - base)) (BS.drop (fromInteger base) carrier)
          (revealed, hidden) = splitAt reveal stack
          call = Run window isFull (start - base) (cursor - base) revealed (stackRoot hidden "") nodeBudget
       in case model call of
            Nothing -> error "the driven stream fails"
            Just outcome@(Paused o fs nodes)
              | nodes > 0 -> (call, outcome) : go (base + o) (fs <> hidden)
              | otherwise -> error "the driven stream makes no progress"
            Just verdict -> [(call, verdict)]

-- | A span between two bytes of a carrier, as the Aiken tests drive it.
driven :: Integer -> Integer -> Int -> ByteString -> [(Run, Outcome)]
driven chunk nodeBudget reveal bs = drive ("\x5a" <> bs <> "\xa5") 1 (len bs) chunk nodeBudget reveal

-- Data as the probes read it -------------------------------------------------------

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

frameD :: Frame -> Data
frameD = \case
  ListF started -> Constr 0 [boolD started]
  MapF remaining -> Constr 1 [I remaining]
  ChunksF seen leading -> Constr 2 [I seen, boolD leading]

framesD :: [Frame] -> Data
framesD = List . fmap frameD

outcomeD :: Outcome -> Data
outcomeD = \case
  Canonical -> Constr 0 []
  NonCanonical -> Constr 1 []
  Paused o fs nodes -> Constr 2 [I o, framesD fs, I nodes]

verdictOf :: Bool -> Outcome
verdictOf ok = if ok then Canonical else NonCanonical

runArgs :: Run -> [Data]
runArgs r = [B r.bytes, boolD r.full, I r.rootStart, I r.offset, framesD r.frames, B r.tailRoot, I r.budget]

-- Vectors --------------------------------------------------------------------------

-- | 64 bytes that start with a byte that is not zero.
x64 :: ByteString
x64 = BS.pack [0xa0 .. 0xdf]

fullChunk :: ByteString
fullChunk = h "5840" <> x64

-- | The Aiken tests' spans with the verdicts they pin.
goldens :: [(String, ByteString, Bool)]
goldens =
  [(s, h s, True) | s <- ["00", "9f00ff", "a10000", "d87980", "d8799f0102ff", "a0", "80"]]
    <> [(s, h s, False) | s <- ["9fff", "d8799fff", "bf00ff", "8100", "0000", "9f00", "a100", "1800"]]
    <> [ (s, h s, True)
       | s <- ["c249010000000000000000", "c349010000000000000000", "c24affffffffffffffffffff", "d86682188080", "d8668218809f00ff", "d8668219ffff80"]
       ]
    <> [ (s, h s, False)
       | s <-
          [ "c240"
          , "c24101"
          , "c248ffffffffffffffff"
          , "c249000100000000000000"
          , "c25f49010000000000000000ff"
          , "d866820080"
          , "d86682187f80"
          , "d8668218808100"
          , "1817"
          , "5fff"
          , "d8798100"
          , "bf0000ff"
          , "6161"
          , "f5"
          , "c11a514b67b0"
          , "18"
          , ""
          ]
       ]
    <> [ ("65 bytes, definite, of the Aiken test", h "5841" <> long65, False)
       , ("65 bytes, as the builtin writes them", serialise (B long65), True)
       ]
  where
    long65 = BS.pack [0 .. 64]

-- | Hand-made spans at each boundary of the grammar, with the verdict expected.
boundaries :: [(String, ByteString, Bool)]
boundaries =
  -- Constructor tags.
  [ ("tag 120", h "d87880", False)
  , ("tag 121", h "d87980", True)
  , ("tag 127", h "d87f80", True)
  , ("tag 128", h "d88080", False)
  , ("tag 1279", h "d904ff80", False)
  , ("tag 1280", h "d9050080", True)
  , ("tag 1400", h "d9057880", True)
  , ("tag 1401", h "d9057980", False)
  , ("tag 121 under a two-byte head", h "d9007980", False)
  , ("tag 1280 under a four-byte head", h "da0000050080", False)
  , ("tag 24, the least of d8", h "d81880", False)
  , ("tag 23 under d8", h "d81780", False)
  , ("tag 121 over an integer", h "d87900", False)
  , ("tag 121 over nothing", h "d879", False)
  , ("tag 121 over a map", h "d879a0", False)
  , ("d8 alone", h "d8", False)
  , ("d9 05 alone", h "d905", False)
  , ("tag 102, alternative 23", h "d866821780", False)
  , ("tag 102, alternative 127", h "d86682187f80", False)
  , ("tag 102, alternative 128", h "d86682188080", True)
  , ("tag 102, alternative 255", h "d8668218ff80", True)
  , ("tag 102, alternative 256", h "d86682190100 80", True)
  , ("tag 102, alternative 255 under 19", h "d866821900ff80", False)
  , ("tag 102, alternative 65536", h "d866821a0001000080", True)
  , ("tag 102, alternative 2^32", h "d866821b000000010000000080", True)
  , ("tag 102, alternative 2^64 - 1", h "d866821bffffffffffffffff80", True)
  , ("tag 102, alternative -1", h "d866822080", False)
  , ("tag 102, alternative -129", h "d86682388080", False)
  , ("tag 102, alternative a bignum", h "d86682c24901000000000000000080", False)
  , ("tag 102, alternative a byte string", h "d86682418080", False)
  , ("tag 102, alternative under 1f", h "d866821f80", False)
  , ("tag 102 over an array of three", h "d86683188080", False)
  , ("tag 102 over an indefinite array", h "d8669f188080ff", False)
  , ("tag 102 with fields", h "d8668218809f00ff", True)
  , ("tag 102 with definite fields", h "d8668218808100", False)
  , ("tag 102 with unstarted fields", h "d8668218809fff", False)
  , ("tag 102 without fields", h "d866821880", False)
  , ("tag 102 cut in the alternative", h "d8668218", False)
  , ("tag 102 cut after 82", h "d86682", False)
  , ("tag 102 alone", h "d866", False)
  , ("tag 102 under a two-byte head", h "d9006682188080", False)
  , -- Integers.
    ("23", h "17", True)
  , ("24", h "1818", True)
  , ("23 under 18", h "1817", False)
  , ("255", h "18ff", True)
  , ("256", h "190100", True)
  , ("255 under 19", h "1900ff", False)
  , ("0 under 19", h "190000", False)
  , ("65535", h "19ffff", True)
  , ("65536", h "1a00010000", True)
  , ("65535 under 1a", h "1a0000ffff", False)
  , ("2^32 - 1", h "1affffffff", True)
  , ("2^32", h "1b0000000100000000", True)
  , ("2^32 - 1 under 1b", h "1b00000000ffffffff", False)
  , ("2^64 - 1", h "1bffffffffffffffff", True)
  , ("-24", h "37", True)
  , ("-25", h "3818", True)
  , ("-24 under 38", h "3817", False)
  , ("-257", h "390100", True)
  , ("-256 under 39", h "3900ff", False)
  , ("-65537", h "3a00010000", True)
  , ("-65536 under 3a", h "3a0000ffff", False)
  , ("-2^32 - 1", h "3b0000000100000000", True)
  , ("-2^32 under 3b", h "3b00000000ffffffff", False)
  , ("-2^64", h "3bffffffffffffffff", True)
  , ("1c", h "1c", False)
  , ("1d and a byte", h "1d00", False)
  , ("1e", h "1e", False)
  , ("1f", h "1f", False)
  , ("3c", h "3c", False)
  , ("3f", h "3f", False)
  , ("19 cut", h "1901", False)
  , ("1a cut", h "1a000100", False)
  , ("1b cut", h "1b00000001000000", False)
  , ("a list holding 1a cut by one", h "9f1affffff", False)
  , ("a list holding 1b cut by one", h "9f1bffffffffffffff", False)
  , -- Bignums.
    ("a magnitude of 8 bytes", h "c248ffffffffffffffff", False)
  , ("a magnitude of 9 bytes", h "c249010000000000000000", True)
  , ("a magnitude of 9 bytes, the first zero", h "c2490001000000000000ff", False)
  , ("a negative magnitude of 9 bytes, the first zero", h "c3490001000000000000ff", False)
  , ("a magnitude of 9 bytes under 58", h "c25809010000000000000000", False)
  , ("a magnitude of 23 bytes", h "c257" <> BS.take 23 x64, True)
  , ("a magnitude of 24 bytes", h "c25818" <> BS.take 24 x64, True)
  , ("a magnitude of 64 bytes", h "c2" <> fullChunk, True)
  , ("a magnitude of 64 bytes, the first zero", h "c25840" <> BS.replicate 64 0, False)
  , ("a magnitude of 64 bytes cut by one", h "c25840" <> BS.take 63 x64, False)
  , ("a magnitude of 65 bytes, definite", h "c25841" <> x64 <> h "00", False)
  , ("a magnitude of 65 bytes", h "c25f" <> fullChunk <> h "4100ff", True)
  , ("a negative magnitude of 65 bytes", h "c35f" <> fullChunk <> h "4100ff", True)
  , ("a magnitude of 65 bytes, the first zero", h "c25f5840" <> BS.replicate 64 0 <> h "4100ff", False)
  , ("a magnitude of 128 bytes", h "c25f" <> fullChunk <> fullChunk <> h "ff", True)
  , ("a magnitude of 128 bytes, the second chunk's first zero", h "c25f" <> fullChunk <> h "5840" <> BS.replicate 64 0 <> h "ff", True)
  , ("a magnitude of 64 bytes, chunked", h "c25f" <> fullChunk <> h "ff", False)
  , ("an empty chunked magnitude", h "c25fff", False)
  , ("a chunked magnitude cut after 5f", h "c25f", False)
  , ("tag 2 over an integer", h "c200", False)
  , ("tag 2 over a list", h "c29f00ff", False)
  , ("tag 2 over text", h "c26161", False)
  , ("tag 2 alone", h "c2", False)
  , ("tag 3 alone", h "c3", False)
  , ("tag 2 under d8", h "d80249010000000000000000", False)
  , ("tag 4", h "c449010000000000000000", False)
  , ("tag 0", h "c000", False)
  , ("tag 1", h "c100", False)
  , -- Byte strings.
    ("no bytes", h "40", True)
  , ("23 bytes", h "57" <> BS.take 23 x64, True)
  , ("23 bytes under 58", h "5817" <> BS.take 23 x64, False)
  , ("24 bytes", h "5818" <> BS.take 24 x64, True)
  , ("64 bytes", fullChunk, True)
  , ("64 bytes cut by one", h "5840" <> BS.take 63 x64, False)
  , ("64 bytes under 59", h "590040" <> x64, False)
  , ("65 bytes, definite", h "5841" <> x64 <> h "00", False)
  , ("256 bytes, definite", h "590100" <> BS.replicate 256 1, False)
  , ("5a, 5b, 5c", h "5c", False)
  , ("64 bytes, chunked", h "5f" <> fullChunk <> h "ff", False)
  , ("65 bytes", h "5f" <> fullChunk <> h "4100ff", True)
  , ("65 bytes without the break", h "5f" <> fullChunk <> h "4100", False)
  , ("65 bytes, the break replaced", h "5f" <> fullChunk <> h "410000", False)
  , ("87 bytes", h "5f" <> fullChunk <> h "57" <> BS.take 23 x64 <> h "ff", True)
  , ("87 bytes, the last chunk under 58", h "5f" <> fullChunk <> h "5817" <> BS.take 23 x64 <> h "ff", False)
  , ("127 bytes", h "5f" <> fullChunk <> h "583f" <> BS.take 63 x64 <> h "ff", True)
  , ("128 bytes", h "5f" <> fullChunk <> fullChunk <> h "ff", True)
  , ("128 bytes without the break", h "5f" <> fullChunk <> fullChunk, False)
  , ("129 bytes", h "5f" <> fullChunk <> fullChunk <> h "4100ff", True)
  , ("an empty chunked string", h "5fff", False)
  , ("5f alone", h "5f", False)
  , ("a first chunk of one byte", h "5f41aaff", False)
  , ("an empty last chunk", h "5f" <> fullChunk <> h "40ff", False)
  , ("two short chunks", h "5f" <> fullChunk <> h "41aa41bbff", False)
  , ("a short chunk before a full one", h "5f583f" <> BS.take 63 x64 <> fullChunk <> h "ff", False)
  , ("a short chunk between full ones", h "5f" <> fullChunk <> h "41aa" <> fullChunk <> h "ff", False)
  , ("a full chunk under 59", h "5f" <> fullChunk <> h "590040" <> x64 <> h "ff", False)
  , ("a chunk of 65 bytes", h "5f" <> fullChunk <> h "5841" <> x64 <> h "00ff", False)
  , ("a chunked chunk", h "5f" <> fullChunk <> h "5f" <> fullChunk <> h "ffff", False)
  , ("an integer for a chunk", h "5f" <> fullChunk <> h "00ff", False)
  , ("text for a chunk", h "5f" <> fullChunk <> h "6161ff", False)
  , ("a full chunk cut by one", h "5f" <> fullChunk <> h "5840" <> BS.take 63 x64, False)
  , -- Lists.
    ("the empty list", h "80", True)
  , ("the empty list, indefinite", h "9fff", False)
  , ("one item", h "9f00ff", True)
  , ("one item, definite", h "8100", False)
  , ("one item without the break", h "9f00", False)
  , ("9f alone", h "9f", False)
  , ("an empty list in a list", h "9f80ff", True)
  , ("an unstarted list in a list", h "9f9fffff", False)
  , ("a list in a list", h "9f9f00ffff", True)
  , ("a list in a list, one break", h "9f9f00ff", False)
  , ("a list of 24 under 98", h "9818" <> BS.replicate 24 0, False)
  , ("a break alone", h "ff", False)
  , ("a break after a list", h "9f00ffff", False)
  , ("a break in a map", h "a100ff", False)
  , -- Maps.
    ("the empty map", h "a0", True)
  , ("the empty map, indefinite", h "bfff", False)
  , ("one entry", h "a10000", True)
  , ("one entry without its value", h "a100", False)
  , ("one entry, indefinite", h "bf0000ff", False)
  , ("two entries with one key", h "a200000001", True)
  , ("23 entries", h "b7" <> BS.replicate 46 0, True)
  , ("24 entries", h "b818" <> BS.replicate 48 0, True)
  , ("23 entries under b8", h "b817" <> BS.replicate 46 0, False)
  , ("256 entries", h "b90100" <> BS.replicate 512 0, True)
  , ("255 entries under b9", h "b900ff" <> BS.replicate 510 0, False)
  , ("24 entries, one value short", h "b818" <> BS.replicate 47 0, False)
  , ("the empty map under b8", h "b800", False)
  , ("2^64 - 1 entries and one of them", h "bbffffffffffffffff0000", False)
  , ("containers as key and value", h "a19f00ffa1d8798040", True)
  , ("an empty map and an empty list in a map", h "a1a080", True)
  , -- What is not Plutus data.
    ("empty text", h "60", False)
  , ("text", h "6161", False)
  , ("indefinite text", h "7fff", False)
  , ("false", h "f4", False)
  , ("null", h "f6", False)
  , ("a simple value", h "e0", False)
  , ("a half float", h "f97e00", False)
  , ("a double", h "fb3ff0000000000000", False)
  , ("the self-described tag", h "d9d9f700", False)
  , ("text in a list", h "9f60ff", False)
  , ("a simple value as a map key", h "a1f400", False)
  , -- Whole spans.
    ("nothing", "", False)
  , ("two items", h "0000", False)
  , ("a break after an item", h "00ff", False)
  , ("a list and an item", h "8000", False)
  , ("a constructor and a break", h "d87980ff", False)
  ]

-- | Values at each boundary, canonical as the builtin writes them.
written :: [(String, Data)]
written =
  [("the integer " <> label, I n) | (label, n) <- integers]
    <> [("the bytes of length " <> show n, B (BS.replicate n 0xab)) | n <- [0, 1, 23, 24, 63, 64, 65, 127, 128, 129, 192, 300]]
    <> [("the constructor " <> show a, Constr a []) | a <- alternatives]
    <> [("the constructor with fields " <> show a, Constr a [I 1, B "\x01"]) | a <- alternatives]
    <> [ ("a list of 30", List (I <$> [0 .. 29]))
       , ("a map of 30", Map [(I n, B "") | n <- [0 .. 29]])
       , ("empty collections together", List [List [], Map [], B "", Constr 0 [], Constr 200 []])
       , ("a map with equal keys out of order", Map [(I 2, I 0), (I 1, I 0), (I 2, I 1)])
       , ("lists 200 deep", iterate (\d -> List [d]) (I 0) !! 200)
       , ("constructors 60 deep", iterate (\d -> Constr 130 [d, I 1]) (List []) !! 60)
       , ("maps 40 deep, in the key", iterate (\d -> Map [(d, I 0)]) (I 0) !! 40)
       , ("maps 40 deep, in the value", iterate (\d -> Map [(I 0, d)]) (I 0) !! 40)
       , ("the small sample", small)
       , ("the long sample", long)
       ]
  where
    alternatives = [0, 6, 7, 127, 128, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int) - 1, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1]
    integers =
      concat
        [ [(label, n), ("-1 - " <> label, -1 - n)]
        | (label, n) <-
            [(show n, n) | n <- [0, 23, 24, 255, 256, 65_535, 65_536]]
              <> [ ("2^" <> show e <> (if d == 0 then "" else " - 1"), 2 ^ e - d)
                 | e <- [32, 64, 72, 504, 512, 520, 1024, 1032 :: Int]
                 , d <- [1, 0]
                 ]
        ]

{- | What @serialiseData@ writes for a constructor whose alternative the
ledger's decoder does not read back. Not canonical.
-}
unreadable :: [(String, ByteString, Bool)]
unreadable =
  [ ("the builtin's constructor 2^64", serialise (Constr (2 ^ (64 :: Int)) []), False)
  , ("the builtin's constructor -1", serialise (Constr (-1) []), False)
  ]

small, long :: Data
small = Constr 1 [I 300, B "abc", List [I (-5)], Map [(I 1, B "")], I (2 ^ (64 :: Int)), Constr 128 []]
long =
  Constr
    9
    [ B (BS.replicate 100 7)
    , List [I 1, Map [(B (BS.replicate 70 9), I (2 ^ (600 :: Int)))], Constr 200 [List []]]
    , I (-(2 ^ (70 :: Int)))
    , Map []
    , List []
    , B (BS.replicate 64 3)
    , I 65_536
    ]

-- | Every span above with its verdict.
vectors :: [(String, ByteString, Bool)]
vectors = goldens <> boundaries <> unreadable <> [(label, serialise d, True) | (label, d) <- written]

-- The sweep ------------------------------------------------------------------------

mix :: Integer -> Integer -> Integer
mix a b = z2 `xor` (z2 `shiftR` 31)
  where
    m = 2 ^ (64 :: Int)
    z0 = (a * 6_364_136_223_846_793_005 + b * 1_442_695_040_888_963_407 + 0x9e37_79b9_7f4a_7c15) `mod` m
    z1 = ((z0 `xor` (z0 `shiftR` 30)) * 0xbf58_476d_1ce4_e5b9) `mod` m
    z2 = ((z1 `xor` (z1 `shiftR` 27)) * 0x94d0_49bb_1331_11eb) `mod` m

pick :: Integer -> [a] -> a
pick seed xs = xs !! fromInteger (seed `mod` toInteger (length xs))

-- | A value from a seed, leaning on the boundaries of the grammar.
generated :: Integer -> Int -> Data
generated seed depth = case mix seed 0 `mod` (if depth <= 0 then 2 else 6) of
  0 -> I (pick (mix seed 1) [id, \n -> -1 - n] (pick (mix seed 2) [0, 1, 23, 24, 255, 256, 65_535, 65_536, 2 ^ (32 :: Int), 2 ^ (64 :: Int) - 1, 2 ^ (64 :: Int), 2 ^ (512 :: Int) - 1, 2 ^ (512 :: Int), 2 ^ (1030 :: Int) + 1]))
  1 -> B (BS.pack [fromInteger (mix seed (5 + i) `mod` 256) | i <- [1 .. pick (mix seed 1) [0, 1, 23, 24, 63, 64, 65, 100, 128, 130, 200]]])
  2 -> List kids
  3 -> Map [(generated (mix seed (20 + 2 * i)) (depth - 1), generated (mix seed (21 + 2 * i)) (depth - 1)) | i <- [1 .. size]]
  _ -> Constr (pick (mix seed 1) [0, 1, 6, 7, 127, 128, 255, 256, 65_536, 2 ^ (64 :: Int) - 1]) kids
  where
    size = mix seed 3 `mod` 4
    kids = [generated (mix seed (10 + i)) (depth - 1) | i <- [1 .. size]]

-- | One byte of a span replaced, removed, inserted or flipped, or the span cut.
mutated :: Integer -> ByteString -> ByteString
mutated seed bs = case mix seed 0 `mod` 8 of
  4 -> before <> BS.drop 1 after
  5 -> before <> BS.cons byte after
  6 -> before
  7 -> case BS.uncons after of
    Just (b, rest) -> before <> BS.cons (complementBit b (fromInteger (mix seed 3 `mod` 8))) rest
    Nothing -> bs
  _ -> before <> BS.cons byte (BS.drop 1 after)
  where
    (before, after) = BS.splitAt (fromInteger (mix seed 1 `mod` (len bs + 1))) bs
    byte =
      pick
        (mix seed 2)
        ([0x00, 0x17, 0x18, 0x19, 0x1b, 0x1f, 0x3f, 0x40, 0x41, 0x58, 0x5f, 0x66, 0x79, 0x80, 0x81, 0x82, 0x9f, 0xa0, 0xa1, 0xbf, 0xc2, 0xc3, 0xd8, 0xd9, 0xff] <> [fromInteger (mix seed 4 `mod` 256)])

-- | @values@ generated spans, each with @each@ mutations of it.
sweep :: Integer -> Integer -> [ByteString]
sweep values each =
  concat
    [ bs : [mutated (mix seed m) bs | m <- [1 .. each]]
    | seed <- [1 .. values]
    , let bs = serialise (generated seed 3)
    ]

-- The model against the definition ---------------------------------------------------

verdictBy :: [(Run, Outcome)] -> Outcome
verdictBy = snd . last

modelIsTheDefinition :: TestTree
modelIsTheDefinition =
  testGroup
    "the plain reading of the stream"
    [ testCase "gives every vector its verdict, as the definition does" $
        forM_ vectors $ \(label, bs, expected) -> do
          unless (canonical bs == expected) $ assertFailure ("the definition on " <> label)
          agree label bs
    , testCase "agrees with the definition on 12,400 generated and mutated spans, whole and resumed" $
        forM_ (zip [0 :: Int ..] (sweep 400 30)) $ \(i, bs) -> agree ("span " <> show i) bs
    , testCase "only pauses on a window that stops short of a canonical span" $
        forM_ [bs | (_, bs, True) <- vectors] $ \bs ->
          forM_ [0 .. BS.length bs - 1] $ \cut ->
            case model (whole bs) {bytes = BS.take cut bs, full = False} of
              Just (Paused {}) -> pure ()
              other -> assertFailure ("a window of " <> show cut <> " bytes of " <> show bs <> ": " <> show other)
    ]
  where
    agree label bs = do
      let expected = verdictOf (canonical bs)
      unless (model (whole bs) == Just expected) $ assertFailure ("whole: " <> label)
      unless (verdictBy (driven 68 1 1 bs) == expected) $ assertFailure ("one node a call: " <> label)
      unless (verdictBy (driven 70 3 100 bs) == expected) $ assertFailure ("three nodes a call: " <> label)
      unless (verdictBy (driven 200 7 2 bs) == expected) $ assertFailure ("seven nodes a call: " <> label)

-- Ports as the probes see them -------------------------------------------------------

bytesOut :: Term s PByteString -> Term s PData
bytesOut = pforgetData . pdata

intOut :: Term s PInteger -> Term s PData
intOut = pforgetData . pdata

int :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
int n xs = pasInt # pat n xs

str :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
str n xs = pasByteStr # pat n xs

items :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
items n xs = pasList # pat n xs

bool :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
bool n xs = pconstr (pat n xs) $ \index _ -> index #== 1

-- | @run_v1@ as a @StreamOutcomeV1@.
runPort :: Term s (PBuiltinList PData :--> PData)
runPort = plam $ \a ->
  prunV1
    (str 0 a)
    (bool 1 a)
    (int 2 a)
    (int 3 a)
    (items 4 a)
    (str 5 a)
    (int 6 a)
    (pconstant (Constr 0 []))
    (pconstant (Constr 1 []))
    (\o fs left -> pconstrOf 2 [intOut o, plistData # fs, intOut (int 6 a - left)])

-- Cases ------------------------------------------------------------------------------

-- | A call with the outcome the plain reading gives, or its failure.
byModel :: String -> Run -> ProbeCase
byModel label r = ProbeCase label (runArgs r) (maybe Fails (Returns . outcomeD) (model r))

-- | A call with a fixed outcome.
fixed :: String -> Run -> Outcome -> ProbeCase
fixed label r outcome = ProbeCase label (runArgs r) (Returns (outcomeD outcome))

stackRootCases :: [ProbeCase]
stackRootCases =
  [ ProbeCase
      "the frames of the Aiken test"
      [framesD twin, B ""]
      (Returns (B (h "04366e7a83b284987e4d689293ab1ae13e11a503371f30218af912b12e65c9c8")))
  , ProbeCase "no frame, no tail" [List [], B ""] (Returns (B ""))
  , ProbeCase "no frame above a tail" [List [], B (blake "t")] (Returns (B (blake "t")))
  ]
    <> [ ProbeCase (show f <> " above " <> label) [framesD [f], B root] (Returns (B (blake (serialise (frameD f) <> root))))
       | f <- [ListF False, ListF True, MapF 0, MapF 24, MapF (2 ^ (65 :: Int) - 2), ChunksF 0 True, ChunksF 2 False]
       , (label, root) <- [("no tail", ""), ("a tail", blake "t")]
       ]
    <> [ ProbeCase (show n <> " frames above a tail") [framesD fs, B (blake "t")] (Returns (B (stackRoot fs (blake "t"))))
       | n <- [2, 3, 40 :: Int]
       , let fs = take n (cycle twin)
       ]
  where
    twin = [ListF True, ListF False, MapF 0, MapF 36_893_488_147_419_103_230, MapF 300, ChunksF 0 True, ChunksF 255 False]

-- | States a resumed call can be handed, each with its outcome written out.
states :: [(String, Run, Maybe Outcome)]
states =
  [ ("an unstarted list at its break", at "ff" [ListF False], Just NonCanonical)
  , ("a started list at its break", at "ff" [ListF True], Just Canonical)
  , ("a started list at its break, then a byte", at "ff00" [ListF True], Just NonCanonical)
  , ("an unstarted list at an item", at "00ff" [ListF False], Just Canonical)
  , ("an unstarted list at an item, one node", (at "00ff" [ListF False]) {budget = 1}, Just (Paused 1 [ListF True] 1))
  , ("a started list at an item, one node", (at "00ff" [ListF True]) {budget = 1}, Just (Paused 1 [ListF True] 1))
  , ("a list at the end of the span", at "" [ListF True], Just NonCanonical)
  , ("a list opening a list, one node", (at "9f00ffff" [ListF False]) {budget = 1}, Just (Paused 1 [ListF False, ListF True] 1))
  , ("a map with nothing left", at "" [MapF 0], Just Canonical)
  , ("a map with nothing left, no node", (at "" [MapF 0]) {budget = 0}, Just (Paused 0 [MapF 0] 0))
  , ("a map with nothing left, then a byte", at "00" [MapF 0], Just NonCanonical)
  , ("a map with one item left", at "00" [MapF 1], Just Canonical)
  , ("a map with one item left, one node", (at "00" [MapF 1]) {budget = 1}, Just (Paused 1 [MapF 0] 1))
  , ("a map with two items left and one of them", at "00" [MapF 2], Just NonCanonical)
  , ("a map opening a map, one node", (at "a10000" [MapF 2]) {budget = 1}, Just (Paused 1 [MapF 2, MapF 1] 1))
  , ("a map at a break", at "ff" [MapF 1], Just NonCanonical)
  , ("chunks at the break after none", at "ff" [ChunksF 0 False], Just NonCanonical)
  , ("chunks at the break after one", at "ff" [ChunksF 1 False], Just NonCanonical)
  , ("chunks at the break after two", at "ff" [ChunksF 2 False], Just Canonical)
  , ("a last chunk after none", at "41aaff" [ChunksF 0 False], Just NonCanonical)
  , ("a last chunk after one", at "41aaff" [ChunksF 1 False], Just Canonical)
  , ("a last chunk of 63 after one", at' (h "583f" <> BS.take 63 x64 <> h "ff") [ChunksF 1 False], Just Canonical)
  , ("a last chunk without its break", at "41aa" [ChunksF 1 False], Just NonCanonical)
  , ("a last chunk before another byte", at "41aa00" [ChunksF 1 False], Just NonCanonical)
  , ("an empty last chunk", at "40ff" [ChunksF 1 False], Just NonCanonical)
  , ("a first full chunk, one node", (at' fullChunk [ChunksF 0 False]) {budget = 1}, Just (Paused 66 [ChunksF 1 False] 1))
  , ("a second full chunk, one node", (at' fullChunk [ChunksF 1 False]) {budget = 1}, Just (Paused 66 [ChunksF 2 False] 1))
  , ("a leading full chunk, one node", (at' fullChunk [ChunksF 0 True]) {budget = 1}, Just (Paused 66 [ChunksF 1 False] 1))
  , ("a leading full chunk that starts with zero", at' (h "5840" <> BS.replicate 64 0) [ChunksF 0 True], Just NonCanonical)
  , ("a later full chunk that starts with zero", (at' (h "5840" <> BS.replicate 64 0) [ChunksF 0 False]) {budget = 1}, Just (Paused 66 [ChunksF 1 False] 1))
  , ("a full chunk cut by one", at' (h "5840" <> BS.take 63 x64) [ChunksF 1 False], Just NonCanonical)
  , ("chunks at the end of the span", at "" [ChunksF 2 False], Just NonCanonical)
  , ("chunks at an integer", at "00" [ChunksF 1 False], Just NonCanonical)
  , ("chunks at 5f", at "5fff" [ChunksF 1 False], Just NonCanonical)
  , ("no frame above a hidden stack", (at "00" []) {tailRoot = blake "t"}, Just (Paused 0 [] 0))
  , ("no frame above a hidden stack, past the root", (at "" []) {tailRoot = blake "t", offset = 0}, Just (Paused 0 [] 0))
  , ("the last revealed frame closes above a hidden stack", (at "ff" [ListF True]) {tailRoot = blake "t"}, Just (Paused 1 [] 1))
  , ("a map with nothing left above a hidden stack", (at "00" [MapF 0]) {tailRoot = blake "t"}, Just (Paused 0 [] 1))
  , ("the root not yet read, no node", (whole "\x00") {budget = 0}, Just (Paused 0 [] 0))
  , ("the root not yet read, a budget below zero", (whole "\x00") {budget = -1}, Just (Paused 0 [] 0))
  , ("the root read, no node", (at "" []) {budget = 0}, Just Canonical)
  , ("the root read before the end of the span", at "00" [], Just NonCanonical)
  , ("the root starts later in the window", (whole "\xff\x00") {rootStart = 1, offset = 1}, Just Canonical)
  , ("an offset before the root's start", (whole "\x00\x00") {rootStart = 1, offset = 0}, Just Canonical)
  , ("an offset past the end of the span", (at "00" []) {offset = 2}, Just NonCanonical)
  , ("a list with an offset past the end of the span", (at "00" [ListF True]) {offset = 2}, Just (Paused 2 [ListF True] 0))
  , ("the root read, the span going on", (at "" []) {full = False}, Just NonCanonical)
  , ("the root in 67 bytes of a longer span", (whole (BS.replicate 67 0)) {full = False}, Just NonCanonical)
  , ("the root in 66 bytes of a longer span", (whole (BS.replicate 66 0)) {full = False}, Just (Paused 0 [] 0))
  , ("a list 66 bytes before the window's end", (at' (BS.replicate 66 0) [ListF True]) {full = False}, Just (Paused 0 [ListF True] 0))
  , ("a list reads to 67 bytes before the window's end", (at' (BS.replicate 68 0) [ListF True]) {full = False}, Just (Paused 2 [ListF True] 2))
  , ("a negative offset under a list", (at "00" [ListF True]) {offset = -1}, Nothing)
  , ("a negative offset under chunks", (at "00" [ChunksF 1 False]) {offset = -1}, Nothing)
  , ("a negative offset at the root", (whole "\x00") {offset = -1}, Nothing)
  , ("a negative offset past the root's start", (whole "\x00") {offset = -1, rootStart = -2}, Just NonCanonical)
  , ("a negative offset under a map with nothing left", (at "" [MapF 0]) {offset = -1, rootStart = -2}, Just NonCanonical)
  ]
  where
    -- The window is the end of a span whose root began before it.
    at' bs fs = Run bs True (-1) 0 fs "" 1_000
    at = at' . h

runCases :: [ProbeCase]
runCases =
  -- The rows of the cost table that matter come first.
  [ fixed "cost: the small sample, 40 bytes" (whole (serialise small)) Canonical
  , fixed "cost: the long sample, 300 bytes" (whole (serialise long)) Canonical
  , fixed "cost: 100 small integers in a list" (whole (serialise (List (I <$> [0 .. 99])))) Canonical
  , fixed "cost: 300 bytes in chunks" (whole (serialise (B (BS.replicate 300 1)))) Canonical
  , fixed "cost: a map of 30 entries" (whole (serialise (Map [(I n, B "k") | n <- [0 .. 29]]))) Canonical
  , fixed "cost: 30 constructors, nested" (whole (serialise (iterate (\d -> Constr 1 [d]) (I 0) !! 30))) Canonical
  , byModel "cost: the long sample, 10 nodes" (whole (serialise long)) {budget = 10}
  ]
    <> [fixed ("span: " <> label) (whole bs) (verdictOf expected) | (label, bs, expected) <- vectors]
    <> [fixed (label <> " cut to " <> show cut) (whole (BS.take cut bs)) NonCanonical | (label, bs) <- samples, cut <- [0 .. BS.length bs - 1]]
    <> [fixed (label <> " and the byte " <> show b) (whole (BS.snoc bs b)) NonCanonical | (label, bs) <- samples, b <- [0x00, 0x80, 0xff]]
    <> [fixed ("sweep " <> show i) (whole bs) (verdictOf (canonical bs)) | (i, bs) <- zip [0 :: Int ..] (sweep 60 5)]
    <> [ProbeCase ("state: " <> label) (runArgs r) (maybe Fails (Returns . outcomeD) outcome) | (label, r, outcome) <- states]
    <> [byModel ("the small sample, budget " <> show b) (whole smallBytes) {budget = b} | b <- [-1 .. 15]]
    <> [ byModel ("the long sample, a window of " <> show cut) (whole longBytes) {bytes = BS.take cut longBytes, full = False}
       | cut <- [0, 7 .. BS.length longBytes - 1] <> [BS.length longBytes]
       ]
    <> concat
      [ [ ProbeCase (label <> ", call " <> show i) (runArgs call) (Returns (outcomeD outcome))
        | (i, (call, outcome)) <- zip [1 :: Int ..] (driven chunk nodes reveal bs)
        ]
      | (label, chunk, nodes, reveal, bs) <-
          [ ("the small sample, a node a call", 68, 1, 1, smallBytes)
          , ("the long sample, a node a call", 68, 1, 1, longBytes)
          , ("the long sample, 3 nodes, all revealed", 70, 3, 100, longBytes)
          , ("the long sample, 5 nodes, 2 revealed", 100, 5, 2, longBytes)
          , ("the long sample with a byte changed", 68, 1, 1, BS.take 150 longBytes <> BS.cons 0x1f (BS.drop 151 longBytes))
          , ("a chunked bignum, a node a call", 68, 1, 1, serialise (I (2 ^ (1100 :: Int))))
          , ("lists 5 deep, a node a call", 68, 1, 1, serialise (iterate (\d -> List [d, Map [(d, d)]]) (I 0) !! 5))
          ]
      ]
  where
    samples = [("the small sample", smallBytes)]
    smallBytes = serialise small
    longBytes = serialise long

statesAreTheModel :: TestTree
statesAreTheModel =
  testCase "the written outcomes of the resumed states are the plain reading's" $
    forM_ states $ \(label, r, outcome) ->
      unless (model r == outcome) $ assertFailure (label <> ": " <> show (model r))

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "canonical_plutus_data_stream_v1"
    [ modelIsTheDefinition
    , statesAreTheModel
    , run "stack_root_v1" (plam $ \a -> bytesOut (pstackRoot # items 0 a # str 1 a)) stackRootCases
    , run "run_v1" runPort runCases
    ]
  where
    run function = probe ledger ("canonical_plutus_data_stream_v1." <> function <> ".mint")
