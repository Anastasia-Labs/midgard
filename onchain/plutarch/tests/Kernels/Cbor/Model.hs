{-# LANGUAGE MultiWayIf #-}

{- | An independent model of the CBOR the kernel reads, written the obvious way
from RFC 8949 and the ledger's rules for Plutus Data, sharing nothing with the
port or the Aiken code: every byte an item needs must be there, and a decoder
of a whole input must use all of it.

* 'decode': the Plutus Data language of @midgard/cbor_deserialise@, with or
  without the 64-byte bound on a byte string or chunk. For the bound it is
  checked against plutus-core's own decoder ('ledgerDecode') in the tests.
* 'headAt': a definite, shortest-form head of a given major type
  (@canonical_cbor_scan_v1.head_at_v1@).
* 'encodeHead' and friends: encoders for building inputs, any width.
-}
module Kernels.Cbor.Model (
  decode,
  ledgerDecode,
  headAt,
  encodeHead,
  minimalHead,
  serialise,
  bigEndian,
) where

import Codec.CBOR.Read qualified as CBOR
import Codec.Serialise qualified as Serialise
import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Word (Word8)
import PlutusCore.Data (Data (B, Constr, I, List, Map))

-- | Big-endian value of bytes.
bigEndian :: ByteString -> Integer
bigEndian = BS.foldl' (\a b -> a * 256 + toInteger b) 0

{- | The item, when the bytes are exactly one item of the language; the bound
is the most bytes a definite byte string or chunk may hold.
-}
decode :: Maybe Integer -> ByteString -> Maybe Data
decode bound bs = do
  (d, o) <- item 0
  if o == BS.length bs then Just d else Nothing
  where
    len = BS.length bs
    byte i = if 0 <= i && i < len then Just (BS.index bs i) else Nothing
    fixed i n = if i + n <= len then Just (bigEndian (BS.take n (BS.drop i bs))) else Nothing

    -- The head at an offset: major type, argument (Nothing when indefinite), offset after.
    hd :: Int -> Maybe (Word8, Maybe Integer, Int)
    hd i = do
      b <- byte i
      let m = b `shiftR` 5
          ai = fromIntegral (b .&. 31) :: Int
      if
        | ai < 24 -> Just (m, Just (toInteger ai), i + 1)
        | ai <= 27 -> let n = 1 `shiftL` (ai - 24) in (\v -> (m, Just v, i + 1 + n)) <$> fixed (i + 1) n
        | ai == 31 -> Just (m, Nothing, i + 1)
        | otherwise -> Nothing

    withinBound w = maybe True (w <=) bound

    -- A byte string at an offset, definite or of definite chunks.
    bytes :: Int -> Maybe (ByteString, Int)
    bytes i = do
      (m, arg, o) <- hd i
      if m /= 2 then Nothing else case arg of
        Just w -> definite w o
        Nothing -> chunks o []
    definite w o
      | withinBound w && toInteger o + w <= toInteger len = Just (BS.take (fromInteger w) (BS.drop o bs), o + fromInteger w)
      | otherwise = Nothing
    chunks o acc = do
      b <- byte o
      if b == 0xff
        then Just (BS.concat (reverse acc), o + 1)
        else do
          (m, arg, o1) <- hd o
          w <- if m == 2 then arg else Nothing
          (c, o2) <- definite w o1
          chunks o2 (c : acc)

    item :: Int -> Maybe (Data, Int)
    item i = do
      b <- byte i
      (m, arg, o) <- hd i
      case (m, arg) of
        (0, Just n) -> Just (I n, o)
        (1, Just n) -> Just (I (-1 - n), o)
        (2, _) -> (\(x, o') -> (B x, o')) <$> bytes i
        (4, Just n) -> (\(xs, o') -> (List xs, o')) <$> sized n o
        (4, Nothing) -> (\(xs, o') -> (List xs, o')) <$> indefinite o
        (5, Just n) -> (\(ps, o') -> (Map ps, o')) <$> sizedPairs n o
        (5, Nothing) -> (\(ps, o') -> (Map ps, o')) <$> indefinitePairs o
        (6, Just t)
          | b == 0xc2 || b == 0xc3 -> do
              (magnitude, o') <- bytes o
              let n = bigEndian magnitude
              Just (I (if b == 0xc2 then n else -1 - n), o')
          | 121 <= t && t <= 127 -> fields (t - 121) o
          | 1280 <= t && t <= 1400 -> fields (t - 1273) o
          | t == 102 -> form102 o
        _ -> Nothing

    fields ix o = do
      (d, o') <- item o
      case d of
        List xs -> Just (Constr ix xs, o')
        _ -> Nothing

    form102 o = do
      (m, arg, o1) <- hd o
      indef <- case (m, arg) of
        (4, Just 2) -> Just False
        (4, Nothing) -> Just True
        _ -> Nothing
      (mi, ix, o2) <- hd o1
      ix' <- if mi == 0 then ix else Nothing
      (d, o3) <- fields ix' o2
      if indef
        then (\b -> if b == 0xff then Just (d, o3 + 1) else Nothing) =<< byte o3
        else Just (d, o3)

    sized :: Integer -> Int -> Maybe ([Data], Int)
    sized 0 o = Just ([], o)
    sized n o = do
      (x, o1) <- item o
      (xs, o2) <- sized (n - 1) o1
      Just (x : xs, o2)
    indefinite o = do
      b <- byte o
      if b == 0xff
        then Just ([], o + 1)
        else do
          (x, o1) <- item o
          (xs, o2) <- indefinite o1
          Just (x : xs, o2)
    sizedPairs :: Integer -> Int -> Maybe ([(Data, Data)], Int)
    sizedPairs 0 o = Just ([], o)
    sizedPairs n o = do
      (k, o1) <- item o
      (v, o2) <- item o1
      (ps, o3) <- sizedPairs (n - 1) o2
      Just ((k, v) : ps, o3)
    indefinitePairs o = do
      b <- byte o
      if b == 0xff
        then Just ([], o + 1)
        else do
          (k, o1) <- item o
          (v, o2) <- item o1
          (ps, o3) <- indefinitePairs o2
          Just ((k, v) : ps, o3)

{- | plutus-core's decoder of Plutus Data, with nothing left over: what the
ledger accepts. (@deserialiseOrFail@ of serialise ignores trailing bytes.)
-}
ledgerDecode :: ByteString -> Maybe Data
ledgerDecode bs = case CBOR.deserialiseFromBytes Serialise.decode (LBS.fromStrict bs) of
  Right (rest, d) | LBS.null rest -> Just d
  _ -> Nothing

-- | @serialiseData@.
serialise :: Data -> ByteString
serialise = LBS.toStrict . Serialise.serialise

{- | A definite, shortest-form head of the major type at the offset: the
offset after it and its argument.
-}
headAt :: ByteString -> Integer -> Integer -> Maybe (Integer, Integer)
headAt bs offset major
  | offset < 0 || offset >= toInteger (BS.length bs) = Nothing
  | toInteger (b `shiftR` 5) /= major = Nothing
  | ai < 24 = Just (offset + 1, toInteger ai)
  | ai == 24 = wide 1 24
  | ai == 25 = wide 2 256
  | ai == 26 = wide 4 65_536
  | ai == 27 = wide 8 4_294_967_296
  | otherwise = Nothing
  where
    o = fromInteger offset
    b = BS.index bs o
    ai = b .&. 31
    wide :: Int -> Integer -> Maybe (Integer, Integer)
    wide n least
      | o + 1 + n > BS.length bs = Nothing
      | v < least = Nothing
      | otherwise = Just (offset + 1 + toInteger n, v)
      where
        v = bigEndian (BS.take n (BS.drop (o + 1) bs))

-- | A head of a major type with its argument in @width@ bytes (0 for inline).
encodeHead :: Word8 -> Int -> Integer -> ByteString
encodeHead major width n = case width of
  0 -> BS.singleton (major * 32 + fromInteger n)
  _ -> BS.cons (major * 32 + 23 + fromIntegral (log2 width + 1)) (BS.pack [fromInteger (n `shiftR` (8 * i)) | i <- [width - 1, width - 2 .. 0]])
  where
    log2 :: Int -> Int
    log2 1 = 0
    log2 w = 1 + log2 (w `div` 2)

-- | The shortest head of a major type for an argument.
minimalHead :: Word8 -> Integer -> ByteString
minimalHead major n
  | n < 24 = encodeHead major 0 n
  | n < 256 = encodeHead major 1 n
  | n < 65_536 = encodeHead major 2 n
  | n < 4_294_967_296 = encodeHead major 4 n
  | otherwise = encodeHead major 8 n
