-- | Raw MPF hashing helpers for fault-proof fixtures.
module Validators.FaultProofs.RawMpfFixture (
  comb,
  nullH,
  merkle16,
  nib,
  nibs,
  suf,
  sparse16,
  commonPrefix,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.NativeTxSupport (blake)

nullH :: ByteString
nullH = BS.replicate 32 0

comb :: ByteString -> ByteString -> ByteString
comb a b = blake (a <> b)

nib :: ByteString -> Int -> Int
nib bs i =
  let b = fromIntegral (BS.index bs (i `div` 2))
   in if even i then b `div` 16 else b `mod` 16

nibs :: ByteString -> Int -> Int -> ByteString
nibs bs s e = BS.pack [fromIntegral (nib bs i) | i <- [s .. e - 1]]

suf :: ByteString -> Int -> ByteString
suf bs c
  | even c = BS.cons 0xff (BS.drop (c `div` 2) bs)
  | otherwise = BS.cons 0x10 (BS.cons (fromIntegral (nib bs c)) (BS.drop ((c + 1) `div` 2) bs))

merkle16 :: [ByteString] -> ByteString
merkle16 [r] = r
merkle16 xs = merkle16 (pairs xs)
  where
    pairs (a : b : rest) = comb a b : pairs rest
    pairs _ = []

sparse16 :: Int -> ByteString -> Int -> ByteString -> ByteString
sparse16 a ah b bh = merkle16 [if i == a then ah else if i == b then bh else nullH | i <- [0 .. 15]]

commonPrefix :: ByteString -> ByteString -> Int
commonPrefix a b = go 0
  where
    go i | nib a i == nib b i = go (i + 1) | otherwise = i
