{- | Shared pure-Haskell RFC 7693 Blake2b compression oracle for kernel and
adversarial-matrix tests.
-}
module Testing.Blake2b (
  wordMod,
  ivWords,
  sigmaM,
  putLE64,
  getLE64,
  wordsToBS,
  bsToWords,
  initChainingM,
  initChaining224,
  initChaining256,
  initWorkingM,
  gMixM,
  applyRoundM,
  foldChainingM,
  compressBlock,
  blake224FinalCV,
  blake224Digest,
  advanceBlake2b256,
) where

import Data.Bits (complement, rotateR, shiftL, shiftR, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word64)

wordMod :: Integer
wordMod = 18_446_744_073_709_551_616

ivWords :: [Word64]
ivWords =
  [ 0x6a09e667f3bcc908
  , 0xbb67ae8584caa73b
  , 0x3c6ef372fe94f82b
  , 0xa54ff53a5f1d36f1
  , 0x510e527fade682d1
  , 0x9b05688c2b3e6c1f
  , 0x1f83d9abfb41bd6b
  , 0x5be0cd19137e2179
  ]

sigmaM :: [[Int]]
sigmaM =
  [ [0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15]
  , [14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3]
  , [11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4]
  , [7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8]
  , [9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13]
  , [2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9]
  , [12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11]
  , [13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10]
  , [6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5]
  , [10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]
  ]

putLE64 :: Word64 -> ByteString
putLE64 w = BS.pack [fromIntegral ((w `shiftR` (8 * i)) .&. 0xff) | i <- [0 .. 7]]

getLE64 :: ByteString -> Int -> Word64
getLE64 bs idx =
  foldr (\i acc -> (acc `shiftL` 8) .|. fromIntegral (BS.index bs (idx * 8 + i))) 0 [0 .. 7]

wordsToBS :: [Word64] -> ByteString
wordsToBS = mconcat . fmap putLE64

bsToWords :: ByteString -> [Word64]
bsToWords bs = [getLE64 bs i | i <- [0 .. BS.length bs `div` 8 - 1]]

initChainingM :: Integer -> ByteString
initChainingM digestBytes =
  let p0 :: Word64
      p0 = fromInteger ((16_842_752 + digestBytes) `mod` wordMod)
   in wordsToBS ((head ivWords `xor` p0) : tail ivWords)

initChaining224 :: ByteString
initChaining224 = initChainingM 28

initChaining256 :: ByteString
initChaining256 = initChainingM 32

initWorkingM :: ByteString -> Integer -> Bool -> ByteString
initWorkingM cv compressed isFinal =
  let low = fromInteger (compressed `mod` wordMod) :: Word64
      high = fromInteger ((compressed `div` wordMod) `mod` wordMod) :: Word64
      ws = bsToWords cv <> ivWords
      upd i f xs = take i xs <> [f (xs !! i)] <> drop (i + 1) xs
   in wordsToBS
        . (if isFinal then upd 14 complement else id)
        . upd 13 (`xor` high)
        . upd 12 (`xor` low)
        $ ws

gMixM :: [Word64] -> Int -> Int -> Int -> Int -> Word64 -> Word64 -> [Word64]
gMixM vs a b c d x y =
  let va1 = (vs !! a) + (vs !! b) + x
      vd1 = rotateR ((vs !! d) `xor` va1) 32
      vc1 = (vs !! c) + vd1
      vb1 = rotateR ((vs !! b) `xor` vc1) 24
      va2 = va1 + vb1 + y
      vd2 = rotateR (vd1 `xor` va2) 16
      vc2 = vc1 + vd2
      vb2 = rotateR (vb1 `xor` vc2) 63
      set i v xs = take i xs <> [v] <> drop (i + 1) xs
   in set d vd2 (set c vc2 (set b vb2 (set a va2 vs)))

applyRoundM :: ByteString -> ByteString -> Integer -> ByteString
applyRoundM wv blk rnd =
  let row = sigmaM !! fromInteger (rnd `mod` 10)
      ms = bsToWords blk
      m i = ms !! (row !! i)
      v0 = bsToWords wv
      v1 = gMixM v0 0 4 8 12 (m 0) (m 1)
      v2 = gMixM v1 1 5 9 13 (m 2) (m 3)
      v3 = gMixM v2 2 6 10 14 (m 4) (m 5)
      v4 = gMixM v3 3 7 11 15 (m 6) (m 7)
      v5 = gMixM v4 0 5 10 15 (m 8) (m 9)
      v6 = gMixM v5 1 6 11 12 (m 10) (m 11)
      v7 = gMixM v6 2 7 8 13 (m 12) (m 13)
      v8 = gMixM v7 3 4 9 14 (m 14) (m 15)
   in wordsToBS v8

foldChainingM :: ByteString -> ByteString -> ByteString
foldChainingM cv wv =
  let hs = bsToWords cv
      vs = bsToWords wv
   in wordsToBS [hs !! i `xor` vs !! i `xor` vs !! (i + 8) | i <- [0 .. 7]]

compressBlock :: ByteString -> ByteString -> Integer -> Bool -> ByteString
compressBlock cv paddedBlock compressed isFinal =
  let wv0 = initWorkingM cv compressed isFinal
      wv12 = foldl (\wv r -> applyRoundM wv paddedBlock r) wv0 [0 .. 11]
   in foldChainingM cv wv12

blake224FinalCV :: ByteString -> ByteString
blake224FinalCV msg
  | BS.null msg = compressBlock initChaining224 (BS.replicate 128 0) 0 True
  | otherwise = go initChaining224 0 msg
  where
    go cv acc remBs
      | BS.length remBs <= 128 =
          let padded = remBs <> BS.replicate (128 - BS.length remBs) 0
           in compressBlock cv padded (acc + toInteger (BS.length remBs)) True
      | otherwise =
          let (blk, rest) = BS.splitAt 128 remBs
              nextCv = compressBlock cv blk (acc + 128) False
           in go nextCv (acc + 128) rest

blake224Digest :: ByteString -> ByteString
blake224Digest = BS.take 28 . blake224FinalCV

advanceBlake2b256 :: ByteString -> Integer -> Integer -> ByteString -> (ByteString, Integer)
advanceBlake2b256 cv0 cur0 totalLen batch = go 0 cur0 cv0
  where
    batchLen = BS.length batch
    go off cur cv
      | off == batchLen = (cv, cur)
      | cur + 128 < totalLen =
          let blk = BS.take 128 (BS.drop off batch)
              cv' = compressBlock cv blk (cur + 128) False
           in go (off + 128) (cur + 128) cv'
      | otherwise =
          let remBs = BS.drop off batch
              padded = remBs <> BS.replicate (128 - BS.length remBs) 0
              cv' = compressBlock cv padded totalLen True
           in (cv', totalLen)
