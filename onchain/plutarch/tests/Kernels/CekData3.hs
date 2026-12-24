{- | Differential probes for K117 (@cek-data@ final slice 3 of 3):
'Midgard.Lib.CekData.Traverse' against @midgard/cek_data_traverse_v1@ (28 probes).

Expected values come from independent Haskell models (Plutus @Data@ semantic
summaries, @DataFrameV1@, @CekDataBytesControlV1@, @CekDataIntegerControlV1@,
and @DataTraverseControlV1@) pinned against every golden in
@cek-data-traverse-v1.test.ak@.
-}
module Kernels.CekData3 (tests) where

import Data.Bits (rotateR, shiftL, shiftR, testBit, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Maybe (fromJust)
import Data.Word (Word64)
import Kernels.Cbor.Batch (probes)
import Kernels.Cbor.Model (minimalHead, serialise)
import Midgard.Lib.CekData.Frame qualified as DF
import Midgard.Lib.CekData.Traverse qualified as DT
import Midgard.Lib.Data (pat, pconstrOf)
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

-- Shared helpers ------------------------------------------------------------------

hx :: ByteString -> ByteString
hx s = case Base16.decode s of
  Right b -> b
  Left err -> error ("bad hex: " <> err)

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

boolData :: Bool -> Data
boolData b = Constr (if b then 1 else 0) []

optionData :: Maybe Data -> Data
optionData = maybe (Constr 1 []) (\d -> Constr 0 [d])

u32Max, u64Max, wordMod :: Integer
u32Max = 4_294_967_295
u64Max = 18_446_744_073_709_551_615
wordMod = 18_446_744_073_709_551_616

cborBytes :: ByteString -> ByteString
cborBytes bs = minimalHead 2 (toInteger (BS.length bs)) <> bs

cborUint :: Integer -> ByteString
cborUint = minimalHead 0

sliceLen :: ByteString -> Integer -> Integer -> ByteString
sliceLen bs off n = BS.take (fromInteger n) (BS.drop (fromInteger off) bs)

bytesMemoryM :: Integer -> Integer
bytesMemoryM n = if n == 0 then 1 else (n - 1) `div` 8 + 1

intMemoryM :: Integer -> Integer
intMemoryM n = go (abs n)
  where
    go m = if m < wordMod then 1 else 1 + go (m `div` wordMod)

-- Plutarch probe adapters ---------------------------------------------------------

boolD :: Term s PBool -> Term s PData
boolD b = pif b (pconstant (Constr 1 [])) (pconstant (Constr 0 []))

maybeD :: (Term s a -> Term s PData) -> Term s (PMaybe a) -> Term s PData
maybeD f m = pmatch m $ \case
  PJust x -> pconstrOf 0 [f x]
  PNothing -> pconstant (Constr 1 [])

intArg :: Integer -> Term s (PBuiltinList PData) -> Term s PInteger
intArg i xs = pasInt # pat i xs

strArg :: Integer -> Term s (PBuiltinList PData) -> Term s PByteString
strArg i xs = pasByteStr # pat i xs

listArg :: Integer -> Term s (PBuiltinList PData) -> Term s (PBuiltinList PData)
listArg i xs = pasList # pat i xs

-- =================================================================================
-- Independent Haskell model: Blake2b-256 + SourceBlob + Bytes + Integer + Frame
-- =================================================================================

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
getLE64 bs idx = foldr (\i acc -> (acc `shiftL` 8) + fromIntegral (BS.index bs (idx * 8 + i))) 0 [0 .. 7]

wordsToBS :: [Word64] -> ByteString
wordsToBS = mconcat . fmap putLE64

bsToWords :: ByteString -> [Word64]
bsToWords bs = [getLE64 bs i | i <- [0 .. BS.length bs `div` 8 - 1]]

initChaining256 :: ByteString
initChaining256 =
  let p0 = fromInteger ((16_842_752 + 32) `mod` wordMod) :: Word64
   in wordsToBS ((head ivWords `xor` p0) : tail ivWords)

initWorkingM :: ByteString -> Integer -> Bool -> ByteString
initWorkingM cv compressed isFinal =
  let low = fromInteger (compressed `mod` wordMod) :: Word64
      high = fromInteger ((compressed `div` wordMod) `mod` wordMod) :: Word64
      ws = bsToWords cv <> ivWords
      upd i f xs = take i xs <> [f (xs !! i)] <> drop (i + 1) xs
   in wordsToBS . (if isFinal then upd 14 (`xor` maxBound) else id) . upd 13 (`xor` high) . upd 12 (`xor` low) $ ws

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

data BlobPeak = BlobPeak {bpHeight :: Integer, bpRoot :: ByteString, bpByteLength :: Integer}
  deriving stock (Eq, Show)

data BlobFrontier = BlobFrontier {bfCount :: Integer, bfByteLength :: Integer, bfPeaks :: [BlobPeak]}
  deriving stock (Eq, Show)

blobFrontierD :: BlobFrontier -> Data
blobFrontierD f = Constr 0 [I f.bfCount, I f.bfByteLength, List [Constr 0 [I p.bpHeight, B p.bpRoot, I p.bpByteLength] | p <- f.bfPeaks]]

blobFrontierDataM :: BlobFrontier -> Data
blobFrontierDataM f = List [I 1, I f.bfCount, I f.bfByteLength, List [List [I p.bpHeight, B p.bpRoot, I p.bpByteLength] | p <- f.bfPeaks]]

encodeBlobFrontierM :: BlobFrontier -> ByteString
encodeBlobFrontierM f =
  "\x84\x01"
    <> cborUint f.bfCount
    <> cborUint f.bfByteLength
    <> minimalHead 4 (toInteger (length f.bfPeaks))
    <> mconcat ["\x83" <> cborUint p.bpHeight <> cborBytes p.bpRoot <> cborUint p.bpByteLength | p <- f.bfPeaks]

blobBranchM :: ByteString -> ByteString -> Integer -> ByteString
blobBranchM l r bl = blake256 ("MidgardCekBlobBranchV1\x83" <> cborBytes l <> cborBytes r <> cborUint bl)

mergeBlobPeakM :: [BlobPeak] -> Integer -> ByteString -> Integer -> [BlobPeak]
mergeBlobPeakM [] h r bl = [BlobPeak h r bl]
mergeBlobPeakM (p : rest) h r bl
  | p.bpHeight == h = let c = p.bpByteLength + bl in mergeBlobPeakM rest (h + 1) (blobBranchM p.bpRoot r c) c
  | otherwise = BlobPeak h r bl : p : rest

finalizeBlobFrontierM :: BlobFrontier -> Maybe ByteString
finalizeBlobFrontierM f = case f.bfPeaks of
  [] -> Nothing
  p0 : rest -> Just (fst (foldl (\(aggR, aggBl) p -> let c = p.bpByteLength + aggBl in (blobBranchM p.bpRoot aggR c, c)) (p0.bpRoot, p0.bpByteLength) rest))

data HashControl = HashControl
  { hcStage :: Integer
  , hcCursor :: Integer
  , hcTotalLength :: Integer
  , hcChainingValue :: ByteString
  , hcActiveBlock :: ByteString
  , hcActiveBlockLength :: Integer
  , hcWorkingValue :: ByteString
  , hcRound :: Integer
  }
  deriving stock (Eq, Show)

hashControlD :: HashControl -> Data
hashControlD c = Constr 0 [I 1, I c.hcStage, I c.hcCursor, I c.hcTotalLength, B c.hcChainingValue, B c.hcActiveBlock, I c.hcActiveBlockLength, B c.hcWorkingValue, I c.hcRound]

hashControlDataM :: HashControl -> Data
hashControlDataM c = List [I 1, I c.hcStage, I c.hcCursor, I c.hcTotalLength, B c.hcChainingValue, B c.hcActiveBlock, I c.hcActiveBlockLength, B c.hcWorkingValue, I c.hcRound]

encodeHashControlM :: HashControl -> ByteString
encodeHashControlM c =
  "\x89\x01"
    <> serialise (I c.hcStage)
    <> serialise (I c.hcCursor)
    <> serialise (I c.hcTotalLength)
    <> serialise (B c.hcChainingValue)
    <> serialise (B c.hcActiveBlock)
    <> serialise (I c.hcActiveBlockLength)
    <> serialise (B c.hcWorkingValue)
    <> serialise (I c.hcRound)

hashInitialM :: Integer -> HashControl
hashInitialM tot = HashControl 0 0 tot initChaining256 "" 0 "" 0

hashStepM :: HashControl -> Maybe ByteString -> Maybe HashControl
hashStepM c mb
  | c.hcStage == 0 = case mb of
      Just blk | toInteger (BS.length blk) == expectedLen ->
        let padded = blk <> BS.replicate (fromInteger (128 - expectedLen)) 0
            compressed = c.hcCursor + expectedLen
         in Just (HashControl 1 c.hcCursor c.hcTotalLength c.hcChainingValue padded expectedLen (initWorkingM c.hcChainingValue compressed (compressed == c.hcTotalLength)) 0)
      _ -> Nothing
  | c.hcStage == 1 && mb == Nothing =
      let r' = c.hcRound + 1 in Just c {hcStage = if r' == 12 then 2 else 1, hcWorkingValue = applyRoundM c.hcWorkingValue c.hcActiveBlock c.hcRound, hcRound = r'}
  | c.hcStage == 2 && mb == Nothing =
      let cur' = c.hcCursor + c.hcActiveBlockLength
       in Just (HashControl (if cur' == c.hcTotalLength then 3 else 0) cur' c.hcTotalLength (foldChainingM c.hcChainingValue c.hcWorkingValue) "" 0 "" 0)
  | otherwise = Nothing
  where
    expectedLen = min 128 (c.hcTotalLength - c.hcCursor)

data SourceBlob = SourceBlob
  { sbStage :: Integer
  , sbStart :: Integer
  , sbLength :: Integer
  , sbFrontier :: BlobFrontier
  , sbHash :: Maybe HashControl
  }
  deriving stock (Eq, Show)

sourceBlobD :: SourceBlob -> Data
sourceBlobD c = Constr 0 [I 1, I c.sbStage, I c.sbStart, I c.sbLength, blobFrontierD c.sbFrontier, optionData (hashControlD <$> c.sbHash)]

sourceBlobDataM :: SourceBlob -> Data
sourceBlobDataM c = List [I 1, I c.sbStage, I c.sbStart, I c.sbLength, blobFrontierDataM c.sbFrontier, optionData (hashControlDataM <$> c.sbHash)]

encodeSourceBlobM :: SourceBlob -> ByteString
encodeSourceBlobM c =
  "\x86\x01"
    <> serialise (I c.sbStage)
    <> serialise (I c.sbStart)
    <> serialise (I c.sbLength)
    <> encodeBlobFrontierM c.sbFrontier
    <> case c.sbHash of
      Nothing -> "\xd8\x7a\x80"
      Just hc -> "\xd8\x79\x9f" <> encodeHashControlM hc <> "\xff"

chunkPrefixM :: Integer -> ByteString
chunkPrefixM cl = "MidgardCekBlobChunkV1" <> minimalHead 2 cl

sbInitialM :: Integer -> Integer -> SourceBlob
sbInitialM start sl =
  let firstChunk = min sl 4095
      prefLen = toInteger (BS.length (chunkPrefixM firstChunk))
   in SourceBlob 0 start sl (BlobFrontier 0 0 []) (Just (hashInitialM (prefLen + firstChunk)))

sbSpanM :: SourceBlob -> Maybe (Integer, Integer)
sbSpanM c = case (c.sbStage, c.sbHash) of
  (0, Just hc) | hc.hcStage == 0 ->
    let cl = if c.sbLength == 0 then 0 else min 4095 (c.sbLength - c.sbFrontier.bfByteLength)
        prefLen = toInteger (BS.length (chunkPrefixM cl))
        blkLen = min 128 (hc.hcTotalLength - hc.hcCursor)
        prefStart = min hc.hcCursor prefLen
        prefEnd = min (hc.hcCursor + blkLen) prefLen
     in Just (c.sbStart + c.sbFrontier.bfByteLength + max 0 (hc.hcCursor - prefLen), blkLen - (prefEnd - prefStart))
  _ -> Nothing

sbStepM :: SourceBlob -> Maybe ByteString -> Maybe SourceBlob
sbStepM c srcOpt
  | c.sbStage /= 0 = Nothing
  | otherwise = case c.sbHash of
      Just hc
        | hc.hcStage == 3 && srcOpt == Nothing ->
            let cl = if c.sbLength == 0 then 0 else min 4095 (c.sbLength - c.sbFrontier.bfByteLength)
                nf = BlobFrontier (c.sbFrontier.bfCount + 1) (c.sbFrontier.bfByteLength + cl) (mergeBlobPeakM c.sbFrontier.bfPeaks 0 (BS.take 32 hc.hcChainingValue) cl)
                chunkCount = if c.sbLength == 0 then 1 else (c.sbLength + 4094) `div` 4095
                isTerm = nf.bfCount == chunkCount
                nextHash = if isTerm then Nothing else let ncl = min 4095 (c.sbLength - nf.bfByteLength) in Just (hashInitialM (toInteger (BS.length (chunkPrefixM ncl)) + ncl))
             in Just (SourceBlob (if isTerm then 1 else 0) c.sbStart c.sbLength nf nextHash)
        | hc.hcStage == 0 -> case srcOpt of
            Just sb ->
              let cl = if c.sbLength == 0 then 0 else min 4095 (c.sbLength - c.sbFrontier.bfByteLength)
                  pref = chunkPrefixM cl
                  prefLen = toInteger (BS.length pref)
                  blkLen = min 128 (hc.hcTotalLength - hc.hcCursor)
                  prefStart = min hc.hcCursor prefLen
                  prefEnd = min (hc.hcCursor + blkLen) prefLen
                  prefTake = prefEnd - prefStart
               in if toInteger (BS.length sb) /= blkLen - prefTake
                    then Nothing
                    else (\hc' -> c {sbHash = Just hc'}) <$> hashStepM hc (Just (sliceLen pref prefStart prefTake <> sb))
            Nothing -> Nothing
        | srcOpt == Nothing -> (\hc' -> c {sbHash = Just hc'}) <$> hashStepM hc Nothing
        | otherwise -> Nothing
      Nothing -> Nothing

-- Bytes & Integer sub-control models ----------------------------------------------

data BytesCtrl = BytesCtrl
  { bcStage :: Integer
  , bcStart :: Integer
  , bcSrcLen :: Integer
  , bcBytesLen :: Integer
  , bcBlob :: Maybe SourceBlob
  }
  deriving stock (Eq, Show)

bytesCtrlD :: BytesCtrl -> Data
bytesCtrlD c = Constr 0 [I 1, I c.bcStage, I c.bcStart, I c.bcSrcLen, I c.bcBytesLen, optionData (sourceBlobD <$> c.bcBlob)]

bytesCtrlDataM :: BytesCtrl -> Data
bytesCtrlDataM c = List [I 1, I c.bcStage, I c.bcStart, I c.bcSrcLen, I c.bcBytesLen, optionData (sourceBlobDataM <$> c.bcBlob)]

encodeBytesCtrlM :: BytesCtrl -> ByteString
encodeBytesCtrlM c =
  "\x86\x01"
    <> serialise (I c.bcStage)
    <> serialise (I c.bcStart)
    <> serialise (I c.bcSrcLen)
    <> serialise (I c.bcBytesLen)
    <> case c.bcBlob of
      Nothing -> "\xd8\x7a\x80"
      Just bc -> "\xd8\x79\x9f" <> encodeSourceBlobM bc <> "\xff"

defBytesHdr :: Integer -> ByteString
defBytesHdr n = if n < 24 then BS.singleton (fromInteger (64 + n)) else BS.pack [0x58, fromInteger n]

bytesSpanM :: BytesCtrl -> Integer -> Maybe (Integer, Integer)
bytesSpanM c srcEnd
  | c.bcStage == 0 = Just (c.bcStart, min c.bcSrcLen 2)
  | c.bcStage == 2 = let a = c.bcStart + c.bcSrcLen in if a < srcEnd then Just (a, min 2 (srcEnd - a)) else Nothing
  | c.bcStage == 1 = case c.bcBlob of
      Just bc -> case sbSpanM bc of
        Just (cs, cl)
          | c.bcBytesLen <= 64 -> Just (c.bcStart + toInteger (BS.length (defBytesHdr c.bcBytesLen)) + cs, cl)
          | otherwise ->
              let rawLen = goLen cs cl
                  rawStart
                    | cs == c.bcBytesLen = c.bcSrcLen - 1
                    | otherwise =
                        let idx = cs `div` 64
                            w = cs - idx * 64
                            cLen = min 64 (c.bcBytesLen - idx * 64)
                            hs = 1 + idx * 66
                         in if w == 0 then hs else hs + toInteger (BS.length (defBytesHdr cLen)) + w
               in Just (c.bcStart + rawStart, rawLen)
        Nothing -> Nothing
      Nothing -> Nothing
  | otherwise = Nothing
  where
    goLen _ 0 = 0
    goLen cur r =
      let cs = (cur `div` 64) * 64
          w = cur - cs
          cLen = min 64 (c.bcBytesLen - cs)
          tk = min r (cLen - w)
          hl = if w == 0 then toInteger (BS.length (defBytesHdr cLen)) else 0
       in hl + tk + goLen (cur + tk) (r - tk)

bytesStepM :: BytesCtrl -> Integer -> Maybe ByteString -> Maybe BytesCtrl
bytesStepM c srcEnd srcOpt
  | c.bcStage == 0 = case srcOpt of
      Just bs ->
        let first = toInteger (BS.index bs 0)
            bl
              | first >= 64 && first <= 87 && c.bcSrcLen == 1 + (first - 64) = Just (first - 64)
              | first == 88 && BS.length bs >= 2 && let v = toInteger (BS.index bs 1) in v >= 24 && v <= 64 && c.bcSrcLen == 2 + v = Just (toInteger (BS.index bs 1))
              | otherwise = Nothing
         in (\v -> c {bcStage = 1, bcBytesLen = v, bcBlob = Just (sbInitialM 0 v)}) <$> bl
      Nothing -> Nothing
  | c.bcStage == 2 = case (srcOpt, bytesSpanM c srcEnd) of
      (Just bs, Just (absS, sLen)) | toInteger (BS.length bs) == sLen ->
        let first = toInteger (BS.index bs 0)
         in if first == 255
              then
                let sl' = c.bcSrcLen + 1
                    f = sl' - 2
                    r = f `mod` 66
                    rb = if r == 0 then 0 else if r >= 2 && r <= 24 then r - 1 else if r >= 26 && r <= 65 then r - 2 else -1
                    bl = (f `div` 66) * 64 + rb
                 in if rb >= 0 && bl > 64 then Just c {bcStage = 1, bcSrcLen = sl', bcBytesLen = bl, bcBlob = Just (sbInitialM 0 bl)} else Nothing
              else
                if (c.bcSrcLen - 1) `mod` 66 /= 0
                  then Nothing
                  else
                    let chunkLen
                          | first >= 65 && first <= 87 = first - 63
                          | first == 88 && sLen == 2 && let cl = toInteger (BS.index bs 1) in cl >= 24 && cl <= 64 = toInteger (BS.index bs 1) + 2
                          | otherwise = -1
                     in if chunkLen > 0 && absS + chunkLen < srcEnd then Just c {bcSrcLen = c.bcSrcLen + chunkLen} else Nothing
      _ -> Nothing
  | c.bcStage == 1 = case c.bcBlob of
      Just bc
        | bc.sbStage == 1 -> if srcOpt == Nothing then Just c {bcStage = 3} else Nothing
        | otherwise -> case sbSpanM bc of
            Nothing -> if srcOpt == Nothing then (\bc' -> c {bcBlob = Just bc'}) <$> sbStepM bc Nothing else Nothing
            Just (cs, cl) -> case srcOpt of
              Just bs -> do
                content <- if c.bcBytesLen <= 64 then Just bs else extract bs 0 cs cl
                bc' <- sbStepM bc (Just content)
                Just c {bcBlob = Just bc'}
              Nothing -> Nothing
      Nothing -> Nothing
  | otherwise = Nothing
  where
    extract src rc _ 0 = if rc == toInteger (BS.length src) then Just "" else Nothing
    extract src rc cur r =
      let cs = (cur `div` 64) * 64
          w = cur - cs
          cLen = min 64 (c.bcBytesLen - cs)
          tk = min r (cLen - w)
          hdr = if w == 0 then defBytesHdr cLen else ""
          hl = toInteger (BS.length hdr)
       in if tk <= 0 || rc + hl + tk > toInteger (BS.length src) || sliceLen src rc hl /= hdr
            then Nothing
            else (sliceLen src (rc + hl) tk <>) <$> extract src (rc + hl + tk) (cur + tk) (r - tk)

bytesFinalizeM :: BytesCtrl -> Maybe DataSummary
bytesFinalizeM c
  | c.bcStage /= 3 = Nothing
  | otherwise = do
      bc <- c.bcBlob
      r <- finalizeBlobFrontierM bc.sbFrontier
      let mem = 4 + bytesMemoryM c.bcBytesLen
          nr = blake256 ("MidgardCekDataNodeV1\x85\x05" <> cborBytes r <> cborUint c.bcBytesLen <> cborUint c.bcSrcLen <> cborUint mem)
      Just (DataSummary nr c.bcSrcLen mem)

data IntCtrl = IntCtrl
  { icStage :: Integer
  , icStart :: Integer
  , icSrcLen :: Integer
  , icMemory :: Integer
  , icBlob :: Maybe SourceBlob
  }
  deriving stock (Eq, Show)

intCtrlD :: IntCtrl -> Data
intCtrlD c = Constr 0 [I 1, I c.icStage, I c.icStart, I c.icSrcLen, I c.icMemory, optionData (sourceBlobD <$> c.icBlob)]

intCtrlDataM :: IntCtrl -> Data
intCtrlDataM c = List [I 1, I c.icStage, I c.icStart, I c.icSrcLen, I c.icMemory, optionData (sourceBlobDataM <$> c.icBlob)]

encodeIntCtrlM :: IntCtrl -> ByteString
encodeIntCtrlM c =
  "\x86\x01"
    <> serialise (I c.icStage)
    <> serialise (I c.icStart)
    <> serialise (I c.icSrcLen)
    <> serialise (I c.icMemory)
    <> case c.icBlob of
      Nothing -> "\xd8\x7a\x80"
      Just bc -> "\xd8\x79\x9f" <> encodeSourceBlobM bc <> "\xff"

readCanonArgM :: ByteString -> Int -> Maybe (Integer, Integer, Int)
readCanonArgM bs off
  | off < 0 || off >= BS.length bs = Nothing
  | add < 24 = Just (maj, add, off + 1)
  | otherwise = do
      (bc, minVal) <- case add of
        24 -> Just (1, 24)
        25 -> Just (2, 256)
        26 -> Just (4, 65_536)
        27 -> Just (8, 4_294_967_296)
        _ -> Nothing
      if off + 1 + bc > BS.length bs
        then Nothing
        else
          let val = BS.foldl' (\acc b -> acc * 256 + toInteger b) 0 (BS.take bc (BS.drop (off + 1) bs))
           in if val >= minVal then Just (maj, val, off + 1 + bc) else Nothing
  where
    ini = toInteger (BS.index bs off)
    maj = ini `div` 32
    add = ini `mod` 32

intSpanM :: IntCtrl -> Integer -> Maybe (Integer, Integer)
intSpanM c srcEnd
  | c.icStage == 3 = let a = c.icStart + c.icSrcLen in if a < srcEnd then Just (a, min 66 (srcEnd - a)) else Nothing
  | c.icStage == 0 = Just (c.icStart, min c.icSrcLen 67)
  | c.icStage == 1 = c.icBlob >>= sbSpanM
  | otherwise = Nothing

intStepM :: IntCtrl -> Integer -> Maybe ByteString -> Maybe IntCtrl
intStepM c srcEnd srcOpt
  | c.icStage == 0 = case srcOpt of
      Just bs | toInteger (BS.length bs) == min c.icSrcLen 67 ->
        let first = toInteger (BS.index bs 0)
         in if BS.length bs >= 2 && (first == 194 || first == 195) && BS.index bs 1 == 95
              then Just (IntCtrl 3 c.icStart 2 (if first == 195 then 1 else 0) Nothing)
              else
                let mMem
                      | first < 64 = do
                          (maj, val, nxt) <- readCanonArgM bs 0
                          if toInteger nxt == c.icSrcLen then Just (4 + intMemoryM (val + maj)) else Nothing
                      | first == 194 || first == 195 = do
                          (maj, magLen, magStart) <- readCanonArgM bs 1
                          if maj == 2 && magLen >= 9 && magLen <= 64 && toInteger magStart + magLen == c.icSrcLen && BS.index bs magStart /= 0
                            then
                              if first == 194
                                then Just (4 + bytesMemoryM magLen)
                                else
                                  let mv = BS.foldl' (\acc b -> acc * 256 + toInteger b) 0 (BS.take (fromInteger magLen) (BS.drop magStart bs))
                                   in Just (4 + intMemoryM (mv + 1))
                            else Nothing
                      | otherwise = Nothing
                 in (\m -> c {icStage = 1, icMemory = m, icBlob = Just (sbInitialM c.icStart c.icSrcLen)}) <$> mMem
      _ -> Nothing
  | c.icStage == 3 = case (srcOpt, intSpanM c srcEnd) of
      (Just bs, Just (absS, sLen)) | toInteger (BS.length bs) == sLen ->
        let first = toInteger (BS.index bs 0)
         in if first == 255
              then
                let enc = c.icSrcLen - 2
                    remB = enc `mod` 66
                    mLen
                      | c.icSrcLen < 68 = -1
                      | remB == 0 = (enc `div` 66) * 64
                      | remB >= 2 && remB <= 24 = (enc `div` 66) * 64 + remB - 1
                      | remB >= 26 && remB <= 65 = (enc `div` 66) * 64 + remB - 2
                      | otherwise = -1
                 in if mLen > 64
                      then
                        let sl' = c.icSrcLen + 1
                            carry = c.icMemory - 4 - mLen
                            fm = 4 + bytesMemoryM mLen + if carry == 1 && mLen `mod` 8 == 0 then 1 else 0
                         in Just (IntCtrl 1 c.icStart sl' fm (Just (sbInitialM c.icStart sl')))
                      else Nothing
              else
                if (c.icSrcLen - 2) `mod` 66 /= 0
                  then Nothing
                  else
                    let hl = if first >= 65 && first <= 87 then 1 else 2
                        cl
                          | hl == 1 = first - 64
                          | first == 88 && sLen >= 2 && let v = toInteger (BS.index bs 1) in v >= 24 && v <= 64 = toInteger (BS.index bs 1)
                          | otherwise = -1
                        isFirst = c.icSrcLen == 2
                     in if cl < 1 || absS + hl + cl >= srcEnd || (isFirst && (cl /= 64 || sLen < 3 || BS.index bs 2 == 0))
                          then Nothing
                          else
                            let prev = ((c.icSrcLen - 2) `div` 66) * 64
                                carry = if isFirst then c.icMemory else c.icMemory - 4 - prev
                                ones = carry == 1 && sliceLen bs hl cl == BS.replicate (fromInteger cl) 0xff
                             in Just c {icSrcLen = c.icSrcLen + hl + cl, icMemory = 4 + prev + cl + if ones then 1 else 0}
      _ -> Nothing
  | c.icStage == 1 = case c.icBlob of
      Just bc
        | bc.sbStage == 1 -> if srcOpt == Nothing then Just c {icStage = 2} else Nothing
        | otherwise -> (\bc' -> c {icBlob = Just bc'}) <$> sbStepM bc srcOpt
      Nothing -> Nothing
  | otherwise = Nothing

intFinalizeM :: IntCtrl -> Maybe DataSummary
intFinalizeM c
  | c.icStage /= 2 = Nothing
  | otherwise = do
      bc <- c.icBlob
      r <- finalizeBlobFrontierM bc.sbFrontier
      let nr = blake256 ("MidgardCekDataNodeV1\x84\x04" <> cborBytes r <> cborUint c.icSrcLen <> cborUint c.icMemory)
      Just (DataSummary nr c.icSrcLen c.icMemory)

-- DataSummary + DataFrame model ---------------------------------------------------

data DataSummary = DataSummary {dsRoot :: ByteString, dsCborLen :: Integer, dsMemory :: Integer}
  deriving stock (Eq, Show)

summaryD :: DataSummary -> Data
summaryD s = Constr 0 [B s.dsRoot, I s.dsCborLen, I s.dsMemory]

summaryDataM :: DataSummary -> Data
summaryDataM s = List [B s.dsRoot, I s.dsCborLen, I s.dsMemory]

encodeOptSummaryM :: Maybe DataSummary -> ByteString
encodeOptSummaryM Nothing = "\xd8\x7a\x80"
encodeOptSummaryM (Just s) = "\xd8\x79\x9f\x83" <> cborBytes s.dsRoot <> cborUint s.dsCborLen <> cborUint s.dsMemory <> "\xff"

data DataSeq = DataSeq {dqRoot :: ByteString, dqLen :: Integer, dqPay :: Integer, dqMem :: Integer}
  deriving stock (Eq, Show)

emptyListSeqM, emptyPairSeqM :: DataSeq
emptyListSeqM = DataSeq (blake256 "MidgardCekDataListNodeV1\x80") 0 0 0
emptyPairSeqM = DataSeq (blake256 "MidgardCekDataPairNodeV1\x80") 0 0 0

vmBranch :: ByteString -> ByteString -> ByteString
vmBranch l r = blake256 ("MidgardValidationMerkleBranchV1" <> l <> r)

vmRoot :: [ByteString] -> ByteString
vmRoot [leaf] = leaf
vmRoot ls = let (l, r) = splitAt (length ls `div` 2) ls in vmBranch (vmRoot l) (vmRoot r)

vmPathOf :: [ByteString] -> Int -> [ByteString]
vmPathOf ls index = go 31 ls index
  where
    go h rest at
      | not (testBit (length ls) h) = go (h - 1) rest at
      | at < size = within (take size rest) at
      | otherwise = go (h - 1) (drop size rest) (at - size)
      where
        size = 1 `shiftL` h
    within [_] _ = []
    within tree at
      | at < half = within l at <> [vmRoot r]
      | otherwise = within r (at - half) <> [vmRoot l]
      where
        half = length tree `div` 2
        (l, r) = splitAt half tree

childLeafHashM :: Integer -> DataSummary -> ByteString
childLeafHashM idx s = blake256 ("MidgardCekDataFrameChildV1\x84" <> cborUint idx <> cborBytes s.dsRoot <> cborUint s.dsCborLen <> cborUint s.dsMemory)

appendVmLeafM :: Integer -> [(Integer, ByteString)] -> ByteString -> [(Integer, ByteString)]
appendVmLeafM = go 0
  where
    go h remC ps carry
      | remC `mod` 2 == 0 = (h, carry) : ps
      | otherwise = case ps of
          (_, ph) : rest -> go (h + 1) (remC `div` 2) rest (vmBranch ph carry)
          [] -> error "bad peaks"

data DataFrame = DataFrame
  { dfKind :: Integer
  , dfCtor :: Integer
  , dfCtorRoot :: ByteString
  , dfCtorLen :: Integer
  , dfCtorMem :: Integer
  , dfTail :: ByteString
  , dfExpCh :: Integer
  , dfCount :: Integer
  , dfPeaks :: [(Integer, ByteString)]
  , dfCursor :: Integer
  , dfSeq :: DataSeq
  }
  deriving stock (Eq, Show)

frameD :: DataFrame -> Data
frameD f =
  Constr
    0
    [ I f.dfKind
    , I f.dfCtor
    , B f.dfCtorRoot
    , I f.dfCtorLen
    , I f.dfCtorMem
    , B f.dfTail
    , I f.dfExpCh
    , I f.dfCount
    , List [Constr 0 [I h, B r] | (h, r) <- f.dfPeaks]
    , I f.dfCursor
    , Constr 0 [B f.dfSeq.dqRoot, I f.dfSeq.dqLen, I f.dfSeq.dqPay, I f.dfSeq.dqMem]
    ]

hashFrameM :: DataFrame -> ByteString
hashFrameM f =
  blake256 $
    "MidgardCekDataFrameV1\x8b"
      <> cborUint f.dfKind
      <> cborUint f.dfCtor
      <> cborBytes f.dfCtorRoot
      <> cborUint f.dfCtorLen
      <> cborUint f.dfCtorMem
      <> cborBytes f.dfTail
      <> cborUint f.dfExpCh
      <> cborUint f.dfCount
      <> minimalHead 4 (toInteger (length f.dfPeaks))
      <> mconcat ["\x82" <> cborUint h <> cborBytes r | (h, r) <- f.dfPeaks]
      <> cborUint f.dfCursor
      <> "\x84"
      <> cborBytes f.dfSeq.dqRoot
      <> cborUint f.dfSeq.dqLen
      <> cborUint f.dfSeq.dqPay
      <> cborUint f.dfSeq.dqMem

initSmallFrameM :: Integer -> ByteString -> DataFrame
initSmallFrameM c tl = DataFrame 0 c "" 0 0 tl 0 0 [] 0 emptyListSeqM

initLargeFrameM :: ByteString -> Integer -> Integer -> ByteString -> DataFrame
initLargeFrameM r cl m tl = DataFrame 1 0 r cl m tl 0 0 [] 0 emptyListSeqM

initListFrameM :: ByteString -> DataFrame
initListFrameM tl = DataFrame 2 0 "" 0 0 tl 0 0 [] 0 emptyListSeqM

initMapFrameM :: ByteString -> Integer -> DataFrame
initMapFrameM tl expCh = DataFrame 3 0 "" 0 0 tl expCh 0 [] 0 emptyPairSeqM

appendFrameChildM :: DataFrame -> DataSummary -> DataFrame
appendFrameChildM f s =
  f {dfCount = f.dfCount + 1, dfPeaks = appendVmLeafM f.dfCount f.dfPeaks (childLeafHashM f.dfCount s)}

foldFrameListM :: DataFrame -> DataSummary -> DataFrame
foldFrameListM f h =
  let t = f.dfSeq
      n = t.dqLen + 1
      p = h.dsCborLen + t.dqPay
      m = h.dsMemory + t.dqMem
      r = blake256 ("MidgardCekDataListNodeV1\x87" <> cborBytes h.dsRoot <> cborUint h.dsCborLen <> cborUint h.dsMemory <> cborBytes t.dqRoot <> cborUint n <> cborUint p <> cborUint m)
   in f {dfCursor = f.dfCursor + 1, dfSeq = DataSeq r n p m}

foldFrameMapM :: DataFrame -> DataSummary -> DataSummary -> DataFrame
foldFrameMapM f k v =
  let t = f.dfSeq
      n = t.dqLen + 1
      p = k.dsCborLen + v.dsCborLen + t.dqPay
      m = k.dsMemory + v.dsMemory + t.dqMem
      r = blake256 ("MidgardCekDataPairNodeV1\x8a" <> cborBytes k.dsRoot <> cborUint k.dsCborLen <> cborUint k.dsMemory <> cborBytes v.dsRoot <> cborUint v.dsCborLen <> cborUint v.dsMemory <> cborBytes t.dqRoot <> cborUint n <> cborUint p <> cborUint m)
   in f {dfCursor = f.dfCursor + 1, dfSeq = DataSeq r n p m}

finalizeFrameM :: DataFrame -> DataSummary
finalizeFrameM f =
  let q = f.dfSeq
      listCL = if q.dqLen == 0 then 1 else 2 + q.dqPay
      m = 4 + q.dqMem
   in case f.dfKind of
        0 ->
          let cl = (if f.dfCtor <= 6 then 2 else 3) + listCL
              r = blake256 ("MidgardCekDataNodeV1\x86\x00" <> cborUint f.dfCtor <> cborUint q.dqLen <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
           in DataSummary r cl m
        1 ->
          let cl = 3 + f.dfCtorLen + listCL
              r = blake256 ("MidgardCekDataNodeV1\x88\x01" <> cborBytes f.dfCtorRoot <> cborUint f.dfCtorLen <> cborUint f.dfCtorMem <> cborUint q.dqLen <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
           in DataSummary r cl m
        2 ->
          let r = blake256 ("MidgardCekDataNodeV1\x85\x03" <> cborUint q.dqLen <> cborBytes q.dqRoot <> cborUint listCL <> cborUint m)
           in DataSummary r listCL m
        _ ->
          let cl = toInteger (BS.length (minimalHead 5 q.dqLen)) + q.dqPay
              r = blake256 ("MidgardCekDataNodeV1\x85\x02" <> cborUint q.dqLen <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
           in DataSummary r cl m

-- Traverse control model ----------------------------------------------------------

data TravCtrl = TravCtrl
  { tcVersion :: Integer
  , tcStage :: Integer
  , tcStart :: Integer
  , tcLen :: Integer
  , tcOff :: Integer
  , tcFrameRoot :: ByteString
  , tcInt :: Maybe IntCtrl
  , tcBytes :: Maybe BytesCtrl
  , tcResult :: Maybe DataSummary
  }
  deriving stock (Eq, Show)

travCtrlD :: TravCtrl -> Data
travCtrlD c =
  Constr
    0
    [ I c.tcVersion
    , I c.tcStage
    , I c.tcStart
    , I c.tcLen
    , I c.tcOff
    , B c.tcFrameRoot
    , optionData (intCtrlD <$> c.tcInt)
    , optionData (bytesCtrlD <$> c.tcBytes)
    , optionData (summaryD <$> c.tcResult)
    ]

travCtrlDataM :: TravCtrl -> Data
travCtrlDataM c =
  List
    [ I c.tcVersion
    , I c.tcStage
    , I c.tcStart
    , I c.tcLen
    , I c.tcOff
    , B c.tcFrameRoot
    , optionData (intCtrlDataM <$> c.tcInt)
    , optionData (bytesCtrlDataM <$> c.tcBytes)
    , optionData (summaryDataM <$> c.tcResult)
    ]

encodeTravCtrlM :: TravCtrl -> ByteString
encodeTravCtrlM c =
  "\x89"
    <> cborUint c.tcVersion
    <> cborUint c.tcStage
    <> cborUint c.tcStart
    <> cborUint c.tcLen
    <> cborUint c.tcOff
    <> cborBytes c.tcFrameRoot
    <> maybe "\xd8\x7a\x80" (\x -> "\xd8\x79\x9f" <> encodeIntCtrlM x <> "\xff") c.tcInt
    <> maybe "\xd8\x7a\x80" (\x -> "\xd8\x79\x9f" <> encodeBytesCtrlM x <> "\xff") c.tcBytes
    <> encodeOptSummaryM c.tcResult

initTravM :: Integer -> Integer -> TravCtrl
initTravM s l = TravCtrl 1 0 s l 0 "" Nothing Nothing Nothing

-- Action constructors as Plutus Data
actNoAction, actHeadScalar, actHeadSeq, actHeadMap, actHeadLargeCtor :: Data
actNoAction = Constr 0 []
actHeadScalar = Constr 1 []
actHeadSeq = Constr 2 []
actHeadMap = Constr 3 []
actHeadLargeCtor = Constr 4 []

actAttachScalar :: Maybe DataFrame -> Data
actAttachScalar p = Constr 5 [optionData (frameD <$> p)]

actFoldList :: DataFrame -> Integer -> DataSummary -> [ByteString] -> Data
actFoldList f idx ch sibs = Constr 6 [frameD f, I idx, summaryD ch, List (B <$> sibs)]

actFoldMap :: DataFrame -> Integer -> DataSummary -> DataSummary -> [ByteString] -> [ByteString] -> Data
actFoldMap f pidx k v ks vs = Constr 7 [frameD f, I pidx, summaryD k, summaryD v, List (B <$> ks), List (B <$> vs)]

actFinalizeFrame :: DataFrame -> Maybe DataFrame -> Data
actFinalizeFrame f p = Constr 8 [frameD f, optionData (frameD <$> p)]

spanD :: (Integer, Integer) -> Data
spanD (s, l) = Constr 0 [I s, I l]

transD :: Integer -> ByteString -> Maybe DataSummary -> Data
transD st r res = Constr 0 [I st, B r, optionData (summaryD <$> res)]

-- Trace helpers for model fixtures ------------------------------------------------

runIntToTerm :: IntCtrl -> ByteString -> Integer -> IntCtrl
runIntToTerm ic src srcStart
  | ic.icStage == 2 = ic
  | otherwise =
      let srcEnd = srcStart + toInteger (BS.length src)
          arg = (\(a, l) -> sliceLen src (a - srcStart) l) <$> intSpanM ic srcEnd
       in runIntToTerm (fromJust (intStepM ic srcEnd arg)) src srcStart

runBytesToTerm :: BytesCtrl -> ByteString -> Integer -> BytesCtrl
runBytesToTerm bc src srcStart
  | bc.bcStage == 3 = bc
  | otherwise =
      let srcEnd = srcStart + toInteger (BS.length src)
          arg = (\(a, l) -> sliceLen src (a - srcStart) l) <$> bytesSpanM bc srcEnd
       in runBytesToTerm (fromJust (bytesStepM bc srcEnd arg)) src srcStart

-- Goldens from cek-data-traverse-v1.test.ak ---------------------------------------

goldenActiveIntCbor, goldenActiveBytesCbor :: ByteString
goldenActiveIntCbor = hx "890101110b0040d8799f860100110b00d87a80ffd87a80d87a80"
goldenActiveBytesCbor = hx "8901021118460040d87a80d8799f860102110100d87a80ffd87a80"

goldenActiveIntCtrl, goldenActiveBytesCtrl :: TravCtrl
goldenActiveIntCtrl = TravCtrl 1 1 17 11 0 "" (Just (IntCtrl 0 17 11 0 Nothing)) Nothing Nothing
goldenActiveBytesCtrl = TravCtrl 1 2 17 70 0 "" Nothing (Just (BytesCtrl 2 17 1 0 Nothing)) Nothing

-- =================================================================================
-- Test tree
-- =================================================================================

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "k-cekdata3 (K117: cek_data_traverse_v1)"
    [ modelSanityTests
    , traverseProbes
    ]
  where
    -- Canonical fixtures across every stage 0..7 ----------------------------------

    -- 1. Nested container: Constr 0 [List []] = d8799f80ff (5B at start=17)
    srcNested = hx "d8799f80ff"
    tcNested0 = initTravM 17 5
    frParent0 = initSmallFrameM 0 ""
    tcNestedParentOpen = tcNested0 {tcStage = 0, tcOff = 3, tcFrameRoot = hashFrameM frParent0}
    frChildEmpty = initListFrameM (hashFrameM frParent0)
    tcNestedChildOpen = tcNested0 {tcStage = 6, tcOff = 4, tcFrameRoot = hashFrameM frChildEmpty}
    sumChildEmpty = finalizeFrameM frChildEmpty
    frParent1 = appendFrameChildM frParent0 sumChildEmpty
    tcNestedClose = tcNested0 {tcStage = 5, tcOff = 4, tcFrameRoot = hashFrameM frParent1}
    tcNestedFold = tcNested0 {tcStage = 6, tcOff = 5, tcFrameRoot = hashFrameM frParent1}
    frParentFolded = foldFrameListM frParent1 sumChildEmpty
    tcNestedFolded = tcNestedFold {tcFrameRoot = hashFrameM frParentFolded}
    sumNested = finalizeFrameM frParentFolded
    tcNestedTerm = TravCtrl 1 7 17 5 5 "" Nothing Nothing (Just sumNested)

    -- 2. Large constructor: Constr 128 [I 1] = d8668218809f01ff (8B at start=17)
    srcLarge = hx "d8668218809f01ff"
    tcLarge0 = initTravM 17 8
    icLarge0 = IntCtrl 0 20 2 0 Nothing
    tcLargeCtor0 = TravCtrl 1 3 17 8 3 "" (Just icLarge0) Nothing Nothing
    icLargeTerm = runIntToTerm icLarge0 srcLarge 17
    tcLargeCtorTerm = tcLargeCtor0 {tcInt = Just icLargeTerm}
    tcLargeFields = TravCtrl 1 4 17 8 5 "" (Just icLargeTerm) Nothing Nothing
    largeCtorRoot = fromJust (finalizeBlobFrontierM (fromJust icLargeTerm.icBlob).sbFrontier)
    frLarge0 = initLargeFrameM largeCtorRoot 2 icLargeTerm.icMemory ""
    tcLargeOpened = TravCtrl 1 0 17 8 6 (hashFrameM frLarge0) Nothing Nothing Nothing

    -- 3. Map: Map [(I 1, B "j")] = a101416a (4B at start=17)
    srcMap = hx "a101416a"
    tcMap0 = initTravM 17 4
    frMap0 = initMapFrameM "" 2
    tcMapOpened = TravCtrl 1 0 17 4 1 (hashFrameM frMap0) Nothing Nothing Nothing
    icKey1 = runIntToTerm (IntCtrl 0 18 1 0 Nothing) srcMap 17
    sumKey1 = fromJust (intFinalizeM icKey1)
    bcVal1 = runBytesToTerm (BytesCtrl 0 19 2 0 Nothing) srcMap 17
    sumVal1 = fromJust (bytesFinalizeM bcVal1)
    frMap1 = appendFrameChildM frMap0 sumKey1
    frMap2 = appendFrameChildM frMap1 sumVal1
    mapLeaves = [childLeafHashM 0 sumKey1, childLeafHashM 1 sumVal1]
    frMapFolded = foldFrameMapM frMap2 sumKey1 sumVal1
    tcMapFold = TravCtrl 1 6 17 4 4 (hashFrameM frMap2) Nothing Nothing Nothing
    tcMapFolded = tcMapFold {tcFrameRoot = hashFrameM frMapFolded}
    sumMap = finalizeFrameM frMapFolded
    tcMapTerm = TravCtrl 1 7 17 4 4 "" Nothing Nothing (Just sumMap)

    -- 4. Standalone integer & bytes scalars
    srcInt1 = hx "01"
    tcInt1Init = initTravM 17 1
    icInt1Start = IntCtrl 0 17 1 0 Nothing
    tcInt1Open = TravCtrl 1 1 17 1 0 "" (Just icInt1Start) Nothing Nothing
    icInt1Term = runIntToTerm icInt1Start srcInt1 17
    tcInt1Term = tcInt1Open {tcInt = Just icInt1Term}
    sumInt1 = fromJust (intFinalizeM icInt1Term)
    tcInt1Done = TravCtrl 1 7 17 1 1 "" Nothing Nothing (Just sumInt1)

    srcBytes65 = "\x5f\x58\x40" <> BS.replicate 64 0x6a <> "\x41\x6a\xff"
    bcBytes65Term = runBytesToTerm (BytesCtrl 2 17 1 0 Nothing) srcBytes65 17
    tcBytes65Term = TravCtrl 1 2 17 70 0 "" Nothing (Just bcBytes65Term) Nothing
    sumBytes65 = fromJust (bytesFinalizeM bcBytes65Term)
    tcBytes65Done = TravCtrl 1 7 17 70 70 "" Nothing Nothing (Just sumBytes65)

    -- Indefinite 128B bytes (134B CBOR -> span 109 <= 132)
    srcBytes128 = "\x5f\x58\x40" <> BS.replicate 64 0x6a <> "\x58\x40" <> BS.replicate 64 0x6a <> "\xff"
    bcBytes128M0 = BytesCtrl 2 17 1 0 Nothing
    bcBytes128M1 = fromJust (bytesStepM bcBytes128M0 151 (Just "\x58\x40"))
    bcBytes128M2 = fromJust (bytesStepM bcBytes128M1 151 (Just "\x58\x40"))
    bcBytes128Blob = fromJust (bytesStepM bcBytes128M2 151 (Just "\xff"))
    tcBytes128Blob = TravCtrl 1 2 17 134 0 "" Nothing (Just bcBytes128Blob) Nothing

    -- 65B chunked bignum scalar 2^512 (71B CBOR)
    srcBignum65 = hx "c25f5840010000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000004100ff"
    icBignum65Term = runIntToTerm (IntCtrl 3 17 2 0 Nothing) srcBignum65 17

    -- Trailing bytes & truncated parent controls for unreadable_v1
    tcIntTrailing = TravCtrl 1 1 17 2 0 "" (Just icInt1Term) Nothing Nothing -- I 1 ends at off=1 < 2
    tcBytesTrailing = TravCtrl 1 2 17 71 0 "" Nothing (Just bcBytes65Term) Nothing -- 65B ends at off=70 < 71
    tcEmptyListTrailing = TravCtrl 1 6 17 2 1 (hashFrameM (initListFrameM "")) Nothing Nothing Nothing -- 80 ends at off=1 < 2
    frListNeedBreak = initListFrameM ""
    tcIntTruncParent = TravCtrl 1 1 17 2 1 (hashFrameM frListNeedBreak) (Just (runIntToTerm (IntCtrl 0 18 1 0 Nothing) "\x9f\x01" 17)) Nothing Nothing -- 9f01 ends at off=2 == len=2 without 0xff!
    frChildNeedBreak = initListFrameM (hashFrameM frListNeedBreak)
    tcChildTruncParent = TravCtrl 1 6 17 2 2 (hashFrameM frChildNeedBreak) Nothing Nothing Nothing -- 9f80 ends at off=2 == len=2 without 0xff!

    modelSanityTests =
      testGroup
        "independent models against Aiken goldens"
        [ testCase "active integer & bytes control CBOR goldens" $ do
            encodeTravCtrlM goldenActiveIntCtrl @?= goldenActiveIntCbor
            encodeTravCtrlM goldenActiveBytesCtrl @?= goldenActiveBytesCbor
        , testCase "65-byte chunked bignum scalar 2^512 golden" $ do
            let s = fromJust (intFinalizeM icBignum65Term)
            s.dsCborLen @?= 71
            s.dsMemory @?= 13
            s.dsRoot @?= hx "cab3184095fef7e4d8b95617d827cbda628b6d97fe3d6c22a1bc0df010769667"
        , testCase "128B indefinite bytes delegated span == 109 <= 132" $ do
            bytesSpanM bcBytes128Blob 151 @?= Just (18, 109)
        ]

    traverseProbes =
      let badControls :: [(String, TravCtrl)]
          badControls =
            [ ("wrong version (0)", tcNested0 {tcVersion = 0})
            , ("wrong version (2)", tcNested0 {tcVersion = 2})
            , ("stage -1", tcNested0 {tcStage = -1})
            , ("stage 8", tcNested0 {tcStage = 8})
            , ("negative source_start", tcNested0 {tcStart = -1})
            , ("source_start > u32Max", tcNested0 {tcStart = u32Max + 1})
            , ("source_length 0", tcNested0 {tcLen = 0})
            , ("source_length > u32Max", tcNested0 {tcLen = u32Max + 1})
            , ("negative offset", tcNested0 {tcOff = -1})
            , ("offset > source_length", tcNested0 {tcOff = 6})
            , ("frame_root 31 bytes", tcNested0 {tcFrameRoot = BS.replicate 31 0xaa})
            , ("head stage offset == source_length", tcNested0 {tcOff = 5})
            , ("head stage empty frame_root with offset > 0", tcNested0 {tcOff = 1})
            , ("head stage Some integer", tcNested0 {tcInt = Just icInt1Start})
            , ("head stage Some bytes", tcNested0 {tcBytes = Just bcBytes128M0})
            , ("head stage Some result", tcNested0 {tcResult = Just sumInt1})
            , ("integer stage None integer", goldenActiveIntCtrl {tcInt = Nothing})
            , ("integer stage source_start mismatch", goldenActiveIntCtrl {tcInt = Just (IntCtrl 0 18 11 0 Nothing)})
            , ("integer stage exceeds source_length", goldenActiveIntCtrl {tcInt = Just (IntCtrl 0 17 12 0 Nothing)})
            , ("bytes stage None bytes", goldenActiveBytesCtrl {tcBytes = Nothing})
            , ("bytes stage source_start mismatch", goldenActiveBytesCtrl {tcBytes = Just (BytesCtrl 2 18 1 0 Nothing)})
            , ("bytes stage exceeds source_length", goldenActiveBytesCtrl {tcBytes = Just (BytesCtrl 0 17 71 0 Nothing)})
            , ("large_constructor stage integer reaches source_length (no room for fields)", tcLargeCtor0 {tcLen = 5})
            , ("large_fields stage non-terminal integer", tcLargeFields {tcInt = Just icLarge0})
            , ("large_fields stage cursor mismatch", tcLargeFields {tcOff = 6})
            , ("large_fields stage offset == source_length", tcLargeFields {tcLen = 5})
            , ("close stage empty frame_root", tcNestedClose {tcFrameRoot = ""})
            , ("close stage offset == source_length", tcNestedClose {tcOff = 5})
            , ("fold stage empty frame_root", tcNestedFold {tcFrameRoot = ""})
            , ("terminal stage offset < source_length", tcNestedTerm {tcOff = 4})
            , ("terminal stage non-empty frame_root", tcNestedTerm {tcFrameRoot = BS.replicate 32 0xaa})
            , ("terminal stage None result", tcNestedTerm {tcResult = Nothing})
            , ("terminal stage malformed result (mem 3)", tcNestedTerm {tcResult = Just sumNested {dsMemory = 3}})
            ]
          badTraverseData :: [(String, Data)]
          badTraverseData =
            [ ("not a list", I 0)
            , ("too few fields (8)", List (take 8 (case travCtrlDataM tcNested0 of List xs -> xs; _ -> [])))
            , ("too many fields (10)", List (case travCtrlDataM tcNested0 of List xs -> xs <> [I 0]; _ -> []))
            , ("bad integer option tag", List [I 1, I 0, I 17, I 5, I 0, B "", Constr 2 [], Constr 1 [], Constr 1 []])
            , ("bad bytes option tag", List [I 1, I 0, I 17, I 5, I 0, B "", Constr 1 [], Constr 2 [], Constr 1 []])
            , ("bad summary option tag", List [I 1, I 0, I 17, I 5, I 0, B "", Constr 1 [], Constr 1 [], Constr 2 []])
            , ("summary with 2 fields", List [I 1, I 7, I 17, I 5, I 5, B "", Constr 1 [], Constr 1 [], Constr 0 [List [B (BS.replicate 32 1), I 5]]])
            , ("malformed control", travCtrlDataM (tcNested0 {tcStage = 8}))
            ]
          badTraverseCbor :: [(String, ByteString)]
          badTraverseCbor =
            [ ("empty", "")
            , ("truncated active int golden", BS.init goldenActiveIntCbor)
            , ("trailing byte", goldenActiveIntCbor <> "\x00")
            , ("wrong version", "\x89\x02" <> BS.drop 2 goldenActiveIntCbor)
            , ("non-canonical source_start", "\x89\x01\x00\x18\x11\x05\x00\x40\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80")
            , ("stage head with Some integer", "\x89\x01\x00" <> BS.drop 3 goldenActiveIntCbor)
            , ("stage integer with None integer", "\x89\x01\x01\x11\x0b\x00\x40\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80")
            , ("stage bytes with None bytes", "\x89\x01\x02\x11\x18\x46\x00\x40\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80")
            , ("stage terminal with None result", "\x89\x01\x07\x11\x05\x05\x40\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80")
            , ("definite Some wrapper on active int", let (p, r) = BS.breakSubstring "\xd8\x79\x9f" goldenActiveIntCbor in p <> "\xd8\x79\x81" <> BS.drop 3 r)
            ]
          r32 = BS.replicate 32 0xaa
          r31 = BS.replicate 31 0xaa
       in testGroup
            "cek_data_traverse_v1"
            [ probes
                "cek_data_traverse_v1.control_is_well_formed.mint"
                (plam $ \a -> boolD (DT.pcontrolIsWellFormed # DT.pfromTraverseData (pat 0 a)))
                [ ( "all 8 valid stages"
                  , [ ProbeCase "cost: stage_head initial" [travCtrlD tcNested0] (Returns (boolData True))
                    , ProbeCase "cost: stage_integer active" [travCtrlD goldenActiveIntCtrl] (Returns (boolData True))
                    , ProbeCase "cost: stage_bytes blob 128B" [travCtrlD tcBytes128Blob] (Returns (boolData True))
                    , ProbeCase "cost: stage_large_fields terminal int" [travCtrlD tcLargeFields] (Returns (boolData True))
                    , ProbeCase "cost: stage_terminal" [travCtrlD tcNestedTerm] (Returns (boolData True))
                    , ProbeCase "stage_head with frame_root" [travCtrlD tcNestedParentOpen] (Returns (boolData True))
                    , ProbeCase "stage_bytes measure golden" [travCtrlD goldenActiveBytesCtrl] (Returns (boolData True))
                    , ProbeCase "stage_large_constructor" [travCtrlD tcLargeCtor0] (Returns (boolData True))
                    , ProbeCase "stage_close" [travCtrlD tcNestedClose] (Returns (boolData True))
                    , ProbeCase "stage_fold" [travCtrlD tcNestedFold] (Returns (boolData True))
                    ]
                  )
                , ("rejected controls (False)", [ProbeCase l [travCtrlD c] (Returns (boolData False)) | (l, c) <- badControls])
                ]
            , probes
                "cek_data_traverse_v1.initial_control.mint"
                (plam $ \a -> DT.ptoTraverseData (DT.pinitialControl # intArg 0 a # intArg 1 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: start=17, len=5" [I 17, I 5] (Returns (travCtrlD tcNested0))
                    , ProbeCase "min (0, 1)" [I 0, I 1] (Returns (travCtrlD (initTravM 0 1)))
                    , ProbeCase "max (u32Max, u32Max)" [I u32Max, I u32Max] (Returns (travCtrlD (initTravM u32Max u32Max)))
                    , ProbeCase "negative start fails" [I (-1), I 5] Fails
                    , ProbeCase "start > u32Max fails" [I (u32Max + 1), I 5] Fails
                    , ProbeCase "len 0 fails" [I 0, I 0] Fails
                    , ProbeCase "len > u32Max fails" [I 0, I (u32Max + 1)] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.encode_optional_summary.mint"
                (plam $ \a -> pB (DT.pencodeOptionalSummary # pat 0 a))
                [ ( "valid & malformed"
                  , [ ProbeCase "cost: None" [optionData Nothing] (Returns (B (encodeOptSummaryM Nothing)))
                    , ProbeCase "cost: Some summary" [optionData (Just (summaryD sumNested))] (Returns (B (encodeOptSummaryM (Just sumNested))))
                    , ProbeCase "Some u64Max cbor/mem" [optionData (Just (summaryD (DataSummary r32 u64Max u64Max)))] (Returns (B (encodeOptSummaryM (Just (DataSummary r32 u64Max u64Max)))))
                    , ProbeCase "31B root fails" [optionData (Just (summaryD (DataSummary r31 1 4)))] Fails
                    , ProbeCase "cbor_length 0 fails" [optionData (Just (summaryD (DataSummary r32 0 4)))] Fails
                    , ProbeCase "memory 3 fails" [optionData (Just (summaryD (DataSummary r32 1 3)))] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.encode_control.mint"
                (plam $ \a -> pB (DT.pencodeControl # DT.pfromTraverseData (pat 0 a)))
                [ ( "all stages & goldens"
                  , [ ProbeCase "cost: active int golden" [travCtrlD goldenActiveIntCtrl] (Returns (B goldenActiveIntCbor))
                    , ProbeCase "cost: active bytes golden" [travCtrlD goldenActiveBytesCtrl] (Returns (B goldenActiveBytesCbor))
                    , ProbeCase "cost: stage_terminal" [travCtrlD tcNestedTerm] (Returns (B (encodeTravCtrlM tcNestedTerm)))
                    , ProbeCase "cost: stage_bytes blob 128B" [travCtrlD tcBytes128Blob] (Returns (B (encodeTravCtrlM tcBytes128Blob)))
                    , ProbeCase "stage_head" [travCtrlD tcNested0] (Returns (B (encodeTravCtrlM tcNested0)))
                    , ProbeCase "stage_large_fields" [travCtrlD tcLargeFields] (Returns (B (encodeTravCtrlM tcLargeFields)))
                    , ProbeCase "stage_close" [travCtrlD tcNestedClose] (Returns (B (encodeTravCtrlM tcNestedClose)))
                    , ProbeCase "stage_fold" [travCtrlD tcNestedFold] (Returns (B (encodeTravCtrlM tcNestedFold)))
                    ]
                  )
                , ("malformed fails", [ProbeCase l [travCtrlD c] Fails | (l, c) <- take 6 badControls])
                ]
            , probes
                "cek_data_traverse_v1.control_from_data.mint"
                (plam $ \a -> DT.ptoTraverseData (DT.pcontrolFromData # pat 0 a))
                [ ( "valid"
                  , [ ProbeCase "cost: active int golden" [travCtrlDataM goldenActiveIntCtrl] (Returns (travCtrlD goldenActiveIntCtrl))
                    , ProbeCase "cost: active bytes golden" [travCtrlDataM goldenActiveBytesCtrl] (Returns (travCtrlD goldenActiveBytesCtrl))
                    , ProbeCase "cost: stage_terminal" [travCtrlDataM tcNestedTerm] (Returns (travCtrlD tcNestedTerm))
                    , ProbeCase "stage_large_fields" [travCtrlDataM tcLargeFields] (Returns (travCtrlD tcLargeFields))
                    , ProbeCase "stage_fold" [travCtrlDataM tcNestedFold] (Returns (travCtrlD tcNestedFold))
                    ]
                  )
                , ("misshapen & malformed (Fail)", [ProbeCase l [d] Fails | (l, d) <- badTraverseData])
                ]
            , probes
                "cek_data_traverse_v1.decode_control.mint"
                (plam $ \a -> DT.ptoTraverseData (DT.pdecodeControl # strArg 0 a))
                [ ( "all stages & goldens"
                  , [ ProbeCase "cost: active int golden" [B goldenActiveIntCbor] (Returns (travCtrlD goldenActiveIntCtrl))
                    , ProbeCase "cost: active bytes golden" [B goldenActiveBytesCbor] (Returns (travCtrlD goldenActiveBytesCtrl))
                    , ProbeCase "cost: stage_terminal" [B (encodeTravCtrlM tcNestedTerm)] (Returns (travCtrlD tcNestedTerm))
                    , ProbeCase "cost: stage_bytes blob 128B" [B (encodeTravCtrlM tcBytes128Blob)] (Returns (travCtrlD tcBytes128Blob))
                    , ProbeCase "stage_head" [B (encodeTravCtrlM tcNested0)] (Returns (travCtrlD tcNested0))
                    , ProbeCase "stage_large_constructor" [B (encodeTravCtrlM tcLargeCtor0)] (Returns (travCtrlD tcLargeCtor0))
                    , ProbeCase "stage_large_fields" [B (encodeTravCtrlM tcLargeFields)] (Returns (travCtrlD tcLargeFields))
                    , ProbeCase "stage_close" [B (encodeTravCtrlM tcNestedClose)] (Returns (travCtrlD tcNestedClose))
                    , ProbeCase "stage_fold" [B (encodeTravCtrlM tcNestedFold)] (Returns (travCtrlD tcNestedFold))
                    ]
                  )
                , ("rejected wire inputs (Fail)", [ProbeCase l [B bs] Fails | (l, bs) <- badTraverseCbor])
                ]
            , probes
                "cek_data_traverse_v1.next_source_span.mint"
                (plam $ \a -> maybeD id (DT.pnextSourceSpan # DT.pfromTraverseData (pat 0 a)))
                [ ( "all stages & malformed"
                  , [ ProbeCase "cost: stage_head (5B)" [travCtrlD tcNested0] (Returns (optionData (Just (spanD (17, 5)))))
                    , ProbeCase "cost: stage_bytes blob 128B (span 109)" [travCtrlD tcBytes128Blob] (Returns (optionData (Just (spanD (18, 109)))))
                    , ProbeCase "cost: stage_large_fields (1B)" [travCtrlD tcLargeFields] (Returns (optionData (Just (spanD (22, 1)))))
                    , ProbeCase "stage_integer active" [travCtrlD goldenActiveIntCtrl] (Returns (optionData (Just (spanD (17, 11)))))
                    , ProbeCase "stage_large_constructor" [travCtrlD tcLargeCtor0] (Returns (optionData (Just (spanD (20, 2)))))
                    , ProbeCase "stage_close" [travCtrlD tcNestedClose] (Returns (optionData (Just (spanD (21, 1)))))
                    , ProbeCase "stage_fold -> None" [travCtrlD tcNestedFold] (Returns (optionData Nothing))
                    , ProbeCase "stage_terminal -> None" [travCtrlD tcNestedTerm] (Returns (optionData Nothing))
                    , ProbeCase "malformed -> None" [travCtrlD (tcNested0 {tcVersion = 2})] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_next_source_span.mint"
                (plam $ \a -> maybeD id (DT.pprevalidatedNextSourceSpan # DT.pfromTraverseData (pat 0 a)))
                [ ( "all stages"
                  , [ ProbeCase "cost: stage_head (clamped to 14)" [travCtrlD (initTravM 17 100)] (Returns (optionData (Just (spanD (17, 14)))))
                    , ProbeCase "cost: stage_bytes blob 128B (span 109)" [travCtrlD tcBytes128Blob] (Returns (optionData (Just (spanD (18, 109)))))
                    , ProbeCase "cost: stage_large_fields (1B)" [travCtrlD tcLargeFields] (Returns (optionData (Just (spanD (22, 1)))))
                    , ProbeCase "stage_integer terminal -> None" [travCtrlD tcInt1Term] (Returns (optionData Nothing))
                    , ProbeCase "stage_fold -> None" [travCtrlD tcNestedFold] (Returns (optionData Nothing))
                    , ProbeCase "stage_integer None integer fails" [travCtrlD (goldenActiveIntCtrl {tcInt = Nothing})] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_head_scalar.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedHeadScalar # DT.pfromTraverseData (pat 0 a) # strArg 1 a))
                [ ( "scalar heads & rejections"
                  , [ ProbeCase "cost: definite uint 1 (0x01)" [travCtrlD tcInt1Init, B srcInt1] (Returns (optionData (Just (travCtrlD tcInt1Open))))
                    , ProbeCase "cost: definite neg bignum 11B" [travCtrlD (initTravM 17 11), B (hx "c349010000000000000000")] (Returns (optionData (Just (travCtrlD goldenActiveIntCtrl))))
                    , ProbeCase "cost: indefinite bytes 0x5f" [travCtrlD (initTravM 17 70), B (BS.take 14 srcBytes65)] (Returns (optionData (Just (travCtrlD goldenActiveBytesCtrl))))
                    , ProbeCase "indefinite bignum 0xc25f -> measure" [travCtrlD (initTravM 17 71), B (BS.take 14 srcBignum65)] (Returns (optionData (Just (travCtrlD (TravCtrl 1 1 17 71 0 "" (Just (IntCtrl 3 17 2 0 Nothing)) Nothing Nothing)))))
                    , ProbeCase "definite bytes 1B (0x4101)" [travCtrlD (initTravM 17 2), B "\x41\x01"] (Returns (optionData (Just (travCtrlD (TravCtrl 1 2 17 2 0 "" Nothing (Just (BytesCtrl 0 17 2 0 Nothing)) Nothing)))))
                    , ProbeCase "definite bytes > 64B refused" [travCtrlD (initTravM 17 67), B "\x58\x41\x00"] (Returns (optionData Nothing))
                    , ProbeCase "item exceeds source_length refused" [travCtrlD (initTravM 17 1), B "\x41"] (Returns (optionData Nothing))
                    , ProbeCase "container head 0x80 refused" [travCtrlD (initTravM 17 1), B "\x80"] (Returns (optionData Nothing))
                    , ProbeCase "empty bytes fails via at(0)" [travCtrlD (initTravM 17 1), B ""] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_head_sequence.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedHeadSequence # DT.pfromTraverseData (pat 0 a) # strArg 1 a))
                [ ( "small constr, list & rejections"
                  , [ ProbeCase "cost: Constr 0 indef (d8799f)" [travCtrlD tcNested0, B srcNested] (Returns (optionData (Just (travCtrlD tcNestedParentOpen))))
                    , ProbeCase "cost: empty list (0x80) inside parent" [travCtrlD tcNestedParentOpen, B "\x80\xff"] (Returns (optionData (Just (travCtrlD tcNestedChildOpen))))
                    , ProbeCase "cost: Constr 7 empty (d9050080)" [travCtrlD (initTravM 17 4), B (hx "d9050080")] (Returns (optionData (Just (travCtrlD (TravCtrl 1 6 17 4 4 (hashFrameM (initSmallFrameM 7 "")) Nothing Nothing Nothing)))))
                    , ProbeCase "Constr 127 empty (d9057880)" [travCtrlD (initTravM 17 4), B (hx "d9057880")] (Returns (optionData (Just (travCtrlD (TravCtrl 1 6 17 4 4 (hashFrameM (initSmallFrameM 127 "")) Nothing Nothing Nothing)))))
                    , ProbeCase "tag 1401 (> 127) refused" [travCtrlD (initTravM 17 4), B (hx "d9057980")] (Returns (optionData Nothing))
                    , ProbeCase "truncated indef list 0x9f refused" [travCtrlD (initTravM 17 1), B "\x9f"] (Returns (optionData Nothing))
                    , ProbeCase "definite 1-elem list 0x81 refused" [travCtrlD (initTravM 17 2), B "\x81\x00"] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_head_map.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedHeadMap # DT.pfromTraverseData (pat 0 a) # strArg 1 a))
                [ ( "maps & rejections"
                  , [ ProbeCase "cost: 1-pair map (0xa1)" [travCtrlD tcMap0, B srcMap] (Returns (optionData (Just (travCtrlD tcMapOpened))))
                    , ProbeCase "cost: empty map (0xa0) -> stage_fold" [travCtrlD (initTravM 17 1), B "\xa0"] (Returns (optionData (Just (travCtrlD (TravCtrl 1 6 17 1 1 (hashFrameM (initMapFrameM "" 0)) Nothing Nothing Nothing)))))
                    , ProbeCase "truncated non-empty map (0xa1, len 1) refused" [travCtrlD (initTravM 17 1), B "\xa1"] (Returns (optionData Nothing))
                    , ProbeCase "indefinite map (0xbf) refused" [travCtrlD (initTravM 17 2), B "\xbf\xff"] (Returns (optionData Nothing))
                    , ProbeCase "map count > u32Max/2 refused" [travCtrlD (initTravM 17 10), B "\xba\x80\x00\x00\x00"] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_head_large_constructor.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedHeadLargeConstructor # DT.pfromTraverseData (pat 0 a) # strArg 1 a))
                [ ( "large constructors & rejections"
                  , [ ProbeCase "cost: Constr 128 (d866821880...)" [travCtrlD tcLarge0, B srcLarge] (Returns (optionData (Just (travCtrlD tcLargeCtor0))))
                    , ProbeCase "Constr u64Max" [travCtrlD (initTravM 17 13), B (hx "d866821bffffffffffffffff80")] (Returns (optionData (Just (travCtrlD (TravCtrl 1 3 17 13 3 "" (Just (IntCtrl 0 20 9 0 Nothing)) Nothing Nothing)))))
                    , ProbeCase "small index 127 (d86682187f80) refused" [travCtrlD (initTravM 17 6), B (hx "d86682187f80")] (Returns (optionData Nothing))
                    , ProbeCase "bignum index (d86682c249...) refused" [travCtrlD (initTravM 17 17), B (BS.take 14 (hx "d86682c2490100000000000000009f01ff"))] (Returns (optionData Nothing))
                    , ProbeCase "no room for fields (len 5) refused" [travCtrlD (initTravM 17 5), B (hx "d866821880")] (Returns (optionData Nothing))
                    , ProbeCase "wrong prefix refused" [travCtrlD (initTravM 17 6), B (hx "d86683188080")] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_attach_integer.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedAttachInteger # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "root & parent attach"
                  , [ ProbeCase "cost: root scalar -> terminal" [travCtrlD tcInt1Term, optionData Nothing] (Returns (optionData (Just (travCtrlD tcInt1Done))))
                    , ProbeCase "cost: attach key 1 into map parent" [travCtrlD (TravCtrl 1 1 17 4 1 (hashFrameM frMap0) (Just icKey1) Nothing Nothing), optionData (Just (frameD frMap0))] (Returns (optionData (Just (travCtrlD (TravCtrl 1 0 17 4 2 (hashFrameM frMap1) Nothing Nothing Nothing)))))
                    , ProbeCase "non-terminal integer -> None" [travCtrlD tcInt1Open, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "trailing bytes -> None" [travCtrlD tcIntTrailing, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "wrong parent hash -> None" [travCtrlD (TravCtrl 1 1 17 4 1 (hashFrameM frMap0) (Just icKey1) Nothing Nothing), optionData (Just (frameD frParent0))] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_attach_bytes.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedAttachBytes # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "root & parent attach"
                  , [ ProbeCase "cost: root 65B -> terminal" [travCtrlD tcBytes65Term, optionData Nothing] (Returns (optionData (Just (travCtrlD tcBytes65Done))))
                    , ProbeCase "cost: attach val 1 into map parent -> stage_fold" [travCtrlD (TravCtrl 1 2 17 4 2 (hashFrameM frMap1) Nothing (Just bcVal1) Nothing), optionData (Just (frameD frMap1))] (Returns (optionData (Just (travCtrlD tcMapFold))))
                    , ProbeCase "non-terminal bytes -> None" [travCtrlD tcBytes128Blob, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "trailing bytes -> None" [travCtrlD tcBytesTrailing, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_advance_integer.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedAdvanceInteger # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "advance & reject"
                  , [ ProbeCase "cost: syntax step (I 1)" [travCtrlD tcInt1Open, optionData (Just (B srcInt1))] (Returns (optionData (Just (travCtrlD (tcInt1Open {tcInt = intStepM icInt1Start 18 (Just srcInt1)})))))
                    , ProbeCase "cost: blob round step" [travCtrlD (tcInt1Open {tcInt = Just (fromJust (intStepM (fromJust (intStepM icInt1Start 18 (Just srcInt1))) 18 (Just srcInt1)))}), optionData Nothing] Succeeds
                    , ProbeCase "missing source_bytes -> None" [travCtrlD tcInt1Open, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "already terminal -> None" [travCtrlD tcInt1Term, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_advance_bytes.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedAdvanceBytes # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "advance & reject"
                  , [ ProbeCase "cost: measure step 0 (128B)" [travCtrlD (TravCtrl 1 2 17 134 0 "" Nothing (Just bcBytes128M0) Nothing), optionData (Just (B "\x58\x40"))] (Returns (optionData (Just (travCtrlD (TravCtrl 1 2 17 134 0 "" Nothing (Just bcBytes128M1) Nothing)))))
                    , ProbeCase "cost: blob load 109B window" [travCtrlD tcBytes128Blob, optionData (Just (B (sliceLen srcBytes128 1 109)))] (Returns (optionData (Just (travCtrlD (tcBytes128Blob {tcBytes = bytesStepM bcBytes128Blob 151 (Just (sliceLen srcBytes128 1 109))})))))
                    , ProbeCase "already terminal -> None" [travCtrlD tcBytes65Term, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_advance_large_constructor.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedAdvanceLargeConstructor # DT.pfromTraverseData (pat 0 a) # pat 1 a # pat 2 a))
                [ ( "syntax, terminal & rejections"
                  , [ ProbeCase "cost: syntax step (128)" [travCtrlD tcLargeCtor0, optionData (Just (B "\x18\x80")), actNoAction] (Returns (optionData (Just (travCtrlD (tcLargeCtor0 {tcInt = intStepM icLarge0 25 (Just "\x18\x80")})))))
                    , ProbeCase "cost: terminal int -> stage_large_fields" [travCtrlD tcLargeCtorTerm, optionData Nothing, actNoAction] (Returns (optionData (Just (travCtrlD tcLargeFields))))
                    , ProbeCase "non-large syntax (0x187f) refused" [travCtrlD tcLargeCtor0, optionData (Just (B "\x18\x7f")), actNoAction] (Returns (optionData Nothing))
                    , ProbeCase "wrong action refused" [travCtrlD tcLargeCtorTerm, optionData Nothing, actHeadScalar] (Returns (optionData Nothing))
                    , ProbeCase "terminal with Some bytes refused" [travCtrlD tcLargeCtorTerm, optionData (Just (B "")), actNoAction] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_advance_large_fields.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedAdvanceLargeFields # DT.pfromTraverseData (pat 0 a) # pat 1 a # pat 2 a))
                [ ( "opener & rejections"
                  , [ ProbeCase "cost: 0x9f opens large constr frame -> stage_head" [travCtrlD tcLargeFields, optionData (Just (B "\x9f")), actNoAction] (Returns (optionData (Just (travCtrlD tcLargeOpened))))
                    , ProbeCase "0x80 empty fields -> stage_fold" [travCtrlD (TravCtrl 1 4 17 6 5 "" (Just icLargeTerm) Nothing Nothing), optionData (Just (B "\x80")), actNoAction] (Returns (optionData (Just (travCtrlD (TravCtrl 1 6 17 6 6 (hashFrameM frLarge0) Nothing Nothing Nothing)))))
                    , ProbeCase "truncated 0x9f (off+1 == len) refused" [travCtrlD (TravCtrl 1 4 17 6 5 "" (Just icLargeTerm) Nothing Nothing), optionData (Just (B "\x9f")), actNoAction] (Returns (optionData Nothing))
                    , ProbeCase "bad opener 0x81 refused" [travCtrlD tcLargeFields, optionData (Just (B "\x81")), actNoAction] (Returns (optionData Nothing))
                    , ProbeCase "wrong action refused" [travCtrlD tcLargeFields, optionData (Just (B "\x9f")), actHeadSeq] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_close.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pprevalidatedClose # DT.pfromTraverseData (pat 0 a) # pat 1 a # pat 2 a))
                [ ( "break & rejections"
                  , [ ProbeCase "cost: 0xff break -> stage_fold" [travCtrlD tcNestedClose, optionData (Just (B "\xff")), actNoAction] (Returns (optionData (Just (travCtrlD tcNestedFold))))
                    , ProbeCase "non-break byte (0x01) refused" [travCtrlD tcNestedClose, optionData (Just (B "\x01")), actNoAction] (Returns (optionData Nothing))
                    , ProbeCase "wrong action refused" [travCtrlD tcNestedClose, optionData (Just (B "\xff")), actHeadScalar] (Returns (optionData Nothing))
                    , ProbeCase "wrong window length refused" [travCtrlD tcNestedClose, optionData (Just (B "\xff\x00")), actNoAction] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_finalize_frame_transition.mint"
                (plam $ \a -> maybeD id (DT.pprevalidatedFinalizeFrameTransition # strArg 0 a # intArg 1 a # intArg 2 a # DF.pfromFrameData (pat 3 a) # pat 4 a))
                [ ( "child pop, root terminal & rejections"
                  , [ ProbeCase "cost: pop empty list child into constr parent" [B (hashFrameM frChildEmpty), I 4, I 5, frameD frChildEmpty, optionData (Just (frameD frParent0))] (Returns (optionData (Just (transD 5 (hashFrameM frParent1) Nothing))))
                    , ProbeCase "cost: finalize root constr -> terminal" [B (hashFrameM frParentFolded), I 5, I 5, frameD frParentFolded, optionData Nothing] (Returns (optionData (Just (transD 7 "" (Just sumNested)))))
                    , ProbeCase "wrong current_frame_root -> None" [B r32, I 5, I 5, frameD frParentFolded, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "unfolded frame -> None" [B (hashFrameM frParent1), I 5, I 5, frameD frParent1, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "root with trailing bytes -> None" [B (hashFrameM frParentFolded), I 4, I 5, frameD frParentFolded, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_fold_map_next_frame_root.mint"
                (plam $ \a -> maybeD pB (DT.pprevalidatedFoldMapNextFrameRoot # strArg 0 a # DF.pfromFrameData (pat 1 a) # intArg 2 a # pat 3 a # pat 4 a # listArg 5 a # listArg 6 a))
                [ ( "valid fold & rejections"
                  , [ ProbeCase "cost: fold pair 0 of 1" [B (hashFrameM frMap2), frameD frMap2, I 0, summaryD sumKey1, summaryD sumVal1, List (B <$> vmPathOf mapLeaves 0), List (B <$> vmPathOf mapLeaves 1)] (Returns (optionData (Just (B (hashFrameM frMapFolded)))))
                    , ProbeCase "wrong frame root -> None" [B r32, frameD frMap2, I 0, summaryD sumKey1, summaryD sumVal1, List (B <$> vmPathOf mapLeaves 0), List (B <$> vmPathOf mapLeaves 1)] (Returns (optionData Nothing))
                    , ProbeCase "wrong pair index -> None" [B (hashFrameM frMap2), frameD frMap2, I 1, summaryD sumKey1, summaryD sumVal1, List (B <$> vmPathOf mapLeaves 0), List (B <$> vmPathOf mapLeaves 1)] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.prevalidated_fold_list_next_frame_root.mint"
                (plam $ \a -> maybeD pB (DT.pprevalidatedFoldListNextFrameRoot # strArg 0 a # DF.pfromFrameData (pat 1 a) # intArg 2 a # pat 3 a # listArg 4 a))
                [ ( "valid fold & rejections"
                  , [ ProbeCase "cost: fold child 0 of 1" [B (hashFrameM frParent1), frameD frParent1, I 0, summaryD sumChildEmpty, List []] (Returns (optionData (Just (B (hashFrameM frParentFolded)))))
                    , ProbeCase "wrong frame root -> None" [B r32, frameD frParent1, I 0, summaryD sumChildEmpty, List []] (Returns (optionData Nothing))
                    , ProbeCase "wrong child summary -> None" [B (hashFrameM frParent1), frameD frParent1, I 0, summaryD sumInt1, List []] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.step.mint"
                (plam $ \a -> maybeD DT.ptoTraverseData (DT.pstep # DT.pfromTraverseData (pat 0 a) # pat 1 a # pat 2 a))
                [ ( "cost across all stages"
                  , [ ProbeCase "cost: HeadSequence Constr 0" [travCtrlD tcNested0, optionData (Just (B srcNested)), actHeadSeq] (Returns (optionData (Just (travCtrlD tcNestedParentOpen))))
                    , ProbeCase "cost: HeadLargeConstructor 128" [travCtrlD tcLarge0, optionData (Just (B srcLarge)), actHeadLargeCtor] (Returns (optionData (Just (travCtrlD tcLargeCtor0))))
                    , ProbeCase "cost: HeadMap 1 pair" [travCtrlD tcMap0, optionData (Just (B srcMap)), actHeadMap] (Returns (optionData (Just (travCtrlD tcMapOpened))))
                    , ProbeCase "cost: advance integer syntax" [travCtrlD tcInt1Open, optionData (Just (B srcInt1)), actNoAction] (Returns (optionData (Just (travCtrlD (tcInt1Open {tcInt = intStepM icInt1Start 18 (Just srcInt1)})))))
                    , ProbeCase "cost: advance bytes blob 109B" [travCtrlD tcBytes128Blob, optionData (Just (B (sliceLen srcBytes128 1 109))), actNoAction] (Returns (optionData (Just (travCtrlD (tcBytes128Blob {tcBytes = bytesStepM bcBytes128Blob 151 (Just (sliceLen srcBytes128 1 109))})))))
                    , ProbeCase "cost: AttachScalar root -> terminal" [travCtrlD tcInt1Term, optionData Nothing, actAttachScalar Nothing] (Returns (optionData (Just (travCtrlD tcInt1Done))))
                    , ProbeCase "cost: stage_large_fields -> open frame" [travCtrlD tcLargeFields, optionData (Just (B "\x9f")), actNoAction] (Returns (optionData (Just (travCtrlD tcLargeOpened))))
                    , ProbeCase "cost: stage_close 0xff -> fold" [travCtrlD tcNestedClose, optionData (Just (B "\xff")), actNoAction] (Returns (optionData (Just (travCtrlD tcNestedFold))))
                    , ProbeCase "cost: FoldList child 0" [travCtrlD tcNestedFold, optionData Nothing, actFoldList frParent1 0 sumChildEmpty []] (Returns (optionData (Just (travCtrlD tcNestedFolded))))
                    , ProbeCase "cost: FoldMap pair 0" [travCtrlD tcMapFold, optionData Nothing, actFoldMap frMap2 0 sumKey1 sumVal1 (vmPathOf mapLeaves 0) (vmPathOf mapLeaves 1)] (Returns (optionData (Just (travCtrlD tcMapFolded))))
                    , ProbeCase "cost: FinalizeFrame child pop" [travCtrlD tcNestedChildOpen, optionData Nothing, actFinalizeFrame frChildEmpty (Just frParent0)] (Returns (optionData (Just (travCtrlD tcNestedClose))))
                    , ProbeCase "cost: FinalizeFrame root -> terminal" [travCtrlD tcNestedFolded, optionData Nothing, actFinalizeFrame frParentFolded Nothing] (Returns (optionData (Just (travCtrlD tcNestedTerm))))
                    ]
                  )
                , ( "stage_close child head & rejections"
                  , [ ProbeCase "stage_close opens next child via HeadScalar" [travCtrlD (TravCtrl 1 5 17 6 4 (hashFrameM frParent1) Nothing Nothing Nothing), optionData (Just (B "\x01\xff")), actHeadScalar] (Returns (optionData (Just (travCtrlD (TravCtrl 1 1 17 6 4 (hashFrameM frParent1) (Just (IntCtrl 0 21 1 0 Nothing)) Nothing Nothing)))))
                    , ProbeCase "stage_close 0xff refused under HeadScalar" [travCtrlD tcNestedClose, optionData (Just (B "\xff")), actHeadScalar] (Returns (optionData Nothing))
                    , ProbeCase "AttachScalar with Some bytes refused" [travCtrlD tcInt1Term, optionData (Just (B "")), actAttachScalar Nothing] (Returns (optionData Nothing))
                    , ProbeCase "stage_terminal refused" [travCtrlD tcNestedTerm, optionData Nothing, actNoAction] (Returns (optionData Nothing))
                    , ProbeCase "malformed control refused" [travCtrlD (tcNested0 {tcVersion = 2}), optionData (Just (B srcNested)), actHeadSeq] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.unreadable_read.mint"
                (plam $ \a -> boolD (DT.punreadableRead # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "unreadable & readable across scalar and frame stages"
                  , [ ProbeCase "cost: head large constr bignum index -> True" [travCtrlD (initTravM 17 17), optionData (Just (B (BS.take 14 (hx "d86682c2490100000000000000009f01ff"))))] (Returns (boolData True))
                    , ProbeCase "cost: stage_integer bad syntax (0x1817) -> True" [travCtrlD (TravCtrl 1 1 17 2 0 "" (Just (IntCtrl 0 17 2 0 Nothing)) Nothing Nothing), optionData (Just (B "\x18\x17"))] (Returns (boolData True))
                    , ProbeCase "cost: stage_bytes bad syntax (0x5817) -> True" [travCtrlD (TravCtrl 1 2 17 25 0 "" Nothing (Just (BytesCtrl 0 17 25 0 Nothing)) Nothing), optionData (Just (B "\x58\x17"))] (Returns (boolData True))
                    , ProbeCase "stage_large_constructor small index (0x187f) -> True" [travCtrlD tcLargeCtor0, optionData (Just (B "\x18\x7f"))] (Returns (boolData True))
                    , ProbeCase "stage_large_fields bad opener (0x81) -> True" [travCtrlD tcLargeFields, optionData (Just (B "\x81"))] (Returns (boolData True))
                    , ProbeCase "stage_close bad byte (0xf6) -> True" [travCtrlD tcNestedClose, optionData (Just (B "\xf6"))] (Returns (boolData True))
                    , ProbeCase "head valid scalar (0x01) -> False" [travCtrlD tcInt1Init, optionData (Just (B "\x01"))] (Returns (boolData False))
                    , ProbeCase "stage_close valid 0xff -> False" [travCtrlD tcNestedClose, optionData (Just (B "\xff"))] (Returns (boolData False))
                    , ProbeCase "stage_fold -> False" [travCtrlD tcNestedFold, optionData Nothing] (Returns (boolData False))
                    , ProbeCase "wrong window length -> False" [travCtrlD (initTravM 17 2), optionData (Just (B "\xf6"))] (Returns (boolData False))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.unreadable_scalar_read.mint"
                (plam $ \a -> boolD (DT.punreadableScalarRead # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "scalar stages vs frame stages"
                  , [ ProbeCase "cost: stage_integer bad syntax (0x1817) -> True" [travCtrlD (TravCtrl 1 1 17 2 0 "" (Just (IntCtrl 0 17 2 0 Nothing)) Nothing Nothing), optionData (Just (B "\x18\x17"))] (Returns (boolData True))
                    , ProbeCase "cost: stage_bytes bad measure (empty chunk 0x40) -> True" [travCtrlD (TravCtrl 1 2 17 70 0 "" Nothing (Just bcBytes128M1) Nothing), optionData (Just (B "\x40\xff"))] (Returns (boolData True))
                    , ProbeCase "cost: stage_large_constructor bad syntax (0x187f) -> True" [travCtrlD tcLargeCtor0, optionData (Just (B "\x18\x7f"))] (Returns (boolData True))
                    , ProbeCase "stage_bytes blob stage never unreadable -> False" [travCtrlD tcBytes128Blob, optionData (Just (B (sliceLen srcBytes128 1 109)))] (Returns (boolData False))
                    , ProbeCase "stage_head returns False even on unreadable byte" [travCtrlD (initTravM 17 1), optionData (Just (B "\xf6"))] (Returns (boolData False))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.unreadable_frame_read.mint"
                (plam $ \a -> boolD (DT.punreadableFrameRead # DT.pfromTraverseData (pat 0 a) # pat 1 a))
                [ ( "frame stages vs scalar stages"
                  , [ ProbeCase "cost: head large constr bignum -> True" [travCtrlD (initTravM 17 17), optionData (Just (B (BS.take 14 (hx "d86682c2490100000000000000009f01ff"))))] (Returns (boolData True))
                    , ProbeCase "cost: head small large constr (d86682187f80) -> True" [travCtrlD (initTravM 17 6), optionData (Just (B (hx "d86682187f80")))] (Returns (boolData True))
                    , ProbeCase "cost: stage_large_fields truncated 0x9f -> True" [travCtrlD (TravCtrl 1 4 17 6 5 "" (Just icLargeTerm) Nothing Nothing), optionData (Just (B "\x9f"))] (Returns (boolData True))
                    , ProbeCase "truncated indef list 0x9f -> True" [travCtrlD (initTravM 17 1), optionData (Just (B "\x9f"))] (Returns (boolData True))
                    , ProbeCase "truncated non-empty map 0xa1 -> True" [travCtrlD (initTravM 17 1), optionData (Just (B "\xa1"))] (Returns (boolData True))
                    , ProbeCase "stage_close bad byte 0xf6 -> True" [travCtrlD tcNestedClose, optionData (Just (B "\xf6"))] (Returns (boolData True))
                    , ProbeCase "stage_close valid 0xff -> False" [travCtrlD tcNestedClose, optionData (Just (B "\xff"))] (Returns (boolData False))
                    , ProbeCase "stage_integer returns False even on bad syntax" [travCtrlD (TravCtrl 1 1 17 2 0 "" (Just (IntCtrl 0 17 2 0 Nothing)) Nothing Nothing), optionData (Just (B "\x18\x17"))] (Returns (boolData False))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.unreadable.mint"
                (plam $ \a -> boolD (DT.punreadable # DT.pfromTraverseData (pat 0 a) # pat 1 a # pat 2 a))
                [ ( "NoAction, AttachScalar & FinalizeFrame extent refusals"
                  , [ ProbeCase "cost: NoAction head bignum large constr -> True" [travCtrlD (initTravM 17 17), optionData (Just (B (BS.take 14 (hx "d86682c2490100000000000000009f01ff")))), actNoAction] (Returns (boolData True))
                    , ProbeCase "cost: AttachScalar root int trailing byte -> True" [travCtrlD tcIntTrailing, optionData Nothing, actAttachScalar Nothing] (Returns (boolData True))
                    , ProbeCase "cost: AttachScalar root bytes trailing byte -> True" [travCtrlD tcBytesTrailing, optionData Nothing, actAttachScalar Nothing] (Returns (boolData True))
                    , ProbeCase "cost: AttachScalar parent missing break at EOF -> True" [travCtrlD tcIntTruncParent, optionData Nothing, actAttachScalar (Just frListNeedBreak)] (Returns (boolData True))
                    , ProbeCase "cost: FinalizeFrame root trailing byte -> True" [travCtrlD tcEmptyListTrailing, optionData Nothing, actFinalizeFrame (initListFrameM "") Nothing] (Returns (boolData True))
                    , ProbeCase "cost: FinalizeFrame parent missing break at EOF -> True" [travCtrlD tcChildTruncParent, optionData Nothing, actFinalizeFrame frChildNeedBreak (Just frListNeedBreak)] (Returns (boolData True))
                    , ProbeCase "HeadLargeConstructor action always False" [travCtrlD (initTravM 17 17), optionData (Just (B (BS.take 14 (hx "d86682c2490100000000000000009f01ff")))), actHeadLargeCtor] (Returns (boolData False))
                    , ProbeCase "AttachScalar exact fit -> False (advances instead)" [travCtrlD tcInt1Term, optionData Nothing, actAttachScalar Nothing] (Returns (boolData False))
                    , ProbeCase "AttachScalar parent with room for next item -> False" [travCtrlD (TravCtrl 1 1 17 4 1 (hashFrameM frMap0) (Just icKey1) Nothing Nothing), optionData Nothing, actAttachScalar (Just frMap0)] (Returns (boolData False))
                    , ProbeCase "FinalizeFrame exact fit -> False (advances instead)" [travCtrlD tcNestedFolded, optionData Nothing, actFinalizeFrame frParentFolded Nothing] (Returns (boolData False))
                    , ProbeCase "FinalizeFrame parent with room for break -> False" [travCtrlD tcNestedChildOpen, optionData Nothing, actFinalizeFrame frChildEmpty (Just frParent0)] (Returns (boolData False))
                    , ProbeCase "FinalizeFrame wrong parent hash -> False" [travCtrlD tcChildTruncParent, optionData Nothing, actFinalizeFrame frChildNeedBreak (Just frParent0)] (Returns (boolData False))
                    ]
                  )
                ]
            , probes
                "cek_data_traverse_v1.finalize.mint"
                (plam $ \a -> maybeD id (DT.pfinalize # DT.pfromTraverseData (pat 0 a)))
                [ ( "terminal, non-terminal & malformed"
                  , [ ProbeCase "cost: terminal nested constr" [travCtrlD tcNestedTerm] (Returns (optionData (Just (summaryD sumNested))))
                    , ProbeCase "cost: terminal map" [travCtrlD tcMapTerm] (Returns (optionData (Just (summaryD sumMap))))
                    , ProbeCase "stage_fold -> None" [travCtrlD tcNestedFold] (Returns (optionData Nothing))
                    , ProbeCase "stage_head -> None" [travCtrlD tcNested0] (Returns (optionData Nothing))
                    , ProbeCase "malformed terminal -> None" [travCtrlD (tcNestedTerm {tcOff = 4})] (Returns (optionData Nothing))
                    ]
                  )
                ]
            ]
