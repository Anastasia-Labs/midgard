{- | Differential probes for K116 (@cek-data@ slice 2 of 3):

* 'Midgard.Lib.CekData.Bytes' against @midgard/cek_data_bytes_v1@ (13 probes)
* 'Midgard.Lib.CekData.Integer' against @midgard/cek_data_integer_v1@ (15 probes)

Expected values come from independent Haskell models pinned against every
cross-language golden in @cek-data-bytes-v1.test.ak@ and
@cek-data-integer-v1.test.ak@ plus the Plutus @blake2b_256@ and @serialiseData@
builtins.
-}
module Kernels.CekData2 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromJust)
import Kernels.Cbor.Batch (probes)
import Kernels.Cbor.Model (decode, serialise)
import Kernels.CekDataModel
import Midgard.Lib.CekData.Bytes qualified as DB
import Midgard.Lib.CekData.Integer qualified as DI
import Midgard.Lib.Data (pat, pconstr)
import Midgard.Lib.ScriptDecode.Exec (pB, pI)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

-- Local helpers -------------------------------------------------------------------

bytesCborLenM :: Integer -> Integer
bytesCborLenM n
  | n <= 64 = (if n < 24 then 1 else 2) + n
  | otherwise =
      let r = n `mod` 64
       in 2 + (n `div` 64) * 66 + if r == 0 then 0 else (if r < 24 then 1 else 2) + r

boolArg :: Integer -> Term s (PBuiltinList PData) -> Term s PBool
boolArg i xs = pconstr (pat i xs) (\t _ -> t #== 1)

finalizeBlobFrontierM :: BlobFrontier -> Maybe ByteString
finalizeBlobFrontierM = finalizeBlobFrontierCheckedM

sbEncodeCheckedM :: SourceBlobControl -> ByteString
sbEncodeCheckedM = sbEncodeControlCheckedM

sbWfM :: SourceBlobControl -> Maybe Bool
sbWfM = sbControlWfM

sbPrevalidatedSpanM :: SourceBlobControl -> Maybe (Integer, Integer)
sbPrevalidatedSpanM = sbPrevalidatedSpanRawM

sbStepM :: SourceBlobControl -> Maybe ByteString -> Maybe SourceBlobControl
sbStepM = sbStepRawM

sbFromDataM :: Data -> Maybe SourceBlobControl
sbFromDataM (List [I v, I st, I start, I sl, List [I 1, I fc, I fbl, List ps], ahD]) = do
  peaks <- mapM (\case List [I h, B r, I bl] -> Just (BlobPeak h r bl); _ -> Nothing) ps
  ah <- case ahD of
    Constr 1 [] -> Just Nothing
    Constr 0 [List [I hv, I hst, I hcu, I htot, B cv, B ab, I abl, B wv, I rnd]] ->
      let h = HashControl hv hst hcu htot cv ab abl wv rnd in if hashControlWfM h then Just (Just h) else Nothing
    _ -> Nothing
  let c = SourceBlobControl v st start sl (BlobFrontier fc fbl peaks) ah
  case sbWfM c of
    Just True -> Just c
    _ -> Nothing
sbFromDataM _ = Nothing

-- =================================================================================
-- 1. Independent model: cek_data_bytes_v1
-- =================================================================================

data BytesControl = BytesControl
  { bcVersion :: Integer
  , bcStage :: Integer
  , bcStart :: Integer
  , bcSourceLength :: Integer
  , bcBytesLength :: Integer
  , bcBlob :: Maybe SourceBlobControl
  }
  deriving stock (Eq, Show)

bytesControlD :: BytesControl -> Data
bytesControlD c = Constr 0 [I c.bcVersion, I c.bcStage, I c.bcStart, I c.bcSourceLength, I c.bcBytesLength, optionData (sourceBlobD <$> c.bcBlob)]

bytesControlDataM :: BytesControl -> Data
bytesControlDataM c = List [I 1, I c.bcStage, I c.bcStart, I c.bcSourceLength, I c.bcBytesLength, optionData (sourceBlobDataM <$> c.bcBlob)]

defBytesHdrM :: Integer -> ByteString
defBytesHdrM n = if n < 24 then BS.singleton (fromInteger (64 + n)) else BS.pack [0x58, fromInteger n]

bytesParseSyntaxM :: ByteString -> Integer -> Maybe Integer
bytesParseSyntaxM bs sl
  | sl < 1 || sl > u32Max || toInteger (BS.length bs) /= min sl 2 = Nothing
  | first >= 64 && first <= 87 = let bl = first - 64 in if sl == 1 + bl then Just bl else Nothing
  | first == 88 && BS.length bs >= 2 =
      let bl = toInteger (BS.index bs 1)
       in if bl >= 24 && bl <= 64 && sl == 2 + bl then Just bl else Nothing
  | otherwise = Nothing
  where
    first = toInteger (BS.index bs 0)

bytesControlWfM :: BytesControl -> Maybe Bool
bytesControlWfM c
  | c.bcVersion /= 1 || c.bcStage < 0 || c.bcStage > 3 || c.bcStart < 0 || c.bcSourceLength < 1 || c.bcSourceLength > u32Max || c.bcBytesLength < 0 || c.bcBytesLength > u32Max = Just False
  | c.bcStage == 0 || c.bcStage == 2 = Just (c.bcBytesLength == 0 && c.bcBlob == Nothing)
  | otherwise = case c.bcBlob of
      Nothing -> Just False
      Just bc ->
        if bytesCborLenM c.bcBytesLength /= c.bcSourceLength
          then Just False
          else do
            bwf <- sbWfM bc
            Just (bwf && bc.sbStart == 0 && bc.sbLength == c.bcBytesLength && (c.bcStage /= 3 || bc.sbStage == 1))

bytesInitialM :: Integer -> Integer -> Maybe BytesControl
bytesInitialM s l = let c = BytesControl 1 0 s l 0 Nothing in if bytesControlWfM c == Just True then Just c else Nothing

bytesInitialMeasureM :: Integer -> Maybe BytesControl
bytesInitialMeasureM s = let c = BytesControl 1 2 s 1 0 Nothing in if bytesControlWfM c == Just True then Just c else Nothing

bytesEncodeCheckedM :: BytesControl -> ByteString
bytesEncodeCheckedM c =
  "\x86\x01"
    <> serialise (I c.bcStage)
    <> serialise (I c.bcStart)
    <> serialise (I c.bcSourceLength)
    <> serialise (I c.bcBytesLength)
    <> case c.bcBlob of
      Nothing -> "\xd8\x7a\x80"
      Just bc -> "\xd8\x79\x9f" <> sbEncodeCheckedM bc <> "\xff"

bytesEncodeM :: BytesControl -> Maybe ByteString
bytesEncodeM c = if bytesControlWfM c == Just True then Just (bytesEncodeCheckedM c) else Nothing

bytesFromDataM :: Data -> Maybe BytesControl
bytesFromDataM (List [I v, I st, I s, I sl, I bl, bD]) = do
  mb <- case bD of
    Constr 1 [] -> Just Nothing
    Constr 0 [inner] -> Just <$> sbFromDataM inner
    _ -> Nothing
  let c = BytesControl v st s sl bl mb
  if bytesControlWfM c == Just True then Just c else Nothing
bytesFromDataM _ = Nothing

bytesDecodeM :: ByteString -> Maybe BytesControl
bytesDecodeM bs = do
  d <- decode (Just 64) bs
  c <- bytesFromDataM d
  if bytesEncodeCheckedM c == bs then Just c else Nothing

indefBytesLenM :: Integer -> Maybe Integer
indefBytesLenM sl =
  let framed = sl - 2
      full = framed `div` 66
      encRem = framed `mod` 66
      remB
        | encRem == 0 = 0
        | encRem >= 2 && encRem <= 24 = encRem - 1
        | encRem >= 26 && encRem <= 65 = encRem - 2
        | otherwise = -1
      bl = full * 64 + remB
   in if sl >= 2 && remB >= 0 && bl > 64 && bl <= u32Max && bytesCborLenM bl == sl then Just bl else Nothing

mappedRawLenM :: Integer -> Integer -> Integer -> Integer
mappedRawLenM _ _ 0 = 0
mappedRawLenM bl cur remN =
  let cStart = (cur `div` 64) * 64
      within = cur - cStart
      cLen = min 64 (bl - cStart)
      takeN = min remN (cLen - within)
      hdrLen = if within == 0 then toInteger (BS.length (defBytesHdrM cLen)) else 0
   in hdrLen + takeN + mappedRawLenM bl (cur + takeN) (remN - takeN)

indefRawStartM :: BytesControl -> Integer -> Integer
indefRawStartM c cs
  | cs == c.bcBytesLength = c.bcSourceLength - 1
  | otherwise =
      let idx = cs `div` 64
          cStart = idx * 64
          within = cs - cStart
          cLen = min 64 (c.bcBytesLength - cStart)
          hStart = 1 + idx * 66
       in if within == 0 then hStart else hStart + toInteger (BS.length (defBytesHdrM cLen)) + within

bytesContentPlanM :: BytesControl -> Maybe (Maybe (Integer, Integer, Integer, Integer))
bytesContentPlanM c
  | c.bcStage /= 1 = Just Nothing
  | otherwise = case c.bcBlob of
      Nothing -> Nothing
      Just bc -> case sbPrevalidatedSpanM bc of
        Nothing -> Just Nothing
        Just (cStart, cLen)
          | cStart < 0 || cStart + cLen > c.bcBytesLength -> Just Nothing
          | c.bcBytesLength <= 64 ->
              if c.bcBytesLength < 0
                then Nothing
                else Just (Just (c.bcStart + toInteger (BS.length (defBytesHdrM c.bcBytesLength)) + cStart, cLen, cStart, cLen))
          | otherwise ->
              let rawLen = mappedRawLenM c.bcBytesLength cStart cLen
               in if rawLen > 132
                    then Just Nothing
                    else Just (Just (c.bcStart + indefRawStartM c cStart, rawLen, cStart, cLen))

bytesPrevalidatedSpanM :: BytesControl -> Integer -> Maybe (Maybe (Integer, Integer))
bytesPrevalidatedSpanM c sourceEnd
  | c.bcStage == 0 = Just (Just (c.bcStart, min c.bcSourceLength 2))
  | c.bcStage == 2 =
      let absS = c.bcStart + c.bcSourceLength
       in Just (if absS < sourceEnd then Just (absS, min 2 (sourceEnd - absS)) else Nothing)
  | otherwise = fmap (\(s, l, _, _) -> (s, l)) <$> bytesContentPlanM c

extractIndefM :: ByteString -> Integer -> Integer -> Integer -> Integer -> Maybe ByteString
extractIndefM src rawCur bl cCur remN
  | remN == 0 = if rawCur == toInteger (BS.length src) then Just "" else Nothing
  | otherwise =
      let cStart = (cCur `div` 64) * 64
          within = cCur - cStart
          cLen = min 64 (bl - cStart)
          takeN = min remN (cLen - within)
          hdr = if within == 0 then defBytesHdrM cLen else ""
          hLen = toInteger (BS.length hdr)
       in if takeN <= 0 || rawCur + hLen + takeN > toInteger (BS.length src) || sliceLen src rawCur hLen /= hdr
            then Nothing
            else (sliceLen src (rawCur + hLen) takeN <>) <$> extractIndefM src (rawCur + hLen + takeN) bl (cCur + takeN) (remN - takeN)

bytesPrevalidatedStepM :: BytesControl -> Integer -> Maybe ByteString -> Maybe BytesControl
bytesPrevalidatedStepM c sourceEnd srcOpt
  | c.bcStage == 0 = case srcOpt of
      Just bs -> (\bl -> c {bcStage = 1, bcBytesLength = bl, bcBlob = Just (sbInitialM 0 bl)}) <$> bytesParseSyntaxM bs c.bcSourceLength
      Nothing -> Nothing
  | c.bcStage == 2 = case (srcOpt, let absS = c.bcStart + c.bcSourceLength in if absS < sourceEnd then Just (absS, min 2 (sourceEnd - absS)) else Nothing) of
      (Just bs, Just (absS, sLen)) | toInteger (BS.length bs) == sLen ->
        let first = toInteger (BS.index bs 0)
         in if first == 255
              then
                let sl' = c.bcSourceLength + 1
                 in (\bl -> c {bcStage = 1, bcSourceLength = sl', bcBytesLength = bl, bcBlob = Just (sbInitialM 0 bl)}) <$> indefBytesLenM sl'
              else
                if (c.bcSourceLength - 1) `mod` 66 /= 0
                  then Nothing
                  else
                    let chunkLen
                          | first >= 65 && first <= 87 = first - 63
                          | first == 88 && sLen == 2 =
                              let cl = toInteger (BS.index bs 1) in if cl >= 24 && cl <= 64 then cl + 2 else -1
                          | otherwise = -1
                     in if chunkLen > 0 && absS + chunkLen < sourceEnd
                          then Just c {bcSourceLength = c.bcSourceLength + chunkLen}
                          else Nothing
      _ -> Nothing
  | c.bcStage == 1 = case c.bcBlob of
      Just bc
        | bc.sbStage == 1 -> if srcOpt == Nothing then Just c {bcStage = 3} else Nothing
        | otherwise -> case fromJust (bytesContentPlanM c) of
            Nothing -> if srcOpt == Nothing then (\bc' -> c {bcBlob = Just bc'}) <$> sbStepM bc Nothing else Nothing
            Just (_, spanLen, cStart, cLen) -> case srcOpt of
              Just bs | toInteger (BS.length bs) == spanLen -> do
                content <- if c.bcBytesLength <= 64 then Just bs else extractIndefM bs 0 c.bcBytesLength cStart cLen
                bc' <- sbStepM bc (Just content)
                Just c {bcBlob = Just bc'}
              _ -> Nothing
      Nothing -> Nothing
  | otherwise = Nothing

bytesStepM :: BytesControl -> Integer -> Maybe ByteString -> Maybe BytesControl
bytesStepM c sourceEnd srcOpt =
  if bytesControlWfM c == Just True then bytesPrevalidatedStepM c sourceEnd srcOpt else Nothing

bytesGrammarStepM :: BytesControl -> Integer -> Maybe ByteString -> Maybe BytesControl
bytesGrammarStepM c sourceEnd srcOpt
  | c.bcStage == 0 || c.bcStage == 2 = bytesPrevalidatedStepM c sourceEnd srcOpt
  | otherwise = Nothing

bytesFinalizeM :: BytesControl -> Maybe (ByteString, Integer, Integer)
bytesFinalizeM c
  | bytesControlWfM c /= Just True || c.bcStage /= 3 = Nothing
  | otherwise = do
      bc <- c.bcBlob
      root <- finalizeBlobFrontierM bc.sbFrontier
      let mem = 4 + bytesMemoryM c.bcBytesLength
          nodeRoot = blake256 ("MidgardCekDataNodeV1\x85\x05" <> cborBytes root <> cborUint c.bcBytesLength <> cborUint c.bcSourceLength <> cborUint mem)
      Just (nodeRoot, c.bcSourceLength, mem)

bytesTraceAll :: BytesControl -> ByteString -> Integer -> Integer -> [(BytesControl, Maybe ByteString, BytesControl)]
bytesTraceAll c0 src start end = go c0
  where
    go ctrl
      | ctrl.bcStage == 3 = []
      | otherwise =
          let arg = case fromJust (bytesPrevalidatedSpanM ctrl end) of
                Nothing -> Nothing
                Just (absS, len) -> Just (sliceLen src (absS - start) len)
              next = fromJust (bytesStepM ctrl end arg)
           in (ctrl, arg, next) : go next

source65 :: ByteString
source65 = "\x5f\x58\x40" <> BS.replicate 64 0x6a <> "\x41\x6a\xff"

goldenBytesTermCbor :: ByteString
goldenBytesTermCbor =
  hx "8601031118461841d8799f86010100184184010118418183005820ebc3448dad1500c73547d17bd6e9e93387c20bc9422b3313e45b434bf26a967c1841d87a80ff"

goldenBytesSummaryRoot :: ByteString
goldenBytesSummaryRoot = hx "51a986a84b9af3d99f4bbfa6f5fd1d1b674b9c2d064d9ce4a1c02ed1403778e3"

-- =================================================================================
-- 2. Independent model: cek_data_integer_v1
-- =================================================================================

data IntControl = IntControl
  { icVersion :: Integer
  , icStage :: Integer
  , icStart :: Integer
  , icSourceLength :: Integer
  , icMemory :: Integer
  , icBlob :: Maybe SourceBlobControl
  }
  deriving stock (Eq, Show)

intControlD :: IntControl -> Data
intControlD c = Constr 0 [I c.icVersion, I c.icStage, I c.icStart, I c.icSourceLength, I c.icMemory, optionData (sourceBlobD <$> c.icBlob)]

intControlDataM :: IntControl -> Data
intControlDataM c = List [I 1, I c.icStage, I c.icStart, I c.icSourceLength, I c.icMemory, optionData (sourceBlobDataM <$> c.icBlob)]

-- Returns Nothing on script failure (1-byte 0xc2/0xc3 indexing byte 1 out of bounds).
intParseSyntaxM :: ByteString -> Integer -> Maybe (Maybe Integer)
intParseSyntaxM bs sl
  | sl < 1 || sl > u32Max || toInteger (BS.length bs) /= min sl 67 = Just Nothing
  | first < 64 = Just $ do
      (maj, val, nxt) <- readCanonArgM bs 0
      if maj <= 1 && val <= u64Max && toInteger nxt == sl
        then Just (4 + intMemoryM (val + maj))
        else Nothing
  | first == 194 || first == 195 =
      if BS.length bs < 2
        then Nothing
        else
          if BS.index bs 1 == 95
            then Just Nothing
            else Just $ do
              (maj, magLen, magStart) <- readCanonArgM bs 1
              if maj == 2 && magLen >= 9 && magLen <= 64 && toInteger magStart + magLen == sl && magStart < BS.length bs && BS.index bs magStart /= 0
                then
                  if first == 194
                    then Just (4 + bytesMemoryM magLen)
                    else
                      let magVal = BS.foldl' (\acc b -> acc * 256 + toInteger b) 0 (BS.take (fromInteger magLen) (BS.drop magStart bs))
                       in Just (4 + intMemoryM (magVal + 1))
                else Nothing
  | otherwise = Just Nothing
  where
    first = toInteger (BS.index bs 0)

intParseLargeCtorM :: ByteString -> Integer -> Maybe (Maybe Integer)
intParseLargeCtorM bs sl = do
  m <- intParseSyntaxM bs sl
  case m of
    Nothing -> Just Nothing
    Just mem ->
      let first = BS.index bs 0
       in if (first >= 25 && first <= 27) || (first == 24 && BS.index bs 1 >= 128)
            then Just (Just mem)
            else Just Nothing

measuredMagLenM :: Integer -> Maybe Integer
measuredMagLenM sl
  | sl < 68 = Nothing
  | remB == 0 = Just (full * 64)
  | remB >= 2 && remB <= 24 = Just (full * 64 + remB - 1)
  | remB >= 26 && remB <= 65 = Just (full * 64 + remB - 2)
  | otherwise = Nothing
  where
    enc = sl - 2
    full = enc `div` 66
    remB = enc `mod` 66

intControlWfM :: IntControl -> Maybe Bool
intControlWfM c
  | c.icVersion /= 1 || c.icStage < 0 || c.icStage > 3 || c.icStart < 0 || c.icSourceLength < 1 || c.icSourceLength > u32Max || c.icMemory < 0 || c.icMemory > u64Max = Just False
  | c.icStage == 0 = Just (c.icMemory == 0 && c.icBlob == Nothing)
  | c.icStage == 3 =
      Just $
        c.icBlob == Nothing
          && if c.icSourceLength == 2
            then c.icMemory == 0 || c.icMemory == 1
            else case measuredMagLenM c.icSourceLength of
              Nothing -> False
              Just mLen -> c.icMemory == 4 + mLen || c.icMemory == 5 + mLen
  | otherwise = case c.icBlob of
      Nothing -> Just False
      Just bc ->
        if c.icMemory < 5
          then Just False
          else do
            bwf <- sbWfM bc
            Just (bwf && bc.sbStart == c.icStart && bc.sbLength == c.icSourceLength && (c.icStage /= 2 || bc.sbStage == 1))

intInitialM :: Integer -> Integer -> Maybe IntControl
intInitialM s l = let c = IntControl 1 0 s l 0 Nothing in if intControlWfM c == Just True then Just c else Nothing

intInitialMeasureM :: Integer -> Bool -> Maybe IntControl
intInitialMeasureM s neg = let c = IntControl 1 3 s 2 (if neg then 1 else 0) Nothing in if intControlWfM c == Just True then Just c else Nothing

intEncodeCheckedM :: IntControl -> ByteString
intEncodeCheckedM c =
  "\x86\x01"
    <> serialise (I c.icStage)
    <> serialise (I c.icStart)
    <> serialise (I c.icSourceLength)
    <> serialise (I c.icMemory)
    <> case c.icBlob of
      Nothing -> "\xd8\x7a\x80"
      Just bc -> "\xd8\x79\x9f" <> sbEncodeCheckedM bc <> "\xff"

intEncodeM :: IntControl -> Maybe ByteString
intEncodeM c = if intControlWfM c == Just True then Just (intEncodeCheckedM c) else Nothing

intFromDataM :: Data -> Maybe IntControl
intFromDataM (List [I v, I st, I s, I sl, I mem, bD]) = do
  mb <- case bD of
    Constr 1 [] -> Just Nothing
    Constr 0 [inner] -> Just <$> sbFromDataM inner
    _ -> Nothing
  let c = IntControl v st s sl mem mb
  if intControlWfM c == Just True then Just c else Nothing
intFromDataM _ = Nothing

intDecodeM :: ByteString -> Maybe IntControl
intDecodeM bs = do
  d <- decode (Just 64) bs
  c <- intFromDataM d
  if intEncodeCheckedM c == bs then Just c else Nothing

intPrevalidatedSpanM :: IntControl -> Integer -> Maybe (Maybe (Integer, Integer))
intPrevalidatedSpanM c sourceEnd
  | c.icStage == 3 = let absS = c.icStart + c.icSourceLength in Just (if absS < sourceEnd then Just (absS, min 66 (sourceEnd - absS)) else Nothing)
  | c.icStage == 0 = Just (Just (c.icStart, min c.icSourceLength 67))
  | c.icStage == 1 = case c.icBlob of
      Nothing -> Nothing
      Just bc -> Just (sbPrevalidatedSpanM bc)
  | otherwise = Just Nothing

intPrevalidatedStepM :: IntControl -> Integer -> Maybe ByteString -> Maybe IntControl
intPrevalidatedStepM c sourceEnd srcOpt
  | c.icStage == 0 = case srcOpt of
      Just bs | toInteger (BS.length bs) == min c.icSourceLength 67 ->
        if BS.length bs >= 2 && (BS.index bs 0 == 194 || BS.index bs 0 == 195) && BS.index bs 1 == 95
          then intInitialMeasureM c.icStart (BS.index bs 0 == 195)
          else case intParseSyntaxM bs c.icSourceLength of
            Just (Just mem) -> Just c {icStage = 1, icMemory = mem, icBlob = Just (sbInitialM c.icStart c.icSourceLength)}
            _ -> Nothing
      _ -> Nothing
  | c.icStage == 3 = case (srcOpt, fromJust (intPrevalidatedSpanM c sourceEnd)) of
      (Just bs, Just (absS, sLen)) | toInteger (BS.length bs) == sLen ->
        let first = toInteger (BS.index bs 0)
         in if first == 255
              then case measuredMagLenM c.icSourceLength of
                Just mLen | mLen > 64 ->
                  let sl' = c.icSourceLength + 1
                      carry = c.icMemory - 4 - mLen
                      finalMem = 4 + bytesMemoryM mLen + if carry == 1 && mLen `mod` 8 == 0 then 1 else 0
                   in Just c {icStage = 1, icSourceLength = sl', icMemory = finalMem, icBlob = Just (sbInitialM c.icStart sl')}
                _ -> Nothing
              else
                if (c.icSourceLength - 2) `mod` 66 /= 0
                  then Nothing
                  else
                    let hdrLen = if first >= 65 && first <= 87 then 1 else 2
                        chunkLen
                          | hdrLen == 1 = first - 64
                          | first == 88 && sLen >= 2 = let v = toInteger (BS.index bs 1) in if v >= 24 && v <= 64 then v else -1
                          | otherwise = -1
                        isFirst = c.icSourceLength == 2
                     in if chunkLen < 1 || absS + hdrLen + chunkLen >= sourceEnd || (isFirst && (chunkLen /= 64 || sLen < 3 || BS.index bs 2 == 0))
                          then Nothing
                          else
                            let prevBytes = ((c.icSourceLength - 2) `div` 66) * 64
                                carry = if isFirst then c.icMemory else c.icMemory - 4 - prevBytes
                                stillOnes = carry == 1 && sliceLen bs hdrLen chunkLen == BS.replicate (fromInteger chunkLen) 0xff
                                mem' = 4 + prevBytes + chunkLen + if stillOnes then 1 else 0
                             in Just c {icSourceLength = c.icSourceLength + hdrLen + chunkLen, icMemory = mem'}
      _ -> Nothing
  | c.icStage == 1 = case c.icBlob of
      Just bc
        | bc.sbStage == 1 -> if srcOpt == Nothing then Just c {icStage = 2} else Nothing
        | otherwise -> (\bc' -> c {icBlob = Just bc'}) <$> sbStepM bc srcOpt
      Nothing -> Nothing
  | otherwise = Nothing

intStepM :: IntControl -> Integer -> Maybe ByteString -> Maybe IntControl
intStepM c sourceEnd srcOpt =
  if intControlWfM c == Just True then intPrevalidatedStepM c sourceEnd srcOpt else Nothing

intDefiniteStepM :: IntControl -> Maybe ByteString -> Maybe IntControl
intDefiniteStepM c srcOpt
  | c.icStage == 0 || c.icStage == 1 = intPrevalidatedStepM c (c.icStart + c.icSourceLength) srcOpt
  | otherwise = Nothing

intGrammarStepM :: IntControl -> Integer -> Maybe ByteString -> Maybe IntControl
intGrammarStepM c sourceEnd srcOpt
  | c.icStage == 0 || c.icStage == 3 = intPrevalidatedStepM c sourceEnd srcOpt
  | otherwise = Nothing

intFinalizeM :: IntControl -> Maybe (ByteString, Integer, Integer)
intFinalizeM c
  | intControlWfM c /= Just True || c.icStage /= 2 = Nothing
  | otherwise = do
      bc <- c.icBlob
      root <- finalizeBlobFrontierM bc.sbFrontier
      let nodeRoot = blake256 ("MidgardCekDataNodeV1\x84\x04" <> cborBytes root <> cborUint c.icSourceLength <> cborUint c.icMemory)
      Just (nodeRoot, c.icSourceLength, c.icMemory)

intTraceAll :: IntControl -> ByteString -> Integer -> [(IntControl, Maybe ByteString, IntControl)]
intTraceAll c0 src start = go c0
  where
    end = start + toInteger (BS.length src)
    go ctrl
      | ctrl.icStage == 2 = []
      | otherwise =
          let arg = case fromJust (intPrevalidatedSpanM ctrl end) of
                Nothing -> Nothing
                Just (absS, len) -> Just (sliceLen src (absS - start) len)
              next = fromJust (intStepM ctrl end arg)
           in (ctrl, arg, next) : go next

goldenNegBignumCbor :: ByteString
goldenNegBignumCbor = hx "c349010000000000000000"

goldenIntTermCbor :: ByteString
goldenIntTermCbor =
  hx "860102110b06d8799f860101110b8401010b8183005820529618b73f1e990ed364ce58c08a76518a3f4ddaf2397ea92207a760422764840bd87a80ff"

goldenIntSummaryRoot :: ByteString
goldenIntSummaryRoot = hx "7dc0c3aab64ed83c197f2d0030ae54549e9cdf6b0077f3919819a9bf4e4516ea"

chunkedPos512Val :: Integer
chunkedPos512Val = 2 ^ (512 :: Int)

chunkedPos512Cbor :: ByteString
chunkedPos512Cbor = serialise (I chunkedPos512Val)

goldenChunkedIntTermCbor :: ByteString
goldenChunkedIntTermCbor =
  hx "8601021118470dd8799f860101111847840101184781830058206f2bcd2c7aaabd4f57c1d3b1d0f2ba43fcbe6927f0551a73dd7daf4fdcf7e3051847d87a80ff"

goldenChunkedIntSummaryRoot :: ByteString
goldenChunkedIntSummaryRoot = hx "cab3184095fef7e4d8b95617d827cbda628b6d97fe3d6c22a1bc0df010769667"

-- =================================================================================
-- Test tree
-- =================================================================================

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "k-cekdata2 (K116: cek_data_bytes_v1, cek_data_integer_v1)"
    [ modelSanityTests
    , bytesProbes
    , integerProbes
    ]
  where
    spanD (s, l) = Constr 0 [I s, I l]
    summaryD (r, cl, m) = Constr 0 [B r, I cl, I m]

    -- Precomputed traces for goldens & probes
    traceBytes65 = bytesTraceAll (fromJust (bytesInitialMeasureM 17)) source65 17 87
    (_, _, bytesTerm65) = last traceBytes65
    traceBytesShort = bytesTraceAll (fromJust (bytesInitialM 5 5)) ("\x44" <> "abcd") 5 10
    (_, _, bytesTermShort) = last traceBytesShort

    traceIntNeg = intTraceAll (fromJust (intInitialM 17 11)) goldenNegBignumCbor 17
    (_, _, intTermNeg) = last traceIntNeg
    traceIntChunked = intTraceAll (fromJust (intInitialM 17 (toInteger (BS.length chunkedPos512Cbor)))) chunkedPos512Cbor 17
    (_, _, intTermChunked) = last traceIntChunked
    two576 = 2 ^ (576 :: Int) :: Integer
    negTwo576Cbor = serialise (I (-two576))
    traceIntAllOnes576 = intTraceAll (fromJust (intInitialM 17 (toInteger (BS.length negTwo576Cbor)))) negTwo576Cbor 17
    (_, _, intTermAllOnes576) = last traceIntAllOnes576

    modelSanityTests =
      testGroup
        "independent models against Aiken goldens"
        [ testCase "cek_data_bytes_v1 65B chunked trace & terminal CBOR golden" $ do
            bytesFinalizeM bytesTerm65 @?= Just (goldenBytesSummaryRoot, 70, 13)
            bytesEncodeM bytesTerm65 @?= Just goldenBytesTermCbor
            bytesDecodeM goldenBytesTermCbor @?= Just bytesTerm65
        , testCase "cek_data_integer_v1 negative bignum & chunked 2^512 goldens" $ do
            intFinalizeM intTermNeg @?= Just (goldenIntSummaryRoot, 11, 6)
            intEncodeM intTermNeg @?= Just goldenIntTermCbor
            intDecodeM goldenIntTermCbor @?= Just intTermNeg
            BS.length chunkedPos512Cbor @?= 71
            intFinalizeM intTermChunked @?= Just (goldenChunkedIntSummaryRoot, 71, 13)
            intEncodeM intTermChunked @?= Just goldenChunkedIntTermCbor
            intDecodeM goldenChunkedIntTermCbor @?= Just intTermChunked
            -- All-ones negative -(2^576) gains a word: 4 + 9 + 1 = 14
            (\(_, _, m) -> m) <$> intFinalizeM intTermAllOnes576 @?= Just 14
        ]

    -- ---------------------------------------------------------------------------
    -- 1. cek_data_bytes_v1 (13 probes)
    -- ---------------------------------------------------------------------------

    bytesProbes =
      let bcInitDef = fromJust (bytesInitialM 5 5)
          bcInitMeas = fromJust (bytesInitialMeasureM 17)
          (_, _, bcMeas1) = traceBytes65 !! 0
          (_, _, bcMeasBreak) = traceBytes65 !! 1
          (_, _, bcBlobReady65) = traceBytes65 !! 2
          (_, _, bcBlobRound65) = traceBytes65 !! 3
          (_, _, bcBlobTerm65) = traceBytes65 !! (length traceBytes65 - 2)
          (_, _, bcBlobReadyDef) = traceBytesShort !! 0
          bcBigStart = fromJust (bytesInitialM wordMod 5)
          bcHugeStart = fromJust (bytesInitialM (2 ^ (520 :: Int)) 5)
          badBytesControls :: [(String, BytesControl)]
          badBytesControls =
            [ ("wrong version (0)", bcInitDef {bcVersion = 0})
            , ("wrong version (2)", bcInitDef {bcVersion = 2})
            , ("stage -1", bcInitDef {bcStage = -1})
            , ("stage 4", bcInitDef {bcStage = 4})
            , ("negative source_start", bcInitDef {bcStart = -1})
            , ("source_length 0", bcInitDef {bcSourceLength = 0})
            , ("source_length > u32Max", bcInitDef {bcSourceLength = u32Max + 1})
            , ("bytes_length -1", bcInitDef {bcBytesLength = -1})
            , ("bytes_length > u32Max", bcInitDef {bcBytesLength = u32Max + 1})
            , ("syntax stage nonzero bytes_length", bcInitDef {bcBytesLength = 1})
            , ("syntax stage Some blob", bcInitDef {bcBlob = bcBlobReadyDef.bcBlob})
            , ("measure stage nonzero bytes_length", bcInitMeas {bcBytesLength = 1})
            , ("measure stage Some blob", bcInitMeas {bcBlob = bcBlobReadyDef.bcBlob})
            , ("blob stage None blob", bcBlobReady65 {bcBlob = Nothing})
            , ("terminal stage None blob", bytesTerm65 {bcBlob = Nothing})
            , ("blob stage bytes_data_cbor_length mismatch", bcBlobReady65 {bcSourceLength = 71})
            , ("blob stage malformed nested blob", bcBlobReady65 {bcBlob = (\b -> b {sbVersion = 2}) <$> bcBlobReady65.bcBlob})
            , ("blob stage nested blob nonzero source_start", bcBlobReady65 {bcBlob = (\b -> b {sbStart = 17}) <$> bcBlobReady65.bcBlob})
            , ("blob stage nested blob length mismatch", bcBlobReady65 {bcBlob = (\b -> b {sbLength = 64}) <$> bcBlobReady65.bcBlob})
            , ("terminal stage with active nested blob", bcBlobReady65 {bcStage = 3})
            ]
          badBytesData :: [(String, Data)]
          badBytesData =
            [ ("not a list", I 0)
            , ("too few fields (5)", List [I 1, I 0, I 5, I 5, I 0])
            , ("too many fields (7)", List [I 1, I 0, I 5, I 5, I 0, Constr 1 [], I 0])
            , ("bad blob option tag (2)", List [I 1, I 0, I 5, I 5, I 0, Constr 2 []])
            , ("None blob with field", List [I 1, I 0, I 5, I 5, I 0, Constr 1 [I 0]])
            , ("Some blob with 2 fields", List [I 1, I 1, I 5, I 5, I 4, Constr 0 [sourceBlobDataM (fromJust bcBlobReadyDef.bcBlob), I 0]])
            , ("malformed control data", bytesControlDataM (bcInitDef {bcStage = 4}))
            ]
          badBytesCbor :: [(String, ByteString)]
          badBytesCbor =
            [ ("empty", "")
            , ("truncated golden", BS.init goldenBytesTermCbor)
            , ("trailing byte", goldenBytesTermCbor <> "\x00")
            , ("wrong version byte", "\x86\x02" <> BS.drop 2 goldenBytesTermCbor)
            , ("non-canonical source_start", "\x86\x01\x00\x18\x05\x05\x00\xd8\x7a\x80")
            , ("bignum source_start below 2^64", "\x86\x01\x00\xc2\x41\x05\x05\x00\xd8\x7a\x80")
            , ("bignum source_start leading zero", "\x86\x01\x00\xc2\x4a\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\x05\x00\xd8\x7a\x80")
            , ("syntax stage with Some blob", "\x86\x01\x00" <> BS.drop 3 goldenBytesTermCbor)
            , ("terminal stage with None blob", "\x86\x01\x03\x11\x18\x46\x18\x41\xd8\x7a\x80")
            , ("definite Some wrapper (d87981)", let (p, r) = BS.breakSubstring "\xd8\x79\x9f" goldenBytesTermCbor in p <> "\xd8\x79\x81" <> BS.init (BS.drop 3 r))
            ]
          -- Multi-chunk 129-byte indefinite string for 2-chunk raw span crossing test
          src129 = "\x5f\x58\x40" <> BS.replicate 64 0x6a <> "\x58\x40" <> BS.replicate 64 0x6b <> "\x41\x6c\xff"
          traceBytes129 = bytesTraceAll (fromJust (bytesInitialMeasureM 10)) src129 10 (10 + toInteger (BS.length src129))
          (_, _, bcBlobReady129) = traceBytes129 !! 3
          (span129Start, span129Len) = fromJust (fromJust (bytesPrevalidatedSpanM bcBlobReady129 (10 + toInteger (BS.length src129))))
          rawWindow129 = sliceLen src129 (span129Start - 10) span129Len
       in testGroup
            "cek_data_bytes_v1"
            [ probes
                "cek_data_bytes_v1.parse_syntax.mint"
                (plam $ \a -> maybeD pI (DB.pparseSyntax # strArg 0 a # intArg 1 a))
                [ ( "canonical boundaries & rejections"
                  , [ ProbeCase "cost: 1B head (23B)" [B "\x57\x6a", I 24] (Returns (optionData (I <$> bytesParseSyntaxM "\x57\x6a" 24)))
                    , ProbeCase "cost: 2B head (64B)" [B "\x58\x40", I 66] (Returns (optionData (I <$> bytesParseSyntaxM "\x58\x40" 66)))
                    , ProbeCase "0B empty bytes (0x40)" [B "\x40", I 1] (Returns (optionData (Just (I 0))))
                    , ProbeCase "1B bytes (0x416a)" [B "\x41\x6a", I 2] (Returns (optionData (Just (I 1))))
                    , ProbeCase "24B bytes (0x5818)" [B "\x58\x18", I 26] (Returns (optionData (Just (I 24))))
                    , ProbeCase "63B bytes (0x583f)" [B "\x58\x3f", I 65] (Returns (optionData (Just (I 63))))
                    , ProbeCase "non-canonical 0x5817 (23)" [B "\x58\x17", I 25] (Returns (optionData Nothing))
                    , ProbeCase "oversized 0x5841 (65)" [B "\x58\x41", I 67] (Returns (optionData Nothing))
                    , ProbeCase "2-byte len 0x59" [B "\x59\x6a", I 66] (Returns (optionData Nothing))
                    , ProbeCase "indefinite opener 0x5f refused" [B "\x5f\x58", I 70] (Returns (optionData Nothing))
                    , ProbeCase "length mismatch" [B "\x41\x6a", I 3] (Returns (optionData Nothing))
                    , ProbeCase "source_length 0" [B "", I 0] (Returns (optionData Nothing))
                    , ProbeCase "source_length > u32Max" [B "\x58\x40", I (u32Max + 1)] (Returns (optionData Nothing))
                    , ProbeCase "wrong window size" [B "\x41", I 2] (Returns (optionData Nothing))
                    , ProbeCase "truncated 0x58 (len 1)" [B "\x58", I 1] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.control_is_well_formed.mint"
                (plam $ \a -> boolD (DB.pcontrolIsWellFormed # DB.pfromBytesData (pat 0 a)))
                [ ( "valid controls"
                  , [ ProbeCase "cost: active blob 65B" [bytesControlD bcBlobReady65] (Returns (boolData True))
                    , ProbeCase "cost: terminal 65B golden" [bytesControlD bytesTerm65] (Returns (boolData True))
                    , ProbeCase "syntax initial" [bytesControlD bcInitDef] (Returns (boolData True))
                    , ProbeCase "measure initial" [bytesControlD bcInitMeas] (Returns (boolData True))
                    , ProbeCase "measure mid-pass" [bytesControlD bcMeas1] (Returns (boolData True))
                    , ProbeCase "blob mid-round" [bytesControlD bcBlobRound65] (Returns (boolData True))
                    , ProbeCase "blob terminal nested" [bytesControlD bcBlobTerm65] (Returns (boolData True))
                    ]
                  )
                , ( "rejected controls (False)"
                  , [ProbeCase l [bytesControlD c] (Returns (boolData False)) | (l, c) <- badBytesControls]
                  )
                ]
            , probes
                "cek_data_bytes_v1.initial_control.mint"
                (plam $ \a -> DB.ptoBytesData (DB.pinitialControl # intArg 0 a # intArg 1 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: start=5, len=5" [I 5, I 5] (expecting bytesControlD (bytesInitialM 5 5))
                    , ProbeCase "min len 1" [I 0, I 1] (expecting bytesControlD (bytesInitialM 0 1))
                    , ProbeCase "max len u32Max" [I 0, I u32Max] (expecting bytesControlD (bytesInitialM 0 u32Max))
                    , ProbeCase "bignum start 2^64" [I wordMod, I 5] (expecting bytesControlD (bytesInitialM wordMod 5))
                    , ProbeCase "negative start fails" [I (-1), I 5] Fails
                    , ProbeCase "len 0 fails" [I 0, I 0] Fails
                    , ProbeCase "len > u32Max fails" [I 0, I (u32Max + 1)] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.initial_measure_control.mint"
                (plam $ \a -> DB.ptoBytesData (DB.pinitialMeasureControl # intArg 0 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: start=17" [I 17] (expecting bytesControlD (bytesInitialMeasureM 17))
                    , ProbeCase "start=0" [I 0] (expecting bytesControlD (bytesInitialMeasureM 0))
                    , ProbeCase "bignum start 2^64" [I wordMod] (expecting bytesControlD (bytesInitialMeasureM wordMod))
                    , ProbeCase "negative start fails" [I (-1)] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.encode_control.mint"
                (plam $ \a -> pB (DB.pencodeControl # DB.pfromBytesData (pat 0 a)))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: terminal 65B golden" [bytesControlD bytesTerm65] (Returns (B goldenBytesTermCbor))
                    , ProbeCase "cost: active blob 65B" [bytesControlD bcBlobReady65] (expecting B (bytesEncodeM bcBlobReady65))
                    , ProbeCase "cost: measure stage" [bytesControlD bcMeas1] (expecting B (bytesEncodeM bcMeas1))
                    , ProbeCase "syntax stage" [bytesControlD bcInitDef] (expecting B (bytesEncodeM bcInitDef))
                    , ProbeCase "bignum start 2^64" [bytesControlD bcBigStart] (expecting B (bytesEncodeM bcBigStart))
                    , ProbeCase "huge bignum start 2^520" [bytesControlD bcHugeStart] (expecting B (bytesEncodeM bcHugeStart))
                    ]
                  )
                , ("malformed fails", [ProbeCase l [bytesControlD c] Fails | (l, c) <- take 6 badBytesControls])
                ]
            , probes
                "cek_data_bytes_v1.control_data.mint"
                (plam $ \a -> DB.pcontrolData # DB.pfromBytesData (pat 0 a))
                [ ( "controls"
                  , [ ProbeCase "cost: terminal 65B golden" [bytesControlD bytesTerm65] (Returns (bytesControlDataM bytesTerm65))
                    , ProbeCase "cost: syntax stage" [bytesControlD bcInitDef] (Returns (bytesControlDataM bcInitDef))
                    , ProbeCase "overwrites version 9 with 1" [bytesControlD (bcInitDef {bcVersion = 9})] (Returns (bytesControlDataM (bcInitDef {bcVersion = 9})))
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.control_from_data.mint"
                (plam $ \a -> DB.ptoBytesData (DB.pcontrolFromData # pat 0 a))
                [ ( "valid"
                  , [ ProbeCase "cost: terminal 65B golden" [bytesControlDataM bytesTerm65] (Returns (bytesControlD bytesTerm65))
                    , ProbeCase "cost: active blob 65B" [bytesControlDataM bcBlobReady65] (Returns (bytesControlD bcBlobReady65))
                    , ProbeCase "measure stage" [bytesControlDataM bcMeas1] (Returns (bytesControlD bcMeas1))
                    , ProbeCase "syntax stage" [bytesControlDataM bcInitDef] (Returns (bytesControlD bcInitDef))
                    ]
                  )
                , ("misshapen & malformed (Fail)", [ProbeCase l [d] Fails | (l, d) <- badBytesData])
                ]
            , probes
                "cek_data_bytes_v1.decode_control.mint"
                (plam $ \a -> DB.ptoBytesData (DB.pdecodeControl # strArg 0 a))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: terminal 65B golden" [B goldenBytesTermCbor] (Returns (bytesControlD bytesTerm65))
                    , ProbeCase "cost: active blob 65B" [B (fromJust (bytesEncodeM bcBlobReady65))] (Returns (bytesControlD bcBlobReady65))
                    , ProbeCase "cost: measure stage" [B (fromJust (bytesEncodeM bcMeas1))] (Returns (bytesControlD bcMeas1))
                    , ProbeCase "syntax stage" [B (fromJust (bytesEncodeM bcInitDef))] (Returns (bytesControlD bcInitDef))
                    , ProbeCase "bignum start 2^64" [B (fromJust (bytesEncodeM bcBigStart))] (Returns (bytesControlD bcBigStart))
                    , ProbeCase "huge chunked bignum start 2^520" [B (fromJust (bytesEncodeM bcHugeStart))] (Returns (bytesControlD bcHugeStart))
                    ]
                  )
                , ("rejected wire inputs (Fail)", [ProbeCase l [B bs] Fails | (l, bs) <- badBytesCbor])
                ]
            , probes
                "cek_data_bytes_v1.prevalidated_next_source_span.mint"
                (plam $ \a -> maybeD id (DB.pprevalidatedNextSourceSpan # DB.pfromBytesData (pat 0 a) # intArg 1 a))
                [ ( "all stages & boundaries"
                  , [ ProbeCase "cost: syntax stage" [bytesControlD bcInitDef, I 10] (expecting (optionData . fmap spanD) (bytesPrevalidatedSpanM bcInitDef 10))
                    , ProbeCase "cost: measure stage (2B window)" [bytesControlD bcInitMeas, I 87] (expecting (optionData . fmap spanD) (bytesPrevalidatedSpanM bcInitMeas 87))
                    , ProbeCase "cost: blob stage definite (4B)" [bytesControlD bcBlobReadyDef, I 10] (expecting (optionData . fmap spanD) (bytesPrevalidatedSpanM bcBlobReadyDef 10))
                    , ProbeCase "cost: blob stage indefinite 65B" [bytesControlD bcBlobReady65, I 87] (expecting (optionData . fmap spanD) (bytesPrevalidatedSpanM bcBlobReady65 87))
                    , ProbeCase "cost: blob stage indefinite 129B (2 chunks)" [bytesControlD bcBlobReady129, I 200] (expecting (optionData . fmap spanD) (bytesPrevalidatedSpanM bcBlobReady129 200))
                    , ProbeCase "measure at final 1B break window" [bytesControlD bcMeasBreak, I 87] (expecting (optionData . fmap spanD) (bytesPrevalidatedSpanM bcMeasBreak 87))
                    , ProbeCase "measure at source_end -> None" [bytesControlD bcMeas1, I 84] (Returns (optionData Nothing))
                    , ProbeCase "blob mid-round -> None" [bytesControlD bcBlobRound65, I 87] (Returns (optionData Nothing))
                    , ProbeCase "terminal -> None" [bytesControlD bytesTerm65, I 87] (Returns (optionData Nothing))
                    , ProbeCase "blob stage with None blob fails" [bytesControlD (bcBlobReady65 {bcBlob = Nothing}), I 87] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.step.mint"
                (plam $ \a -> maybeD DB.ptoBytesData (DB.pstep # DB.pfromBytesData (pat 0 a) # intArg 1 a # pat 2 a))
                [ ( "cost & key transitions"
                  , [ ProbeCase "cost: syntax definite 4B" [bytesControlD bcInitDef, I 10, optionData (Just (B "\x44\x61"))] (Returns (optionData (bytesControlD <$> bytesStepM bcInitDef 10 (Just "\x44\x61"))))
                    , ProbeCase "cost: measure chunk 0 (64B)" [bytesControlD bcInitMeas, I 87, optionData (Just (B "\x58\x40"))] (Returns (optionData (bytesControlD <$> bytesStepM bcInitMeas 87 (Just "\x58\x40"))))
                    , ProbeCase "cost: measure break 0xff -> blob" [bytesControlD bcMeasBreak, I 87, optionData (Just (B "\xff"))] (Returns (optionData (bytesControlD <$> bytesStepM bcMeasBreak 87 (Just "\xff"))))
                    , ProbeCase "cost: blob extract indefinite 129B (2 headers)" [bytesControlD bcBlobReady129, I 200, optionData (Just (B rawWindow129))] (Returns (optionData (bytesControlD <$> bytesStepM bcBlobReady129 200 (Just rawWindow129))))
                    , ProbeCase "cost: blob round step" [bytesControlD bcBlobRound65, I 87, optionData Nothing] (Returns (optionData (bytesControlD <$> bytesStepM bcBlobRound65 87 Nothing)))
                    , ProbeCase "cost: blob terminal -> terminal" [bytesControlD bcBlobTerm65, I 87, optionData Nothing] (Returns (optionData (bytesControlD <$> bytesStepM bcBlobTerm65 87 Nothing)))
                    ]
                  )
                , ( "rejected steps (None)"
                  , [ ProbeCase "syntax missing bytes" [bytesControlD bcInitDef, I 10, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "measure empty chunk 0x40 refused" [bytesControlD bcMeas1, I 200, optionData (Just (B "\x40\x41"))] (Returns (optionData Nothing))
                    , ProbeCase "measure chunk after partial refused" [bytesControlD bcMeasBreak, I 200, optionData (Just (B "\x41\x6a"))] (Returns (optionData Nothing))
                    , ProbeCase "measure 1-chunk break refused (<= 64B)" [bytesControlD bcMeas1, I 85, optionData (Just (B "\xff"))] (Returns (optionData Nothing))
                    , ProbeCase "measure chunk reaches source_end (no room for break)" [bytesControlD bcMeas1, I 86, optionData (Just (B "\x41\x6a"))] (Returns (optionData Nothing))
                    , ProbeCase "blob malformed chunk header byte" [bytesControlD bcBlobReady65, I 87, optionData (Just (B ("\x00" <> BS.tail (sliceLen source65 1 68))))] (Returns (optionData Nothing))
                    , ProbeCase "blob terminal with unexpected Some bytes" [bytesControlD bcBlobTerm65, I 87, optionData (Just (B ""))] (Returns (optionData Nothing))
                    , ProbeCase "terminal control refused" [bytesControlD bytesTerm65, I 87, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "malformed control refused" [bytesControlD (bcInitDef {bcVersion = 2}), I 10, optionData (Just (B "\x44\x61"))] (Returns (optionData Nothing))
                    ]
                  )
                , ( "full 65B indefinite trace"
                  , [ProbeCase ("65B step " <> show i) [bytesControlD c, I 87, optionData (B <$> mb)] (Returns (optionData (Just (bytesControlD nxt)))) | (i, (c, mb, nxt)) <- zip [0 :: Int ..] traceBytes65]
                  )
                ]
            , probes
                "cek_data_bytes_v1.prevalidated_step.mint"
                (plam $ \a -> maybeD DB.ptoBytesData (DB.pprevalidatedStep # DB.pfromBytesData (pat 0 a) # intArg 1 a # pat 2 a))
                [ ( "prevalidated transitions"
                  , [ ProbeCase "cost: syntax definite 4B" [bytesControlD bcInitDef, I 10, optionData (Just (B "\x44\x61"))] (Returns (optionData (bytesControlD <$> bytesPrevalidatedStepM bcInitDef 10 (Just "\x44\x61"))))
                    , ProbeCase "cost: measure break 0xff" [bytesControlD bcMeasBreak, I 87, optionData (Just (B "\xff"))] (Returns (optionData (bytesControlD <$> bytesPrevalidatedStepM bcMeasBreak 87 (Just "\xff"))))
                    , ProbeCase "cost: blob extract indefinite 129B" [bytesControlD bcBlobReady129, I 200, optionData (Just (B rawWindow129))] (Returns (optionData (bytesControlD <$> bytesPrevalidatedStepM bcBlobReady129 200 (Just rawWindow129))))
                    , ProbeCase "cost: blob round step" [bytesControlD bcBlobRound65, I 87, optionData Nothing] (Returns (optionData (bytesControlD <$> bytesPrevalidatedStepM bcBlobRound65 87 Nothing)))
                    , ProbeCase "blob terminal -> terminal" [bytesControlD bcBlobTerm65, I 87, optionData Nothing] (Returns (optionData (bytesControlD <$> bytesPrevalidatedStepM bcBlobTerm65 87 Nothing)))
                    , ProbeCase "terminal -> None" [bytesControlD bytesTerm65, I 87, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.prevalidated_grammar_step.mint"
                (plam $ \a -> maybeD DB.ptoBytesData (DB.pprevalidatedGrammarStep # DB.pfromBytesData (pat 0 a) # intArg 1 a # pat 2 a))
                [ ( "grammar stages & non-grammar None"
                  , [ ProbeCase "cost: syntax definite 4B" [bytesControlD bcInitDef, I 10, optionData (Just (B "\x44\x61"))] (Returns (optionData (bytesControlD <$> bytesGrammarStepM bcInitDef 10 (Just "\x44\x61"))))
                    , ProbeCase "cost: measure chunk 0" [bytesControlD bcInitMeas, I 87, optionData (Just (B "\x58\x40"))] (Returns (optionData (bytesControlD <$> bytesGrammarStepM bcInitMeas 87 (Just "\x58\x40"))))
                    , ProbeCase "cost: measure break -> blob" [bytesControlD bcMeasBreak, I 87, optionData (Just (B "\xff"))] (Returns (optionData (bytesControlD <$> bytesGrammarStepM bcMeasBreak 87 (Just "\xff"))))
                    , ProbeCase "blob stage -> None" [bytesControlD bcBlobReady65, I 87, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "terminal stage -> None" [bytesControlD bytesTerm65, I 87, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_bytes_v1.finalize.mint"
                (plam $ \a -> maybeD id (DB.pfinalize # DB.pfromBytesData (pat 0 a)))
                [ ( "terminal, active & malformed"
                  , [ ProbeCase "cost: terminal 65B golden" [bytesControlD bytesTerm65] (Returns (optionData (summaryD <$> bytesFinalizeM bytesTerm65)))
                    , ProbeCase "cost: terminal 4B definite" [bytesControlD bytesTermShort] (Returns (optionData (summaryD <$> bytesFinalizeM bytesTermShort)))
                    , ProbeCase "active blob -> None" [bytesControlD bcBlobReady65] (Returns (optionData Nothing))
                    , ProbeCase "syntax stage -> None" [bytesControlD bcInitDef] (Returns (optionData Nothing))
                    , ProbeCase "malformed terminal -> None" [bytesControlD (bytesTerm65 {bcVersion = 2})] (Returns (optionData Nothing))
                    ]
                  )
                ]
            ]

    -- ---------------------------------------------------------------------------
    -- 2. cek_data_integer_v1 (15 probes)
    -- ---------------------------------------------------------------------------

    integerProbes =
      let icInitNeg = fromJust (intInitialM 17 11)
          icInitChunked = fromJust (intInitialM 17 71)
          icInitMeasPos = fromJust (intInitialMeasureM 17 False)
          icInitMeasNeg = fromJust (intInitialMeasureM 17 True)
          (_, _, icBlobReadyNeg) = traceIntNeg !! 0
          (_, _, icBlobRoundNeg) = traceIntNeg !! 1
          (_, _, icBlobTermNeg) = traceIntNeg !! (length traceIntNeg - 2)
          (_, _, icMeas1) = traceIntChunked !! 1
          (_, _, icMeas2) = traceIntChunked !! 2
          (_, _, icMeasBreak) = traceIntChunked !! 2
          (_, _, icAllOnesMeas1) = traceIntAllOnes576 !! 1
          (_, _, icAllOnesBreak) = traceIntAllOnes576 !! 2
          icBigStart = fromJust (intInitialM wordMod 11)
          icHugeStart = fromJust (intInitialM (2 ^ (520 :: Int)) 11)
          allOnes64 = BS.replicate 64 0xff
          leadingOneChunk = "\x58\x40\x01" <> BS.replicate 63 0x00
          badIntControls :: [(String, IntControl)]
          badIntControls =
            [ ("wrong version (0)", icInitNeg {icVersion = 0})
            , ("wrong version (2)", icInitNeg {icVersion = 2})
            , ("stage -1", icInitNeg {icStage = -1})
            , ("stage 4", icInitNeg {icStage = 4})
            , ("negative source_start", icInitNeg {icStart = -1})
            , ("source_length 0", icInitNeg {icSourceLength = 0})
            , ("source_length > u32Max", icInitNeg {icSourceLength = u32Max + 1})
            , ("negative memory", icInitNeg {icMemory = -1})
            , ("memory > u64Max", icInitNeg {icMemory = u64Max + 1})
            , ("syntax stage nonzero memory", icInitNeg {icMemory = 5})
            , ("syntax stage Some blob", icInitNeg {icBlob = icBlobReadyNeg.icBlob})
            , ("measure stage Some blob", icInitMeasPos {icBlob = icBlobReadyNeg.icBlob})
            , ("measure stage source_length 2 bad sign (2)", icInitMeasPos {icMemory = 2})
            , ("measure stage source_length 10 (< 68)", icInitMeasPos {icSourceLength = 10, icMemory = 12})
            , ("measure stage invalid remainder (69)", icInitMeasPos {icSourceLength = 69, icMemory = 68})
            , ("measure stage wrong memory (off by 2)", icMeas1 {icMemory = icMeas1.icMemory + 2})
            , ("blob stage None blob", icBlobReadyNeg {icBlob = Nothing})
            , ("blob stage memory 4 (< 5)", icBlobReadyNeg {icMemory = 4})
            , ("blob stage malformed nested blob", icBlobReadyNeg {icBlob = (\b -> b {sbVersion = 2}) <$> icBlobReadyNeg.icBlob})
            , ("blob stage nested source_start mismatch", icBlobReadyNeg {icBlob = (\b -> b {sbStart = 0}) <$> icBlobReadyNeg.icBlob})
            , ("blob stage nested source_length mismatch", icBlobReadyNeg {icBlob = (\b -> b {sbLength = 10}) <$> icBlobReadyNeg.icBlob})
            , ("terminal stage with active nested blob", icBlobReadyNeg {icStage = 2})
            ]
          badIntData :: [(String, Data)]
          badIntData =
            [ ("not a list", I 0)
            , ("too few fields (5)", List [I 1, I 0, I 17, I 11, I 0])
            , ("too many fields (7)", List [I 1, I 0, I 17, I 11, I 0, Constr 1 [], I 0])
            , ("bad blob option tag (2)", List [I 1, I 0, I 17, I 11, I 0, Constr 2 []])
            , ("None blob with field", List [I 1, I 0, I 17, I 11, I 0, Constr 1 [I 0]])
            , ("Some blob with 2 fields", List [I 1, I 1, I 17, I 11, I 6, Constr 0 [sourceBlobDataM (fromJust icBlobReadyNeg.icBlob), I 0]])
            , ("malformed control data", intControlDataM (icInitNeg {icStage = 4}))
            ]
          badIntCbor :: [(String, ByteString)]
          badIntCbor =
            [ ("empty", "")
            , ("truncated golden", BS.init goldenIntTermCbor)
            , ("trailing byte", goldenIntTermCbor <> "\x00")
            , ("wrong version byte", "\x86\x02" <> BS.drop 2 goldenIntTermCbor)
            , ("non-canonical source_start", "\x86\x01\x00\x18\x11\x0b\x00\xd8\x7a\x80")
            , ("bignum source_start below 2^64", "\x86\x01\x00\xc2\x41\x11\x0b\x00\xd8\x7a\x80")
            , ("bignum source_start leading zero", "\x86\x01\x00\xc2\x4a\x00\x01\x00\x00\x00\x00\x00\x00\x00\x00\x0b\x00\xd8\x7a\x80")
            , ("syntax stage with Some blob", "\x86\x01\x00" <> BS.drop 3 goldenIntTermCbor)
            , ("terminal stage with None blob", "\x86\x01\x02\x11\x0b\x06\xd8\x7a\x80")
            , ("definite Some wrapper (d87981)", let (p, r) = BS.breakSubstring "\xd8\x79\x9f" goldenIntTermCbor in p <> "\xd8\x79\x81" <> BS.init (BS.drop 3 r))
            ]
       in testGroup
            "cek_data_integer_v1"
            [ probes
                "cek_data_integer_v1.parse_syntax.mint"
                (plam $ \a -> maybeD pI (DI.pparseSyntax # strArg 0 a # intArg 1 a))
                [ ( "canonical signed & bignum boundaries"
                  , [ ProbeCase "cost: uint64 max (1bffffffffffffffff)" [B (hx "1bffffffffffffffff"), I 9] (expecting (optionData . fmap I) (intParseSyntaxM (hx "1bffffffffffffffff") 9))
                    , ProbeCase "cost: neg -2^64 (3bffffffffffffffff -> mem 6)" [B (hx "3bffffffffffffffff"), I 9] (expecting (optionData . fmap I) (intParseSyntaxM (hx "3bffffffffffffffff") 9))
                    , ProbeCase "cost: neg bignum 64B all-ones (-(2^512) -> mem 13)" [B ("\xc3\x58\x40" <> allOnes64), I 67] (expecting (optionData . fmap I) (intParseSyntaxM ("\xc3\x58\x40" <> allOnes64) 67))
                    , ProbeCase "0 (0x00)" [B "\x00", I 1] (Returns (optionData (Just (I 5))))
                    , ProbeCase "-1 (0x20)" [B "\x20", I 1] (Returns (optionData (Just (I 5))))
                    , ProbeCase "2^63 - 1" [B (hx "1b7fffffffffffffff"), I 9] (Returns (optionData (Just (I 5))))
                    , ProbeCase "-(2^63)" [B (hx "3b7fffffffffffffff"), I 9] (Returns (optionData (Just (I 5))))
                    , ProbeCase "pos bignum 2^64" [B (hx "c249010000000000000000"), I 11] (Returns (optionData (Just (I 6))))
                    , ProbeCase "neg bignum -(2^64+1)" [B goldenNegBignumCbor, I 11] (Returns (optionData (Just (I 6))))
                    , ProbeCase "pos bignum 64B all-ones (mem 12)" [B ("\xc2\x58\x40" <> allOnes64), I 67] (Returns (optionData (Just (I 12))))
                    , ProbeCase "neg bignum 64B non-all-ones (mem 12)" [B ("\xc3\x58\x40" <> BS.replicate 63 0xff <> "\xfe"), I 67] (Returns (optionData (Just (I 12))))
                    , ProbeCase "neg bignum 16B all-ones (-(2^128) -> mem 7)" [B ("\xc3\x50" <> BS.replicate 16 0xff), I 18] (Returns (optionData (Just (I 7))))
                    , ProbeCase "neg bignum 15B all-ones (-(2^120) -> mem 6)" [B ("\xc3\x4f" <> BS.replicate 15 0xff), I 17] (Returns (optionData (Just (I 6))))
                    ]
                  )
                , ( "rejected & failing syntax"
                  , [ ProbeCase "non-minimal 0x1817" [B "\x18\x17", I 2] (Returns (optionData Nothing))
                    , ProbeCase "8-byte bignum (too small)" [B (hx "c248ffffffffffffffff"), I 10] (Returns (optionData Nothing))
                    , ProbeCase "bignum leading zero byte" [B (hx "c249000100000000000000"), I 11] (Returns (optionData Nothing))
                    , ProbeCase "bignum non-minimal len head" [B (hx "c25809010000000000000000"), I 12] (Returns (optionData Nothing))
                    , ProbeCase "indefinite bignum refused at syntax" [B (hx "c25f490100000000000000ff"), I 12] (Returns (optionData Nothing))
                    , ProbeCase "definite magnitude > 64B refused" [B (hx "c258410100000000000000000000"), I 68] (Returns (optionData Nothing))
                    , ProbeCase "non-integer 0x40" [B "\x40", I 1] (Returns (optionData Nothing))
                    , ProbeCase "1-byte 0xc2 fails via eager at(1)" [B "\xc2", I 1] Fails
                    , ProbeCase "1-byte 0xc3 fails via eager at(1)" [B "\xc3", I 1] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.parse_large_constructor_syntax.mint"
                (plam $ \a -> maybeD pI (DI.pparseLargeConstructorSyntax # strArg 0 a # intArg 1 a))
                [ ( "constructor >= 128 boundaries"
                  , [ ProbeCase "cost: 128 (0x1880)" [B "\x18\x80", I 2] (expecting (optionData . fmap I) (intParseLargeCtorM "\x18\x80" 2))
                    , ProbeCase "cost: u64Max (1bffffffffffffffff)" [B (hx "1bffffffffffffffff"), I 9] (expecting (optionData . fmap I) (intParseLargeCtorM (hx "1bffffffffffffffff") 9))
                    , ProbeCase "uint16 256 (0x190100)" [B "\x19\x01\x00", I 3] (Returns (optionData (Just (I 5))))
                    , ProbeCase "uint32 65536 (0x1a00010000)" [B "\x1a\x00\x01\x00\x00", I 5] (Returns (optionData (Just (I 5))))
                    , ProbeCase "127 rejected (0x187f)" [B "\x18\x7f", I 2] (Returns (optionData Nothing))
                    , ProbeCase "non-minimal 0x1817 rejected" [B "\x18\x17", I 2] (Returns (optionData Nothing))
                    , ProbeCase "negative -129 (0x3880) rejected" [B "\x38\x80", I 2] (Returns (optionData Nothing))
                    , ProbeCase "pos bignum rejected" [B (hx "c249010000000000000000"), I 11] (Returns (optionData Nothing))
                    , ProbeCase "neg bignum rejected" [B goldenNegBignumCbor, I 11] (Returns (optionData Nothing))
                    , ProbeCase "1-byte 0xc2 fails" [B "\xc2", I 1] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.control_is_well_formed.mint"
                (plam $ \a -> boolD (DI.pcontrolIsWellFormed # DI.pfromIntegerData (pat 0 a)))
                [ ( "valid controls"
                  , [ ProbeCase "cost: active blob neg bignum" [intControlD icBlobReadyNeg] (Returns (boolData True))
                    , ProbeCase "cost: terminal neg bignum golden" [intControlD intTermNeg] (Returns (boolData True))
                    , ProbeCase "cost: measure stage mid-pass" [intControlD icMeas1] (Returns (boolData True))
                    , ProbeCase "syntax initial" [intControlD icInitNeg] (Returns (boolData True))
                    , ProbeCase "measure initial pos" [intControlD icInitMeasPos] (Returns (boolData True))
                    , ProbeCase "measure initial neg" [intControlD icInitMeasNeg] (Returns (boolData True))
                    , ProbeCase "measure partial chunk" [intControlD icMeas2] (Returns (boolData True))
                    , ProbeCase "measure all-ones carry" [intControlD icAllOnesMeas1] (Returns (boolData True))
                    , ProbeCase "terminal chunked 2^512" [intControlD intTermChunked] (Returns (boolData True))
                    ]
                  )
                , ("rejected controls (False)", [ProbeCase l [intControlD c] (Returns (boolData False)) | (l, c) <- badIntControls])
                ]
            , probes
                "cek_data_integer_v1.initial_measure_control.mint"
                (plam $ \a -> DI.ptoIntegerData (DI.pinitialMeasureControl # intArg 0 a # boolArg 1 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: start=17, positive" [I 17, boolData False] (expecting intControlD (intInitialMeasureM 17 False))
                    , ProbeCase "cost: start=17, negative" [I 17, boolData True] (expecting intControlD (intInitialMeasureM 17 True))
                    , ProbeCase "start=0, positive" [I 0, boolData False] (expecting intControlD (intInitialMeasureM 0 False))
                    , ProbeCase "negative start fails" [I (-1), boolData False] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.initial_control.mint"
                (plam $ \a -> DI.ptoIntegerData (DI.pinitialControl # intArg 0 a # intArg 1 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: start=17, len=11" [I 17, I 11] (expecting intControlD (intInitialM 17 11))
                    , ProbeCase "min len 1" [I 0, I 1] (expecting intControlD (intInitialM 0 1))
                    , ProbeCase "max len u32Max" [I 0, I u32Max] (expecting intControlD (intInitialM 0 u32Max))
                    , ProbeCase "negative start fails" [I (-1), I 11] Fails
                    , ProbeCase "len 0 fails" [I 0, I 0] Fails
                    , ProbeCase "len > u32Max fails" [I 0, I (u32Max + 1)] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.encode_control.mint"
                (plam $ \a -> pB (DI.pencodeControl # DI.pfromIntegerData (pat 0 a)))
                [ ( "valid & goldens"
                  , [ ProbeCase "cost: terminal neg bignum golden" [intControlD intTermNeg] (Returns (B goldenIntTermCbor))
                    , ProbeCase "cost: terminal chunked 2^512 golden" [intControlD intTermChunked] (Returns (B goldenChunkedIntTermCbor))
                    , ProbeCase "cost: active blob neg bignum" [intControlD icBlobReadyNeg] (expecting B (intEncodeM icBlobReadyNeg))
                    , ProbeCase "measure stage" [intControlD icMeas1] (expecting B (intEncodeM icMeas1))
                    , ProbeCase "syntax stage" [intControlD icInitNeg] (expecting B (intEncodeM icInitNeg))
                    , ProbeCase "bignum start 2^64" [intControlD icBigStart] (expecting B (intEncodeM icBigStart))
                    , ProbeCase "huge bignum start 2^520" [intControlD icHugeStart] (expecting B (intEncodeM icHugeStart))
                    ]
                  )
                , ("malformed fails", [ProbeCase l [intControlD c] Fails | (l, c) <- take 6 badIntControls])
                ]
            , probes
                "cek_data_integer_v1.control_data.mint"
                (plam $ \a -> DI.pcontrolData # DI.pfromIntegerData (pat 0 a))
                [ ( "controls"
                  , [ ProbeCase "cost: terminal neg bignum golden" [intControlD intTermNeg] (Returns (intControlDataM intTermNeg))
                    , ProbeCase "cost: measure stage" [intControlD icMeas1] (Returns (intControlDataM icMeas1))
                    , ProbeCase "overwrites version 9 with 1" [intControlD (icInitNeg {icVersion = 9})] (Returns (intControlDataM (icInitNeg {icVersion = 9})))
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.control_from_data.mint"
                (plam $ \a -> DI.ptoIntegerData (DI.pcontrolFromData # pat 0 a))
                [ ( "valid"
                  , [ ProbeCase "cost: terminal neg bignum golden" [intControlDataM intTermNeg] (Returns (intControlD intTermNeg))
                    , ProbeCase "cost: active blob neg bignum" [intControlDataM icBlobReadyNeg] (Returns (intControlD icBlobReadyNeg))
                    , ProbeCase "measure stage" [intControlDataM icMeas1] (Returns (intControlD icMeas1))
                    , ProbeCase "syntax stage" [intControlDataM icInitNeg] (Returns (intControlD icInitNeg))
                    ]
                  )
                , ("misshapen & malformed (Fail)", [ProbeCase l [d] Fails | (l, d) <- badIntData])
                ]
            , probes
                "cek_data_integer_v1.decode_control.mint"
                (plam $ \a -> DI.ptoIntegerData (DI.pdecodeControl # strArg 0 a))
                [ ( "valid & goldens"
                  , [ ProbeCase "cost: terminal neg bignum golden" [B goldenIntTermCbor] (Returns (intControlD intTermNeg))
                    , ProbeCase "cost: terminal chunked 2^512 golden" [B goldenChunkedIntTermCbor] (Returns (intControlD intTermChunked))
                    , ProbeCase "cost: active blob neg bignum" [B (fromJust (intEncodeM icBlobReadyNeg))] (Returns (intControlD icBlobReadyNeg))
                    , ProbeCase "measure stage" [B (fromJust (intEncodeM icMeas1))] (Returns (intControlD icMeas1))
                    , ProbeCase "syntax stage" [B (fromJust (intEncodeM icInitNeg))] (Returns (intControlD icInitNeg))
                    , ProbeCase "bignum start 2^64" [B (fromJust (intEncodeM icBigStart))] (Returns (intControlD icBigStart))
                    , ProbeCase "huge chunked bignum start 2^520" [B (fromJust (intEncodeM icHugeStart))] (Returns (intControlD icHugeStart))
                    ]
                  )
                , ("rejected wire inputs (Fail)", [ProbeCase l [B bs] Fails | (l, bs) <- badIntCbor])
                ]
            , probes
                "cek_data_integer_v1.prevalidated_next_source_span.mint"
                (plam $ \a -> maybeD id (DI.pprevalidatedNextSourceSpan # DI.pfromIntegerData (pat 0 a) # intArg 1 a))
                [ ( "all stages & boundaries"
                  , [ ProbeCase "cost: syntax stage (11B)" [intControlD icInitNeg, I 28] (expecting (optionData . fmap spanD) (intPrevalidatedSpanM icInitNeg 28))
                    , ProbeCase "cost: measure stage (66B window)" [intControlD icInitMeasPos, I 88] (expecting (optionData . fmap spanD) (intPrevalidatedSpanM icInitMeasPos 88))
                    , ProbeCase "cost: blob stage ready" [intControlD icBlobReadyNeg, I 28] (expecting (optionData . fmap spanD) (intPrevalidatedSpanM icBlobReadyNeg 28))
                    , ProbeCase "measure final break window (1B)" [intControlD icMeasBreak, I 88] (expecting (optionData . fmap spanD) (intPrevalidatedSpanM icMeasBreak 88))
                    , ProbeCase "measure at source_end -> None" [intControlD icMeas1, I 85] (Returns (optionData Nothing))
                    , ProbeCase "blob mid-round -> None" [intControlD icBlobRoundNeg, I 28] (Returns (optionData Nothing))
                    , ProbeCase "terminal -> None" [intControlD intTermNeg, I 28] (Returns (optionData Nothing))
                    , ProbeCase "blob stage with None blob fails" [intControlD (icBlobReadyNeg {icBlob = Nothing}), I 28] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.step.mint"
                (plam $ \a -> maybeD DI.ptoIntegerData (DI.pstep # DI.pfromIntegerData (pat 0 a) # intArg 1 a # pat 2 a))
                [ ( "cost & key transitions"
                  , [ ProbeCase "cost: syntax neg bignum -> blob" [intControlD icInitNeg, I 28, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData (intControlD <$> intStepM icInitNeg 28 (Just goldenNegBignumCbor))))
                    , ProbeCase "cost: syntax indefinite opener -> measure" [intControlD icInitChunked, I 88, optionData (Just (B (BS.take 67 chunkedPos512Cbor)))] (Returns (optionData (intControlD <$> intStepM icInitChunked 88 (Just (BS.take 67 chunkedPos512Cbor)))))
                    , ProbeCase "cost: measure first 64B chunk (all ones neg)" [intControlD icInitMeasNeg, I 96, optionData (Just (B ("\x58\x40" <> allOnes64)))] (Returns (optionData (intControlD <$> intStepM icInitMeasNeg 96 (Just ("\x58\x40" <> allOnes64)))))
                    , ProbeCase "cost: measure break 0xff all-ones carry (+1 word)" [intControlD icAllOnesBreak, I 95, optionData (Just (B "\xff"))] (Returns (optionData (intControlD <$> intStepM icAllOnesBreak 95 (Just "\xff"))))
                    , ProbeCase "cost: blob load block" [intControlD icBlobReadyNeg, I 28, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData (intControlD <$> intStepM icBlobReadyNeg 28 (Just goldenNegBignumCbor))))
                    , ProbeCase "cost: blob round step" [intControlD icBlobRoundNeg, I 28, optionData Nothing] (Returns (optionData (intControlD <$> intStepM icBlobRoundNeg 28 Nothing)))
                    , ProbeCase "cost: blob terminal -> terminal" [intControlD icBlobTermNeg, I 28, optionData Nothing] (Returns (optionData (intControlD <$> intStepM icBlobTermNeg 28 Nothing)))
                    ]
                  )
                , ( "rejected steps (None)"
                  , [ ProbeCase "syntax missing bytes" [intControlD icInitNeg, I 28, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "syntax short bytes" [intControlD icInitNeg, I 28, optionData (Just (B (BS.init goldenNegBignumCbor)))] (Returns (optionData Nothing))
                    , ProbeCase "syntax surplus bytes" [intControlD icInitNeg, I 28, optionData (Just (B (goldenNegBignumCbor <> "\x00")))] (Returns (optionData Nothing))
                    , ProbeCase "measure single 64B chunk then break refused" [intControlD icMeas1, I 86, optionData (Just (B "\xff"))] (Returns (optionData Nothing))
                    , ProbeCase "measure zero leading byte refused" [intControlD icInitMeasPos, I 100, optionData (Just (B ("\x58\x40\x00" <> BS.replicate 63 0x00)))] (Returns (optionData Nothing))
                    , ProbeCase "measure oversized 65B chunk refused" [intControlD icMeas1, I 200, optionData (Just (B ("\x58\x41" <> BS.replicate 64 0x01)))] (Returns (optionData Nothing))
                    , ProbeCase "measure chunk after partial refused" [intControlD icMeasBreak, I 200, optionData (Just (B ("\x41\x01" <> BS.replicate 64 0x00)))] (Returns (optionData Nothing))
                    , ProbeCase "measure first chunk not 64B refused" [intControlD icInitMeasPos, I 100, optionData (Just (B ("\x41\x01" <> BS.replicate 64 0x00)))] (Returns (optionData Nothing))
                    , ProbeCase "measure chunk reaches source_end (no room for break)" [intControlD icInitMeasPos, I 85, optionData (Just (B leadingOneChunk))] (Returns (optionData Nothing))
                    , ProbeCase "blob terminal with Some bytes refused" [intControlD icBlobTermNeg, I 28, optionData (Just (B ""))] (Returns (optionData Nothing))
                    , ProbeCase "terminal control refused" [intControlD intTermNeg, I 28, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "malformed control refused" [intControlD (icInitNeg {icVersion = 2}), I 28, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData Nothing))
                    ]
                  )
                , ( "full neg bignum trace"
                  , [ProbeCase ("neg step " <> show i) [intControlD c, I 28, optionData (B <$> mb)] (Returns (optionData (Just (intControlD nxt)))) | (i, (c, mb, nxt)) <- zip [0 :: Int ..] traceIntNeg]
                  )
                , ( "full chunked 2^512 trace"
                  , [ProbeCase ("chunked step " <> show i) [intControlD c, I 88, optionData (B <$> mb)] (Returns (optionData (Just (intControlD nxt)))) | (i, (c, mb, nxt)) <- zip [0 :: Int ..] traceIntChunked]
                  )
                ]
            , probes
                "cek_data_integer_v1.prevalidated_step.mint"
                (plam $ \a -> maybeD DI.ptoIntegerData (DI.pprevalidatedStep # DI.pfromIntegerData (pat 0 a) # intArg 1 a # pat 2 a))
                [ ( "prevalidated transitions"
                  , [ ProbeCase "cost: syntax neg bignum" [intControlD icInitNeg, I 28, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData (intControlD <$> intPrevalidatedStepM icInitNeg 28 (Just goldenNegBignumCbor))))
                    , ProbeCase "cost: measure break all-ones" [intControlD icAllOnesBreak, I 95, optionData (Just (B "\xff"))] (Returns (optionData (intControlD <$> intPrevalidatedStepM icAllOnesBreak 95 (Just "\xff"))))
                    , ProbeCase "cost: blob round step" [intControlD icBlobRoundNeg, I 28, optionData Nothing] (Returns (optionData (intControlD <$> intPrevalidatedStepM icBlobRoundNeg 28 Nothing)))
                    , ProbeCase "blob terminal -> terminal" [intControlD icBlobTermNeg, I 28, optionData Nothing] (Returns (optionData (intControlD <$> intPrevalidatedStepM icBlobTermNeg 28 Nothing)))
                    , ProbeCase "terminal -> None" [intControlD intTermNeg, I 28, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.prevalidated_definite_step.mint"
                (plam $ \a -> maybeD DI.ptoIntegerData (DI.pprevalidatedDefiniteStep # DI.pfromIntegerData (pat 0 a) # pat 1 a))
                [ ( "definite stages & measure None"
                  , [ ProbeCase "cost: syntax neg bignum" [intControlD icInitNeg, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData (intControlD <$> intDefiniteStepM icInitNeg (Just goldenNegBignumCbor))))
                    , ProbeCase "cost: blob load block" [intControlD icBlobReadyNeg, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData (intControlD <$> intDefiniteStepM icBlobReadyNeg (Just goldenNegBignumCbor))))
                    , ProbeCase "cost: blob round step" [intControlD icBlobRoundNeg, optionData Nothing] (Returns (optionData (intControlD <$> intDefiniteStepM icBlobRoundNeg Nothing)))
                    , ProbeCase "blob terminal -> terminal" [intControlD icBlobTermNeg, optionData Nothing] (Returns (optionData (intControlD <$> intDefiniteStepM icBlobTermNeg Nothing)))
                    , ProbeCase "measure stage -> None" [intControlD icMeas1, optionData (Just (B "\xff"))] (Returns (optionData Nothing))
                    , ProbeCase "terminal stage -> None" [intControlD intTermNeg, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.prevalidated_grammar_step.mint"
                (plam $ \a -> maybeD DI.ptoIntegerData (DI.pprevalidatedGrammarStep # DI.pfromIntegerData (pat 0 a) # intArg 1 a # pat 2 a))
                [ ( "grammar stages & non-grammar None"
                  , [ ProbeCase "cost: syntax neg bignum" [intControlD icInitNeg, I 28, optionData (Just (B goldenNegBignumCbor))] (Returns (optionData (intControlD <$> intGrammarStepM icInitNeg 28 (Just goldenNegBignumCbor))))
                    , ProbeCase "cost: measure chunk 0" [intControlD icInitMeasNeg, I 96, optionData (Just (B ("\x58\x40" <> allOnes64)))] (Returns (optionData (intControlD <$> intGrammarStepM icInitMeasNeg 96 (Just ("\x58\x40" <> allOnes64)))))
                    , ProbeCase "cost: measure break all-ones" [intControlD icAllOnesBreak, I 95, optionData (Just (B "\xff"))] (Returns (optionData (intControlD <$> intGrammarStepM icAllOnesBreak 95 (Just "\xff"))))
                    , ProbeCase "blob stage -> None" [intControlD icBlobReadyNeg, I 28, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "terminal stage -> None" [intControlD intTermNeg, I 28, optionData Nothing] (Returns (optionData Nothing))
                    ]
                  )
                ]
            , probes
                "cek_data_integer_v1.finalize.mint"
                (plam $ \a -> maybeD id (DI.pfinalize # DI.pfromIntegerData (pat 0 a)))
                [ ( "terminal, active & malformed"
                  , [ ProbeCase "cost: terminal neg bignum golden" [intControlD intTermNeg] (Returns (optionData (summaryD <$> intFinalizeM intTermNeg)))
                    , ProbeCase "cost: terminal chunked 2^512 golden" [intControlD intTermChunked] (Returns (optionData (summaryD <$> intFinalizeM intTermChunked)))
                    , ProbeCase "terminal all-ones -(2^576) mem 14" [intControlD intTermAllOnes576] (Returns (optionData (summaryD <$> intFinalizeM intTermAllOnes576)))
                    , ProbeCase "active blob -> None" [intControlD icBlobReadyNeg] (Returns (optionData Nothing))
                    , ProbeCase "measure stage -> None" [intControlD icMeas1] (Returns (optionData Nothing))
                    , ProbeCase "syntax stage -> None" [intControlD icInitNeg] (Returns (optionData Nothing))
                    , ProbeCase "malformed terminal -> None" [intControlD (intTermNeg {icVersion = 2})] (Returns (optionData Nothing))
                    ]
                  )
                ]
            ]
