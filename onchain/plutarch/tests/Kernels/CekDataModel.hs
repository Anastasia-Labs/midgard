{- | Shared independent Haskell models and Plutarch probe adapters for
"Kernels.CekData1", "Kernels.CekData2", and "Kernels.CekData3".
-}
module Kernels.CekDataModel (
  -- * Basic helpers & constants
  hx,
  blake256,
  boolData,
  optionData,
  expecting,
  u32Max,
  u64Max,
  cborBytes,
  cborUint,
  sliceLen,
  bytesMemoryM,
  intMemoryM,
  readCanonArgM,

  -- * Re-exported RFC 7693 Blake2b oracle
  module Testing.Blake2b,

  -- * Plutarch probe adapters
  boolD,
  maybeD,
  intArg,
  strArg,
  listArg,

  -- * BlobFrontier model
  BlobPeak (..),
  BlobFrontier (..),
  blobPeakD,
  blobFrontierD,
  blobFrontierDataM,
  blobBranchHashM,
  emptyBlobFrontierM,
  blobFrontierWfM,
  mergeBlobPeakM,
  encodeBlobFrontierCheckedM,
  finalizeBlobFrontierCheckedM,

  -- * HashControl & SourceBlobControl models
  HashControl (..),
  hashControlD,
  hashControlDataM,
  encodeHashControlCheckedM,
  hashControlWfM,
  hashInitialM,
  hashStepM,
  SourceBlobControl (..),
  sourceBlobD,
  sourceBlobDataM,
  sbEncodeControlCheckedM,
  expectedChunkCountM,
  activeChunkLenM,
  chunkPrefixM,
  chunkPrefixRawM,
  sbControlWfM,
  sbInitialM,
  sbPrevalidatedSpanRawM,
  sbStepRawM,

  -- * ValidationMerkle + DataSummary + DataFrame models
  vmBranch,
  vmRoot,
  vmPathOf,
  vmWellFormed,
  appendVmLeafM,
  DataSummary (..),
  DataSeqSummary (..),
  summaryD,
  seqSummaryD,
  emptyListSeqM,
  emptyPairSeqM,
  summaryWfM,
  listCborLenM,
  mapCborLenM,
  prependListM,
  prependPairM,
  smallConstrSummaryM,
  largeConstrSummaryM,
  listSummaryM,
  mapSummaryM,
  DataFrame (..),
  frameD,
  encodeFrameUncheckedM,
  hashFrameUncheckedM,
  childLeafHashUncheckedM,
) where

import Data.Bits (shiftL, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Kernels.Cbor.Model (minimalHead, serialise)
import Midgard.Lib.Data (pat, pconstrOf)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import PlutusTx.Builtins qualified as Builtins
import Testing.Blake2b (
  applyRoundM,
  bsToWords,
  foldChainingM,
  gMixM,
  getLE64,
  initChaining256,
  initWorkingM,
  ivWords,
  putLE64,
  sigmaM,
  wordMod,
  wordsToBS,
 )
import Testing.Probe (Want (..))

-- Shared helpers --------------------------------------------------------------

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

expecting :: (a -> Data) -> Maybe a -> Want
expecting f = maybe Fails (Returns . f)

u32Max, u64Max :: Integer
u32Max = 4_294_967_295
u64Max = 18_446_744_073_709_551_615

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

-- Plutarch probe adapters -----------------------------------------------------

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

-- BlobFrontier model ----------------------------------------------------------

data BlobPeak = BlobPeak
  { bpHeight :: Integer
  , bpRoot :: ByteString
  , bpByteLength :: Integer
  }
  deriving stock (Eq, Show)

data BlobFrontier = BlobFrontier
  { bfCount :: Integer
  , bfByteLength :: Integer
  , bfPeaks :: [BlobPeak]
  }
  deriving stock (Eq, Show)

blobPeakD :: BlobPeak -> Data
blobPeakD p = Constr 0 [I p.bpHeight, B p.bpRoot, I p.bpByteLength]

blobFrontierD :: BlobFrontier -> Data
blobFrontierD f = Constr 0 [I f.bfCount, I f.bfByteLength, List (blobPeakD <$> f.bfPeaks)]

blobFrontierDataM :: BlobFrontier -> Data
blobFrontierDataM f =
  List
    [ I 1
    , I f.bfCount
    , I f.bfByteLength
    , List [List [I p.bpHeight, B p.bpRoot, I p.bpByteLength] | p <- f.bfPeaks]
    ]

blobBranchHashM :: ByteString -> ByteString -> Integer -> ByteString
blobBranchHashM l r bl =
  blake256 ("MidgardCekBlobBranchV1\x83" <> cborBytes l <> cborBytes r <> cborUint bl)

emptyBlobFrontierM :: BlobFrontier
emptyBlobFrontierM = BlobFrontier 0 0 []

-- Returns Nothing on script failure (negative peak height reached during check).
blobFrontierWfM :: BlobFrontier -> Maybe Bool
blobFrontierWfM f
  | f.bfCount < 0 || f.bfCount > u32Max = Just False
  | f.bfByteLength < minLen || f.bfByteLength > maxLen = Just False
  | sum [p.bpByteLength | p <- f.bfPeaks] /= f.bfByteLength = Just False
  | otherwise = go f.bfCount (-1) f.bfPeaks True
  where
    maxLen = f.bfCount * 4095
    minLen = if f.bfCount == 0 then 0 else maxLen - 4095
    go remC _ [] _ = Just (remC == 0)
    go remC priorH (p : rest) isFirst
      | p.bpHeight < 0 = Nothing
      | p.bpHeight > 31 || p.bpHeight <= priorH || BS.length p.bpRoot /= 32 = Just False
      | otherwise =
          let leaves = 2 ^ p.bpHeight
              pMax = leaves * 4095
              pMin = if isFirst then pMax - 4095 else pMax
           in if p.bpByteLength < pMin
                || p.bpByteLength > pMax
                || remC `mod` (leaves * 2) < leaves
                then Just False
                else go (remC - leaves) p.bpHeight rest False

mergeBlobPeakM :: [BlobPeak] -> Integer -> ByteString -> Integer -> [BlobPeak]
mergeBlobPeakM [] h r bl = [BlobPeak h r bl]
mergeBlobPeakM (p : rest) h r bl
  | p.bpHeight == h =
      let combined = p.bpByteLength + bl
       in mergeBlobPeakM rest (h + 1) (blobBranchHashM p.bpRoot r combined) combined
  | otherwise = BlobPeak h r bl : p : rest

encodeBlobFrontierCheckedM :: BlobFrontier -> ByteString
encodeBlobFrontierCheckedM f =
  "\x84\x01"
    <> cborUint f.bfCount
    <> cborUint f.bfByteLength
    <> minimalHead 4 (toInteger (length f.bfPeaks))
    <> mconcat ["\x83" <> cborUint p.bpHeight <> cborBytes p.bpRoot <> cborUint p.bpByteLength | p <- f.bfPeaks]

finalizeBlobFrontierCheckedM :: BlobFrontier -> Maybe ByteString
finalizeBlobFrontierCheckedM f = case f.bfPeaks of
  [] -> Nothing
  p0 : rest -> Just (fst (foldl stepPeak (p0.bpRoot, p0.bpByteLength) rest))
  where
    stepPeak (aggR, aggBl) p =
      let combined = p.bpByteLength + aggBl
       in (blobBranchHashM p.bpRoot aggR combined, combined)

-- HashControl & SourceBlobControl models --------------------------------------

data HashControl = HashControl
  { hcVersion :: Integer
  , hcStage :: Integer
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
hashControlD c =
  Constr
    0
    [ I c.hcVersion
    , I c.hcStage
    , I c.hcCursor
    , I c.hcTotalLength
    , B c.hcChainingValue
    , B c.hcActiveBlock
    , I c.hcActiveBlockLength
    , B c.hcWorkingValue
    , I c.hcRound
    ]

hashControlDataM :: HashControl -> Data
hashControlDataM c =
  List
    [ I 1
    , I c.hcStage
    , I c.hcCursor
    , I c.hcTotalLength
    , B c.hcChainingValue
    , B c.hcActiveBlock
    , I c.hcActiveBlockLength
    , B c.hcWorkingValue
    , I c.hcRound
    ]

encodeHashControlCheckedM :: HashControl -> ByteString
encodeHashControlCheckedM c =
  "\x89"
    <> serialise (I 1)
    <> serialise (I c.hcStage)
    <> serialise (I c.hcCursor)
    <> serialise (I c.hcTotalLength)
    <> serialise (B c.hcChainingValue)
    <> serialise (B c.hcActiveBlock)
    <> serialise (I c.hcActiveBlockLength)
    <> serialise (B c.hcWorkingValue)
    <> serialise (I c.hcRound)

hashControlWfM :: HashControl -> Bool
hashControlWfM c =
  c.hcVersion == 1
    && c.hcStage >= 0
    && c.hcStage <= 3
    && c.hcCursor >= 0
    && c.hcTotalLength > 0
    && c.hcCursor <= c.hcTotalLength
    && BS.length c.hcChainingValue == 64
    && (c.hcCursor /= 0 || c.hcChainingValue == initChaining256)
    && case c.hcStage of
      0 -> c.hcCursor < c.hcTotalLength && c.hcCursor `mod` 128 == 0 && emptyActive
      3 -> c.hcCursor == c.hcTotalLength && emptyActive
      _ ->
        c.hcCursor < c.hcTotalLength
          && c.hcCursor `mod` 128 == 0
          && BS.length c.hcActiveBlock == 128
          && c.hcActiveBlockLength == expectedLen
          && (expectedLen == 128 || BS.drop (fromInteger expectedLen) c.hcActiveBlock == BS.replicate (fromInteger (128 - expectedLen)) 0)
          && BS.length c.hcWorkingValue == 128
          && if c.hcStage == 1 then c.hcRound >= 0 && c.hcRound < 12 else c.hcRound == 12
  where
    emptyActive = BS.null c.hcActiveBlock && c.hcActiveBlockLength == 0 && BS.null c.hcWorkingValue && c.hcRound == 0
    expectedLen = min 128 (c.hcTotalLength - c.hcCursor)

hashInitialM :: Integer -> HashControl
hashInitialM tot = HashControl 1 0 0 tot initChaining256 "" 0 "" 0

hashStepM :: HashControl -> Maybe ByteString -> Maybe HashControl
hashStepM c mb
  | not (hashControlWfM c) = Nothing
  | c.hcStage == 0 = case mb of
      Just blk | toInteger (BS.length blk) == expectedLen ->
        let padded = blk <> BS.replicate (fromInteger (128 - expectedLen)) 0
            compressed = c.hcCursor + expectedLen
            wv = initWorkingM c.hcChainingValue compressed (compressed == c.hcTotalLength)
         in Just (HashControl 1 1 c.hcCursor c.hcTotalLength c.hcChainingValue padded expectedLen wv 0)
      _ -> Nothing
  | c.hcStage == 1 = case mb of
      Nothing ->
        let wv' = applyRoundM c.hcWorkingValue c.hcActiveBlock c.hcRound
            r' = c.hcRound + 1
            st' = if r' == 12 then 2 else 1
         in Just (HashControl 1 st' c.hcCursor c.hcTotalLength c.hcChainingValue c.hcActiveBlock c.hcActiveBlockLength wv' r')
      Just _ -> Nothing
  | c.hcStage == 2 = case mb of
      Nothing ->
        let cv' = foldChainingM c.hcChainingValue c.hcWorkingValue
            cur' = c.hcCursor + c.hcActiveBlockLength
            st' = if cur' == c.hcTotalLength then 3 else 0
         in Just (HashControl 1 st' cur' c.hcTotalLength cv' "" 0 "" 0)
      Just _ -> Nothing
  | otherwise = Nothing
  where
    expectedLen = min 128 (c.hcTotalLength - c.hcCursor)

data SourceBlobControl = SourceBlobControl
  { sbVersion :: Integer
  , sbStage :: Integer
  , sbStart :: Integer
  , sbLength :: Integer
  , sbFrontier :: BlobFrontier
  , sbActiveHash :: Maybe HashControl
  }
  deriving stock (Eq, Show)

sourceBlobD :: SourceBlobControl -> Data
sourceBlobD c =
  Constr
    0
    [ I c.sbVersion
    , I c.sbStage
    , I c.sbStart
    , I c.sbLength
    , blobFrontierD c.sbFrontier
    , optionData (hashControlD <$> c.sbActiveHash)
    ]

sourceBlobDataM :: SourceBlobControl -> Data
sourceBlobDataM c =
  List
    [ I 1
    , I c.sbStage
    , I c.sbStart
    , I c.sbLength
    , blobFrontierDataM c.sbFrontier
    , optionData (hashControlDataM <$> c.sbActiveHash)
    ]

sbEncodeControlCheckedM :: SourceBlobControl -> ByteString
sbEncodeControlCheckedM c =
  "\x86\x01"
    <> serialise (I c.sbStage)
    <> serialise (I c.sbStart)
    <> serialise (I c.sbLength)
    <> encodeBlobFrontierCheckedM c.sbFrontier
    <> case c.sbActiveHash of
      Nothing -> "\xd8\x7a\x80"
      Just hc -> "\xd8\x79\x9f" <> encodeHashControlCheckedM hc <> "\xff"

expectedChunkCountM :: Integer -> Integer
expectedChunkCountM sl = if sl == 0 then 1 else (sl + 4094) `div` 4095

activeChunkLenM :: Integer -> Integer -> Integer
activeChunkLenM sl fBl = if sl == 0 then 0 else min 4095 (sl - fBl)

chunkPrefixRawM :: Integer -> ByteString
chunkPrefixRawM cl = "MidgardCekBlobChunkV1" <> minimalHead 2 cl

chunkPrefixM :: Integer -> Maybe ByteString
chunkPrefixM cl
  | cl < 0 || cl > 4095 = Nothing
  | otherwise = Just (chunkPrefixRawM cl)

sbControlWfM :: SourceBlobControl -> Maybe Bool
sbControlWfM c
  | c.sbVersion /= 1 || c.sbStage < 0 || c.sbStage > 1 || c.sbStart < 0 || c.sbLength < 0 = Just False
  | chunkCount > u32Max = Just False
  | otherwise = do
      fwf <- blobFrontierWfM c.sbFrontier
      if not fwf
        || c.sbFrontier.bfCount > chunkCount
        || c.sbFrontier.bfByteLength /= min c.sbLength (c.sbFrontier.bfCount * 4095)
        then Just False
        else case (c.sbStage, c.sbActiveHash) of
          (1, Nothing) -> Just (c.sbFrontier.bfCount == chunkCount)
          (0, Just hc) ->
            let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
             in if c.sbFrontier.bfCount >= chunkCount || cl < 0
                  then Just False
                  else case chunkPrefixM cl of
                    Nothing -> Nothing
                    Just pref -> Just (hashControlWfM hc && hc.hcTotalLength == toInteger (BS.length pref) + cl)
          _ -> Just False
  where
    chunkCount = expectedChunkCountM c.sbLength

sbInitialM :: Integer -> Integer -> SourceBlobControl
sbInitialM start sl =
  let firstChunk = min sl 4095
      prefLen = toInteger (BS.length (chunkPrefixRawM firstChunk))
   in SourceBlobControl 1 0 start sl emptyBlobFrontierM (Just (hashInitialM (prefLen + firstChunk)))

sbPrevalidatedSpanRawM :: SourceBlobControl -> Maybe (Integer, Integer)
sbPrevalidatedSpanRawM c
  | c.sbStage /= 0 = Nothing
  | otherwise = case c.sbActiveHash of
      Just hc | hc.hcStage == 0 ->
        let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
            prefLen = toInteger (BS.length (chunkPrefixRawM cl))
            blkLen = min 128 (hc.hcTotalLength - hc.hcCursor)
            prefStart = min hc.hcCursor prefLen
            prefEnd = min (hc.hcCursor + blkLen) prefLen
         in Just (c.sbStart + c.sbFrontier.bfByteLength + max 0 (hc.hcCursor - prefLen), blkLen - (prefEnd - prefStart))
      _ -> Nothing

sbStepRawM :: SourceBlobControl -> Maybe ByteString -> Maybe SourceBlobControl
sbStepRawM c srcOpt = case sbControlWfM c of
  Just True | c.sbStage == 0 -> case c.sbActiveHash of
    Just hc
      | hc.hcStage == 3 && srcOpt == Nothing ->
          let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
              nf = BlobFrontier (c.sbFrontier.bfCount + 1) (c.sbFrontier.bfByteLength + cl) (mergeBlobPeakM c.sbFrontier.bfPeaks 0 (BS.take 32 hc.hcChainingValue) cl)
              chunkCount = expectedChunkCountM c.sbLength
              isTerm = nf.bfCount == chunkCount
              nextHash =
                if isTerm
                  then Nothing
                  else let ncl = min 4095 (c.sbLength - nf.bfByteLength) in Just (hashInitialM (toInteger (BS.length (chunkPrefixRawM ncl)) + ncl))
           in Just (SourceBlobControl 1 (if isTerm then 1 else 0) c.sbStart c.sbLength nf nextHash)
      | hc.hcStage == 0 -> case srcOpt of
          Just sb ->
            let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
                pref = chunkPrefixRawM cl
                prefLen = toInteger (BS.length pref)
                blkLen = min 128 (hc.hcTotalLength - hc.hcCursor)
                prefStart = min hc.hcCursor prefLen
                prefEnd = min (hc.hcCursor + blkLen) prefLen
                prefTake = prefEnd - prefStart
             in if toInteger (BS.length sb) /= blkLen - prefTake
                  then Nothing
                  else (\hc' -> c {sbActiveHash = Just hc'}) <$> hashStepM hc (Just (sliceLen pref prefStart prefTake <> sb))
          Nothing -> Nothing
      | srcOpt == Nothing -> (\hc' -> c {sbActiveHash = Just hc'}) <$> hashStepM hc Nothing
      | otherwise -> Nothing
    Nothing -> Nothing
  _ -> Nothing

-- ValidationMerkle + DataSummary + DataFrame models ---------------------------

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

vmWellFormed :: Integer -> [(Integer, ByteString)] -> Bool
vmWellFormed cnt ps = cnt >= 0 && cnt <= u32Max && go cnt 0 ps
  where
    go 0 _ [] = True
    go 0 _ _ = False
    go r h xs
      | r `mod` 2 == 0 = go (r `div` 2) (h + 1) xs
      | otherwise = case xs of
          (ph, hash) : rest -> ph == h && BS.length hash == 32 && go (r `div` 2) (h + 1) rest
          [] -> False

appendVmLeafM :: Integer -> [(Integer, ByteString)] -> ByteString -> [(Integer, ByteString)]
appendVmLeafM = go 0
  where
    go h remC ps carry
      | remC `mod` 2 == 0 = (h, carry) : ps
      | otherwise = case ps of
          (_, ph) : rest -> go (h + 1) (remC `div` 2) rest (vmBranch ph carry)
          [] -> error "malformed peaks"

data DataSummary = DataSummary
  { dsRoot :: ByteString
  , dsCborLength :: Integer
  , dsMemory :: Integer
  }
  deriving stock (Eq, Show)

data DataSeqSummary = DataSeqSummary
  { dqRoot :: ByteString
  , dqLength :: Integer
  , dqPayload :: Integer
  , dqMemory :: Integer
  }
  deriving stock (Eq, Show)

summaryD :: DataSummary -> Data
summaryD s = Constr 0 [B s.dsRoot, I s.dsCborLength, I s.dsMemory]

seqSummaryD :: DataSeqSummary -> Data
seqSummaryD q = Constr 0 [B q.dqRoot, I q.dqLength, I q.dqPayload, I q.dqMemory]

emptyListSeqM, emptyPairSeqM :: DataSeqSummary
emptyListSeqM = DataSeqSummary (blake256 "MidgardCekDataListNodeV1\x80") 0 0 0
emptyPairSeqM = DataSeqSummary (blake256 "MidgardCekDataPairNodeV1\x80") 0 0 0

summaryWfM :: DataSummary -> Bool
summaryWfM s = BS.length s.dsRoot == 32 && s.dsCborLength > 0 && s.dsCborLength <= u64Max && s.dsMemory >= 4 && s.dsMemory <= u64Max

listCborLenM :: Integer -> Integer -> Integer
listCborLenM n payload = if n == 0 then 1 else 2 + payload

mapCborLenM :: Integer -> Integer -> Integer
mapCborLenM n payload = toInteger (BS.length (minimalHead 5 n)) + payload

prependListM :: DataSummary -> DataSeqSummary -> DataSeqSummary
prependListM h t =
  let n = t.dqLength + 1
      p = h.dsCborLength + t.dqPayload
      m = h.dsMemory + t.dqMemory
      r =
        blake256
          ( "MidgardCekDataListNodeV1\x87"
              <> cborBytes h.dsRoot
              <> cborUint h.dsCborLength
              <> cborUint h.dsMemory
              <> cborBytes t.dqRoot
              <> cborUint n
              <> cborUint p
              <> cborUint m
          )
   in DataSeqSummary r n p m

prependPairM :: DataSummary -> DataSummary -> DataSeqSummary -> DataSeqSummary
prependPairM k v t =
  let n = t.dqLength + 1
      p = k.dsCborLength + v.dsCborLength + t.dqPayload
      m = k.dsMemory + v.dsMemory + t.dqMemory
      r =
        blake256
          ( "MidgardCekDataPairNodeV1\x8a"
              <> cborBytes k.dsRoot
              <> cborUint k.dsCborLength
              <> cborUint k.dsMemory
              <> cborBytes v.dsRoot
              <> cborUint v.dsCborLength
              <> cborUint v.dsMemory
              <> cborBytes t.dqRoot
              <> cborUint n
              <> cborUint p
              <> cborUint m
          )
   in DataSeqSummary r n p m

smallConstrSummaryM :: Integer -> DataSeqSummary -> DataSummary
smallConstrSummaryM ctor q =
  let cl = (if ctor <= 6 then 2 else 3) + listCborLenM q.dqLength q.dqPayload
      m = 4 + q.dqMemory
      r = blake256 ("MidgardCekDataNodeV1\x86" <> cborUint 0 <> cborUint ctor <> cborUint q.dqLength <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
   in DataSummary r cl m

largeConstrSummaryM :: ByteString -> Integer -> Integer -> DataSeqSummary -> DataSummary
largeConstrSummaryM cRoot cLen cMem q =
  let cl = 3 + cLen + listCborLenM q.dqLength q.dqPayload
      m = 4 + q.dqMemory
      r = blake256 ("MidgardCekDataNodeV1\x88" <> cborUint 1 <> cborBytes cRoot <> cborUint cLen <> cborUint cMem <> cborUint q.dqLength <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
   in DataSummary r cl m

listSummaryM :: DataSeqSummary -> DataSummary
listSummaryM q =
  let cl = listCborLenM q.dqLength q.dqPayload
      m = 4 + q.dqMemory
      r = blake256 ("MidgardCekDataNodeV1\x85" <> cborUint 3 <> cborUint q.dqLength <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
   in DataSummary r cl m

mapSummaryM :: DataSeqSummary -> DataSummary
mapSummaryM q =
  let cl = mapCborLenM q.dqLength q.dqPayload
      m = 4 + q.dqMemory
      r = blake256 ("MidgardCekDataNodeV1\x85" <> cborUint 2 <> cborUint q.dqLength <> cborBytes q.dqRoot <> cborUint cl <> cborUint m)
   in DataSummary r cl m

data DataFrame = DataFrame
  { dfKind :: Integer
  , dfConstructor :: Integer
  , dfCtorRoot :: ByteString
  , dfCtorLen :: Integer
  , dfCtorMem :: Integer
  , dfTail :: ByteString
  , dfExpectedChildren :: Integer
  , dfChildCount :: Integer
  , dfChildPeaks :: [(Integer, ByteString)]
  , dfFoldCursor :: Integer
  , dfSequence :: DataSeqSummary
  }
  deriving stock (Eq, Show)

frameD :: DataFrame -> Data
frameD f =
  Constr
    0
    [ I f.dfKind
    , I f.dfConstructor
    , B f.dfCtorRoot
    , I f.dfCtorLen
    , I f.dfCtorMem
    , B f.dfTail
    , I f.dfExpectedChildren
    , I f.dfChildCount
    , List [Constr 0 [I h, B r] | (h, r) <- f.dfChildPeaks]
    , I f.dfFoldCursor
    , seqSummaryD f.dfSequence
    ]

encodeFrameUncheckedM :: DataFrame -> ByteString
encodeFrameUncheckedM f =
  "\x8b"
    <> cborUint f.dfKind
    <> cborUint f.dfConstructor
    <> cborBytes f.dfCtorRoot
    <> cborUint f.dfCtorLen
    <> cborUint f.dfCtorMem
    <> cborBytes f.dfTail
    <> cborUint f.dfExpectedChildren
    <> cborUint f.dfChildCount
    <> minimalHead 4 (toInteger (length f.dfChildPeaks))
    <> mconcat ["\x82" <> cborUint h <> cborBytes r | (h, r) <- f.dfChildPeaks]
    <> cborUint f.dfFoldCursor
    <> "\x84"
    <> cborBytes f.dfSequence.dqRoot
    <> cborUint f.dfSequence.dqLength
    <> cborUint f.dfSequence.dqPayload
    <> cborUint f.dfSequence.dqMemory

hashFrameUncheckedM :: DataFrame -> ByteString
hashFrameUncheckedM f = blake256 ("MidgardCekDataFrameV1" <> encodeFrameUncheckedM f)

childLeafHashUncheckedM :: Integer -> DataSummary -> ByteString
childLeafHashUncheckedM idx child =
  blake256
    ( "MidgardCekDataFrameChildV1\x84"
        <> cborUint idx
        <> cborBytes child.dsRoot
        <> cborUint child.dsCborLength
        <> cborUint child.dsMemory
    )
