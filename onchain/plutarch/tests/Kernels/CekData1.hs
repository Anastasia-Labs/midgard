{- | Differential probes for K115 (@cek-data@ slice 1 of 3):

* 'Midgard.Lib.CekData.BlobFrontier' against @midgard/cek_blob_frontier_v1@ (8 probes)
* 'Midgard.Lib.CekData.SourceBlob' against @midgard/cek_source_blob_v1@ (9 probes)
* 'Midgard.Lib.CekData.Frame' against @midgard/cek_data_frame_v1@ (12 probes)

Expected values come from independent Haskell models pinned against every
cross-language golden in @cek-blob-frontier-v1.test.ak@,
@cek-source-blob-v1.test.ak@, and @cek-data-frame-v1.test.ak@ plus the Plutus
@blake2b_256@ and @serialiseData@ builtins.
-}
module Kernels.CekData1 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromJust)
import Kernels.Cbor.Batch (probes)
import Kernels.Cbor.Model (decode)
import Kernels.CekDataModel
import Midgard.Lib.CekData.BlobFrontier qualified as BF
import Midgard.Lib.CekData.Frame qualified as DF
import Midgard.Lib.CekData.SourceBlob qualified as SB
import Midgard.Lib.Data (pat)
import Midgard.Lib.ScriptDecode.Exec (pB)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (Data (B, Constr, I, List))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Testing.Differential (Ledger)
import Testing.Probe (ProbeCase (..), Want (..))

-- Local helpers -------------------------------------------------------------------

unwrap2 :: Maybe (Maybe a) -> a
unwrap2 (Just (Just x)) = x
unwrap2 _ = error "expected Just (Just _)"

-- =================================================================================
-- 1. Independent model: cek_blob_frontier_v1
-- =================================================================================

blobChunkHashM :: ByteString -> Maybe ByteString
blobChunkHashM bs
  | BS.length bs > 4095 = Nothing
  | otherwise = Just (blake256 ("MidgardCekBlobChunkV1" <> cborBytes bs))

appendChunkRootM :: BlobFrontier -> ByteString -> Integer -> Maybe (Maybe BlobFrontier)
appendChunkRootM f r cl = do
  wf <- blobFrontierWfM f
  if not wf
    || f.bfCount >= u32Max
    || BS.length r /= 32
    || cl < 0
    || cl > 4095
    || f.bfByteLength /= f.bfCount * 4095
    then Just Nothing
    else Just (Just (BlobFrontier (f.bfCount + 1) (f.bfByteLength + cl) (mergeBlobPeakM f.bfPeaks 0 r cl)))

appendChunkM :: BlobFrontier -> ByteString -> Maybe (Maybe BlobFrontier)
appendChunkM f bs = do
  r <- blobChunkHashM bs
  appendChunkRootM f r (toInteger (BS.length bs))

finalizeBlobFrontierM :: BlobFrontier -> Maybe (Maybe ByteString)
finalizeBlobFrontierM f = do
  wf <- blobFrontierWfM f
  if not wf
    then Just Nothing
    else Just (finalizeBlobFrontierCheckedM f)

encodeBlobFrontierM :: BlobFrontier -> Maybe ByteString
encodeBlobFrontierM f = case blobFrontierWfM f of
  Just True -> Just (encodeBlobFrontierCheckedM f)
  _ -> Nothing

rootFromChunksM :: [ByteString] -> Maybe (Maybe ByteString)
rootFromChunksM [] = Just Nothing
rootFromChunksM cs = go emptyBlobFrontierM cs
  where
    go f [] = finalizeBlobFrontierM f
    go f (c : rest) = do
      r <- blobChunkHashM c
      mf <- appendChunkRootM f r (toInteger (BS.length c))
      case mf of
        Nothing -> Just Nothing
        Just f' -> go f' rest

golden3LeafFrontier :: BlobFrontier
golden3LeafFrontier =
  let c1 = BS.replicate 4095 0x6a
      c3 = "\x6a"
      f1 = unwrap2 (appendChunkM emptyBlobFrontierM c1)
      f2 = unwrap2 (appendChunkM f1 c1)
      f3 = unwrap2 (appendChunkM f2 c3)
   in f3

golden3LeafFrontierCbor :: ByteString
golden3LeafFrontierCbor =
  hx "840103191fff8283005820344b2b0f0e31517cd429e9ed6bc07028defbc437648e4988fbd3f20c64f87d7b01830158203160ec563e32826cc3fc245286437e12ab09796f078e4780a8596b2a09995d8b191ffe"

-- =================================================================================
-- 2. Independent model: cek_source_blob_v1
-- =================================================================================

sbInitialControlM :: Integer -> Integer -> Maybe SourceBlobControl
sbInitialControlM start sl
  | start < 0 || sl < 0 || expectedChunkCountM sl > u32Max = Nothing
  | otherwise = Just (sbInitialM start sl)

sbEncodeControlM :: SourceBlobControl -> Maybe ByteString
sbEncodeControlM c = case sbControlWfM c of
  Just True -> Just (sbEncodeControlCheckedM c)
  _ -> Nothing

sbControlFromDataM :: Data -> Maybe SourceBlobControl
sbControlFromDataM (List [I v, I st, I start, I sl, fD, ahD]) = do
  fr <- frontierFromDataM fD
  ah <- case ahD of
    Constr 1 [] -> Just Nothing
    Constr 0 [hD] -> Just <$> hashFromDataM hD
    _ -> Nothing
  let c = SourceBlobControl v st start sl fr ah
  case sbControlWfM c of
    Just True -> Just c
    _ -> Nothing
  where
    peakFromData (List [I h, B r, I bl]) = Just (BlobPeak h r bl)
    peakFromData _ = Nothing
    frontierFromDataM (List [I fv, I fc, I fbl, List ps]) | fv == 1 = do
      peaks <- mapM peakFromData ps
      let f = BlobFrontier fc fbl peaks
      case blobFrontierWfM f of
        Just True -> Just f
        _ -> Nothing
    frontierFromDataM _ = Nothing
    hashFromDataM (List [I hv, I hst, I hcu, I htot, B cv, B ab, I abl, B wv, I rnd]) =
      let h = HashControl hv hst hcu htot cv ab abl wv rnd
       in if hashControlWfM h then Just h else Nothing
    hashFromDataM _ = Nothing
sbControlFromDataM _ = Nothing

sbDecodeControlM :: ByteString -> Maybe SourceBlobControl
sbDecodeControlM bs = do
  d <- decode (Just 64) bs
  c <- sbControlFromDataM d
  if sbEncodeControlCheckedM c == bs then Just c else Nothing

sbPrevalidatedSpanM :: SourceBlobControl -> Maybe (Maybe (Integer, Integer))
sbPrevalidatedSpanM c
  | c.sbStage /= 0 = Just Nothing
  | otherwise = case c.sbActiveHash of
      Nothing -> Just Nothing
      Just hc
        | hc.hcStage /= 0 -> Just Nothing
        | otherwise -> do
            let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
            pref <- chunkPrefixM cl
            let prefLen = toInteger (BS.length pref)
                blkLen = min 128 (hc.hcTotalLength - hc.hcCursor)
                prefStart = min hc.hcCursor prefLen
                prefEnd = min (hc.hcCursor + blkLen) prefLen
                srcStart = c.sbStart + c.sbFrontier.bfByteLength + max 0 (hc.hcCursor - prefLen)
                srcLen = blkLen - (prefEnd - prefStart)
            Just (Just (srcStart, srcLen))

sbStepM :: SourceBlobControl -> Maybe ByteString -> Maybe (Maybe SourceBlobControl)
sbStepM c srcOpt = do
  wf <- sbControlWfM c
  if not wf || c.sbStage /= 0
    then Just Nothing
    else case c.sbActiveHash of
      Nothing -> Just Nothing
      Just hc
        | hc.hcStage == 3 -> case srcOpt of
            Nothing ->
              let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
                  chunkRoot = BS.take 32 hc.hcChainingValue
               in case appendChunkRootM c.sbFrontier chunkRoot cl of
                    Just (Just nf) ->
                      let isTerm = nf.bfCount == expectedChunkCountM c.sbLength
                          nextStage = if isTerm then 1 else 0
                          nextHash =
                            if isTerm
                              then Nothing
                              else
                                let nextCl = min 4095 (c.sbLength - nf.bfByteLength)
                                    prefLen = toInteger (BS.length (fromJust (chunkPrefixM nextCl)))
                                 in Just (hashInitialM (prefLen + nextCl))
                       in Just (Just (SourceBlobControl 1 nextStage c.sbStart c.sbLength nf nextHash))
                    _ -> Just Nothing
            Just _ -> Just Nothing
        | hc.hcStage == 0 -> case srcOpt of
            Just srcBytes ->
              let cl = activeChunkLenM c.sbLength c.sbFrontier.bfByteLength
                  pref = fromJust (chunkPrefixM cl)
                  prefLen = toInteger (BS.length pref)
                  blkLen = min 128 (hc.hcTotalLength - hc.hcCursor)
                  prefStart = min hc.hcCursor prefLen
                  prefEnd = min (hc.hcCursor + blkLen) prefLen
                  prefTake = prefEnd - prefStart
               in if toInteger (BS.length srcBytes) /= blkLen - prefTake
                    then Just Nothing
                    else
                      let msgBlk = BS.take (fromInteger prefTake) (BS.drop (fromInteger prefStart) pref) <> srcBytes
                       in case hashStepM hc (Just msgBlk) of
                            Nothing -> Just Nothing
                            Just hc' -> Just (Just c {sbActiveHash = Just hc'})
            Nothing -> Just Nothing
        | otherwise -> case srcOpt of
            Nothing -> case hashStepM hc Nothing of
              Nothing -> Just Nothing
              Just hc' -> Just (Just c {sbActiveHash = Just hc'})
            Just _ -> Just Nothing

sbFinalizeM :: SourceBlobControl -> Maybe (Maybe ByteString)
sbFinalizeM c = do
  wf <- sbControlWfM c
  if not wf || c.sbStage /= 1
    then Just Nothing
    else finalizeBlobFrontierM c.sbFrontier

sbTraceAll :: Integer -> ByteString -> [(SourceBlobControl, Maybe ByteString, SourceBlobControl)]
sbTraceAll start src = go (fromJust (sbInitialControlM start (toInteger (BS.length src))))
  where
    go ctrl
      | ctrl.sbStage == 1 = []
      | otherwise =
          let arg = case fromJust (sbPrevalidatedSpanM ctrl) of
                Nothing -> Nothing
                Just (absStart, len) ->
                  Just (BS.take (fromInteger len) (BS.drop (fromInteger (absStart - start)) src))
              next = fromJust (fromJust (sbStepM ctrl arg))
           in (ctrl, arg, next) : go next

goldenTerminalSbCbor :: ByteString
goldenTerminalSbCbor =
  hx "860101111910008401021910008183015820eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d191000d87a80"

goldenTerminalSbControl :: SourceBlobControl
goldenTerminalSbControl =
  SourceBlobControl
    1
    1
    17
    4096
    (BlobFrontier 2 4096 [BlobPeak 1 (hx "eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d") 4096])
    Nothing

-- =================================================================================
-- 3. Independent model: ValidationMerkle + cek_data_v1 + cek_data_frame_v1
-- =================================================================================

-- Returns Nothing on script failure (sibling of wrong length when count matches peak height).
vmVerifyMembership :: Integer -> [(Integer, ByteString)] -> Integer -> ByteString -> [ByteString] -> Maybe Bool
vmVerifyMembership cnt ps idx leaf sibs
  | not (vmWellFormed cnt ps) || idx < 0 || idx >= cnt || BS.length leaf /= 32 = Just False
  | otherwise = findPeak cnt 0 ps idx
  where
    findPeak _ _ [] _ = Just False
    findPeak remC h ((ph, peakHash) : rest) curIdx
      | remC `mod` 2 == 0 = findPeak (remC `div` 2) (h + 1) ((ph, peakHash) : rest) (curIdx `div` 2)
      | curIdx == remC - 1 =
          if toInteger (length sibs) /= h
            then Just False
            else foldPath leaf idx sibs >>= \folded -> Just (folded == peakHash)
      | otherwise = findPeak (remC `div` 2) (h + 1) rest (curIdx `div` 2)
    foldPath acc _ [] = Just acc
    foldPath acc cur (s : rest)
      | BS.length s /= 32 = Nothing
      | otherwise =
          let next = if cur `mod` 2 == 0 then vmBranch acc s else vmBranch s acc
           in foldPath next (cur `div` 2) rest

isOptHashM :: ByteString -> Bool
isOptHashM bs = BS.null bs || BS.length bs == 32

frameWfM :: DataFrame -> Bool
frameWfM f =
  f.dfKind >= 0
    && f.dfKind <= 3
    && ctorOk
    && isOptHashM f.dfTail
    && (if f.dfKind == 3 then f.dfExpectedChildren >= 0 && f.dfExpectedChildren <= u32Max && f.dfExpectedChildren `mod` 2 == 0 && f.dfChildCount <= f.dfExpectedChildren else f.dfExpectedChildren == 0)
    && f.dfChildCount >= 0
    && f.dfChildCount <= u32Max
    && vmWellFormed f.dfChildCount f.dfChildPeaks
    && f.dfFoldCursor >= 0
    && f.dfFoldCursor <= u32Max
    && f.dfFoldCursor <= completeCur
    && BS.length f.dfSequence.dqRoot == 32
    && f.dfSequence.dqLength >= 0
    && f.dfSequence.dqLength <= u32Max
    && f.dfSequence.dqLength == f.dfFoldCursor
    && f.dfSequence.dqPayload >= 0
    && f.dfSequence.dqPayload <= u64Max
    && f.dfSequence.dqMemory >= 0
    && f.dfSequence.dqMemory <= u64Max
    && (if f.dfFoldCursor == 0 then f.dfSequence == emptySeq else f.dfChildCount == seqChildren)
  where
    emptySeq = if f.dfKind == 3 then emptyPairSeqM else emptyListSeqM
    seqChildren = if f.dfKind == 3 then f.dfExpectedChildren else f.dfChildCount
    completeCur = if f.dfKind == 3 then f.dfExpectedChildren `div` 2 else f.dfChildCount
    ctorOk
      | f.dfKind == 0 = f.dfConstructor >= 0 && f.dfConstructor <= 127 && BS.null f.dfCtorRoot && f.dfCtorLen == 0 && f.dfCtorMem == 0
      | f.dfKind == 1 = f.dfConstructor == 0 && BS.length f.dfCtorRoot == 32 && f.dfCtorLen > 0 && f.dfCtorLen <= u32Max && f.dfCtorMem >= 5 && f.dfCtorMem <= u64Max
      | otherwise = f.dfConstructor == 0 && BS.null f.dfCtorRoot && f.dfCtorLen == 0 && f.dfCtorMem == 0

encodeFrameM :: DataFrame -> Maybe ByteString
encodeFrameM f
  | not (frameWfM f) = Nothing
  | otherwise = Just (encodeFrameUncheckedM f)

hashFrameM :: DataFrame -> Maybe ByteString
hashFrameM f = (\enc -> blake256 ("MidgardCekDataFrameV1" <> enc)) <$> encodeFrameM f

childLeafHashM :: Integer -> DataSummary -> Maybe ByteString
childLeafHashM idx child
  | idx < 0 || idx > u32Max || not (summaryWfM child) = Nothing
  | otherwise = Just (childLeafHashUncheckedM idx child)

initSmallM :: Integer -> ByteString -> Maybe DataFrame
initSmallM c tl = let f = DataFrame 0 c "" 0 0 tl 0 0 [] 0 emptyListSeqM in if frameWfM f then Just f else Nothing

initLargeM :: ByteString -> Integer -> Integer -> ByteString -> Maybe DataFrame
initLargeM r l m tl = let f = DataFrame 1 0 r l m tl 0 0 [] 0 emptyListSeqM in if frameWfM f then Just f else Nothing

initListM :: ByteString -> Maybe DataFrame
initListM tl = let f = DataFrame 2 0 "" 0 0 tl 0 0 [] 0 emptyListSeqM in if frameWfM f then Just f else Nothing

initMapM :: ByteString -> Integer -> Maybe DataFrame
initMapM tl expCh = let f = DataFrame 3 0 "" 0 0 tl expCh 0 [] 0 emptyPairSeqM in if frameWfM f then Just f else Nothing

appendChildM :: DataFrame -> DataSummary -> Maybe DataFrame
appendChildM f child
  | not (frameWfM f && summaryWfM child && f.dfFoldCursor == 0 && f.dfChildCount < maxC) = Nothing
  | otherwise =
      let leaf = fromJust (childLeafHashM f.dfChildCount child)
          peaks' = appendVmLeafM f.dfChildCount f.dfChildPeaks leaf
       in Just f {dfChildCount = f.dfChildCount + 1, dfChildPeaks = peaks'}
  where
    maxC = if f.dfKind == 3 then f.dfExpectedChildren else u32Max

-- Returns Nothing on script failure (bad child summary or bad sibling length reached after pre-guards).
foldListChildM :: DataFrame -> Integer -> DataSummary -> [ByteString] -> Maybe (Maybe DataFrame)
foldListChildM f idx child sibs
  | not (frameWfM f && f.dfKind /= 3 && f.dfFoldCursor < f.dfChildCount && idx == f.dfChildCount - f.dfFoldCursor - 1) = Just Nothing
  | otherwise = do
      leaf <- childLeafHashM idx child
      ok <- vmVerifyMembership f.dfChildCount f.dfChildPeaks idx leaf sibs
      if ok
        then Just (Just f {dfFoldCursor = f.dfFoldCursor + 1, dfSequence = prependListM child f.dfSequence})
        else Just Nothing

foldMapPairM :: DataFrame -> Integer -> DataSummary -> DataSummary -> [ByteString] -> [ByteString] -> Maybe (Maybe DataFrame)
foldMapPairM f pairIdx k v kSibs vSibs
  | not (frameWfM f && f.dfKind == 3 && f.dfChildCount == f.dfExpectedChildren && f.dfFoldCursor < pairCount && pairIdx == pairCount - f.dfFoldCursor - 1) = Just Nothing
  | otherwise = do
      kLeaf <- childLeafHashM keyIdx k
      kOk <- vmVerifyMembership f.dfChildCount f.dfChildPeaks keyIdx kLeaf kSibs
      if not kOk
        then Just Nothing
        else do
          vLeaf <- childLeafHashM (keyIdx + 1) v
          vOk <- vmVerifyMembership f.dfChildCount f.dfChildPeaks (keyIdx + 1) vLeaf vSibs
          if vOk
            then Just (Just f {dfFoldCursor = f.dfFoldCursor + 1, dfSequence = prependPairM k v f.dfSequence})
            else Just Nothing
  where
    pairCount = f.dfExpectedChildren `div` 2
    keyIdx = pairIdx * 2

finalizedSummaryM :: DataFrame -> Maybe DataSummary
finalizedSummaryM f
  | not (frameWfM f) = Nothing
  | f.dfKind == 3 && (f.dfChildCount /= f.dfExpectedChildren || f.dfFoldCursor /= f.dfExpectedChildren `div` 2) = Nothing
  | f.dfKind /= 3 && f.dfFoldCursor /= f.dfChildCount = Nothing
  | otherwise = Just $ case f.dfKind of
      0 -> smallConstrSummaryM f.dfConstructor f.dfSequence
      1 -> largeConstrSummaryM f.dfCtorRoot f.dfCtorLen f.dfCtorMem f.dfSequence
      2 -> listSummaryM f.dfSequence
      _ -> mapSummaryM f.dfSequence

goldenLargeFrame :: DataFrame
goldenLargeFrame = fromJust (initLargeM (BS.replicate 32 199) 16_384 16_388 (BS.replicate 32 66))

goldenLargeFrameEncoding :: ByteString
goldenLargeFrameEncoding =
  hx "8b01005820"
    <> BS.replicate 32 199
    <> hx "1940001940045820"
    <> BS.replicate 32 66
    <> hx "000080008458208c446a903f125939fd6e036b313c52340c9ac0539e6730f08e95eaec9052fa56000000"

goldenLargeFrameHash :: ByteString
goldenLargeFrameHash = hx "4933e73934afebd5eb26cbaf32513b4e660ba5f1f2d4a42dba9cbd5aa75d6711"

-- =================================================================================
-- Shared fixtures
-- =================================================================================

r32A, r32B, r32C, r31, r33 :: ByteString
r32A = BS.replicate 32 0xaa
r32B = BS.replicate 32 0xbb
r32C = BS.replicate 32 0xcc
r31 = BS.replicate 31 0xaa
r33 = BS.replicate 33 0xaa

fullChunk :: ByteString
fullChunk = BS.replicate 4095 0x6a

sum0, sum1, sum2, sum3 :: DataSummary
sum0 = DataSummary (BS.replicate 32 16) 1 5
sum1 = DataSummary (BS.replicate 32 17) 2 6
sum2 = DataSummary (BS.replicate 32 32) 3 7
sum3 = DataSummary (BS.replicate 32 33) 4 8

-- Build a well-formed frame with appended children plus their leaves for membership proofs.
buildFrameWith :: DataFrame -> [DataSummary] -> (DataFrame, [ByteString])
buildFrameWith f0 cs =
  let fFinal = foldl (\f c -> fromJust (appendChildM f c)) f0 cs
      leaves = [fromJust (childLeafHashM i c) | (i, c) <- zip [0 ..] cs]
   in (fFinal, leaves)

-- =================================================================================
-- Test tree
-- =================================================================================

tests :: Ledger -> TestTree
tests _ =
  testGroup
    "k-cekdata1 (K115: blob_frontier, source_blob, data_frame)"
    [ modelSanityTests
    , blobFrontierProbes
    , sourceBlobProbes
    , dataFrameProbes
    ]
  where
    modelSanityTests =
      testGroup
        "independent models against Aiken goldens"
        [ testCase "cek_blob_frontier_v1 3-leaf CBOR and root golden" $ do
            encodeBlobFrontierM golden3LeafFrontier @?= Just golden3LeafFrontierCbor
            let c1 = fullChunk
                c3 = "\x6a"
                h1 = fromJust (blobChunkHashM c1)
                h3 = fromJust (blobChunkHashM c3)
                left = blobBranchHashM h1 h1 8190
                expected = blobBranchHashM left h3 8191
            rootFromChunksM [c1, c1, c3] @?= Just (Just expected)
            finalizeBlobFrontierM golden3LeafFrontier @?= Just (Just expected)
        , testCase "cek_source_blob_v1 64B trace and 4096B terminal CBOR golden" $ do
            let src64 = BS.replicate 64 0x6a
                (_, _, term64) = last (sbTraceAll 73 src64)
            sbFinalizeM term64 @?= Just (blobChunkHashM src64)
            sbDecodeControlM goldenTerminalSbCbor @?= Just goldenTerminalSbControl
            sbEncodeControlM goldenTerminalSbControl @?= Just goldenTerminalSbCbor
            sbFinalizeM goldenTerminalSbControl @?= Just (Just (hx "eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d"))
        , testCase "cek_data_frame_v1 large constr encoding and hash golden" $ do
            encodeFrameM goldenLargeFrame @?= Just goldenLargeFrameEncoding
            hashFrameM goldenLargeFrame @?= Just goldenLargeFrameHash
        ]

    -- ---------------------------------------------------------------------------
    -- 1. cek_blob_frontier_v1 (8 probes)
    -- ---------------------------------------------------------------------------

    blobFrontierProbes =
      let fEmpty = emptyBlobFrontierM
          f1Full = unwrap2 (appendChunkM fEmpty fullChunk)
          f1Part = unwrap2 (appendChunkM fEmpty "\x6a")
          f1Zero = unwrap2 (appendChunkM fEmpty "")
          f2Full = unwrap2 (appendChunkM f1Full fullChunk)
          f3 = golden3LeafFrontier
          fMax =
            BlobFrontier
              u32Max
              (u32Max * 4095)
              [BlobPeak h r32A ((2 ^ h) * 4095) | h <- [0 .. 31]]
          fMaxPartial =
            BlobFrontier
              u32Max
              (u32Max * 4095 - 4095)
              (BlobPeak 0 r32A 0 : [BlobPeak h r32A ((2 ^ h) * 4095) | h <- [1 .. 31]])
          -- Every well-formedness rule broken alone
          badFrontiers :: [(String, BlobFrontier)]
          badFrontiers =
            [ ("negative count", BlobFrontier (-1) 0 [])
            , ("count 2^32", BlobFrontier (u32Max + 1) ((u32Max + 1) * 4095) [])
            , ("empty count with nonzero byte length", BlobFrontier 0 1 [])
            , ("empty count with negative byte length", BlobFrontier 0 (-1) [])
            , ("empty count with peak of length 0", BlobFrontier 0 0 [BlobPeak 0 r32A 0])
            , ("count 1 byte length below min (-1)", BlobFrontier 1 (-1) [BlobPeak 0 r32A (-1)])
            , ("count 1 byte length above max (4096)", BlobFrontier 1 4096 [BlobPeak 0 r32A 4096])
            , ("count 2 byte length below min (4094)", BlobFrontier 2 4094 [BlobPeak 1 r32A 4094])
            , ("count 2 byte length above max (8191)", BlobFrontier 2 8191 [BlobPeak 1 r32A 8191])
            , ("peak length sum mismatch", BlobFrontier 1 10 [BlobPeak 0 r32A 9])
            , ("missing peak for count 1", BlobFrontier 1 0 [])
            , ("extra peak for count 1", BlobFrontier 1 4095 [BlobPeak 0 r32A 4095, BlobPeak 1 r32B 0])
            , ("height 32 (> 31)", BlobFrontier 1 10 [BlobPeak 32 r32A 10])
            , ("non-increasing peak heights (equal)", BlobFrontier 2 8190 [BlobPeak 0 r32A 4095, BlobPeak 0 r32B 4095])
            , ("non-increasing peak heights (descending)", BlobFrontier 3 8191 [BlobPeak 1 r32B 8190, BlobPeak 0 r32A 1])
            , ("peak root 31 bytes", BlobFrontier 1 10 [BlobPeak 0 r31 10])
            , ("peak root 33 bytes", BlobFrontier 1 10 [BlobPeak 0 r33 10])
            , ("non-first peak not full", BlobFrontier 3 8190 [BlobPeak 0 r32A 1, BlobPeak 1 r32B 8189])
            , ("first peak negative byte length", BlobFrontier 3 8189 [BlobPeak 0 r32A (-1), BlobPeak 1 r32B 8190])
            , ("peak height not matching set bit of count", BlobFrontier 1 10 [BlobPeak 1 r32A 10])
            , ("sum mismatch masks negative height (False not Fail)", BlobFrontier 1 10 [BlobPeak (-1) r32A 5])
            ]
          failingFrontiers :: [(String, BlobFrontier)]
          failingFrontiers =
            [ ("negative height (-1) fails via power_of_two", BlobFrontier 1 10 [BlobPeak (-1) r32A 10])
            , ("negative height (-5) in second peak fails", BlobFrontier 3 8191 [BlobPeak 0 r32A 1, BlobPeak (-5) r32B 8190])
            ]
       in testGroup
            "cek_blob_frontier_v1"
            [ probes
                "cek_blob_frontier_v1.frontier_is_well_formed.mint"
                (plam $ \a -> boolD (BF.pfrontierIsWellFormed # pat 0 a))
                [ ( "valid frontiers"
                  , [ ProbeCase "cost: 3-leaf frontier" [blobFrontierD f3] (Returns (boolData True))
                    , ProbeCase "cost: 32-peak max frontier" [blobFrontierD fMax] (Returns (boolData True))
                    , ProbeCase "empty frontier" [blobFrontierD fEmpty] (Returns (boolData True))
                    , ProbeCase "single full leaf" [blobFrontierD f1Full] (Returns (boolData True))
                    , ProbeCase "single partial leaf (1B)" [blobFrontierD f1Part] (Returns (boolData True))
                    , ProbeCase "single empty leaf (0B)" [blobFrontierD f1Zero] (Returns (boolData True))
                    , ProbeCase "two full leaves merged" [blobFrontierD f2Full] (Returns (boolData True))
                    , ProbeCase "32-peak max frontier with 0B final leaf" [blobFrontierD fMaxPartial] (Returns (boolData True))
                    ]
                  )
                , ( "rejected frontiers (False)"
                  , [ProbeCase l [blobFrontierD f] (Returns (boolData False)) | (l, f) <- badFrontiers]
                  )
                , ( "failing frontiers (negative peak height)"
                  , [ProbeCase l [blobFrontierD f] Fails | (l, f) <- failingFrontiers]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.empty_frontier.mint"
                (plam $ \_ -> BF.pemptyFrontier)
                [ ( "constant"
                  , [ProbeCase "cost: empty_frontier_v1" [] (Returns (blobFrontierD fEmpty))]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.append_chunk_root.mint"
                (plam $ \a -> maybeD id (BF.pappendChunkRoot # pat 0 a # strArg 1 a # intArg 2 a))
                [ ( "valid appends & merges"
                  , [ ProbeCase "cost: append 1st full chunk root" [blobFrontierD fEmpty, B r32A, I 4095] (expecting (optionData . fmap blobFrontierD) (appendChunkRootM fEmpty r32A 4095))
                    , ProbeCase "cost: merge 2nd leaf into height-1 peak" [blobFrontierD f1Full, B r32B, I 4095] (expecting (optionData . fmap blobFrontierD) (appendChunkRootM f1Full r32B 4095))
                    , ProbeCase "cost: append partial 3rd leaf" [blobFrontierD f2Full, B r32C, I 1] (expecting (optionData . fmap blobFrontierD) (appendChunkRootM f2Full r32C 1))
                    , ProbeCase "append 0-byte chunk root to empty" [blobFrontierD fEmpty, B r32A, I 0] (expecting (optionData . fmap blobFrontierD) (appendChunkRootM fEmpty r32A 0))
                    ]
                  )
                , ( "rejected appends (None) & failing negative height"
                  , [ ProbeCase "after partial leaf (1B)" [blobFrontierD f1Part, B r32B, I 1] (Returns (optionData Nothing))
                    , ProbeCase "after 0-byte leaf" [blobFrontierD f1Zero, B r32B, I 0] (Returns (optionData Nothing))
                    , ProbeCase "at maximum leaf count" [blobFrontierD fMax, B r32B, I 1] (Returns (optionData Nothing))
                    , ProbeCase "root 31 bytes" [blobFrontierD fEmpty, B r31, I 4095] (Returns (optionData Nothing))
                    , ProbeCase "root 33 bytes" [blobFrontierD fEmpty, B r33, I 4095] (Returns (optionData Nothing))
                    , ProbeCase "chunk length -1" [blobFrontierD fEmpty, B r32A, I (-1)] (Returns (optionData Nothing))
                    , ProbeCase "chunk length 4096" [blobFrontierD fEmpty, B r32A, I 4096] (Returns (optionData Nothing))
                    , ProbeCase "malformed frontier" [blobFrontierD (BlobFrontier 1 10 []), B r32A, I 10] (Returns (optionData Nothing))
                    , ProbeCase "negative peak height fails" [blobFrontierD (BlobFrontier 1 10 [BlobPeak (-1) r32A 10]), B r32B, I 10] Fails
                    ]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.append_chunk.mint"
                (plam $ \a -> maybeD id (BF.pappendChunk # pat 0 a # strArg 1 a))
                [ ( "valid & rejected appends"
                  , [ ProbeCase "cost: append 4095B chunk to empty" [blobFrontierD fEmpty, B fullChunk] (expecting (optionData . fmap blobFrontierD) (appendChunkM fEmpty fullChunk))
                    , ProbeCase "cost: merge 2nd 4095B chunk" [blobFrontierD f1Full, B fullChunk] (expecting (optionData . fmap blobFrontierD) (appendChunkM f1Full fullChunk))
                    , ProbeCase "append 3rd partial chunk (golden)" [blobFrontierD f2Full, B "\x6a"] (Returns (optionData (Just (blobFrontierD f3))))
                    , ProbeCase "append empty chunk to empty" [blobFrontierD fEmpty, B ""] (expecting (optionData . fmap blobFrontierD) (appendChunkM fEmpty ""))
                    , ProbeCase "reject append after partial leaf" [blobFrontierD f1Part, B "\x6a"] (Returns (optionData Nothing))
                    , ProbeCase "reject malformed frontier with valid chunk" [blobFrontierD (BlobFrontier 1 10 []), B "\x6a"] (Returns (optionData Nothing))
                    ]
                  )
                , ( "eager chunk-hash failure (> 4095B)"
                  , [ ProbeCase "4096B chunk on empty frontier fails" [blobFrontierD fEmpty, B (BS.replicate 4096 0x6a)] Fails
                    , ProbeCase "4096B chunk after partial leaf STILL fails" [blobFrontierD f1Part, B (BS.replicate 4096 0x6a)] Fails
                    , ProbeCase "4096B chunk on malformed frontier STILL fails" [blobFrontierD (BlobFrontier (-1) 0 []), B (BS.replicate 4096 0x6a)] Fails
                    ]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.finalize.mint"
                (plam $ \a -> maybeD pB (BF.pfinalize # pat 0 a))
                [ ( "valid, empty & malformed"
                  , [ ProbeCase "cost: 3-leaf frontier" [blobFrontierD f3] (expecting (optionData . fmap B) (finalizeBlobFrontierM f3))
                    , ProbeCase "cost: single peak" [blobFrontierD f1Full] (expecting (optionData . fmap B) (finalizeBlobFrontierM f1Full))
                    , ProbeCase "cost: 32-peak max frontier" [blobFrontierD fMax] (expecting (optionData . fmap B) (finalizeBlobFrontierM fMax))
                    , ProbeCase "empty frontier -> None" [blobFrontierD fEmpty] (Returns (optionData Nothing))
                    , ProbeCase "0-byte single leaf -> Some" [blobFrontierD f1Zero] (expecting (optionData . fmap B) (finalizeBlobFrontierM f1Zero))
                    , ProbeCase "malformed frontier -> None" [blobFrontierD (BlobFrontier 1 10 [])] (Returns (optionData Nothing))
                    , ProbeCase "malformed frontier exact arity -> None" [blobFrontierD (BlobFrontier 1 10 [BlobPeak 0 r31 10])] (Returns (optionData Nothing))
                    , ProbeCase "negative peak height fails" [blobFrontierD (BlobFrontier 1 10 [BlobPeak (-1) r32A 10])] Fails
                    ]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.encode_frontier.mint"
                (plam $ \a -> pB (BF.pencodeFrontier # pat 0 a))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: 3-leaf golden" [blobFrontierD f3] (Returns (B golden3LeafFrontierCbor))
                    , ProbeCase "cost: 32-peak max frontier (height >= 24)" [blobFrontierD fMax] (expecting B (encodeBlobFrontierM fMax))
                    , ProbeCase "empty frontier" [blobFrontierD fEmpty] (expecting B (encodeBlobFrontierM fEmpty))
                    , ProbeCase "single 0B leaf" [blobFrontierD f1Zero] (expecting B (encodeBlobFrontierM f1Zero))
                    ]
                  )
                , ( "malformed fails"
                  , [ProbeCase l [blobFrontierD f] Fails | (l, f) <- take 6 badFrontiers <> failingFrontiers]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.frontier_data.mint"
                (plam $ \a -> BF.pfrontierData # pat 0 a)
                [ ( "well-formed and unchecked"
                  , [ ProbeCase "cost: 3-leaf frontier" [blobFrontierD f3] (Returns (blobFrontierDataM f3))
                    , ProbeCase "empty frontier" [blobFrontierD fEmpty] (Returns (blobFrontierDataM fEmpty))
                    , ProbeCase "unchecked malformed frontier still emits version 1" [blobFrontierD (BlobFrontier (-3) 99 [BlobPeak (-1) r31 7])] (Returns (blobFrontierDataM (BlobFrontier (-3) 99 [BlobPeak (-1) r31 7])))
                    ]
                  )
                ]
            , probes
                "cek_blob_frontier_v1.root_from_chunks.mint"
                (plam $ \a -> maybeD pB (BF.prootFromChunks # listArg 0 a))
                [ ( "valid, empty, partial & failing"
                  , [ ProbeCase "cost: 3-leaf golden" [List [B fullChunk, B fullChunk, B "\x6a"]] (expecting (optionData . fmap B) (rootFromChunksM [fullChunk, fullChunk, "\x6a"]))
                    , ProbeCase "cost: single 64B chunk" [List [B (BS.replicate 64 0x6a)]] (expecting (optionData . fmap B) (rootFromChunksM [BS.replicate 64 0x6a]))
                    , ProbeCase "empty list -> None" [List []] (Returns (optionData Nothing))
                    , ProbeCase "single empty chunk -> Some" [List [B ""]] (expecting (optionData . fmap B) (rootFromChunksM [""]))
                    , ProbeCase "partial followed by another -> None" [List [B "\x6a", B "\x6a"]] (Returns (optionData Nothing))
                    , ProbeCase "chunk > 4095B fails" [List [B (BS.replicate 4096 0x6a)]] Fails
                    , ProbeCase "partial followed by > 4095B STILL fails" [List [B "\x6a", B (BS.replicate 4096 0x6a)]] Fails
                    ]
                  )
                ]
            ]

    -- ---------------------------------------------------------------------------
    -- 2. cek_source_blob_v1 (9 probes)
    -- ---------------------------------------------------------------------------

    sourceBlobProbes =
      let maxSrcLen = u32Max * 4095
          init0 = fromJust (sbInitialControlM 0 0)
          init64 = fromJust (sbInitialControlM 73 64)
          init129 = fromJust (sbInitialControlM 9 129)
          init4096 = fromJust (sbInitialControlM 17 4096)
          initBigStart = fromJust (sbInitialControlM wordMod 64)
          initHugeStart = fromJust (sbInitialControlM (2 ^ (520 :: Int)) 64)
          trace0 = sbTraceAll 0 ""
          trace64 = sbTraceAll 73 (BS.replicate 64 0x6a)
          trace129 = sbTraceAll 9 (BS.replicate 129 0x6a)
          -- Representative states along the 129-byte trace: ready0, round0, fold0, ready1, terminalHash, terminalControl
          stReady0 = init129
          (_, _, stRound0) = trace129 !! 0
          (_, _, stFold0) = trace129 !! 12
          (_, _, stReady1) = trace129 !! 13
          (_, _, stTermHash) = trace129 !! 27
          (_, _, stTerm129) = last trace129
          (_, _, stTerm0) = last trace0
          -- Multi-chunk transition: manually advance chunk 0 of 4096B to hash-terminal so step_v1 appends chunk 0 and opens chunk 1
          chunk0HashTerm =
            let chunk0Root = fromJust (blobChunkHashM (BS.replicate 4095 0x6a))
                hcTerm = HashControl 1 3 4119 4119 (chunk0Root <> BS.replicate 32 0x11) "" 0 "" 0
             in init4096 {sbActiveHash = Just hcTerm}
          afterChunk0 = unwrap2 (sbStepM chunk0HashTerm Nothing)
          -- All well-formedness violations isolated one by one
          badControls :: [(String, SourceBlobControl)]
          badControls =
            [ ("wrong version (0)", init64 {sbVersion = 0})
            , ("wrong version (2)", init64 {sbVersion = 2})
            , ("stage -1", init64 {sbStage = -1})
            , ("stage 2", init64 {sbStage = 2})
            , ("negative source_start", init64 {sbStart = -1})
            , ("negative source_length", init64 {sbLength = -1})
            , ("source_length > max_leaf_count * 4095", init64 {sbLength = maxSrcLen + 1})
            , ("malformed frontier", init64 {sbFrontier = BlobFrontier 1 10 []})
            , ("frontier count > expected chunk count", init64 {sbFrontier = BlobFrontier 2 64 [BlobPeak 1 r32A 64]})
            , ("frontier byte_length mismatch", afterChunk0 {sbFrontier = BlobFrontier 1 4094 [BlobPeak 0 r32A 4094]})
            , ("terminal stage with active_hash Some", stTerm129 {sbActiveHash = init64.sbActiveHash})
            , ("terminal stage with frontier count < expected", goldenTerminalSbControl {sbFrontier = afterChunk0.sbFrontier})
            , ("active stage with active_hash None", init64 {sbActiveHash = Nothing})
            , ("active stage with frontier count == expected", init64 {sbFrontier = stTerm129.sbFrontier, sbLength = 129})
            , ("active stage with malformed hash_control", init64 {sbActiveHash = Just (hashInitialM 87) {hcVersion = 2}})
            , ("active stage with wrong hash_control.total_length (+1)", init64 {sbActiveHash = Just (hashInitialM 88)})
            , ("active stage with wrong hash_control.total_length (-1)", init64 {sbActiveHash = Just (hashInitialM 86)})
            ]
          badDataInputs :: [(String, Data)]
          badDataInputs =
            [ ("not a list", I 0)
            , ("too few fields (5)", List (take 5 (case sourceBlobDataM init64 of List xs -> xs; _ -> [])))
            , ("too many fields (7)", List (case sourceBlobDataM init64 of List xs -> xs <> [I 0]; _ -> []))
            , ("frontier wrong version", List [I 1, I 1, I 17, I 4096, List [I 2, I 2, I 4096, List [List [I 1, B r32A, I 4096]]], Constr 1 []])
            , ("frontier wrong peak arity", List [I 1, I 1, I 17, I 4096, List [I 1, I 2, I 4096, List [List [I 1, B r32A]]], Constr 1 []])
            , ("active_hash bad constr tag (2)", List [I 1, I 1, I 17, I 4096, blobFrontierDataM goldenTerminalSbControl.sbFrontier, Constr 2 []])
            , ("active_hash Some with 2 fields", List [I 1, I 0, I 73, I 64, blobFrontierDataM emptyBlobFrontierM, Constr 0 [hashControlDataM (hashInitialM 87), I 0]])
            , ("active_hash None with 1 field", List [I 1, I 1, I 17, I 4096, blobFrontierDataM goldenTerminalSbControl.sbFrontier, Constr 1 [I 0]])
            , ("well-shaped but malformed control", sourceBlobDataM (init64 {sbStage = 2}))
            ]
          badDecodeCbor :: [(String, ByteString)]
          badDecodeCbor =
            [ ("empty bytes", "")
            , ("truncated golden", BS.init goldenTerminalSbCbor)
            , ("trailing garbage byte", goldenTerminalSbCbor <> "\x00")
            , ("wrong outer version (2)", "\x86\x02" <> BS.drop 2 goldenTerminalSbCbor)
            , ("wrong outer array len (5)", "\x85" <> BS.tail goldenTerminalSbCbor)
            , ("non-canonical source_start (0x18 0x11 instead of 0x11)", hx "86010118111910008401021910008183015820eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d191000d87a80")
            , ("bignum source_start below 2^64", hx "860101c241111910008401021910008183015820eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d191000d87a80")
            , ("bignum source_start with leading zero byte", hx "860101c24a000100000000000000001910008401021910008183015820eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d191000d87a80")
            , ("bignum indefinite chunk <= 64B (non-canonical)", hx "860101c25f49010000000000000000ff1910008401021910008183015820eeae7280d2825a069ee81fdde1b202e15766bb7bf1689a514224772d104bc59d191000d87a80")
            , ( "definite active_hash Some wrapper (0xd87981 instead of 0xd8799f..ff)"
              , let enc = fromJust (sbEncodeControlM init64)
                    (pref, rest) = BS.breakSubstring "\xd8\x79\x9f" enc
                 in pref <> "\xd8\x79\x81" <> BS.init (BS.drop 3 rest)
              )
            , ("stage 1 with Some hash", BS.take 2 (fromJust (sbEncodeControlM init64)) <> "\x01" <> BS.drop 3 (fromJust (sbEncodeControlM init64)))
            , ("stage 0 with None hash", BS.take 2 goldenTerminalSbCbor <> "\x00" <> BS.drop 3 goldenTerminalSbCbor)
            ]
       in testGroup
            "cek_source_blob_v1"
            [ probes
                "cek_source_blob_v1.control_is_well_formed.mint"
                (plam $ \a -> boolD (SB.pcontrolIsWellFormed # SB.pfromSourceBlobData (pat 0 a)))
                [ ( "valid controls"
                  , [ ProbeCase "cost: active initial 129B" [sourceBlobD init129] (Returns (boolData True))
                    , ProbeCase "cost: terminal 4096B golden" [sourceBlobD goldenTerminalSbControl] (Returns (boolData True))
                    , ProbeCase "active 0B source" [sourceBlobD init0] (Returns (boolData True))
                    , ProbeCase "terminal 0B source" [sourceBlobD stTerm0] (Returns (boolData True))
                    , ProbeCase "active round 0" [sourceBlobD stRound0] (Returns (boolData True))
                    , ProbeCase "active fold 0" [sourceBlobD stFold0] (Returns (boolData True))
                    , ProbeCase "active ready block 1" [sourceBlobD stReady1] (Returns (boolData True))
                    , ProbeCase "active hash-terminal" [sourceBlobD stTermHash] (Returns (boolData True))
                    , ProbeCase "active after chunk 0 (4096B)" [sourceBlobD afterChunk0] (Returns (boolData True))
                    , ProbeCase "active max source_length" [sourceBlobD (fromJust (sbInitialControlM 0 maxSrcLen))] (Returns (boolData True))
                    , ProbeCase "active bignum source_start (2^64)" [sourceBlobD initBigStart] (Returns (boolData True))
                    ]
                  )
                , ( "rejected controls (False) & failing negative peak height"
                  , [ProbeCase l [sourceBlobD c] (Returns (boolData False)) | (l, c) <- badControls]
                      <> [ProbeCase "negative peak height in frontier fails" [sourceBlobD (init64 {sbFrontier = BlobFrontier 1 64 [BlobPeak (-1) r32A 64]})] Fails]
                  )
                ]
            , probes
                "cek_source_blob_v1.initial_control.mint"
                (plam $ \a -> SB.ptoSourceBlobData (SB.pinitialControl # intArg 0 a # intArg 1 a))
                [ ( "valid & boundary"
                  , [ ProbeCase "cost: start=73, len=64" [I 73, I 64] (expecting sourceBlobD (sbInitialControlM 73 64))
                    , ProbeCase "cost: start=0, len=4096" [I 0, I 4096] (expecting sourceBlobD (sbInitialControlM 0 4096))
                    , ProbeCase "empty source (len=0)" [I 0, I 0] (expecting sourceBlobD (sbInitialControlM 0 0))
                    , ProbeCase "len=23 (1B CBOR bytes head)" [I 5, I 23] (expecting sourceBlobD (sbInitialControlM 5 23))
                    , ProbeCase "len=24 (2B CBOR bytes head)" [I 5, I 24] (expecting sourceBlobD (sbInitialControlM 5 24))
                    , ProbeCase "len=255 (2B CBOR bytes head)" [I 5, I 255] (expecting sourceBlobD (sbInitialControlM 5 255))
                    , ProbeCase "len=256 (3B CBOR bytes head)" [I 5, I 256] (expecting sourceBlobD (sbInitialControlM 5 256))
                    , ProbeCase "len=4095 (single max chunk)" [I 5, I 4095] (expecting sourceBlobD (sbInitialControlM 5 4095))
                    , ProbeCase "max source_length ((2^32-1)*4095)" [I 0, I maxSrcLen] (expecting sourceBlobD (sbInitialControlM 0 maxSrcLen))
                    , ProbeCase "bignum source_start (2^64)" [I wordMod, I 64] (expecting sourceBlobD (sbInitialControlM wordMod 64))
                    ]
                  )
                , ( "rejected bounds (Fail)"
                  , [ ProbeCase "negative source_start" [I (-1), I 64] Fails
                    , ProbeCase "negative source_length" [I 0, I (-1)] Fails
                    , ProbeCase "source_length > max" [I 0, I (maxSrcLen + 1)] Fails
                    ]
                  )
                ]
            , probes
                "cek_source_blob_v1.encode_control.mint"
                (plam $ \a -> pB (SB.pencodeControl # SB.pfromSourceBlobData (pat 0 a)))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: terminal 4096B golden" [sourceBlobD goldenTerminalSbControl] (Returns (B goldenTerminalSbCbor))
                    , ProbeCase "cost: active initial 129B" [sourceBlobD init129] (expecting B (sbEncodeControlM init129))
                    , ProbeCase "cost: active round 0" [sourceBlobD stRound0] (expecting B (sbEncodeControlM stRound0))
                    , ProbeCase "active 0B source" [sourceBlobD init0] (expecting B (sbEncodeControlM init0))
                    , ProbeCase "terminal 0B source" [sourceBlobD stTerm0] (expecting B (sbEncodeControlM stTerm0))
                    , ProbeCase "active bignum source_start (2^64)" [sourceBlobD initBigStart] (expecting B (sbEncodeControlM initBigStart))
                    , ProbeCase "active huge bignum source_start (2^520)" [sourceBlobD initHugeStart] (expecting B (sbEncodeControlM initHugeStart))
                    ]
                  )
                , ( "malformed fails"
                  , [ProbeCase l [sourceBlobD c] Fails | (l, c) <- take 6 badControls]
                  )
                ]
            , probes
                "cek_source_blob_v1.control_data.mint"
                (plam $ \a -> SB.pcontrolData # SB.pfromSourceBlobData (pat 0 a))
                [ ( "well-formed and unchecked"
                  , [ ProbeCase "cost: active initial 129B" [sourceBlobD init129] (Returns (sourceBlobDataM init129))
                    , ProbeCase "cost: terminal 4096B golden" [sourceBlobD goldenTerminalSbControl] (Returns (sourceBlobDataM goldenTerminalSbControl))
                    , ProbeCase "overwrites bad version with 1 without checking" [sourceBlobD (goldenTerminalSbControl {sbVersion = 9})] (Returns (sourceBlobDataM (goldenTerminalSbControl {sbVersion = 9})))
                    ]
                  )
                ]
            , probes
                "cek_source_blob_v1.control_from_data.mint"
                (plam $ \a -> SB.ptoSourceBlobData (SB.pcontrolFromData # pat 0 a))
                [ ( "valid"
                  , [ ProbeCase "cost: terminal 4096B golden" [sourceBlobDataM goldenTerminalSbControl] (Returns (sourceBlobD goldenTerminalSbControl))
                    , ProbeCase "cost: active initial 129B" [sourceBlobDataM init129] (Returns (sourceBlobD init129))
                    , ProbeCase "active round 0" [sourceBlobDataM stRound0] (Returns (sourceBlobD stRound0))
                    , ProbeCase "active after chunk 0" [sourceBlobDataM afterChunk0] (Returns (sourceBlobD afterChunk0))
                    ]
                  )
                , ( "misshapen & malformed (Fail)"
                  , [ProbeCase l [d] Fails | (l, d) <- badDataInputs]
                  )
                ]
            , probes
                "cek_source_blob_v1.decode_control.mint"
                (plam $ \a -> SB.ptoSourceBlobData (SB.pdecodeControl # strArg 0 a))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: terminal 4096B golden" [B goldenTerminalSbCbor] (Returns (sourceBlobD goldenTerminalSbControl))
                    , ProbeCase "cost: active initial 129B" [B (fromJust (sbEncodeControlM init129))] (Returns (sourceBlobD init129))
                    , ProbeCase "cost: active round 0" [B (fromJust (sbEncodeControlM stRound0))] (Returns (sourceBlobD stRound0))
                    , ProbeCase "active 0B source" [B (fromJust (sbEncodeControlM init0))] (Returns (sourceBlobD init0))
                    , ProbeCase "terminal 0B source" [B (fromJust (sbEncodeControlM stTerm0))] (Returns (sourceBlobD stTerm0))
                    , ProbeCase "active after chunk 0" [B (fromJust (sbEncodeControlM afterChunk0))] (Returns (sourceBlobD afterChunk0))
                    , ProbeCase "bignum source_start (2^64)" [B (fromJust (sbEncodeControlM initBigStart))] (Returns (sourceBlobD initBigStart))
                    , ProbeCase "huge chunked bignum source_start (2^520)" [B (fromJust (sbEncodeControlM initHugeStart))] (Returns (sourceBlobD initHugeStart))
                    ]
                  )
                , ( "rejected wire inputs (Fail)"
                  , [ProbeCase l [B bs] Fails | (l, bs) <- badDecodeCbor]
                  )
                ]
            , probes
                "cek_source_blob_v1.prevalidated_next_source_span.mint"
                (plam $ \a -> maybeD id (SB.pprevalidatedNextSourceSpan # SB.pfromSourceBlobData (pat 0 a)))
                [ ( "spans & non-ready states"
                  , [ ProbeCase "cost: active ready 64B (prefix 23B)" [sourceBlobD init64] (expecting (optionData . fmap (\(s, l) -> Constr 0 [I s, I l])) (sbPrevalidatedSpanM init64))
                    , ProbeCase "cost: active ready block 1 of 129B (no prefix overlap)" [sourceBlobD stReady1] (expecting (optionData . fmap (\(s, l) -> Constr 0 [I s, I l])) (sbPrevalidatedSpanM stReady1))
                    , ProbeCase "active ready 0B (span length 0)" [sourceBlobD init0] (expecting (optionData . fmap (\(s, l) -> Constr 0 [I s, I l])) (sbPrevalidatedSpanM init0))
                    , ProbeCase "active ready 4096B chunk 0 (prefix 24B, 104B source)" [sourceBlobD init4096] (expecting (optionData . fmap (\(s, l) -> Constr 0 [I s, I l])) (sbPrevalidatedSpanM init4096))
                    , ProbeCase "active ready chunk 1 of 4096B (prefix 22B, 1B source)" [sourceBlobD afterChunk0] (expecting (optionData . fmap (\(s, l) -> Constr 0 [I s, I l])) (sbPrevalidatedSpanM afterChunk0))
                    , ProbeCase "active round 0 -> None" [sourceBlobD stRound0] (Returns (optionData Nothing))
                    , ProbeCase "active fold 0 -> None" [sourceBlobD stFold0] (Returns (optionData Nothing))
                    , ProbeCase "active hash-terminal -> None" [sourceBlobD stTermHash] (Returns (optionData Nothing))
                    , ProbeCase "terminal control -> None" [sourceBlobD goldenTerminalSbControl] (Returns (optionData Nothing))
                    , ProbeCase "unvalidated mid-prefix cursor (10)" [sourceBlobD (init64 {sbActiveHash = Just (hashInitialM 87) {hcCursor = 10}})] (expecting (optionData . fmap (\(s, l) -> Constr 0 [I s, I l])) (sbPrevalidatedSpanM (init64 {sbActiveHash = Just (hashInitialM 87) {hcCursor = 10}})))
                    , ProbeCase "unvalidated negative chunk length fails via prefix guard" [sourceBlobD (init64 {sbLength = 10, sbFrontier = BlobFrontier 1 20 []})] Fails
                    ]
                  )
                ]
            , probes
                "cek_source_blob_v1.step.mint"
                (plam $ \a -> maybeD SB.ptoSourceBlobData (SB.pstep # SB.pfromSourceBlobData (pat 0 a) # pat 1 a))
                [ ( "cost & key transitions"
                  , [ ProbeCase "cost: load first block (129B)" [sourceBlobD stReady0, optionData (Just (B (BS.replicate 105 0x6a)))] (expecting (optionData . fmap sourceBlobD) (sbStepM stReady0 (Just (BS.replicate 105 0x6a))))
                    , ProbeCase "cost: compression round 0" [sourceBlobD stRound0, optionData Nothing] (expecting (optionData . fmap sourceBlobD) (sbStepM stRound0 Nothing))
                    , ProbeCase "cost: fold block 0" [sourceBlobD stFold0, optionData Nothing] (expecting (optionData . fmap sourceBlobD) (sbStepM stFold0 Nothing))
                    , ProbeCase "cost: load second block (no prefix)" [sourceBlobD stReady1, optionData (Just (B (BS.replicate 24 0x6a)))] (expecting (optionData . fmap sourceBlobD) (sbStepM stReady1 (Just (BS.replicate 24 0x6a))))
                    , ProbeCase "cost: close final chunk -> terminal" [sourceBlobD stTermHash, optionData Nothing] (expecting (optionData . fmap sourceBlobD) (sbStepM stTermHash Nothing))
                    , ProbeCase "cost: close chunk 0 of 4096B -> open chunk 1" [sourceBlobD chunk0HashTerm, optionData Nothing] (expecting (optionData . fmap sourceBlobD) (sbStepM chunk0HashTerm Nothing))
                    ]
                  )
                , ( "rejected steps (None)"
                  , [ ProbeCase "missing source_bytes on ready" [sourceBlobD init129, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "short source_bytes (104 vs 105)" [sourceBlobD init129, optionData (Just (B (BS.replicate 104 0x6a)))] (Returns (optionData Nothing))
                    , ProbeCase "surplus source_bytes (106 vs 105)" [sourceBlobD init129, optionData (Just (B (BS.replicate 106 0x6a)))] (Returns (optionData Nothing))
                    , ProbeCase "unexpected Some bytes during round" [sourceBlobD stRound0, optionData (Just (B ""))] (Returns (optionData Nothing))
                    , ProbeCase "unexpected Some bytes during fold" [sourceBlobD stFold0, optionData (Just (B ""))] (Returns (optionData Nothing))
                    , ProbeCase "unexpected Some bytes on hash-terminal" [sourceBlobD stTermHash, optionData (Just (B ""))] (Returns (optionData Nothing))
                    , ProbeCase "step on terminal control" [sourceBlobD goldenTerminalSbControl, optionData Nothing] (Returns (optionData Nothing))
                    , ProbeCase "step on malformed control" [sourceBlobD (init129 {sbVersion = 2}), optionData (Just (B (BS.replicate 105 0x6a)))] (Returns (optionData Nothing))
                    ]
                  )
                , ( "full 0-byte trace"
                  , [ProbeCase ("0B step " <> show i) [sourceBlobD c, optionData (B <$> mb)] (Returns (optionData (Just (sourceBlobD nxt)))) | (i, (c, mb, nxt)) <- zip [0 :: Int ..] trace0]
                  )
                , ( "full 64-byte trace"
                  , [ProbeCase ("64B step " <> show i) [sourceBlobD c, optionData (B <$> mb)] (Returns (optionData (Just (sourceBlobD nxt)))) | (i, (c, mb, nxt)) <- zip [0 :: Int ..] trace64]
                  )
                ]
            , probes
                "cek_source_blob_v1.finalize.mint"
                (plam $ \a -> maybeD pB (SB.pfinalize # SB.pfromSourceBlobData (pat 0 a)))
                [ ( "terminal, active & malformed"
                  , [ ProbeCase "cost: terminal 4096B golden" [sourceBlobD goldenTerminalSbControl] (expecting (optionData . fmap B) (sbFinalizeM goldenTerminalSbControl))
                    , ProbeCase "terminal 0B" [sourceBlobD stTerm0] (expecting (optionData . fmap B) (sbFinalizeM stTerm0))
                    , ProbeCase "terminal 129B" [sourceBlobD stTerm129] (expecting (optionData . fmap B) (sbFinalizeM stTerm129))
                    , ProbeCase "active control -> None" [sourceBlobD init129] (Returns (optionData Nothing))
                    , ProbeCase "active hash-terminal -> None" [sourceBlobD stTermHash] (Returns (optionData Nothing))
                    , ProbeCase "malformed terminal -> None" [sourceBlobD (goldenTerminalSbControl {sbVersion = 2})] (Returns (optionData Nothing))
                    ]
                  )
                ]
            ]

    -- ---------------------------------------------------------------------------
    -- 3. cek_data_frame_v1 (12 probes)
    -- ---------------------------------------------------------------------------

    dataFrameProbes =
      let fSmall0 = fromJust (initSmallM 7 "")
          fSmall127 = fromJust (initSmallM 127 r32A)
          fLarge0 = goldenLargeFrame
          fList0 = fromJust (initListM r32B)
          fMap0Empty = fromJust (initMapM "" 0)
          fMap4 = fromJust (initMapM "" 4)
          -- Populated frames
          (fLarge2, largeLeaves) = buildFrameWith fLarge0 [sum0, sum1]
          (fList3, listLeaves) = buildFrameWith fList0 [sum0, sum1, sum2]
          (fSmall2, smallLeaves) = buildFrameWith fSmall0 [sum0, sum1]
          (fMap4Full, mapLeaves) = buildFrameWith fMap4 [sum0, sum1, sum2, sum3]
          (fMap4Partial, _) = buildFrameWith fMap4 [sum0, sum1]
          -- Folded frames
          fLargeFold1 = unwrap2 (foldListChildM fLarge2 1 sum1 (vmPathOf largeLeaves 1))
          fLargeDone = unwrap2 (foldListChildM fLargeFold1 0 sum0 (vmPathOf largeLeaves 0))
          fListFold1 = unwrap2 (foldListChildM fList3 2 sum2 (vmPathOf listLeaves 2))
          fListFold2 = unwrap2 (foldListChildM fListFold1 1 sum1 (vmPathOf listLeaves 1))
          fListDone = unwrap2 (foldListChildM fListFold2 0 sum0 (vmPathOf listLeaves 0))
          fSmallFold1 = unwrap2 (foldListChildM fSmall2 1 sum1 (vmPathOf smallLeaves 1))
          fSmallDone = unwrap2 (foldListChildM fSmallFold1 0 sum0 (vmPathOf smallLeaves 0))
          fMapFold1 = unwrap2 (foldMapPairM fMap4Full 1 sum2 sum3 (vmPathOf mapLeaves 2) (vmPathOf mapLeaves 3))
          fMapDone = unwrap2 (foldMapPairM fMapFold1 0 sum0 sum1 (vmPathOf mapLeaves 0) (vmPathOf mapLeaves 1))
          -- Every frame_is_well_formed rule broken alone
          badFrames :: [(String, DataFrame)]
          badFrames =
            [ ("kind -1", fList0 {dfKind = -1})
            , ("kind 4", fList0 {dfKind = 4})
            , ("small constr < 0", fSmall0 {dfConstructor = -1})
            , ("small constr > 127", fSmall0 {dfConstructor = 128})
            , ("small constr nonzero cbor root", fSmall0 {dfCtorRoot = r32A})
            , ("small constr nonzero cbor len", fSmall0 {dfCtorLen = 1})
            , ("small constr nonzero cbor mem", fSmall0 {dfCtorMem = 5})
            , ("large constr nonzero constructor field", fLarge0 {dfConstructor = 1})
            , ("large constr 31B root", fLarge0 {dfCtorRoot = r31})
            , ("large constr 0 cbor len", fLarge0 {dfCtorLen = 0})
            , ("large constr cbor len > u32Max", fLarge0 {dfCtorLen = u32Max + 1})
            , ("large constr mem 4 (< 5)", fLarge0 {dfCtorMem = 4})
            , ("large constr mem > u64Max", fLarge0 {dfCtorMem = u64Max + 1})
            , ("list frame nonzero constructor", fList0 {dfConstructor = 1})
            , ("map frame nonzero cbor root", fMap4 {dfCtorRoot = r32A})
            , ("tail 31 bytes", fList0 {dfTail = r31})
            , ("tail 33 bytes", fList0 {dfTail = r33})
            , ("non-map frame nonzero expected_children", fList0 {dfExpectedChildren = 2})
            , ("map frame odd expected_children", fMap4 {dfExpectedChildren = 3})
            , ("map frame negative expected_children", fMap4 {dfExpectedChildren = -2})
            , ("map frame expected_children > u32Max", fMap4 {dfExpectedChildren = u32Max + 1})
            , ("map frame child_count > expected_children", fMap4Full {dfExpectedChildren = 2})
            , ("negative child_count", fList0 {dfChildCount = -1})
            , ("child_count > u32Max", fList0 {dfChildCount = u32Max + 1})
            , ("malformed child_peaks (missing)", fList3 {dfChildPeaks = []})
            , ("malformed child_peaks (31B hash)", fList3 {dfChildPeaks = [(0, r31), (1, r32B)]})
            , ("negative fold_cursor", fList3 {dfFoldCursor = -1})
            , ("fold_cursor > child_count (list)", fList3 {dfFoldCursor = 4, dfSequence = fListDone.dfSequence {dqLength = 4}})
            , ("fold_cursor > expected/2 (map)", fMapDone {dfFoldCursor = 3, dfSequence = fMapDone.dfSequence {dqLength = 3}})
            , ("sequence root 31B", fListFold1 {dfSequence = fListFold1.dfSequence {dqRoot = r31}})
            , ("sequence length /= fold_cursor", fListFold1 {dfSequence = fListFold1.dfSequence {dqLength = 2}})
            , ("sequence payload < 0", fListFold1 {dfSequence = fListFold1.dfSequence {dqPayload = -1}})
            , ("sequence payload > u64Max", fListFold1 {dfSequence = fListFold1.dfSequence {dqPayload = u64Max + 1}})
            , ("sequence memory < 0", fListFold1 {dfSequence = fListFold1.dfSequence {dqMemory = -1}})
            , ("sequence memory > u64Max", fListFold1 {dfSequence = fListFold1.dfSequence {dqMemory = u64Max + 1}})
            , ("fold_cursor == 0 with forged non-empty root (list)", fList3 {dfSequence = emptyListSeqM {dqRoot = r32A}})
            , ("fold_cursor == 0 with pair root on list frame", fList3 {dfSequence = emptyPairSeqM})
            , ("fold_cursor == 0 with list root on map frame", fMap4 {dfSequence = emptyListSeqM})
            , ("map fold_cursor > 0 before all expected_children attached", fMap4Partial {dfFoldCursor = 1, dfSequence = fMapFold1.dfSequence})
            ]
          badSummaries :: [(String, DataSummary)]
          badSummaries =
            [ ("31B root", DataSummary r31 1 4)
            , ("33B root", DataSummary r33 1 4)
            , ("cbor_length 0", DataSummary r32A 0 4)
            , ("cbor_length -1", DataSummary r32A (-1) 4)
            , ("cbor_length > u64Max", DataSummary r32A (u64Max + 1) 4)
            , ("memory 3 (< 4)", DataSummary r32A 1 3)
            , ("memory > u64Max", DataSummary r32A 1 (u64Max + 1))
            ]
          -- Isolated-guard test: a valid Merkle peak exists at wrong index so ONLY child_index == expected_index rejects!
          isolatedListWrongIdxFrame = fList3 -- expected_index = 2; index 0 IS a valid member with vmPathOf listLeaves 0!
          isolatedMapWrongIdxFrame = fMap4Full -- expected pair_index = 1; pair 0 IS a valid member with vmPathOf mapLeaves 0 & 1!
          -- Isolated-guard test: map frame handed to fold_list_child with valid index 3 & valid path!
          isolatedMapAsListFrame = fMap4Full
       in testGroup
            "cek_data_frame_v1"
            [ probes
                "cek_data_frame_v1.frame_is_well_formed.mint"
                (plam $ \a -> boolD (DF.pframeIsWellFormed # DF.pfromFrameData (pat 0 a)))
                [ ( "valid frames"
                  , [ ProbeCase "cost: initial large constr golden" [frameD fLarge0] (Returns (boolData True))
                    , ProbeCase "cost: populated 3-child list frame" [frameD fList3] (Returns (boolData True))
                    , ProbeCase "cost: folded map frame" [frameD fMapDone] (Returns (boolData True))
                    , ProbeCase "small constr 0..127" [frameD fSmall127] (Returns (boolData True))
                    , ProbeCase "empty map frame (0 expected)" [frameD fMap0Empty] (Returns (boolData True))
                    , ProbeCase "partial map frame (2 of 4 attached)" [frameD fMap4Partial] (Returns (boolData True))
                    , ProbeCase "mid-fold list frame" [frameD fListFold1] (Returns (boolData True))
                    , ProbeCase "mid-fold map frame" [frameD fMapFold1] (Returns (boolData True))
                    ]
                  )
                , ( "rejected frames (False)"
                  , [ProbeCase l [frameD f] (Returns (boolData False)) | (l, f) <- badFrames]
                  )
                ]
            , probes
                "cek_data_frame_v1.encode_frame.mint"
                (plam $ \a -> pB (DF.pencodeFrame # DF.pfromFrameData (pat 0 a)))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: initial large constr golden" [frameD fLarge0] (Returns (B goldenLargeFrameEncoding))
                    , ProbeCase "cost: 3-child list frame (2 peaks)" [frameD fList3] (expecting B (encodeFrameM fList3))
                    , ProbeCase "cost: folded map frame" [frameD fMapDone] (expecting B (encodeFrameM fMapDone))
                    , ProbeCase "small constr 127" [frameD fSmall127] (expecting B (encodeFrameM fSmall127))
                    , ProbeCase "32-peak frontier (height >= 24)" [frameD (fList0 {dfChildCount = u32Max, dfChildPeaks = [(h, r32A) | h <- [0 .. 31]]})] (expecting B (encodeFrameM (fList0 {dfChildCount = u32Max, dfChildPeaks = [(h, r32A) | h <- [0 .. 31]]})))
                    ]
                  )
                , ( "malformed fails"
                  , [ProbeCase l [frameD f] Fails | (l, f) <- take 6 badFrames]
                  )
                ]
            , probes
                "cek_data_frame_v1.hash_frame.mint"
                (plam $ \a -> pB (DF.phashFrame # DF.pfromFrameData (pat 0 a)))
                [ ( "valid & golden"
                  , [ ProbeCase "cost: initial large constr golden" [frameD fLarge0] (Returns (B goldenLargeFrameHash))
                    , ProbeCase "cost: 3-child list frame" [frameD fList3] (expecting B (hashFrameM fList3))
                    , ProbeCase "folded map frame" [frameD fMapDone] (expecting B (hashFrameM fMapDone))
                    , ProbeCase "malformed fails" [frameD (fLarge0 {dfCtorMem = 4})] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.child_leaf_hash.mint"
                (plam $ \a -> pB (DF.pchildLeafHash # intArg 0 a # pat 1 a))
                [ ( "valid & boundary"
                  , [ ProbeCase "cost: index 0" [I 0, summaryD sum0] (expecting B (childLeafHashM 0 sum0))
                    , ProbeCase "cost: index u32Max, u64Max cbor/mem" [I u32Max, summaryD (DataSummary r32A u64Max u64Max)] (expecting B (childLeafHashM u32Max (DataSummary r32A u64Max u64Max)))
                    , ProbeCase "index 256" [I 256, summaryD sum2] (expecting B (childLeafHashM 256 sum2))
                    ]
                  )
                , ( "rejected (Fail)"
                  , [ ProbeCase "negative index" [I (-1), summaryD sum0] Fails
                    , ProbeCase "index > u32Max" [I (u32Max + 1), summaryD sum0] Fails
                    ]
                      <> [ProbeCase l [I 0, summaryD s] Fails | (l, s) <- badSummaries]
                  )
                ]
            , probes
                "cek_data_frame_v1.initial_small_constr_frame.mint"
                (plam $ \a -> DF.ptoFrameData (DF.pinitialSmallConstrFrame # intArg 0 a # strArg 1 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: constr 0, empty tail" [I 0, B ""] (expecting frameD (initSmallM 0 ""))
                    , ProbeCase "cost: constr 127, 32B tail" [I 127, B r32A] (expecting frameD (initSmallM 127 r32A))
                    , ProbeCase "constr -1 fails" [I (-1), B ""] Fails
                    , ProbeCase "constr 128 fails" [I 128, B ""] Fails
                    , ProbeCase "tail 31B fails" [I 0, B r31] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.initial_large_constr_frame.mint"
                (plam $ \a -> DF.ptoFrameData (DF.pinitialLargeConstrFrame # strArg 0 a # intArg 1 a # intArg 2 a # strArg 3 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: golden large constr" [B (BS.replicate 32 199), I 16_384, I 16_388, B (BS.replicate 32 66)] (Returns (frameD goldenLargeFrame))
                    , ProbeCase "boundary min (len=1, mem=5, empty tail)" [B r32A, I 1, I 5, B ""] (expecting frameD (initLargeM r32A 1 5 ""))
                    , ProbeCase "boundary max (len=u32Max, mem=u64Max)" [B r32A, I u32Max, I u64Max, B r32B] (expecting frameD (initLargeM r32A u32Max u64Max r32B))
                    , ProbeCase "31B root fails" [B r31, I 1, I 5, B ""] Fails
                    , ProbeCase "len 0 fails" [B r32A, I 0, I 5, B ""] Fails
                    , ProbeCase "len > u32Max fails" [B r32A, I (u32Max + 1), I 5, B ""] Fails
                    , ProbeCase "mem 4 fails" [B r32A, I 1, I 4, B ""] Fails
                    , ProbeCase "mem > u64Max fails" [B r32A, I 1, I (u64Max + 1), B ""] Fails
                    , ProbeCase "31B tail fails" [B r32A, I 1, I 5, B r31] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.initial_list_frame.mint"
                (plam $ \a -> DF.ptoFrameData (DF.pinitialListFrame # strArg 0 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: 32B tail" [B r32B] (expecting frameD (initListM r32B))
                    , ProbeCase "empty tail" [B ""] (expecting frameD (initListM ""))
                    , ProbeCase "31B tail fails" [B r31] Fails
                    , ProbeCase "33B tail fails" [B r33] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.initial_map_frame.mint"
                (plam $ \a -> DF.ptoFrameData (DF.pinitialMapFrame # strArg 0 a # intArg 1 a))
                [ ( "valid & rejected"
                  , [ ProbeCase "cost: expected 4, empty tail" [B "", I 4] (expecting frameD (initMapM "" 4))
                    , ProbeCase "expected 0, 32B tail" [B r32A, I 0] (expecting frameD (initMapM r32A 0))
                    , ProbeCase "max even u32 (u32Max - 1)" [B "", I (u32Max - 1)] (expecting frameD (initMapM "" (u32Max - 1)))
                    , ProbeCase "odd expected_children (3) fails" [B "", I 3] Fails
                    , ProbeCase "negative expected_children (-2) fails" [B "", I (-2)] Fails
                    , ProbeCase "expected_children > u32Max fails" [B "", I (u32Max + 1)] Fails
                    , ProbeCase "31B tail fails" [B r31, I 4] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.append_child.mint"
                (plam $ \a -> maybeD DF.ptoFrameData (DF.pappendChild # DF.pfromFrameData (pat 0 a) # pat 1 a))
                [ ( "valid appends & merges"
                  , [ ProbeCase "cost: append 1st child to list" [frameD fList0, summaryD sum0] (Returns (optionData (frameD <$> appendChildM fList0 sum0)))
                    , ProbeCase "cost: append 2nd child (carry merge)" [frameD (fromJust (appendChildM fList0 sum0)), summaryD sum1] (Returns (optionData (frameD <$> appendChildM (fromJust (appendChildM fList0 sum0)) sum1)))
                    , ProbeCase "cost: append 4th child to map (2-level carry)" [frameD (fromJust (appendChildM fMap4Partial sum2)), summaryD sum3] (Returns (optionData (frameD <$> appendChildM (fromJust (appendChildM fMap4Partial sum2)) sum3)))
                    ]
                  )
                , ( "rejected appends (None)"
                  , [ ProbeCase "append after folding started" [frameD fListFold1, summaryD sum3] (Returns (optionData Nothing))
                    , ProbeCase "append to full map frame" [frameD fMap4Full, summaryD sum0] (Returns (optionData Nothing))
                    , ProbeCase "append to 0-expected map frame" [frameD fMap0Empty, summaryD sum0] (Returns (optionData Nothing))
                    , ProbeCase "append at u32Max children" [frameD (fList0 {dfChildCount = u32Max, dfChildPeaks = [(h, r32A) | h <- [0 .. 31]]}), summaryD sum0] (Returns (optionData Nothing))
                    , ProbeCase "malformed frame" [frameD (fList0 {dfKind = 9}), summaryD sum0] (Returns (optionData Nothing))
                    ]
                      <> [ProbeCase ("malformed child: " <> l) [frameD fList0, summaryD s] (Returns (optionData Nothing)) | (l, s) <- badSummaries]
                  )
                ]
            , probes
                "cek_data_frame_v1.fold_list_child.mint"
                (plam $ \a -> maybeD DF.ptoFrameData (DF.pfoldListChild # DF.pfromFrameData (pat 0 a) # intArg 1 a # pat 2 a # listArg 3 a))
                [ ( "valid folds"
                  , [ ProbeCase "cost: fold last child (idx 2, 0 sibs)" [frameD fList3, I 2, summaryD sum2, List (B <$> vmPathOf listLeaves 2)] (expecting (optionData . fmap frameD) (foldListChildM fList3 2 sum2 (vmPathOf listLeaves 2)))
                    , ProbeCase "cost: fold child idx 1 (1 sib)" [frameD fListFold1, I 1, summaryD sum1, List (B <$> vmPathOf listLeaves 1)] (expecting (optionData . fmap frameD) (foldListChildM fListFold1 1 sum1 (vmPathOf listLeaves 1)))
                    , ProbeCase "cost: fold child idx 0 (1 sib)" [frameD fListFold2, I 0, summaryD sum0, List (B <$> vmPathOf listLeaves 0)] (expecting (optionData . fmap frameD) (foldListChildM fListFold2 0 sum0 (vmPathOf listLeaves 0)))
                    , ProbeCase "fold large constr child 1" [frameD fLarge2, I 1, summaryD sum1, List (B <$> vmPathOf largeLeaves 1)] (expecting (optionData . fmap frameD) (foldListChildM fLarge2 1 sum1 (vmPathOf largeLeaves 1)))
                    , ProbeCase "fold small constr child 1" [frameD fSmall2, I 1, summaryD sum1, List (B <$> vmPathOf smallLeaves 1)] (expecting (optionData . fmap frameD) (foldListChildM fSmall2 1 sum1 (vmPathOf smallLeaves 1)))
                    ]
                  )
                , ( "isolated guard rejections (None) & failure boundaries"
                  , [ ProbeCase "wrong index with VALID Merkle proof (idx 0 instead of 2)" [frameD isolatedListWrongIdxFrame, I 0, summaryD sum0, List (B <$> vmPathOf listLeaves 0)] (Returns (optionData Nothing))
                    , ProbeCase "map frame with VALID index & Merkle proof" [frameD isolatedMapAsListFrame, I 3, summaryD sum3, List (B <$> vmPathOf mapLeaves 3)] (Returns (optionData Nothing))
                    , ProbeCase "already completely folded" [frameD fListDone, I (-1), summaryD sum0, List []] (Returns (optionData Nothing))
                    , ProbeCase "wrong sibling hash" [frameD fListFold1, I 1, summaryD sum1, List [B r32C]] (Returns (optionData Nothing))
                    , ProbeCase "wrong sibling count (extra)" [frameD fList3, I 2, summaryD sum2, List [B r32A]] (Returns (optionData Nothing))
                    , ProbeCase "wrong child summary (valid shape, mismatch leaf)" [frameD fList3, I 2, summaryD sum0, List []] (Returns (optionData Nothing))
                    , ProbeCase "malformed child short-circuited on wrong index -> None" [frameD fList3, I 0, summaryD (DataSummary r31 0 0), List []] (Returns (optionData Nothing))
                    , ProbeCase "malformed child at expected index FAILS via child_leaf_hash" [frameD fList3, I 2, summaryD (DataSummary r31 1 4), List []] Fails
                    , ProbeCase "non-32B sibling at matching height FAILS via verify_membership" [frameD fListFold1, I 1, summaryD sum1, List [B r31]] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.fold_map_pair.mint"
                (plam $ \a -> maybeD DF.ptoFrameData (DF.pfoldMapPair # DF.pfromFrameData (pat 0 a) # intArg 1 a # pat 2 a # pat 3 a # listArg 4 a # listArg 5 a))
                [ ( "valid folds"
                  , [ ProbeCase "cost: fold pair 1 of 2 (2 sibs each)" [frameD fMap4Full, I 1, summaryD sum2, summaryD sum3, List (B <$> vmPathOf mapLeaves 2), List (B <$> vmPathOf mapLeaves 3)] (expecting (optionData . fmap frameD) (foldMapPairM fMap4Full 1 sum2 sum3 (vmPathOf mapLeaves 2) (vmPathOf mapLeaves 3)))
                    , ProbeCase "cost: fold pair 0 of 2 (2 sibs each)" [frameD fMapFold1, I 0, summaryD sum0, summaryD sum1, List (B <$> vmPathOf mapLeaves 0), List (B <$> vmPathOf mapLeaves 1)] (expecting (optionData . fmap frameD) (foldMapPairM fMapFold1 0 sum0 sum1 (vmPathOf mapLeaves 0) (vmPathOf mapLeaves 1)))
                    ]
                  )
                , ( "isolated guard rejections (None) & failure boundaries"
                  , [ ProbeCase "wrong pair_index with VALID Merkle proofs (pair 0 instead of 1)" [frameD isolatedMapWrongIdxFrame, I 0, summaryD sum0, summaryD sum1, List (B <$> vmPathOf mapLeaves 0), List (B <$> vmPathOf mapLeaves 1)] (Returns (optionData Nothing))
                    , ProbeCase "non-map frame (list)" [frameD fList3, I 0, summaryD sum0, summaryD sum1, List [], List []] (Returns (optionData Nothing))
                    , ProbeCase "map frame not yet fully attached (2 of 4)" [frameD fMap4Partial, I 1, summaryD sum0, summaryD sum1, List [], List []] (Returns (optionData Nothing))
                    , ProbeCase "already completely folded" [frameD fMapDone, I (-1), summaryD sum0, summaryD sum1, List [], List []] (Returns (optionData Nothing))
                    , ProbeCase "wrong key sibling" [frameD fMap4Full, I 1, summaryD sum2, summaryD sum3, List [B r32C, B r32C], List (B <$> vmPathOf mapLeaves 3)] (Returns (optionData Nothing))
                    , ProbeCase "wrong value sibling" [frameD fMap4Full, I 1, summaryD sum2, summaryD sum3, List (B <$> vmPathOf mapLeaves 2), List [B r32C, B r32C]] (Returns (optionData Nothing))
                    , ProbeCase "swapped key and value" [frameD fMap4Full, I 1, summaryD sum3, summaryD sum2, List (B <$> vmPathOf mapLeaves 2), List (B <$> vmPathOf mapLeaves 3)] (Returns (optionData Nothing))
                    , ProbeCase "malformed value short-circuited when key proof fails -> None" [frameD fMap4Full, I 1, summaryD sum2, summaryD (DataSummary r31 0 0), List [B r32C, B r32C], List []] (Returns (optionData Nothing))
                    , ProbeCase "malformed key at expected pair FAILS" [frameD fMap4Full, I 1, summaryD (DataSummary r31 1 4), summaryD sum3, List (B <$> vmPathOf mapLeaves 2), List (B <$> vmPathOf mapLeaves 3)] Fails
                    , ProbeCase "malformed value after valid key proof FAILS" [frameD fMap4Full, I 1, summaryD sum2, summaryD (DataSummary r31 1 4), List (B <$> vmPathOf mapLeaves 2), List (B <$> vmPathOf mapLeaves 3)] Fails
                    , ProbeCase "non-32B key sibling FAILS" [frameD fMap4Full, I 1, summaryD sum2, summaryD sum3, List [B r31, B r32C], List (B <$> vmPathOf mapLeaves 3)] Fails
                    ]
                  )
                ]
            , probes
                "cek_data_frame_v1.finalized_summary.mint"
                (plam $ \a -> maybeD id (DF.pfinalizedSummary # DF.pfromFrameData (pat 0 a)))
                [ ( "all 4 finalized kinds & empty"
                  , [ ProbeCase "cost: small constr 7 (2 children)" [frameD fSmallDone] (Returns (optionData (summaryD <$> finalizedSummaryM fSmallDone)))
                    , ProbeCase "cost: large constr (2 children)" [frameD fLargeDone] (Returns (optionData (summaryD <$> finalizedSummaryM fLargeDone)))
                    , ProbeCase "cost: list (3 children)" [frameD fListDone] (Returns (optionData (summaryD <$> finalizedSummaryM fListDone)))
                    , ProbeCase "cost: map (2 pairs)" [frameD fMapDone] (Returns (optionData (summaryD <$> finalizedSummaryM fMapDone)))
                    , ProbeCase "empty small constr 127" [frameD fSmall127] (Returns (optionData (summaryD <$> finalizedSummaryM fSmall127)))
                    , ProbeCase "empty large constr" [frameD fLarge0] (Returns (optionData (summaryD <$> finalizedSummaryM fLarge0)))
                    , ProbeCase "empty list" [frameD fList0] (Returns (optionData (summaryD <$> finalizedSummaryM fList0)))
                    , ProbeCase "empty map (0 expected)" [frameD fMap0Empty] (Returns (optionData (summaryD <$> finalizedSummaryM fMap0Empty)))
                    ]
                  )
                , ( "incomplete & malformed (None)"
                  , [ ProbeCase "unfolded list frame" [frameD fList3] (Returns (optionData Nothing))
                    , ProbeCase "partially folded list frame" [frameD fListFold1] (Returns (optionData Nothing))
                    , ProbeCase "empty map expecting 4 children" [frameD fMap4] (Returns (optionData Nothing))
                    , ProbeCase "partially attached map frame (2 of 4)" [frameD fMap4Partial] (Returns (optionData Nothing))
                    , ProbeCase "attached but unfolded map frame" [frameD fMap4Full] (Returns (optionData Nothing))
                    , ProbeCase "partially folded map frame (1 of 2)" [frameD fMapFold1] (Returns (optionData Nothing))
                    , ProbeCase "malformed frame" [frameD (fListDone {dfKind = 9})] (Returns (optionData Nothing))
                    ]
                  )
                ]
            ]
