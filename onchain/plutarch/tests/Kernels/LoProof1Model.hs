{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell oracle & fixture builders for @K127-lo-proof@
(@lane-k-lo-proof1@: "Midgard.Lib.LedgerOutput.Proof.Raw",
"Midgard.Lib.LedgerOutput.Proof.Control",
"Midgard.Lib.LedgerOutput.Proof.Stages", and
"Midgard.Lib.LedgerOutput.Proof.Descriptor").
-}
module Kernels.LoProof1Model (
  hx,
  h32,
  h28,
  blake256,
  boolD,
  optD,
  serialiseD,
  deserialiseD,
  minimalHead,
  cborUint,
  cborInt,
  cborBytes,
  cborArr,
  encodeRawItemM,
  encodeRawFrameM,
  initChaining224,
  blake224FinalCV,
  blake224Digest,
  peaksOfM,
  frontierCommitmentM,
  hashChunkM,
  boundedItemCommitmentM,
  chunkProofAt,
  assetLeafHashM,
  SumM (..),
  SeqM (..),
  sumD,
  sumWireD,
  seqD,
  seqWireD,
  emptyListSeqM,
  emptyPairSeqM,
  mapSumM,
  factDigestM,
  longTerminalCbor,
  entProtAddr,
  entUnprotAddr,
  baseUnprotAddr,
  noRefOutput,
  smallRefOutput,
  smallDatumOutput,
  nativeScriptPayload,
  nativeRefOutput,
  assetPol1,
  multiAssetOutput,
  baseAddrOutput,
  mkScanCtrl,
  initialScanCtrl,
  mkValueCtrl,
  mkTraverseTerminalCtrl,
  mkBlake224Ctrl,
  mkNativeCtrl,
  mkSpanWin,
  mkProofCtrl,
  noRefFixture,
  smallRefFixture,
  smallDatumFixture,
  nativeRefFixture,
  baseAddrFixture,
  withAllFacts,
) where

import Codec.CBOR.Decoding qualified as D
import Codec.CBOR.Read qualified as Read
import Data.Bits (rotateR, shiftL, shiftR, testBit, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as LBS
import Data.Word (Word64, Word8)
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Basic byte/hex/hash helpers --------------------------------------------------

hx :: ByteString -> ByteString
hx s = case Base16.decode s of
  Right b -> b
  Left err -> error ("hx: bad hex: " <> err)

h32 :: Word8 -> ByteString
h32 w = BS.replicate 32 w

h28 :: Word8 -> ByteString
h28 w = BS.replicate 28 w

blake256 :: ByteString -> ByteString
blake256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

boolD :: Bool -> Data
boolD b = Constr (if b then 1 else 0) []

optD :: Maybe Data -> Data
optD = maybe (Constr 1 []) (\x -> Constr 0 [x])

-- Plutus Data CBOR serialisation/deserialisation -------------------------------

serialiseD :: Data -> ByteString
serialiseD = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.toBuiltin

deserialiseD :: ByteString -> Data
deserialiseD bs = case Read.deserialiseFromBytes decodePlutusData (LBS.fromStrict bs) of
  Right (rest, d) | LBS.null rest -> d
  Right _ -> error "deserialiseD: trailing bytes"
  Left err -> error ("deserialiseD: " <> show err)

decodePlutusData :: D.Decoder s Data
decodePlutusData = do
  tk <- D.peekTokenType
  case tk of
    D.TypeUInt -> I <$> D.decodeInteger
    D.TypeUInt64 -> I <$> D.decodeInteger
    D.TypeNInt -> I <$> D.decodeInteger
    D.TypeNInt64 -> I <$> D.decodeInteger
    D.TypeInteger -> I <$> D.decodeInteger
    D.TypeBytes -> B <$> D.decodeBytes
    D.TypeBytesIndef -> B <$> (D.decodeBytesIndef >> goBytes [])
    D.TypeListLen -> do
      n <- D.decodeListLen
      List <$> sequence (replicate n decodePlutusData)
    D.TypeListLen64 -> do
      n <- D.decodeListLen
      List <$> sequence (replicate n decodePlutusData)
    D.TypeListLenIndef -> List <$> (D.decodeListLenIndef >> goList [])
    D.TypeMapLen -> do
      n <- D.decodeMapLen
      Map <$> sequence (replicate n ((,) <$> decodePlutusData <*> decodePlutusData))
    D.TypeMapLenIndef -> Map <$> (D.decodeMapLenIndef >> goMap [])
    D.TypeTag -> decodeTagged
    D.TypeTag64 -> decodeTagged
    other -> fail ("decodePlutusData: unexpected token " <> show other)
  where
    goBytes acc = do
      done <- D.decodeBreakOr
      if done then pure (BS.concat (reverse acc)) else D.decodeBytes >>= \c -> goBytes (c : acc)
    goList acc = do
      done <- D.decodeBreakOr
      if done then pure (reverse acc) else decodePlutusData >>= \x -> goList (x : acc)
    goMap acc = do
      done <- D.decodeBreakOr
      if done then pure (reverse acc) else ((,) <$> decodePlutusData <*> decodePlutusData) >>= \p -> goMap (p : acc)
    decodeTagged = do
      tag <- D.decodeTag64
      case tag of
        2 -> I <$> decodeBignumPos
        3 -> I . (\n -> -1 - n) <$> decodeBignumPos
        102 -> do
          _ <- D.decodeListLen
          c <- D.decodeInteger
          fs <- decodeDataList
          pure (Constr c fs)
        _
          | tag >= 121 && tag <= 127 -> Constr (toInteger (tag - 121)) <$> decodeDataList
          | tag >= 1280 && tag <= 1400 -> Constr (toInteger (tag - 1280 + 7)) <$> decodeDataList
          | otherwise -> fail ("decodePlutusData: unexpected tag " <> show tag)
    decodeBignumPos = do
      bs <- D.decodeBytes
      pure (BS.foldl' (\acc b -> acc * 256 + toInteger b) 0 bs)
    decodeDataList = do
      tk <- D.peekTokenType
      case tk of
        D.TypeListLen -> D.decodeListLen >>= \n -> sequence (replicate n decodePlutusData)
        D.TypeListLenIndef -> D.decodeListLenIndef >> goList []
        _ -> fail "decodeDataList: expected list"

-- Minimal CBOR heads & raw item codec ------------------------------------------

minimalHead :: Word8 -> Integer -> ByteString
minimalHead major n
  | n < 0 = error "minimalHead: negative"
  | n <= 23 = BS.singleton (major * 32 + fromInteger n)
  | n <= 0xff = BS.pack [major * 32 + 24, fromInteger n]
  | n <= 0xffff = BS.pack [major * 32 + 25, fromInteger (n `shiftR` 8), fromInteger (n .&. 0xff)]
  | n <= 0xffffffff =
      BS.pack
        [ major * 32 + 26
        , fromInteger (n `shiftR` 24)
        , fromInteger ((n `shiftR` 16) .&. 0xff)
        , fromInteger ((n `shiftR` 8) .&. 0xff)
        , fromInteger (n .&. 0xff)
        ]
  | n < 18_446_744_073_709_551_616 =
      BS.pack $ (major * 32 + 27) : [fromInteger ((n `shiftR` (8 * i)) .&. 0xff) | i <- [7, 6 .. 0]]
  | otherwise = error "minimalHead: >= 2^64"

cborUint :: Integer -> ByteString
cborUint = minimalHead 0

cborInt :: Integer -> ByteString
cborInt n
  | n >= 0 && n < 18_446_744_073_709_551_616 = minimalHead 0 n
  | n < 0 && n >= -18_446_744_073_709_551_616 = minimalHead 1 (-1 - n)
  | otherwise = serialiseD (I n)

cborBytes :: ByteString -> ByteString
cborBytes bs = minimalHead 2 (toInteger (BS.length bs)) <> bs

cborArr :: [ByteString] -> ByteString
cborArr xs = minimalHead 4 (toInteger (length xs)) <> BS.concat xs

encodeRawItemM :: Data -> ByteString
encodeRawItemM = \case
  Constr 1 [] -> "\xd8\x7a\x80"
  Constr 0 [v] -> "\xd8\x79\x9f" <> encodeRawItemM v <> "\xff"
  Constr {} -> error "encodeRawItemM: bad constr"
  Map _ -> error "encodeRawItemM: map"
  List xs -> minimalHead 4 (toInteger (length xs)) <> BS.concat (fmap encodeRawItemM xs)
  I n -> serialiseD (I n)
  B bs -> serialiseD (B bs)

encodeRawFrameM :: [Data] -> ByteString
encodeRawFrameM xs = "\x91" <> BS.concat (fmap encodeRawItemM xs)

-- Independent Blake2b-512 compression oracle (for Blake2b-224 traces) ----------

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

initChaining224 :: ByteString
initChaining224 =
  let p0 = 0x01010000 + 28 :: Word64
   in wordsToBS ((head ivWords `xor` p0) : tail ivWords)

mixG :: Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> Word64 -> (Word64, Word64, Word64, Word64)
mixG a0 b0 c0 d0 x y =
  let a1 = a0 + b0 + x
      d1 = rotateR (d0 `xor` a1) 32
      c1 = c0 + d1
      b1 = rotateR (b0 `xor` c1) 24
      a2 = a1 + b1 + y
      d2 = rotateR (d1 `xor` a2) 16
      c2 = c1 + d2
      b2 = rotateR (b1 `xor` c2) 63
   in (a2, b2, c2, d2)

setIdx :: Int -> a -> [a] -> [a]
setIdx i v xs = take i xs <> [v] <> drop (i + 1) xs

applyRoundM :: [Word64] -> [Word64] -> Int -> [Word64]
applyRoundM v0 m rnd =
  let s = sigmaM !! (rnd `mod` 10)
      step (ia, ib, ic, id', ix, iy) v =
        let (na, nb, nc, nd) = mixG (v !! ia) (v !! ib) (v !! ic) (v !! id') (m !! (s !! ix)) (m !! (s !! iy))
         in setIdx ia na (setIdx ib nb (setIdx ic nc (setIdx id' nd v)))
   in foldl
        (flip step)
        v0
        [ (0, 4, 8, 12, 0, 1)
        , (1, 5, 9, 13, 2, 3)
        , (2, 6, 10, 14, 4, 5)
        , (3, 7, 11, 15, 6, 7)
        , (0, 5, 10, 15, 8, 9)
        , (1, 6, 11, 12, 10, 11)
        , (2, 7, 8, 13, 12, 13)
        , (3, 4, 9, 14, 14, 15)
        ]

compressBlock224 :: ByteString -> ByteString -> Integer -> Bool -> ByteString
compressBlock224 cv paddedBlock compressed isFinal =
  let h = bsToWords cv
      m = bsToWords paddedBlock
      t0 = fromInteger (compressed .&. 0xffffffffffffffff) :: Word64
      t1 = fromInteger (compressed `shiftR` 64) :: Word64
      vInit =
        h
          <> [ ivWords !! 0
             , ivWords !! 1
             , ivWords !! 2
             , ivWords !! 3
             , (ivWords !! 4) `xor` t0
             , (ivWords !! 5) `xor` t1
             , if isFinal then (ivWords !! 6) `xor` 0xffffffffffffffff else ivWords !! 6
             , ivWords !! 7
             ]
      vFinal = foldl (\v r -> applyRoundM v m r) vInit [0 .. 11]
      hOut = [h !! i `xor` (vFinal !! i) `xor` (vFinal !! (i + 8)) | i <- [0 .. 7]]
   in wordsToBS hOut

blake224FinalCV :: ByteString -> ByteString
blake224FinalCV msg
  | BS.null msg = compressBlock224 initChaining224 (BS.replicate 128 0) 0 True
  | otherwise = go initChaining224 0 msg
  where
    go cv acc remBs
      | BS.length remBs <= 128 =
          let padded = remBs <> BS.replicate (128 - BS.length remBs) 0
           in compressBlock224 cv padded (acc + toInteger (BS.length remBs)) True
      | otherwise =
          let (blk, rest) = BS.splitAt 128 remBs
              nextCv = compressBlock224 cv blk (acc + 128) False
           in go nextCv (acc + 128) rest

blake224Digest :: ByteString -> ByteString
blake224Digest = BS.take 28 . blake224FinalCV

-- Independent Merkle frontier & BoundedItem model ------------------------------

chunkBytesM :: Int
chunkBytesM = 4095

branchHashM :: ByteString -> ByteString -> ByteString
branchHashM l r = blake256 ("MidgardValidationMerkleBranchV1" <> l <> r)

fullTreeM :: [ByteString] -> ByteString
fullTreeM [x] = x
fullTreeM xs = let (l, r) = splitAt (length xs `div` 2) xs in branchHashM (fullTreeM l) (fullTreeM r)

peaksOfM :: [ByteString] -> [(Integer, ByteString)]
peaksOfM leaves = reverse (go 31 leaves)
  where
    go :: Int -> [ByteString] -> [(Integer, ByteString)]
    go h rest
      | h < 0 = []
      | testBit (length leaves) h =
          let (mine, others) = splitAt (1 `shiftL` h) rest
           in (toInteger h, fullTreeM mine) : go (h - 1) others
      | otherwise = go (h - 1) rest

frontierCommitmentM :: Integer -> [(Integer, ByteString)] -> ByteString
frontierCommitmentM cnt peaks =
  blake256
    ( "MidgardValidationMerkleFrontierV1"
        <> cborUint cnt
        <> minimalHead 4 (toInteger (length peaks))
        <> BS.concat ["\x82" <> cborUint h <> cborBytes hsh | (h, hsh) <- peaks]
    )

hashChunkM :: Integer -> Integer -> Integer -> ByteString -> ByteString
hashChunkM fieldIdx itemIdx chunkIdx chunkBs =
  blake256
    ( "MidgardBoundedItemChunkV1\x85\x01"
        <> cborUint fieldIdx
        <> cborUint itemIdx
        <> cborUint chunkIdx
        <> cborBytes chunkBs
    )

splitChunks :: ByteString -> [ByteString]
splitChunks bs
  | BS.null bs = [BS.empty]
  | otherwise = go bs
  where
    go r
      | BS.null r = []
      | otherwise = let (c, rest) = BS.splitAt chunkBytesM r in c : go rest

boundedItemCommitmentM :: Integer -> Integer -> ByteString -> (ByteString, [(Integer, ByteString)], [ByteString])
boundedItemCommitmentM fieldIdx itemIdx bs =
  let chunks = splitChunks bs
      leaves = [hashChunkM fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      peaks = peaksOfM leaves
      fComm = frontierCommitmentM (toInteger (length leaves)) peaks
      comm =
        blake256
          ( "MidgardBoundedItemCommitmentV1\x85\x01"
              <> cborUint fieldIdx
              <> cborUint itemIdx
              <> cborUint (toInteger (BS.length bs))
              <> "\x58\x20"
              <> fComm
          )
   in (comm, peaks, chunks)

peakData :: (Integer, ByteString) -> Data
peakData (h, hsh) = Constr 0 [I h, B hsh]

peakWireData :: (Integer, ByteString) -> Data
peakWireData (h, hsh) = List [I h, B hsh]

-- | Build @ChunkProofV1@ for 1-chunk or 2-chunk items.
chunkProofAt :: Integer -> Integer -> ByteString -> Int -> Data
chunkProofAt fieldIdx itemIdx bs idx =
  let (_, peaks, chunks) = boundedItemCommitmentM fieldIdx itemIdx bs
      leaves = [hashChunkM fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      sibs = case length chunks of
        1 -> []
        2 -> [leaves !! (1 - idx)]
        _ -> error "chunkProofAt: supports 1 or 2 chunks"
   in Constr
        0
        [ I 1
        , I fieldIdx
        , I itemIdx
        , I (toInteger (BS.length bs))
        , I (toInteger idx)
        , B (chunks !! idx)
        , List (fmap peakData peaks)
        , List (fmap B sibs)
        ]

assetLeafHashM :: ByteString -> ByteString -> Integer -> ByteString
assetLeafHashM pol name qty =
  blake256 ("MidgardLedgerOutputAssetLeafV1\x83\x58\x1c" <> pol <> cborBytes name <> cborUint qty)

-- Independent DataSummaryV1 model ----------------------------------------------

data SumM = SumM {smRoot :: ByteString, smCbor :: Integer, smMem :: Integer}
  deriving stock (Eq, Show)

data SeqM = SeqM {sqRoot :: ByteString, sqLen :: Integer, sqCbor :: Integer, sqMem :: Integer}
  deriving stock (Eq, Show)

sumD :: SumM -> Data
sumD s = Constr 0 [B (smRoot s), I (smCbor s), I (smMem s)]

sumWireD :: SumM -> Data
sumWireD s = List [B (smRoot s), I (smCbor s), I (smMem s)]

seqD :: SeqM -> Data
seqD q = Constr 0 [B (sqRoot q), I (sqLen q), I (sqCbor q), I (sqMem q)]

seqWireD :: SeqM -> Data
seqWireD q = List [B (sqRoot q), I (sqLen q), I (sqCbor q), I (sqMem q)]

emptyDataListRootM, emptyDataPairRootM :: ByteString
emptyDataListRootM = blake256 "MidgardCekDataListNodeV1\x80"
emptyDataPairRootM = blake256 "MidgardCekDataPairNodeV1\x80"

emptyListSeqM, emptyPairSeqM :: SeqM
emptyListSeqM = SeqM emptyDataListRootM 0 0 0
emptyPairSeqM = SeqM emptyDataPairRootM 0 0 0

prependListM :: SumM -> SeqM -> SeqM
prependListM s q =
  let l = sqLen q + 1
      c = smCbor s + sqCbor q
      m = smMem s + sqMem q
      r =
        blake256
          ( "MidgardCekDataListNodeV1\x87\x58\x20"
              <> smRoot s
              <> cborUint (smCbor s)
              <> cborUint (smMem s)
              <> "\x58\x20"
              <> sqRoot q
              <> cborUint l
              <> cborUint c
              <> cborUint m
          )
   in SeqM r l c m

shortBytesSumM :: ByteString -> SumM
shortBytesSumM bs =
  let n = toInteger (BS.length bs)
      hdrLen = if n < 24 then 1 else 2
      cl = hdrLen + n
      m = 4 + if n == 0 then 1 else (n - 1) `div` 8 + 1
      chunkR = blake256 ("MidgardCekBlobChunkV1" <> cborBytes bs)
      r = blake256 ("MidgardCekDataNodeV1\x85\x05\x58\x20" <> chunkR <> cborUint n <> cborUint cl <> cborUint m)
   in SumM r cl m

smallConstrSumM :: Integer -> SeqM -> SumM
smallConstrSumM tag q =
  let hdr = if tag <= 6 then 2 else 3
      fcl = if sqLen q == 0 then 1 else 2 + sqCbor q
      cl = hdr + fcl
      m = 4 + sqMem q
      r = blake256 ("MidgardCekDataNodeV1\x86\x00" <> cborUint tag <> cborUint (sqLen q) <> "\x58\x20" <> sqRoot q <> cborUint cl <> cborUint m)
   in SumM r cl m

mapSumM :: SeqM -> SumM
mapSumM q =
  let hdr = if sqLen q < 24 then 1 else if sqLen q <= 255 then 2 else 3
      cl = hdr + sqCbor q
      m = 4 + sqMem q
      r = blake256 ("MidgardCekDataNodeV1\x85\x02" <> cborUint (sqLen q) <> "\x58\x20" <> sqRoot q <> cborUint cl <> cborUint m)
   in SumM r cl m

addrSumM :: ByteString -> Bool -> SumM
addrSumM addrBs midgard =
  let hdr = BS.index addrBs 0
      kind = hdr `div` 16
      nib = hdr `mod` 16
      prot = nib >= 8
      payScript = kind == 1 || kind == 3 || kind == 7
      payHash = BS.take 28 (BS.drop 1 addrBs)
      payCred = smallConstrSumM (if payScript then 1 else 0) (prependListM (shortBytesSumM payHash) emptyListSeqM)
      stakeCred =
        if kind < 4
          then
            let stakeScript = kind == 2 || kind == 3
                stakeHash = BS.take 28 (BS.drop 29 addrBs)
                inner = smallConstrSumM (if stakeScript then 1 else 0) (prependListM (shortBytesSumM stakeHash) emptyListSeqM)
             in smallConstrSumM 0 (prependListM (smallConstrSumM 0 (prependListM inner emptyListSeqM)) emptyListSeqM)
          else smallConstrSumM 1 emptyListSeqM
   in smallConstrSumM (if midgard && prot then 1 else 0) (prependListM payCred (prependListM stakeCred emptyListSeqM))

txOutSumM :: ByteString -> Bool -> SumM -> Maybe SumM -> Maybe ByteString -> SumM
txOutSumM addrBs midgard valSum mDat mRefHash =
  let datF = maybe (smallConstrSumM 0 emptyListSeqM) (\d -> smallConstrSumM 2 (prependListM d emptyListSeqM)) mDat
      refF = maybe (smallConstrSumM 1 emptyListSeqM) (\h -> smallConstrSumM 0 (prependListM (shortBytesSumM h) emptyListSeqM)) mRefHash
   in smallConstrSumM
        0
        ( prependListM
            (addrSumM addrBs midgard)
            (prependListM valSum (prependListM datF (prependListM refF emptyListSeqM)))
        )

spendDatumSumM :: Maybe SumM -> SumM
spendDatumSumM = maybe (smallConstrSumM 1 emptyListSeqM) (\d -> smallConstrSumM 0 (prependListM d emptyListSeqM))

-- Commitment descriptor & fact digest oracle -----------------------------------

factDigestM :: [Data] -> ByteString
factDigestM ds = blake256 (serialiseD (List ds))

encodeSummaryCbor :: SumM -> ByteString
encodeSummaryCbor s = "\x83\x58\x20" <> smRoot s <> cborUint (smCbor s) <> cborUint (smMem s)

encodeDescriptorM ::
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  SumM ->
  SumM ->
  SumM ->
  (Data, ByteString)
encodeDescriptorM outIdx totLen itemComm addrBs lov aCnt aFComm valSz rLang rHash rLen rComm cOut mOut cSpend =
  let d =
        Constr
          0
          [ I 1
          , I outIdx
          , I totLen
          , B itemComm
          , B addrBs
          , I lov
          , I aCnt
          , B aFComm
          , I valSz
          , I rLang
          , B rHash
          , I rLen
          , B rComm
          , sumD cOut
          , sumD mOut
          , sumD cSpend
          ]
      bs =
        "\x90\x01"
          <> cborUint outIdx
          <> cborUint totLen
          <> cborBytes itemComm
          <> cborBytes addrBs
          <> cborUint lov
          <> cborUint aCnt
          <> cborBytes aFComm
          <> cborUint valSz
          <> cborInt rLang
          <> cborBytes rHash
          <> cborUint rLen
          <> cborBytes rComm
          <> encodeSummaryCbor cOut
          <> encodeSummaryCbor mOut
          <> encodeSummaryCbor cSpend
   in (d, bs)

-- Control record & wire frame builders -----------------------------------------

-- | Real Aiken golden terminal control from @ledger-output-proof-raw.test.ak:7@.
longTerminalCbor :: ByteString
longTerminalCbor =
  hx "91010600192bf15820df9ca61ac2b387114175c5666592059ef0258587263fc76c7be14b469c8d347b970107192bf10402581d78111111111111111111111111111111111111111111111111111111111a007a1200182e000000581c555555555555555555555555555555555555555555555555555555554040028182015820de4ab123673d8a9958247e2b709508944a6f64a4db4c7208d0a871d3358804c01854191427000319147c191481191770d8799f8701020040845820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba2000000845820bbcb3bff6f87a2005a336b6cb5fe5fbea093815716945279140f31aec8cbaba2000000d8799f835820233bd2aae8185621523dffd5a39f13af90fb3f627b68ace872480fb8855463a818301837ffffd8799f890107185419142719142740d87a80d87a80d8799f8358207606c843941807d21c529dd66924503dd31b7349ffae8b133f300fdeb5cc6eef191427190275ffff02818201582028f935b37d798dd5f68f23fa40e9d9dd02037d6b1e1fa7ad7edfdcb84b63a26cd8799f8901031917711917715840634e9ca63abb532a52c53389db12d1514358f8ff155e3d82c0622098dbdd88d3a54a6646cce0bede0423668a5079fb08595004db249d66dbc8e10681056a775c40004000ffd87a80d87a80d87a80d87a80d87a80d87a80"

-- | Canonical Midgard outputs matching @ledger-output-proof-descriptor.test.ak@.
entProtAddr, entUnprotAddr, baseUnprotAddr :: ByteString
entProtAddr = hx "7811111111111111111111111111111111111111111111111111111111"
entUnprotAddr = hx "6011111111111111111111111111111111111111111111111111111111"
baseUnprotAddr = hx "00" <> h28 0x11 <> h28 0x22

noRefOutput, smallRefOutput, smallDatumOutput, nativeRefOutput, multiAssetOutput, baseAddrOutput :: ByteString
noRefOutput = hx "a200581d7811111111111111111111111111111111111111111111111111111111018200a0"
smallRefOutput = hx "a300581d7811111111111111111111111111111111111111111111111111111111018200a0038203436b6b6b"
smallDatumOutput = hx "a300581d7811111111111111111111111111111111111111111111111111111111018200a00243d87980"
-- Native script: [0, h'<28B 0x22>'] = 32 bytes (82 00 58 1c 22..22), language 0
nativeScriptPayload :: ByteString
nativeScriptPayload = "\x82\x00\x58\x1c" <> h28 0x22
nativeRefOutput =
  hx "a300581d7811111111111111111111111111111111111111111111111111111111018200a00382005820" <> nativeScriptPayload
-- 2,000,000 lovelace + 1 policy 0x55..55 + 1 asset "abc" qty 5
assetPol1 :: ByteString
assetPol1 = h28 0x55
multiAssetOutput =
  "\xa2\x00\x58\x1d" <> entUnprotAddr <> "\x01\x82\x1a\x00\x1e\x84\x80\xa1\x58\x1c" <> assetPol1 <> "\xa1\x43\&abc\x05"
baseAddrOutput =
  "\xa2\x00\x58\x39" <> baseUnprotAddr <> "\x01\x82\x00\xa0"

-- | Build a 23-field @LedgerOutputScanControlV1@ (both Constr Data and Wire List Data).
mkScanCtrl ::
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  Integer ->
  [(Integer, ByteString)] ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  (Data, Data)
mkScanCtrl st cur entries opt addrBs lov vsz pRem aRem pCur prevP curP prevA aCnt peaks dOff dLen payRem rLang rItem rOff rLen =
  let base pks =
        [ I 1
        , I st
        , I cur
        , I entries
        , I opt
        , B addrBs
        , I lov
        , I vsz
        , I pRem
        , I aRem
        , I pCur
        , B prevP
        , B curP
        , B prevA
        , I aCnt
        , List pks
        , I dOff
        , I dLen
        , I payRem
        , I rLang
        , I rItem
        , I rOff
        , I rLen
        ]
   in (Constr 0 (base (fmap peakData peaks)), List (base (fmap peakWireData peaks)))

initialScanCtrl :: (Data, Data)
initialScanCtrl = mkScanCtrl 0 0 0 0 "" 0 0 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0

mkValueCtrl :: Integer -> Integer -> ByteString -> SeqM -> SeqM -> Maybe SumM -> (Data, Data)
mkValueCtrl st aRem curP curA valE mRes =
  let cData = Constr 0 [I 1, I st, I aRem, B curP, seqD curA, seqD valE, optD (fmap sumD mRes)]
      wData = List [I 1, I st, I aRem, B curP, seqWireD curA, seqWireD valE, optD (fmap sumWireD mRes)]
   in (cData, wData)

mkTraverseTerminalCtrl :: Integer -> Integer -> SumM -> (Data, Data)
mkTraverseTerminalCtrl start len resSum =
  let cData = Constr 0 [I 1, I 7, I start, I len, I len, B "", Constr 1 [], Constr 1 [], Constr 0 [sumD resSum]]
      wData = List [I 1, I 7, I start, I len, I len, B "", Constr 1 [], Constr 1 [], Constr 0 [sumWireD resSum]]
   in (cData, wData)

mkBlake224Ctrl :: Integer -> Integer -> Integer -> ByteString -> ByteString -> Integer -> ByteString -> Integer -> (Data, Data)
mkBlake224Ctrl st cur tot cv ab abl wv rnd =
  let fs = [I 1, I st, I cur, I tot, B cv, B ab, I abl, B wv, I rnd]
   in (Constr 0 fs, List fs)

mkNativeCtrl :: Integer -> Integer -> Integer -> Integer -> ByteString -> Integer -> Integer -> (Data, Data)
mkNativeCtrl st start cur end root dep nodes =
  let fs = [I 1, I st, I start, I cur, I end, B root, I dep, I nodes]
   in (Constr 0 fs, List fs)

mkSpanWin :: Integer -> Integer -> ByteString -> (Data, Data)
mkSpanWin s l d = (Constr 0 [I s, I l, B d], List [I s, I l, B d])

-- | Assemble a 17-field @LedgerOutputProofControlV1@ (Constr Data + Wire Frame + CBOR).
mkProofCtrl ::
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  (Data, Data) ->
  Maybe (Data, Data) ->
  Maybe (Data, Data) ->
  Integer ->
  [(Integer, ByteString)] ->
  Maybe (Data, Data) ->
  Maybe (Data, Data) ->
  Maybe (Data, Data) ->
  Maybe ByteString ->
  Maybe ByteString ->
  Maybe ByteString ->
  Maybe ByteString ->
  (Data, [Data], ByteString)
mkProofCtrl st outIdx totLen itemComm (scC, scW) mVal mDat refCnt refPeaks mHash mNat mWin f0 f1 f2 f3 =
  let cData =
        Constr
          0
          [ I 1
          , I st
          , I outIdx
          , I totLen
          , B itemComm
          , scC
          , optD (fmap fst mVal)
          , optD (fmap fst mDat)
          , I refCnt
          , List (fmap peakData refPeaks)
          , optD (fmap fst mHash)
          , optD (fmap fst mNat)
          , optD (fmap fst mWin)
          , optD (fmap B f0)
          , optD (fmap B f1)
          , optD (fmap B f2)
          , optD (fmap B f3)
          ]
      wItems =
        [ I 1
        , I st
        , I outIdx
        , I totLen
        , B itemComm
        , scW
        , optD (fmap snd mVal)
        , optD (fmap snd mDat)
        , I refCnt
        , List (fmap peakWireData refPeaks)
        , optD (fmap snd mHash)
        , optD (fmap snd mNat)
        , optD (fmap snd mWin)
        , optD (fmap B f0)
        , optD (fmap B f1)
        , optD (fmap B f2)
        , optD (fmap B f3)
        ]
   in (cData, wItems, encodeRawFrameM wItems)

-- Complete pre-built terminal fixtures for all output kinds --------------------

-- | Terminal proof + descriptor for @noRefOutput@ (no datum, no ref script, protected enterprise addr).
noRefFixture :: (Data, [Data], ByteString, Data, ByteString, SumM)
noRefFixture =
  let outLen = toInteger (BS.length noRefOutput)
      (comm, _, _) = boundedItemCommitmentM 2 0 noRefOutput
      scanT = mkScanCtrl 7 outLen 2 0 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      cOut = txOutSumM entProtAddr False valSum Nothing Nothing
      mOut = txOutSumM entProtAddr True valSum Nothing Nothing
      cSpend = spendDatumSumM Nothing
      (descD, descCbor) =
        encodeDescriptorM 0 outLen comm entProtAddr 0 0 (frontierCommitmentM 0 []) 1 (-1) "" 0 "" cOut mOut cSpend
      (cD, wF, cbor) = mkProofCtrl 6 0 outLen comm scanT (Just valT) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
   in (cD, wF, cbor, descD, descCbor, valSum)

-- | Terminal proof + descriptor for @smallRefOutput@ (Plutus V3 ref script @6b6b6b@).
smallRefFixture :: (Data, [Data], ByteString, Data, ByteString, SumM, ByteString, [(Integer, ByteString)])
smallRefFixture =
  let outLen = toInteger (BS.length smallRefOutput)
      -- a3 (1) 00 581d <29B> (32) 01 82 00 a0 (37) 03 (38) 82 03 43 (41) 6b6b6b (44)
      -- reference_script_item_offset = 38 (at 0x82), offset = 41 (at 6b6b6b), len = 3
      (comm, _, _) = boundedItemCommitmentM 2 0 smallRefOutput
      scanT = mkScanCtrl 7 outLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 3 38 41 3
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      refItemSlice = BS.drop 38 smallRefOutput
      (refComm, refPeaks, _) = boundedItemCommitmentM 2 0 refItemSlice
      hashMsg = "\x03\x6b\x6b\x6b"
      cvFinal = blake224FinalCV hashMsg
      refDigest = BS.take 28 cvFinal
      hashT = mkBlake224Ctrl 3 4 4 cvFinal "" 0 "" 0
      cOut = txOutSumM entProtAddr False valSum Nothing (Just refDigest)
      mOut = txOutSumM entProtAddr True valSum Nothing (Just refDigest)
      cSpend = spendDatumSumM Nothing
      (descD, descCbor) =
        encodeDescriptorM 0 outLen comm entProtAddr 0 0 (frontierCommitmentM 0 []) 1 3 refDigest 6 refComm cOut mOut cSpend
      (cD, wF, cbor) = mkProofCtrl 6 0 outLen comm scanT (Just valT) Nothing 1 refPeaks (Just hashT) Nothing Nothing Nothing Nothing Nothing Nothing
   in (cD, wF, cbor, descD, descCbor, valSum, refDigest, refPeaks)

-- | Terminal proof + descriptor for @smallDatumOutput@ (inline datum @Constr 0 []@ = @d87980@).
smallDatumFixture :: (Data, [Data], ByteString, Data, ByteString, SumM, SumM)
smallDatumFixture =
  let outLen = toInteger (BS.length smallDatumOutput)
      -- a3 (1) 00 581d <29B> (32) 01 82 00 a0 (37) 02 (38) 43 (39) d87980 (42)
      -- datum_offset = 39, datum_length = 3
      (comm, _, _) = boundedItemCommitmentM 2 0 smallDatumOutput
      scanT = mkScanCtrl 7 outLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] 39 3 0 (-1) (-1) (-1) 0
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      datSum = smallConstrSumM 0 emptyListSeqM
      datT = mkTraverseTerminalCtrl 39 3 datSum
      cOut = txOutSumM entProtAddr False valSum (Just datSum) Nothing
      mOut = txOutSumM entProtAddr True valSum (Just datSum) Nothing
      cSpend = spendDatumSumM (Just datSum)
      (descD, descCbor) =
        encodeDescriptorM 0 outLen comm entProtAddr 0 0 (frontierCommitmentM 0 []) 1 (-1) "" 0 "" cOut mOut cSpend
      (cD, wF, cbor) = mkProofCtrl 6 0 outLen comm scanT (Just valT) (Just datT) 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
   in (cD, wF, cbor, descD, descCbor, valSum, datSum)

-- | Terminal proof + descriptor for @nativeRefOutput@ (language 0 native Sig script).
nativeRefFixture :: (Data, [Data], ByteString, Data, ByteString, SumM)
nativeRefFixture =
  let outLen = toInteger (BS.length nativeRefOutput)
      -- a3 (1) 00 581d <29B> (32) 01 82 00 a0 (37) 03 (38) 82 00 58 20 (42) <32B> (74)
      (comm, _, _) = boundedItemCommitmentM 2 0 nativeRefOutput
      scanT = mkScanCtrl 7 outLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 0 38 42 32
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      refItemSlice = BS.drop 38 nativeRefOutput
      (refComm, refPeaks, _) = boundedItemCommitmentM 2 0 refItemSlice
      hashMsg = "\x00" <> nativeScriptPayload
      cvFinal = blake224FinalCV hashMsg
      refDigest = BS.take 28 cvFinal
      hashT = mkBlake224Ctrl 3 33 33 cvFinal "" 0 "" 0
      natT = mkNativeCtrl 3 42 74 74 "" 0 1
      cOut = txOutSumM entProtAddr False valSum Nothing (Just refDigest)
      mOut = txOutSumM entProtAddr True valSum Nothing (Just refDigest)
      cSpend = spendDatumSumM Nothing
      (descD, descCbor) =
        encodeDescriptorM 0 outLen comm entProtAddr 0 0 (frontierCommitmentM 0 []) 1 0 refDigest 36 refComm cOut mOut cSpend
      (cD, wF, cbor) = mkProofCtrl 6 0 outLen comm scanT (Just valT) Nothing 1 refPeaks (Just hashT) (Just natT) Nothing Nothing Nothing Nothing Nothing
   in (cD, wF, cbor, descD, descCbor, valSum)

-- | Terminal proof + descriptor for @baseAddrOutput@ (unprotected 57-byte base addr).
baseAddrFixture :: (Data, [Data], ByteString, Data, ByteString, SumM)
baseAddrFixture =
  let outLen = toInteger (BS.length baseAddrOutput)
      (comm, _, _) = boundedItemCommitmentM 2 0 baseAddrOutput
      scanT = mkScanCtrl 7 outLen 2 0 baseUnprotAddr 0 1 0 0 0 "" "" "" 0 [] (-1) 0 0 (-1) (-1) (-1) 0
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      cOut = txOutSumM baseUnprotAddr False valSum Nothing Nothing
      mOut = txOutSumM baseUnprotAddr True valSum Nothing Nothing
      cSpend = spendDatumSumM Nothing
      (descD, descCbor) =
        encodeDescriptorM 0 outLen comm baseUnprotAddr 0 0 (frontierCommitmentM 0 []) 1 (-1) "" 0 "" cOut mOut cSpend
      (cD, wF, cbor) = mkProofCtrl 6 0 outLen comm scanT (Just valT) Nothing 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
   in (cD, wF, cbor, descD, descCbor, valSum)

-- | Attach all 4 facts (roles 2, 3, 1, 0) onto a terminal proof control.
withAllFacts ::
  [Data] ->
  ByteString ->
  Data ->
  Data ->
  SumM ->
  Maybe SumM ->
  (Data, [Data], ByteString, ByteString, ByteString, ByteString, ByteString)
withAllFacts wItems descCbor descD cData valSum mDat =
  let f2 = factDigestM [optD (fmap sumD mDat)]
      f3 = factDigestM [sumD valSum]
      f1 = case descD of
        Constr 0 fs -> factDigestM [fs !! 9, fs !! 10, fs !! 11, fs !! 12]
        _ -> error "withAllFacts: bad descD"
      f0 = factDigestM [B descCbor]
      wWith =
        take 13 wItems
          <> [Constr 0 [B f0], Constr 0 [B f1], Constr 0 [B f2], Constr 0 [B f3]]
      cWith = case cData of
        Constr 0 fs ->
          Constr 0 (take 13 fs <> [Constr 0 [B f0], Constr 0 [B f1], Constr 0 [B f2], Constr 0 [B f3]])
        _ -> error "withAllFacts: bad cData"
   in (cWith, wWith, encodeRawFrameM wWith, f0, f1, f2, f3)
