{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell oracle & fixture builders for @lane-p-vt-lo-datum@
(K128 + P129 + P130 + 3: 18 ledger-output-proof datum/scalar/span yield
validators / 36 handlers).
-}
module Validators.FaultProofs.ValidationTraceLoDatumModel (
  -- * Yield transaction builders
  dispatcherHash,
  otherDispatcherHash,
  yieldCred,
  dispatcherListD,
  mkYieldTxRaw,
  mkElseCases,

  -- * Blake2b-256 & SourceBlob / scalar control builders
  initChaining256,
  blake256InitWorking,
  blake256FinalCV,
  blobChunkHashM,
  mkBlake256Ctrl,
  mkBlobFrontier,
  mkSourceBlobCtrl,
  mkIntScalarCtrl,
  mkBytesScalarCtrl,
  scalarClaimD,

  -- * DataSummary & DataFrame builders
  intSumM,
  bytesSumM,
  smallConstrSumM,
  largeConstrSumM,
  prependPairM,
  DataFrameM (..),
  frameD,
  hashFrameM,
  childLeafHashM,
  initialSmallConstrFrameM,
  initialLargeConstrFrameM,
  initialListFrameM,
  initialMapFrameM,
  appendChildM,
  foldListChildM,
  foldMapPairM,

  -- * Traverse & LOP frame builders
  travWireD,
  mkLopDatumFrame,
  mkLopDatumFrameWithRef,
  withSpanWindowFrame,
  datumWitnessD,
  spanAttachWitnessD,

  -- * Concrete outputs
  largeConstrDatumOut,
  emptyLargeConstrDatumOut,
  bytesDatumOut,
  emptyBytesDatumOut,
  indefBytesDatumOut,
  indefBignumDatumOut,
  smallConstrDatumOut,
  smallConstr7DatumOut,
  listDatumOut,
  emptyListDatumOut,
  mapDatumOut,
  emptyMapDatumOut,
  datumWithRefOut,
) where

import Data.Bits (rotateR, shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word64)
import Kernels.LoProof1Model (
  SeqM (..),
  SumM (..),
  blake256,
  boundedItemCommitmentM,
  cborBytes,
  cborUint,
  emptyListSeqM,
  emptyPairSeqM,
  encodeRawFrameM,
  entProtAddr,
  h28,
  hx,
  mapSumM,
  minimalHead,
  mkProofCtrl,
  mkScanCtrl,
  mkValueCtrl,
  optD,
  peaksOfM,
  sumWireD,
 )
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import Testing.Differential (Case (..), Expect (..))
import Testing.Tx (
  Tx (..),
  adaValue,
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
 )

-- Yield transaction builders ---------------------------------------------------

dispatcherHash, otherDispatcherHash :: ScriptHash
dispatcherHash = ScriptHash (toBuiltin (h28 0xa1))
otherDispatcherHash = ScriptHash (toBuiltin (h28 0xa2))

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin (h28 0xb1)))

dispatcherListD :: Data
dispatcherListD = List [B (h28 0xa1)]

mkDispInput :: TxOutRef -> ScriptHash -> OutputDatum -> TxInInfo
mkDispInput ref sh outDat =
  TxInInfo
    { txInInfoOutRef = ref
    , txInInfoResolved =
        TxOut
          { txOutAddress = Address (ScriptCredential sh) Nothing
          , txOutValue = adaValue 2_000_000
          , txOutDatum = outDat
          , txOutReferenceScript = Nothing
          }
    }

mkYieldTxRaw ::
  String ->
  Expect ->
  [Data] ->
  [(TxOutRef, ScriptHash, OutputDatum, Data)] ->
  Data ->
  Case
mkYieldTxRaw lbl ex ps dispIns wdrlRed =
  let ins = [mkDispInput r sh od | (r, sh, od, _) <- dispIns]
      spendReds = [(Spending r, rd) | (r, _, _, rd) <- dispIns]
      tx =
        emptyTx
          { inputs = ins
          , withdrawals = [(yieldCred, 0)]
          , redeemers = spendReds <> [(Rewarding yieldCred, wdrlRed)]
          }
   in Case
        { name = lbl
        , params = ps
        , scriptContext = rewardingContext tx yieldCred
        , expect = ex
        }

-- | Standard `.else` rejection cases (spending & minting) for every yield validator.
mkElseCases :: [Case]
mkElseCases =
  let ref0 = TxOutRef (TxId (toBuiltin (BS.replicate 32 0x41))) 0
      cs = CurrencySymbol (toBuiltin (h28 0xc1))
      spendTx =
        emptyTx
          { inputs = [mkDispInput ref0 dispatcherHash (OutputDatum (Datum (dataToBuiltinData (Constr 0 []))))]
          , redeemers = [(Spending ref0, Constr 0 [])]
          }
      mintTx =
        emptyTx
          { mint = [(cs, TokenName (toBuiltin ("t" :: ByteString)), 1)]
          , redeemers = [(Minting cs, Constr 0 [])]
          }
   in [ Case "else: spending rejected" [dispatcherListD] (spendingContext spendTx ref0) Reject
      , Case "else: minting rejected" [dispatcherListD] (mintingContext mintTx cs) Reject
      ]

-- Independent Blake2b-256 compression oracle -----------------------------------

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
  let p0 = 0x01010000 + 32 :: Word64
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

blake256InitWorking :: ByteString -> Integer -> Bool -> ByteString
blake256InitWorking cv compressed isFinal =
  let h = bsToWords cv
      t0 = fromInteger (compressed .&. 0xffffffffffffffff) :: Word64
      t1 = fromInteger (compressed `shiftR` 64) :: Word64
   in wordsToBS $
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

compressBlock256 :: ByteString -> ByteString -> Integer -> Bool -> ByteString
compressBlock256 cv paddedBlock compressed isFinal =
  let h = bsToWords cv
      m = bsToWords paddedBlock
      vInit = bsToWords (blake256InitWorking cv compressed isFinal)
      vFinal = foldl (\v r -> applyRoundM v m r) vInit [0 .. 11]
      hOut = [h !! i `xor` (vFinal !! i) `xor` (vFinal !! (i + 8)) | i <- [0 .. 7]]
   in wordsToBS hOut

blake256FinalCV :: ByteString -> ByteString
blake256FinalCV msg
  | BS.null msg = compressBlock256 initChaining256 (BS.replicate 128 0) 0 True
  | otherwise = go initChaining256 0 msg
  where
    go cv acc remBs
      | BS.length remBs <= 128 =
          let padded = remBs <> BS.replicate (128 - BS.length remBs) 0
           in compressBlock256 cv padded (acc + toInteger (BS.length remBs)) True
      | otherwise =
          let (blk, rest) = BS.splitAt 128 remBs
              nextCv = compressBlock256 cv blk (acc + 128) False
           in go nextCv (acc + 128) rest

-- SourceBlob & scalar control builders -----------------------------------------

blobChunkHashM :: ByteString -> ByteString
blobChunkHashM bs = blake256 ("MidgardCekBlobChunkV1" <> cborBytes bs)

mkBlake256Ctrl :: Integer -> Integer -> Integer -> ByteString -> ByteString -> Integer -> ByteString -> Integer -> (Data, Data)
mkBlake256Ctrl st cur tot cv ab abl wv rnd =
  let fs = [I 1, I st, I cur, I tot, B cv, B ab, I abl, B wv, I rnd]
   in (Constr 0 fs, List fs)

mkBlobFrontier :: Integer -> Integer -> [(Integer, ByteString, Integer)] -> (Data, Data)
mkBlobFrontier cnt bl pks =
  let cPeaks = [Constr 0 [I h, B r, I l] | (h, r, l) <- pks]
      wPeaks = [List [I h, B r, I l] | (h, r, l) <- pks]
   in (Constr 0 [I cnt, I bl, List cPeaks], List [I 1, I cnt, I bl, List wPeaks])

mkSourceBlobCtrl :: Integer -> Integer -> Integer -> (Data, Data) -> Maybe (Data, Data) -> (Data, Data)
mkSourceBlobCtrl st start len (fC, fW) mHash =
  let cD = Constr 0 [I 1, I st, I start, I len, fC, optD (fmap fst mHash)]
      wD = List [I 1, I st, I start, I len, fW, optD (fmap snd mHash)]
   in (cD, wD)

mkIntScalarCtrl :: Integer -> Integer -> Integer -> Integer -> Maybe (Data, Data) -> (Data, Data)
mkIntScalarCtrl st start len mem mBlob =
  let cD = Constr 0 [I 1, I st, I start, I len, I mem, optD (fmap fst mBlob)]
      wD = List [I 1, I st, I start, I len, I mem, optD (fmap snd mBlob)]
   in (cD, wD)

mkBytesScalarCtrl :: Integer -> Integer -> Integer -> Integer -> Maybe (Data, Data) -> (Data, Data)
mkBytesScalarCtrl st start len bLen mBlob =
  let cD = Constr 0 [I 1, I st, I start, I len, I bLen, optD (fmap fst mBlob)]
      wD = List [I 1, I st, I start, I len, I bLen, optD (fmap snd mBlob)]
   in (cD, wD)

scalarClaimD :: Integer -> Integer -> Integer -> ByteString -> Data -> Data
scalarClaimD start len off root scalarC =
  Constr 0 [I start, I len, I off, B root, scalarC]

-- DataSummary & DataFrame builders ---------------------------------------------

intSumM :: ByteString -> Integer -> SumM
intSumM cborBs mem =
  let r = blobChunkHashM cborBs
      cl = toInteger (BS.length cborBs)
      root = blake256 ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> r <> cborUint cl <> cborUint mem)
   in SumM root cl mem

bytesSumM :: ByteString -> SumM
bytesSumM bs =
  let n = toInteger (BS.length bs)
      cl
        | n <= 64 = (if n < 24 then 1 else 2) + n
        | otherwise =
            let (q, remN) = n `divMod` 64
             in 2 + q * 66 + if remN == 0 then 0 else (if remN < 24 then 1 else 2) + remN
      mem = 4 + if n == 0 then 1 else (n - 1) `div` 8 + 1
      r = blobChunkHashM bs
      root = blake256 ("MidgardCekDataNodeV1\x85\x05\x58\x20" <> r <> cborUint n <> cborUint cl <> cborUint mem)
   in SumM root cl mem

smallConstrSumM :: Integer -> SeqM -> SumM
smallConstrSumM tag q =
  let hdr = if tag <= 6 then 2 else 3
      fcl = if sqLen q == 0 then 1 else 2 + sqCbor q
      cl = hdr + fcl
      mem = 4 + sqMem q
      root = blake256 ("MidgardCekDataNodeV1\x86\x00" <> cborUint tag <> cborUint (sqLen q) <> "\x58\x20" <> sqRoot q <> cborUint cl <> cborUint mem)
   in SumM root cl mem

largeConstrSumM :: ByteString -> Integer -> Integer -> SeqM -> SumM
largeConstrSumM cRoot cLen cMem q =
  let fcl = if sqLen q == 0 then 1 else 2 + sqCbor q
      cl = 3 + cLen + fcl
      mem = 4 + sqMem q
      root =
        blake256
          ( "MidgardCekDataNodeV1\x88\x01\x58\x20"
              <> cRoot
              <> cborUint cLen
              <> cborUint cMem
              <> cborUint (sqLen q)
              <> "\x58\x20"
              <> sqRoot q
              <> cborUint cl
              <> cborUint mem
          )
   in SumM root cl mem

prependListM' :: SumM -> SeqM -> SeqM
prependListM' s q =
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

prependPairM :: SumM -> SumM -> SeqM -> SeqM
prependPairM k v q =
  let l = sqLen q + 1
      c = smCbor k + smCbor v + sqCbor q
      m = smMem k + smMem v + sqMem q
      r =
        blake256
          ( "MidgardCekDataPairNodeV1\x8a\x58\x20"
              <> smRoot k
              <> cborUint (smCbor k)
              <> cborUint (smMem k)
              <> "\x58\x20"
              <> smRoot v
              <> cborUint (smCbor v)
              <> cborUint (smMem v)
              <> "\x58\x20"
              <> sqRoot q
              <> cborUint l
              <> cborUint c
              <> cborUint m
          )
   in SeqM r l c m

data DataFrameM = DataFrameM
  { dfKind :: Integer
  , dfCtor :: Integer
  , dfCRoot :: ByteString
  , dfCLen :: Integer
  , dfCMem :: Integer
  , dfTail :: ByteString
  , dfExp :: Integer
  , dfCount :: Integer
  , dfLeaves :: [ByteString]
  , dfCursor :: Integer
  , dfSeq :: SeqM
  }
  deriving stock (Eq, Show)

childLeafHashM :: Integer -> SumM -> ByteString
childLeafHashM idx s =
  blake256
    ( "MidgardCekDataFrameChildV1\x84"
        <> cborUint idx
        <> "\x58\x20"
        <> smRoot s
        <> cborUint (smCbor s)
        <> cborUint (smMem s)
    )

framePeaks :: DataFrameM -> [(Integer, ByteString)]
framePeaks df = peaksOfM (dfLeaves df)

frameD :: DataFrameM -> Data
frameD df =
  Constr
    0
    [ I (dfKind df)
    , I (dfCtor df)
    , B (dfCRoot df)
    , I (dfCLen df)
    , I (dfCMem df)
    , B (dfTail df)
    , I (dfExp df)
    , I (dfCount df)
    , List [Constr 0 [I h, B r] | (h, r) <- framePeaks df]
    , I (dfCursor df)
    , Constr 0 [B (sqRoot (dfSeq df)), I (sqLen (dfSeq df)), I (sqCbor (dfSeq df)), I (sqMem (dfSeq df))]
    ]

encodeOptHashM :: ByteString -> ByteString
encodeOptHashM bs = if BS.null bs then "\x40" else "\x58\x20" <> bs

hashFrameM :: DataFrameM -> ByteString
hashFrameM df =
  let pks = framePeaks df
      encPeaks =
        minimalHead 4 (toInteger (length pks))
          <> BS.concat ["\x82" <> cborUint h <> "\x58\x20" <> r | (h, r) <- pks]
      q = dfSeq df
      encSeq = "\x84\x58\x20" <> sqRoot q <> cborUint (sqLen q) <> cborUint (sqCbor q) <> cborUint (sqMem q)
      enc =
        "\x8b"
          <> cborUint (dfKind df)
          <> cborUint (dfCtor df)
          <> encodeOptHashM (dfCRoot df)
          <> cborUint (dfCLen df)
          <> cborUint (dfCMem df)
          <> encodeOptHashM (dfTail df)
          <> cborUint (dfExp df)
          <> cborUint (dfCount df)
          <> encPeaks
          <> cborUint (dfCursor df)
          <> encSeq
   in blake256 ("MidgardCekDataFrameV1" <> enc)

initialSmallConstrFrameM :: Integer -> ByteString -> DataFrameM
initialSmallConstrFrameM ctor tl = DataFrameM 0 ctor "" 0 0 tl 0 0 [] 0 emptyListSeqM

initialLargeConstrFrameM :: ByteString -> Integer -> Integer -> ByteString -> DataFrameM
initialLargeConstrFrameM cRoot cLen cMem tl = DataFrameM 1 0 cRoot cLen cMem tl 0 0 [] 0 emptyListSeqM

initialListFrameM :: ByteString -> DataFrameM
initialListFrameM tl = DataFrameM 2 0 "" 0 0 tl 0 0 [] 0 emptyListSeqM

initialMapFrameM :: ByteString -> Integer -> DataFrameM
initialMapFrameM tl expCh = DataFrameM 3 0 "" 0 0 tl expCh 0 [] 0 emptyPairSeqM

appendChildM :: DataFrameM -> SumM -> DataFrameM
appendChildM df s =
  let leaf = childLeafHashM (dfCount df) s
   in df {dfCount = dfCount df + 1, dfLeaves = dfLeaves df <> [leaf]}

foldListChildM :: DataFrameM -> SumM -> DataFrameM
foldListChildM df s =
  df {dfCursor = dfCursor df + 1, dfSeq = prependListM' s (dfSeq df)}

foldMapPairM :: DataFrameM -> SumM -> SumM -> DataFrameM
foldMapPairM df k v =
  df {dfCursor = dfCursor df + 1, dfSeq = prependPairM k v (dfSeq df)}

-- Traverse & LOP frame builders ------------------------------------------------

travWireD ::
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Maybe Data ->
  Maybe Data ->
  Maybe SumM ->
  Data
travWireD st start len off root mIntW mBytesW mRes =
  List
    [ I 1
    , I st
    , I start
    , I len
    , I off
    , B root
    , optD mIntW
    , optD mBytesW
    , optD (fmap sumWireD mRes)
    ]

mkLopDatumFrame ::
  ByteString ->
  Integer ->
  Integer ->
  Data ->
  Maybe (Integer, Integer, ByteString) ->
  ([Data], ByteString)
mkLopDatumFrame outBs dOff dLen datW mWin =
  let outLen = toInteger (BS.length outBs)
      (comm, _, _) = boundedItemCommitmentM 2 0 outBs
      scanT = mkScanCtrl 7 outLen 3 1 entProtAddr 0 1 0 0 0 "" "" "" 0 [] dOff dLen 0 (-1) (-1) (-1) 0
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      mWinPair = fmap (\(s, l, d) -> (Constr 0 [I s, I l, B d], List [I s, I l, B d])) mWin
      (_, wItems, cbor) = mkProofCtrl 2 0 outLen comm scanT (Just valT) (Just (I 0, datW)) 0 [] Nothing Nothing mWinPair Nothing Nothing Nothing Nothing
   in (wItems, cbor)

mkLopDatumFrameWithRef ::
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Integer ->
  Data ->
  ([Data], ByteString)
mkLopDatumFrameWithRef outBs dOff dLen rLang rItem rOff rLen datW =
  let outLen = toInteger (BS.length outBs)
      (comm, _, _) = boundedItemCommitmentM 2 0 outBs
      scanT = mkScanCtrl 7 outLen 4 2 entProtAddr 0 1 0 0 0 "" "" "" 0 [] dOff dLen 0 rLang rItem rOff rLen
      valSum = mapSumM emptyPairSeqM
      valT = mkValueCtrl 2 0 "" emptyPairSeqM emptyPairSeqM (Just valSum)
      (_, wItems, cbor) = mkProofCtrl 2 0 outLen comm scanT (Just valT) (Just (I 0, datW)) 0 [] Nothing Nothing Nothing Nothing Nothing Nothing Nothing
   in (wItems, cbor)

withSpanWindowFrame :: [Data] -> Integer -> Integer -> ByteString -> ([Data], ByteString)
withSpanWindowFrame wItems start len winBytes =
  let winW = Constr 0 [List [I start, I len, B (blake256 winBytes)]]
      wNext = take 12 wItems <> [winW] <> drop 13 wItems
   in (wNext, encodeRawFrameM wNext)

datumWitnessD :: Data -> Maybe ByteString -> Data
datumWitnessD actionD mWinBytes =
  Constr 3 [actionD, optD (fmap B mWinBytes)]

spanAttachWitnessD :: Data -> Maybe Data -> Data
spanAttachWitnessD chunkProofD mNext =
  Constr 5 [chunkProofD, optD mNext]

-- Concrete outputs (all datum start at offset 39 unless noted) -----------------

mkDatumOut :: ByteString -> ByteString
mkDatumOut datumCbor =
  -- a3 00 581d <29B addr> 01 82 00 a0 02 <cborBytes datumCbor>
  -- header prefix length = 38; for len < 24, cborBytes adds 1B -> datum starts at 39!
  "\xa3\x00\x58\x1d" <> entProtAddr <> "\x01\x82\x00\xa0\x02" <> cborBytes datumCbor

-- | Large constructor tag 2^56 (`d8 66 82 1b 0100000000000000 9f 01 ff`), len 15 at off 39.
largeConstrDatumOut :: ByteString
largeConstrDatumOut = mkDatumOut (hx "d866821b01000000000000009f01ff")

-- | Large constructor tag 128 with empty fields (`d8 66 82 18 80 80`), len 6 at off 39.
emptyLargeConstrDatumOut :: ByteString
emptyLargeConstrDatumOut = mkDatumOut (hx "d86682188080")

-- | Definite short bytes `"abc"` (`43 616263`), len 4 at off 39.
bytesDatumOut :: ByteString
bytesDatumOut = mkDatumOut (hx "43616263")

-- | Empty bytes `""` (`40`), len 1 at off 39.
emptyBytesDatumOut :: ByteString
emptyBytesDatumOut = mkDatumOut (hx "40")

-- | Indefinite bytes `5f 41 61 ff` (`"a"`), len 4 at off 39.
indefBytesDatumOut :: ByteString
indefBytesDatumOut = mkDatumOut (hx "5f4161ff")

-- | Indefinite bignum `c2 5f 41 01 ff`, len 5 at off 39.
indefBignumDatumOut :: ByteString
indefBignumDatumOut = mkDatumOut (hx "c25f4101ff")

-- | Small constructor `Constr 0 []` (`d8 79 80`), len 3 at off 39.
smallConstrDatumOut :: ByteString
smallConstrDatumOut = mkDatumOut (hx "d87980")

-- | Small constructor `Constr 7 [1]` (`d9 05 00 9f 01 ff`), len 6 at off 39.
smallConstr7DatumOut :: ByteString
smallConstr7DatumOut = mkDatumOut (hx "d905009f01ff")

-- | List `[1]` (`9f 01 ff`), len 3 at off 39.
listDatumOut :: ByteString
listDatumOut = mkDatumOut (hx "9f01ff")

-- | Empty list `[]` (`80`), len 1 at off 39.
emptyListDatumOut :: ByteString
emptyListDatumOut = mkDatumOut (hx "80")

-- | Map `{1: 2}` (`a1 01 02`), len 3 at off 39.
mapDatumOut :: ByteString
mapDatumOut = mkDatumOut (hx "a10102")

-- | Empty map `{}` (`a0`), len 1 at off 39.
emptyMapDatumOut :: ByteString
emptyMapDatumOut = mkDatumOut (hx "a0")

-- | Output with both inline datum (`d87980` at off 39, len 3) and Plutus V3 ref script (`6b6b6b`).
datumWithRefOut :: ByteString
datumWithRefOut =
  "\xa4\x00\x58\x1d" <> entProtAddr <> "\x01\x82\x00\xa0\x02\x43\xd8\x79\x80\x03\x82\x03\x43\x6b\x6b\x6b"
