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

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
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
  prependListM,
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
import Testing.Blake2b (compressBlock, initChaining256)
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

blake256FinalCV :: ByteString -> ByteString
blake256FinalCV msg
  | BS.null msg = compressBlock initChaining256 (BS.replicate 128 0) 0 True
  | otherwise = go initChaining256 0 msg
  where
    go cv acc remBs
      | BS.length remBs <= 128 =
          let padded = remBs <> BS.replicate (128 - BS.length remBs) 0
           in compressBlock cv padded (acc + toInteger (BS.length remBs)) True
      | otherwise =
          let (blk, rest) = BS.splitAt 128 remBs
              nextCv = compressBlock cv blk (acc + 128) False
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
  df {dfCursor = dfCursor df + 1, dfSeq = prependListM s (dfSeq df)}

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
