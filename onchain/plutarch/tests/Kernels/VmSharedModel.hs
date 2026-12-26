{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell golden models, fixtures, and CBOR/Merkle/Data-summary
encoders for @Kernels.VmShared@ (@K086-vm-shared@). Does not import any module
under test.
-}
module Kernels.VmSharedModel (
  -- * Primitives & CBOR
  blake2b256,
  blake2b224,
  serialiseDataBS,
  cborInt,
  defBytes,
  optionD,
  h28,
  h32,

  -- * Validation Merkle frontiers & proofs
  merkleBranch,
  buildPeaks,
  appendLeafPeaks,
  encodeFrontierCBOR,
  frontierCommitment,
  peakD,
  peaksD,
  rawPeaksD,
  builtFrontierD,
  merkleProofSiblings,

  -- * Script proof & mint leaves
  signerLeafHash,
  purposeLeafHash,
  executionLeafHash,
  mintAssetLeafHashModel,

  -- * CEK machine state & Data summaries
  cekMachineStateHashModel,
  machineStateD,
  DataSummary (..),
  dataSummaryD,
  DataSeqSummary (..),
  dataSeqSummaryD,
  emptyDataListSummaryModel,
  emptyDataPairSummaryModel,
  prependCekObserverItemModel,
  finalizeCekObserverItemsModel,
  prependMintAssetSummaryModel,

  -- * Wire Data helpers (SharedExt)
  txBodyCompactD,
  pubKeyCredD,
  scriptCredD,
  midgardAddrD,
  noSignerProofD,
  signerMembershipProofD,
  emptySignerSetProofD,
  signerBelowFirstProofD,
  signerAboveLastProofD,
  signerBetweenProofD,
  authAuthorizedD,
  authMissingD,
  authMalformedD,
  discoveryControlD,

  -- * NativeScriptsControlV1 & witness encoders
  NativeControlSpec (..),
  mkDefaultControl,
  nativeControlD,
  encodeNativeControlModel,
  encodeScriptIntegrityW0,
  encodeScriptIntegrityW1,
  encodeScriptIntegrityW2,
  encodeScriptIntegrityW3,
  encodeCekWitnessModel,
  expectedScriptIntegrityHashModel,

  -- * Compact tx & ValidationMachineStateV1 fixtures
  F (..),
  field,
  TxFixture (..),
  mkTxFixture,
  defaultCtxCbor,
  hashValidationContext,
  hashWorkWitness,
  hashRejectionCode,
  encodeFieldScanW,
  StateSpec (..),
  stateD,
  transitionD,
  evidenceD,
  noAuxD,
  fieldItemAuxD,
  otherAuxD,
  controlAndStageD,
) where

import Data.Bits (testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  Source (..),
  arrayHeader,
  be,
  bs,
  fieldOf,
  zero32,
 )
import Midgard.Lib.ScriptLanguageViews (canonicalCostModelView, emptyScriptIntegrityHash)
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Primitives & CBOR -----------------------------------------------------------

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

blake2b224 :: ByteString -> ByteString
blake2b224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin

serialiseDataBS :: Data -> ByteString
serialiseDataBS = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

cborInt :: Integer -> ByteString
cborInt = serialiseDataBS . I

defBytes :: ByteString -> ByteString
defBytes b
  | n < 24 = BS.cons (fromIntegral (0x40 + n)) b
  | n <= 0xff = BS.pack [0x58, fromIntegral n] <> b
  | n <= 0xffff = BS.cons 0x59 (be 2 (toInteger n)) <> b
  | otherwise = BS.cons 0x5a (be 4 (toInteger n)) <> b
  where
    n = BS.length b

optionD :: Maybe Data -> Data
optionD (Just x) = Constr 0 [x]
optionD Nothing = Constr 1 []

h28 :: Word8 -> ByteString
h28 = bs 28

h32 :: Word8 -> ByteString
h32 = bs 32

-- Validation Merkle frontiers & proofs ----------------------------------------

merkleBranch :: ByteString -> ByteString -> ByteString
merkleBranch l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)

appendLeafPeaks :: [(Integer, ByteString)] -> ByteString -> [(Integer, ByteString)]
appendLeafPeaks peaks leaf = push peaks (0, leaf)
  where
    push [] p = [p]
    push ((h, prev) : rest) (h', cur)
      | h == h' = push rest (h + 1, merkleBranch prev cur)
      | otherwise = (h', cur) : (h, prev) : rest

buildPeaks :: [ByteString] -> [(Integer, ByteString)]
buildPeaks = foldl appendLeafPeaks []

encodeFrontierCBOR :: [(Integer, ByteString)] -> ByteString
encodeFrontierCBOR peaks =
  arrayHeader (length peaks) <> mconcat ["\x82" <> cborInt h <> defBytes p | (h, p) <- peaks]

frontierCommitment :: Integer -> [(Integer, ByteString)] -> ByteString
frontierCommitment cnt peaks =
  blake2b256 ("MidgardValidationMerkleFrontierV1" <> cborInt cnt <> encodeFrontierCBOR peaks)

peakD :: (Integer, ByteString) -> Data
peakD (h, p) = Constr 0 [I h, B p]

peaksD :: [(Integer, ByteString)] -> Data
peaksD = List . map peakD

rawPeaksD :: [(Integer, ByteString)] -> Data
rawPeaksD ps = List [List [I h, B p] | (h, p) <- ps]

builtFrontierD :: Integer -> [(Integer, ByteString)] -> Data
builtFrontierD cnt peaks = Constr 0 [I cnt, peaksD peaks]

-- | Computes the exact Merkle sibling path for leaf @idx@ in @leaves@.
merkleProofSiblings :: [ByteString] -> Integer -> [ByteString]
merkleProofSiblings leaves idx =
  let count = length leaves
      -- Walk set bits from MSB to LSB to find the peak owning @idx@.
      maxBit = goBit 0
        where
          goBit b = if (1 :: Int) * (2 ^ (b + 1)) <= count then goBit (b + 1) else b
      findSlice b off
        | b < 0 = error "merkleProofSiblings: idx out of range"
        | testBit count b =
            let sz = 2 ^ b
             in if fromIntegral idx < off + sz
                  then (take sz (drop off leaves), fromIntegral idx - off)
                  else findSlice (b - 1) (off + sz)
        | otherwise = findSlice (b - 1) off
      (treeLeaves, localIdx) = findSlice maxBit 0
      walk level cur
        | length level <= 1 = []
        | otherwise =
            let sibIdx = if even cur then cur + 1 else cur - 1
                sib = level !! sibIdx
                nextLevel = pairUp level
             in sib : walk nextLevel (cur `div` 2)
      pairUp (a : b : xs) = merkleBranch a b : pairUp xs
      pairUp _ = []
   in walk treeLeaves localIdx

-- Script proof & mint leaves --------------------------------------------------

signerLeafHash :: ByteString -> ByteString
signerLeafHash h = blake2b256 ("MidgardSignerLeafV1" <> defBytes h)

purposeLeafHash :: Integer -> Integer -> ByteString -> ByteString -> ByteString
purposeLeafHash kind idx sh subj =
  blake2b256 ("MidgardScriptPurposeLeafV1" <> cborInt kind <> cborInt idx <> defBytes sh <> defBytes subj)

executionLeafHash :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
executionLeafHash langTag purpLeaf srcLeaf redLeaf =
  blake2b256 ("MidgardScriptExecutionLeafV1" <> cborInt langTag <> defBytes purpLeaf <> defBytes srcLeaf <> defBytes redLeaf)

mintAssetLeafHashModel :: ByteString -> ByteString -> Integer -> ByteString
mintAssetLeafHashModel pol name qty =
  blake2b256 ("MidgardMintAssetLeafV1" <> defBytes pol <> defBytes name <> cborInt qty)

-- CEK machine state & Data summaries ------------------------------------------

cekMachineStateHashModel ::
  Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> ByteString
cekMachineStateHashModel mode execIdx focus env cont aux cpu mem =
  blake2b256
    ( "MidgardCekMachineStateV1\x89\x01"
        <> cborInt mode
        <> cborInt execIdx
        <> defBytes focus
        <> defBytes env
        <> defBytes cont
        <> cborInt aux
        <> cborInt cpu
        <> cborInt mem
    )

machineStateD ::
  Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data
machineStateD mode execIdx focus env cont aux cpu mem =
  Constr 0 [I mode, I execIdx, B focus, B env, B cont, I aux, I cpu, I mem]

data DataSummary = DataSummary
  { dsRoot :: ByteString
  , dsCborLen :: Integer
  , dsMem :: Integer
  }

dataSummaryD :: DataSummary -> Data
dataSummaryD s = Constr 0 [B s.dsRoot, I s.dsCborLen, I s.dsMem]

data DataSeqSummary = DataSeqSummary
  { dssRoot :: ByteString
  , dssLen :: Integer
  , dssPayloadLen :: Integer
  , dssMem :: Integer
  }

dataSeqSummaryD :: DataSeqSummary -> Data
dataSeqSummaryD s = Constr 0 [B s.dssRoot, I s.dssLen, I s.dssPayloadLen, I s.dssMem]

boundedBlobRootModel :: ByteString -> ByteString
boundedBlobRootModel bytes =
  let len = BS.length bytes
   in if len <= 4095
        then blake2b256 ("MidgardCekBlobChunkV1" <> defBytes bytes)
        else
          let leftLen
                | len <= 8190 = 4095
                | len <= 16380 = 8190
                | otherwise = 16380
              l = boundedBlobRootModel (BS.take leftLen bytes)
              r = boundedBlobRootModel (BS.drop leftLen bytes)
           in blake2b256 ("MidgardCekBlobBranchV1\x83" <> defBytes l <> defBytes r <> cborInt (toInteger len))

bytesHeaderLen :: Integer -> Integer
bytesHeaderLen n
  | n < 24 = 1
  | n <= 255 = 2
  | n <= 65_535 = 3
  | otherwise = 5

bytesDataCborLenModel :: Integer -> Integer
bytesDataCborLenModel n
  | n <= 64 = bytesHeaderLen n + n
  | otherwise =
      let (full, rem') = n `divMod` 64
       in 2 + full * 66 + if rem' == 0 then 0 else bytesHeaderLen rem' + rem'

bytesMemoryModel :: Integer -> Integer
bytesMemoryModel 0 = 1
bytesMemoryModel n = (n - 1) `div` 8 + 1

intMemoryModel :: Integer -> Integer
intMemoryModel v = wordsOf (abs v)
  where
    mod64 = 18_446_744_073_709_551_616
    wordsOf m = if m < mod64 then 1 else 1 + wordsOf (m `div` mod64)

listCborLenModel :: Integer -> Integer -> Integer
listCborLenModel 0 _ = 1
listCborLenModel _ payload = 2 + payload

mapCborLenModel :: Integer -> Integer -> Integer
mapCborLenModel n payload = bytesHeaderLen n + payload

emptyDataListSummaryModel :: DataSeqSummary
emptyDataListSummaryModel =
  DataSeqSummary
    { dssRoot = blake2b256 "MidgardCekDataListNodeV1\x80"
    , dssLen = 0
    , dssPayloadLen = 0
    , dssMem = 0
    }

emptyDataPairSummaryModel :: DataSeqSummary
emptyDataPairSummaryModel =
  DataSeqSummary
    { dssRoot = blake2b256 "MidgardCekDataPairNodeV1\x80"
    , dssLen = 0
    , dssPayloadLen = 0
    , dssMem = 0
    }

bytesDataSummaryModel :: ByteString -> DataSummary
bytesDataSummaryModel b =
  let blen = toInteger (BS.length b)
      clen = bytesDataCborLenModel blen
      mem = 4 + bytesMemoryModel blen
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x85\x05"
              <> defBytes (boundedBlobRootModel b)
              <> cborInt blen
              <> cborInt clen
              <> cborInt mem
          )
   in DataSummary root clen mem

integerDataSummaryModel :: Integer -> DataSummary
integerDataSummaryModel n =
  let ser = serialiseDataBS (I n)
      clen = toInteger (BS.length ser)
      mem = 4 + intMemoryModel n
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x84\x04"
              <> defBytes (boundedBlobRootModel ser)
              <> cborInt clen
              <> cborInt mem
          )
   in DataSummary root clen mem

prependDataListSummaryModel :: DataSummary -> DataSeqSummary -> DataSeqSummary
prependDataListSummaryModel h t =
  let len' = t.dssLen + 1
      payload' = h.dsCborLen + t.dssPayloadLen
      mem' = h.dsMem + t.dssMem
      root' =
        blake2b256
          ( "MidgardCekDataListNodeV1\x87"
              <> defBytes h.dsRoot
              <> cborInt h.dsCborLen
              <> cborInt h.dsMem
              <> defBytes t.dssRoot
              <> cborInt len'
              <> cborInt payload'
              <> cborInt mem'
          )
   in DataSeqSummary root' len' payload' mem'

prependDataPairSummaryModel :: DataSummary -> DataSummary -> DataSeqSummary -> DataSeqSummary
prependDataPairSummaryModel k v t =
  let len' = t.dssLen + 1
      payload' = k.dsCborLen + v.dsCborLen + t.dssPayloadLen
      mem' = k.dsMem + v.dsMem + t.dssMem
      root' =
        blake2b256
          ( "MidgardCekDataPairNodeV1\x8a"
              <> defBytes k.dsRoot
              <> cborInt k.dsCborLen
              <> cborInt k.dsMem
              <> defBytes v.dsRoot
              <> cborInt v.dsCborLen
              <> cborInt v.dsMem
              <> defBytes t.dssRoot
              <> cborInt len'
              <> cborInt payload'
              <> cborInt mem'
          )
   in DataSeqSummary root' len' payload' mem'

smallConstrDataSummaryModel :: Integer -> DataSeqSummary -> DataSummary
smallConstrDataSummaryModel ctor fields =
  let fclen = listCborLenModel fields.dssLen fields.dssPayloadLen
      clen = (if ctor <= 6 then 2 else 3) + fclen
      mem = 4 + fields.dssMem
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x86\x00"
              <> cborInt ctor
              <> cborInt fields.dssLen
              <> defBytes fields.dssRoot
              <> cborInt clen
              <> cborInt mem
          )
   in DataSummary root clen mem

prependCekObserverItemModel :: ByteString -> Bool -> DataSeqSummary -> DataSeqSummary
prependCekObserverItemModel obsHash midgardEnc tailSeq =
  let obsSum = bytesDataSummaryModel obsHash
   in if midgardEnc
        then prependDataListSummaryModel obsSum tailSeq
        else
          let keySum = smallConstrDataSummaryModel 1 (prependDataListSummaryModel obsSum emptyDataListSummaryModel)
              valSum = integerDataSummaryModel 0
           in prependDataPairSummaryModel keySum valSum tailSeq

finalizeCekObserverItemsModel :: DataSeqSummary -> Bool -> DataSummary
finalizeCekObserverItemsModel items midgardEnc
  | midgardEnc =
      let clen = listCborLenModel items.dssLen items.dssPayloadLen
          mem = 4 + items.dssMem
          root =
            blake2b256
              ( "MidgardCekDataNodeV1\x85\x03"
                  <> cborInt items.dssLen
                  <> defBytes items.dssRoot
                  <> cborInt clen
                  <> cborInt mem
              )
       in DataSummary root clen mem
  | otherwise =
      let clen = mapCborLenModel items.dssLen items.dssPayloadLen
          mem = 4 + items.dssMem
          root =
            blake2b256
              ( "MidgardCekDataNodeV1\x85\x02"
                  <> cborInt items.dssLen
                  <> defBytes items.dssRoot
                  <> cborInt clen
                  <> cborInt mem
              )
       in DataSummary root clen mem

prependMintAssetSummaryModel :: ByteString -> Integer -> DataSeqSummary -> DataSeqSummary
prependMintAssetSummaryModel name qty tailSeq =
  prependDataPairSummaryModel (bytesDataSummaryModel name) (integerDataSummaryModel qty) tailSeq

-- Wire Data helpers (SharedExt) -----------------------------------------------

txBodyCompactD :: Integer -> Integer -> Data
txBodyCompactD start end =
  Constr
    0
    [ B zero32
    , B zero32
    , B zero32
    , I 200_000
    , I start
    , I end
    , B zero32
    , B zero32
    , B zero32
    , B zero32
    , B zero32
    , I 1
    ]

pubKeyCredD, scriptCredD :: ByteString -> Data
pubKeyCredD h = Constr 0 [B h]
scriptCredD h = Constr 1 [B h]

midgardAddrD :: Data -> Data
midgardAddrD payCred = Constr 0 [Constr 0 [], I 1, payCred, optionD Nothing]

noSignerProofD :: Data
noSignerProofD = Constr 0 []

signerMembershipProofD :: [(Integer, ByteString)] -> Integer -> [ByteString] -> Data
signerMembershipProofD peaks idx sibs = Constr 1 [peaksD peaks, I idx, List (B <$> sibs)]

emptySignerSetProofD :: [(Integer, ByteString)] -> Data
emptySignerSetProofD peaks = Constr 2 [peaksD peaks]

signerBelowFirstProofD :: [(Integer, ByteString)] -> ByteString -> [ByteString] -> Data
signerBelowFirstProofD peaks firstHash sibs = Constr 3 [peaksD peaks, B firstHash, List (B <$> sibs)]

signerAboveLastProofD :: [(Integer, ByteString)] -> ByteString -> [ByteString] -> Data
signerAboveLastProofD peaks lastHash sibs = Constr 4 [peaksD peaks, B lastHash, List (B <$> sibs)]

signerBetweenProofD ::
  [(Integer, ByteString)] -> Integer -> ByteString -> [ByteString] -> ByteString -> [ByteString] -> Data
signerBetweenProofD peaks lowerIdx lowerHash lowerSibs upperHash upperSibs =
  Constr 5 [peaksD peaks, I lowerIdx, B lowerHash, List (B <$> lowerSibs), B upperHash, List (B <$> upperSibs)]

authAuthorizedD, authMissingD, authMalformedD :: Data
authAuthorizedD = Constr 0 []
authMissingD = Constr 1 []
authMalformedD = Constr 2 []

discoveryControlD :: Integer -> Integer -> ByteString -> ByteString -> Integer -> [(Integer, ByteString)] -> Data
discoveryControlD purpKind purpIdx scriptHash subject execCnt execPeaks =
  Constr
    0
    [ I 0
    , I 0
    , I 0
    , I purpKind
    , I purpIdx
    , B scriptHash
    , B subject
    , I (-1)
    , I (-1)
    , B zero32
    , I 0
    , I 0
    , B zero32
    , I execCnt
    , peaksD execPeaks
    ]

-- NativeScriptsControlV1 & witness encoders -----------------------------------

data NativeControlSpec = NativeControlSpec
  { ncCompactCbor :: ByteString
  , ncWitnessSetCbor :: ByteString
  , ncLengthsCbor :: ByteString
  , ncContextCbor :: ByteString
  , ncResolvedInputCount :: Integer
  , ncSpendInputCount :: Integer
  , ncResolvedItemPeaks :: [(Integer, ByteString)]
  , ncSignerCount :: Integer
  , ncSignerFrontierCommitment :: ByteString
  , ncSourceCount :: Integer
  , ncSourcePeaks :: [(Integer, ByteString)]
  , ncRedeemerCount :: Integer
  , ncRedeemerPeaks :: [(Integer, ByteString)]
  , ncPurposeCount :: Integer
  , ncPurposePeaks :: [(Integer, ByteString)]
  , ncOutputCount :: Integer
  , ncOutputPeaks :: [(Integer, ByteString)]
  , ncOutputDescriptorPeaks :: [(Integer, ByteString)]
  , ncMintCount :: Integer
  , ncMintPeaks :: [(Integer, ByteString)]
  , ncExecutionCount :: Integer
  , ncExecutionPeaks :: [(Integer, ByteString)]
  , ncExecutionCursor :: Integer
  , ncLanguageBitmap :: Integer
  , ncResolutionScheduleHash :: ByteString
  }

mkDefaultControl :: TxFixture -> NativeControlSpec
mkDefaultControl fx =
  let resPeaks = buildPeaks [h32 0xa1, h32 0xa2]
      srcPeaks = buildPeaks [h32 0xb1]
      redPeaks = buildPeaks [h32 0xc1]
      purpPeaks = buildPeaks [h32 0xd1, h32 0xd2]
      outPeaks = buildPeaks [h32 0xe1]
      outDescPeaks = buildPeaks [h32 0xe2]
      mintPeaks = buildPeaks [h32 0xf1]
      execPeaks = buildPeaks [h32 0x91, h32 0x92]
   in NativeControlSpec
        { ncCompactCbor = fx.fxCompactCbor
        , ncWitnessSetCbor = fx.fxWitnessSetCbor
        , ncLengthsCbor = fx.fxLengthsCbor
        , ncContextCbor = defaultCtxCbor
        , ncResolvedInputCount = 2
        , ncSpendInputCount = 1
        , ncResolvedItemPeaks = resPeaks
        , ncSignerCount = 0
        , ncSignerFrontierCommitment = frontierCommitment 0 []
        , ncSourceCount = 1
        , ncSourcePeaks = srcPeaks
        , ncRedeemerCount = 1
        , ncRedeemerPeaks = redPeaks
        , ncPurposeCount = 2
        , ncPurposePeaks = purpPeaks
        , ncOutputCount = 1
        , ncOutputPeaks = outPeaks
        , ncOutputDescriptorPeaks = outDescPeaks
        , ncMintCount = 1
        , ncMintPeaks = mintPeaks
        , ncExecutionCount = 2
        , ncExecutionPeaks = execPeaks
        , ncExecutionCursor = 2
        , ncLanguageBitmap = 1
        , ncResolutionScheduleHash = h32 0x77
        }

nativeControlD :: NativeControlSpec -> Data
nativeControlD c =
  Constr
    0
    [ B c.ncCompactCbor
    , B c.ncWitnessSetCbor
    , B c.ncLengthsCbor
    , B c.ncContextCbor
    , I c.ncResolvedInputCount
    , I c.ncSpendInputCount
    , peaksD c.ncResolvedItemPeaks
    , I c.ncSignerCount
    , B c.ncSignerFrontierCommitment
    , I c.ncSourceCount
    , peaksD c.ncSourcePeaks
    , I c.ncRedeemerCount
    , peaksD c.ncRedeemerPeaks
    , I c.ncPurposeCount
    , peaksD c.ncPurposePeaks
    , I c.ncOutputCount
    , peaksD c.ncOutputPeaks
    , peaksD c.ncOutputDescriptorPeaks
    , I c.ncMintCount
    , peaksD c.ncMintPeaks
    , I c.ncExecutionCount
    , peaksD c.ncExecutionPeaks
    , I c.ncExecutionCursor
    , I c.ncLanguageBitmap
    , B c.ncResolutionScheduleHash
    ]

encodeNativeControlModel :: NativeControlSpec -> ByteString
encodeNativeControlModel c =
  "\x98\x19"
    <> defBytes c.ncCompactCbor
    <> defBytes c.ncWitnessSetCbor
    <> defBytes c.ncLengthsCbor
    <> defBytes c.ncContextCbor
    <> cborInt c.ncResolvedInputCount
    <> cborInt c.ncSpendInputCount
    <> encodeFrontierCBOR c.ncResolvedItemPeaks
    <> cborInt c.ncSignerCount
    <> defBytes c.ncSignerFrontierCommitment
    <> cborInt c.ncSourceCount
    <> encodeFrontierCBOR c.ncSourcePeaks
    <> cborInt c.ncRedeemerCount
    <> encodeFrontierCBOR c.ncRedeemerPeaks
    <> cborInt c.ncPurposeCount
    <> encodeFrontierCBOR c.ncPurposePeaks
    <> cborInt c.ncOutputCount
    <> encodeFrontierCBOR c.ncOutputPeaks
    <> encodeFrontierCBOR c.ncOutputDescriptorPeaks
    <> cborInt c.ncMintCount
    <> encodeFrontierCBOR c.ncMintPeaks
    <> cborInt c.ncExecutionCount
    <> encodeFrontierCBOR c.ncExecutionPeaks
    <> cborInt c.ncExecutionCursor
    <> cborInt c.ncLanguageBitmap
    <> defBytes c.ncResolutionScheduleHash

encodeScriptIntegrityW0, encodeScriptIntegrityW1 :: NativeControlSpec -> ByteString
encodeScriptIntegrityW0 c = "\x82" <> defBytes (encodeNativeControlModel c) <> "\x00"
encodeScriptIntegrityW1 c = "\x82" <> defBytes (encodeNativeControlModel c) <> "\x01"

encodeScriptIntegrityW2, encodeScriptIntegrityW3 :: NativeControlSpec -> ByteString -> ByteString -> ByteString
encodeScriptIntegrityW2 c sih wsh =
  "\x84" <> defBytes (encodeNativeControlModel c) <> "\x02" <> defBytes sih <> defBytes wsh
encodeScriptIntegrityW3 c sih redHash =
  "\x84" <> defBytes (encodeNativeControlModel c) <> "\x03" <> defBytes sih <> defBytes redHash

-- | Note wire order: @program_script_hash@ comes immediately after @active_state_hash@.
encodeCekWitnessModel ::
  NativeControlSpec ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString
encodeCekWitnessModel c ctxCtrl execCur compCpu compMem activeHash cpuLim memLim progHash purpKind purpIdx =
  "\x8b"
    <> defBytes (encodeNativeControlModel c)
    <> defBytes ctxCtrl
    <> cborInt execCur
    <> cborInt compCpu
    <> cborInt compMem
    <> defBytes activeHash
    <> defBytes progHash
    <> cborInt cpuLim
    <> cborInt memLim
    <> cborInt purpKind
    <> cborInt purpIdx

expectedScriptIntegrityHashModel :: ByteString -> Integer -> ByteString
expectedScriptIntegrityHashModel redHash bitmap = case bitmap of
  0 -> emptyScriptIntegrityHash
  1 -> blake2b256 ("\x82" <> defBytes redHash <> "\xa1\x02" <> canonicalCostModelView)
  2 -> blake2b256 ("\x82" <> defBytes redHash <> "\xa1\x18\x80" <> canonicalCostModelView)
  3 -> blake2b256 ("\x82" <> defBytes redHash <> "\xa2\x02" <> canonicalCostModelView <> "\x18\x80" <> canonicalCostModelView)
  _ -> error "expectedScriptIntegrityHashModel: bitmap out of range"

-- Compact tx & ValidationMachineStateV1 fixtures ------------------------------

data F = F {fItems :: [ByteString], fBytes :: ByteString}

field :: [ByteString] -> F
field is = F is (fieldOf is)

data TxFixture = TxFixture
  { fxSourceKind :: Integer
  , fxBodyCbor :: ByteString
  , fxCompactCbor :: ByteString
  , fxWitnessSetCbor :: ByteString
  , fxWitnessSetHash :: ByteString
  , fxRedeemerWitsHash :: ByteString
  , fxScriptIntegrityHash :: ByteString
  , fxLengthsCbor :: ByteString
  , fxTxId :: ByteString
  , fxTxComm :: ByteString
  , fxSource :: Source
  }

mkTxFixture :: Integer -> [(Integer, F)] -> Maybe ByteString -> TxFixture
mkTxFixture srcKind fs mSih =
  let getF i = maybe (field []) id (lookup i fs)
      comm i = blake2b256 (getF i).fBytes
      redHash = comm 8
      sih = maybe (expectedScriptIntegrityHashModel redHash 1) id mSih
      bodyCbor =
        "\x8c"
          <> defBytes (comm 0)
          <> defBytes (comm 1)
          <> defBytes (comm 2)
          <> cborInt 200_000
          <> cborInt (-1)
          <> cborInt (-1)
          <> defBytes (comm 3)
          <> defBytes (comm 4)
          <> defBytes (comm 5)
          <> defBytes sih
          <> defBytes zero32
          <> (if srcKind == 1 then "\x18\xff" else "\x01")
      wsCbor = "\x83" <> defBytes (comm 7) <> defBytes (comm 6) <> defBytes redHash
      wsHash = blake2b256 wsCbor
      compactCbor =
        if srcKind == 1
          then "\x83\x01" <> bodyCbor <> defBytes wsHash
          else "\x84\x01" <> bodyCbor <> defBytes wsHash <> "\x01"
      lens = [toInteger (BS.length (getF i).fBytes) | i <- [0 .. 8]]
      lengthsCbor = "\x89" <> mconcat (cborInt <$> lens)
      txId = blake2b256 ("MidgardNativeTxBodyV1\x01" <> bodyCbor)
      prefix =
        if srcKind == 1
          then "MidgardForcedTxProofSourceV1\x01\x83"
          else "MidgardNativeTxProofSourceV1\x01\x83"
      txComm = blake2b256 (prefix <> defBytes compactCbor <> defBytes wsCbor <> defBytes lengthsCbor)
      src =
        Source
          { preimages = [(i, (getF i).fBytes) | i <- [0 .. 8]]
          , witnessOverride = Nothing
          , txId = txId
          }
   in TxFixture
        { fxSourceKind = srcKind
        , fxBodyCbor = bodyCbor
        , fxCompactCbor = compactCbor
        , fxWitnessSetCbor = wsCbor
        , fxWitnessSetHash = wsHash
        , fxRedeemerWitsHash = redHash
        , fxScriptIntegrityHash = sih
        , fxLengthsCbor = lengthsCbor
        , fxTxId = txId
        , fxTxComm = txComm
        , fxSource = src
        }

defaultCtxCbor :: ByteString
defaultCtxCbor =
  serialiseDataBS $ List [I 1, B "midgard-consensus-v1", I 1_700_000_020_000, I 1, I 44, I 155_381, I 86_400]

hashValidationContext :: ByteString -> ByteString
hashValidationContext c = blake2b256 ("MidgardValidationContextV1" <> c)

hashWorkWitness :: Integer -> Integer -> ByteString -> ByteString
hashWorkWitness phase pc w =
  blake2b256 ("MidgardValidationWorkWitnessV1\x83" <> cborInt phase <> cborInt pc <> serialiseDataBS (B w))

hashRejectionCode :: Data -> ByteString
hashRejectionCode r = blake2b256 ("MidgardValidationRejectCodeV1" <> serialiseDataBS r)

encodeFieldScanW :: ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
encodeFieldScanW compact ws lengths ctx fi ii ci cnt enc =
  "\x89"
    <> defBytes compact
    <> defBytes ws
    <> defBytes lengths
    <> defBytes ctx
    <> cborInt fi
    <> cborInt ii
    <> cborInt ci
    <> cborInt cnt
    <> cborInt enc

data StateSpec = StateSpec
  { stTxId :: ByteString
  , stTxComm :: ByteString
  , stCtxHash :: ByteString
  , stSourceKind :: Integer
  , stPriorRoot :: ByteString
  , stPhase :: Integer
  , stPc :: Integer
  , stWorkRoot :: ByteString
  , stVerdict :: Integer
  , stRejHash :: ByteString
  }

stateD :: StateSpec -> Data
stateD s =
  Constr
    0
    [ I 1
    , B (h32 0x11)
    , B s.stTxId
    , B s.stTxComm
    , B s.stCtxHash
    , Constr s.stSourceKind []
    , B s.stPriorRoot
    , Constr s.stPhase []
    , I s.stPc
    , B s.stWorkRoot
    , I 1_000_000_000
    , I 10_000_000
    , Constr s.stVerdict []
    , B s.stRejHash
    ]

transitionD :: ByteString -> Data -> Data
transitionD w post = Constr 0 [B w, post]

evidenceD :: Data -> Data -> Data
evidenceD trans aux = Constr 0 [trans, aux]

noAuxD :: Data
noAuxD = Constr 0 []

fieldItemAuxD :: Data -> Data
fieldItemAuxD carriage = Constr 28 [carriage]

otherAuxD :: Data
otherAuxD = Constr 1 [I 0, I 0, Constr 0 [B ""]]

controlAndStageD :: NativeControlSpec -> Integer -> Data
controlAndStageD c stage = Constr 0 [nativeControlD c, I stage]
