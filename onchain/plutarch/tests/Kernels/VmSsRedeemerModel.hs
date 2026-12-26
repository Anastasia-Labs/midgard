{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell golden models and fixtures for @Kernels.VmSsRedeemer@
(@K118-vm-ss-redeemer@). Does not import any module under test.
-}
module Kernels.VmSsRedeemerModel (
  -- * Primitives & CBOR
  blake2b256,
  serialiseDataBS,
  cborInt,
  be,
  defArrayHeader,
  defBytes,
  boolD,
  optionD,
  h28,
  h32,
  zero32,

  -- * Validation Merkle & BoundedItem chunks
  merkleBranch,
  appendLeafPeaks,
  buildPeaks,
  encodeFrontierCBOR,
  frontierCommitment,
  peakD,
  rawPeakD,
  merkleProofSiblings,
  chunkBytes,
  hashChunkModel,
  boundedCommitmentModel,
  chunkProofsForItem,
  chunkProofD,

  -- * CekDataTraverse & RedeemerItemProof models
  dataSummaryIntD,
  travInitD,
  travIntStartD,
  travTerminalD,
  encodeTravInitModel,
  encodeTravTerminalModel,
  RedeemerItemSpec (..),
  mkInitItemSpec,
  itemCtrlD,
  descCtrlD,
  itemDescriptorD,
  encodeItemPrefixModel,
  encodeItemControlModel,
  hashItemControlModel,
  itemSpanD,
  itemWitnessD,
  descStepClaimD,
  mkRedeemerItemCbor,

  -- * ValidationMachineState & RawScriptSourcesFrame models
  txProofCommitmentModel,
  hashValidationContextModel,
  hashWorkWitnessModel,
  hashRejectionCodeModel,
  redeemerItemLeafHashModel,
  machineStateD,
  oneStepWitD,
  RawWitnessSpec (..),
  defaultRawWitnessSpec,
  encodeRawWitnessItems,
  encodeRawWitnessCbor,
  rawWitnessDataItems,
  rawFramePrefixModel,
  rawFrameD,
  sampleCompactNormal,
  sampleWsCompact,
  sampleLengthsCbor,
  sampleContextCbor,

  -- * RedeemerNormalization models
  narrowPreimageHashModel,
  canonicalAuxHashModel,
  canonicalItemActionHashModel,
  canonicalActionHashModel,
  travActionIdModel,
  carrierIdModel,
  envelopeCommitmentModel,
  baseProvenanceIdModel,
  preparedResD,
  winningResD,
  EnvelopeSpec (..),
  defaultEnvelopeSpec,
  envelopeD,
  outerNormD,
  attestedStateD,
  foldMapTmplModel,
  finalizeFrameTmplModel,
) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Primitives & CBOR -----------------------------------------------------------

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialiseDataBS :: Data -> ByteString
serialiseDataBS = Builtins.fromBuiltin . Builtins.serialiseData . Builtins.dataToBuiltinData

cborInt :: Integer -> ByteString
cborInt = serialiseDataBS . I

be :: Int -> Integer -> ByteString
be width n = BS.pack [fromInteger ((n `shiftR` (8 * i)) .&. 0xff) | i <- [width - 1, width - 2 .. 0]]

defHeader :: Word8 -> Integer -> ByteString
defHeader major n
  | n < 0 = error "defHeader negative"
  | n < 24 = BS.singleton (major + fromInteger n)
  | n <= 0xff = BS.pack [major + 24, fromInteger n]
  | n <= 0xffff = BS.cons (major + 25) (be 2 n)
  | n <= 0xffffffff = BS.cons (major + 26) (be 4 n)
  | otherwise = error "defHeader > u32"

defArrayHeader :: Int -> ByteString
defArrayHeader = defHeader 0x80 . toInteger

defBytes :: ByteString -> ByteString
defBytes b = defHeader 0x40 (toInteger (BS.length b)) <> b

boolD :: Bool -> Data
boolD False = Constr 0 []
boolD True = Constr 1 []

optionD :: Maybe Data -> Data
optionD (Just x) = Constr 0 [x]
optionD Nothing = Constr 1 []

h28 :: Word8 -> ByteString
h28 = BS.replicate 28

h32 :: Word8 -> ByteString
h32 = BS.replicate 32

zero32 :: ByteString
zero32 = BS.replicate 32 0

-- Validation Merkle & BoundedItem chunks --------------------------------------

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
  defArrayHeader (length peaks) <> mconcat ["\x82" <> cborInt h <> defBytes p | (h, p) <- peaks]

frontierCommitment :: Integer -> [(Integer, ByteString)] -> ByteString
frontierCommitment cnt peaks =
  blake2b256 ("MidgardValidationMerkleFrontierV1" <> cborInt cnt <> encodeFrontierCBOR peaks)

peakD :: (Integer, ByteString) -> Data
peakD (h, p) = Constr 0 [I h, B p]

rawPeakD :: (Integer, ByteString) -> Data
rawPeakD (h, p) = List [I h, B p]

merkleProofSiblings :: [ByteString] -> Int -> [ByteString]
merkleProofSiblings leaves idx = go leaves idx
  where
    go [] _ = error "empty leaves"
    go [_] _ = []
    go xs i =
      let n = length xs
          largestPow2 k
            | k * 2 <= n = largestPow2 (k * 2)
            | otherwise = k
          p = largestPow2 1
       in if i < p
            then treeSibs (take p xs) i
            else go (drop p xs) (i - p)
    treeSibs [_] _ = []
    treeSibs xs i =
      let mid = length xs `div` 2
          (ls, rs) = splitAt mid xs
          rootOf [x] = x
          rootOf ys =
            let m = length ys `div` 2
             in merkleBranch (rootOf (take m ys)) (rootOf (drop m ys))
       in if i < mid
            then treeSibs ls i <> [rootOf rs]
            else treeSibs rs (i - mid) <> [rootOf ls]

chunkBytes :: Int
chunkBytes = 4_095

hashChunkModel :: Integer -> Integer -> Integer -> ByteString -> ByteString
hashChunkModel fieldIdx itemIdx chunkIdx chunk =
  blake2b256 $
    "MidgardBoundedItemChunkV1"
      <> "\x85\x01"
      <> cborInt fieldIdx
      <> cborInt itemIdx
      <> cborInt chunkIdx
      <> defBytes chunk

splitChunks :: ByteString -> [ByteString]
splitChunks bs
  | BS.null bs = [""]
  | otherwise = go bs
  where
    go b
      | BS.null b = []
      | otherwise = let (h, t) = BS.splitAt chunkBytes b in h : go t

boundedCommitmentModel :: Integer -> Integer -> ByteString -> ByteString
boundedCommitmentModel fieldIdx itemIdx fullBytes =
  let chunks = splitChunks fullBytes
      leaves = [hashChunkModel fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      peaks = buildPeaks leaves
      frontRoot = frontierCommitment (toInteger (length chunks)) peaks
   in blake2b256 $
        "MidgardBoundedItemCommitmentV1"
          <> "\x85\x01"
          <> cborInt fieldIdx
          <> cborInt itemIdx
          <> cborInt (toInteger (BS.length fullBytes))
          <> defBytes frontRoot

chunkProofD :: Integer -> Integer -> Integer -> Integer -> ByteString -> [(Integer, ByteString)] -> [ByteString] -> Data
chunkProofD fieldIdx itemIdx totLen chunkIdx chunk peaks sibs =
  Constr 0 [I 1, I fieldIdx, I itemIdx, I totLen, I chunkIdx, B chunk, List (peakD <$> peaks), List (B <$> sibs)]

chunkProofsForItem :: Integer -> Integer -> ByteString -> (ByteString, [Data])
chunkProofsForItem fieldIdx itemIdx fullBytes =
  let chunks = splitChunks fullBytes
      leaves = [hashChunkModel fieldIdx itemIdx (toInteger i) c | (i, c) <- zip [0 :: Int ..] chunks]
      peaks = buildPeaks leaves
      totLen = toInteger (BS.length fullBytes)
      comm = boundedCommitmentModel fieldIdx itemIdx fullBytes
      proofs =
        [ chunkProofD fieldIdx itemIdx totLen (toInteger i) c peaks (merkleProofSiblings leaves i)
        | (i, c) <- zip [0 :: Int ..] chunks
        ]
   in (comm, proofs)

-- CekDataTraverse & RedeemerItemProof models ----------------------------------

dataSummaryIntD :: Integer -> Data
dataSummaryIntD n =
  let cbor = cborInt n
      cborLen = toInteger (BS.length cbor)
      cborRoot = blake2b256 ("MidgardCekBlobChunkV1" <> defBytes cbor)
      mem = 5 -- 4 (base) + 1 (small int)
      h = blake2b256 ("MidgardCekDataNodeV1\x84\x04\x58\x20" <> cborRoot <> cborInt cborLen <> cborInt mem)
   in Constr 0 [B h, I cborLen, I mem]

emptyTravFrameRoot :: ByteString
emptyTravFrameRoot = ""

travInitD :: Integer -> Integer -> Data
travInitD start len =
  Constr 0 [I 1, I 0, I start, I len, I 0, B emptyTravFrameRoot, optionD Nothing, optionD Nothing, optionD Nothing]

travIntStartD :: Integer -> Integer -> Data
travIntStartD start len =
  Constr
    0
    [ I 1
    , I 1
    , I start
    , I len
    , I 0
    , B emptyTravFrameRoot
    , optionD (Just (Constr 0 [I 1, I 0, I start, I len, I 0, optionD Nothing]))
    , optionD Nothing
    , optionD Nothing
    ]

travTerminalD :: Integer -> Integer -> Data -> Data
travTerminalD start len summary =
  Constr 0 [I 1, I 7, I start, I len, I len, B emptyTravFrameRoot, optionD Nothing, optionD Nothing, optionD (Just summary)]

encodeTravInitModel :: Integer -> Integer -> ByteString
encodeTravInitModel start len =
  "\x89\x01\x00"
    <> cborInt start
    <> cborInt len
    <> "\x00"
    <> defBytes emptyTravFrameRoot
    <> "\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80"

encodeTravSummaryModel :: Data -> ByteString
encodeTravSummaryModel (Constr 0 [B h, I sz, I mem]) =
  "\x83" <> defBytes h <> cborInt sz <> cborInt mem
encodeTravSummaryModel _ = error "encodeTravSummaryModel: bad summary"

encodeTravTerminalModel :: Integer -> Integer -> Data -> ByteString
encodeTravTerminalModel start len summary =
  "\x89\x01\x07"
    <> cborInt start
    <> cborInt len
    <> cborInt len
    <> defBytes emptyTravFrameRoot
    <> "\xd8\x7a\x80\xd8\x7a\x80"
    <> "\xd8\x79\x9f"
    <> encodeTravSummaryModel summary
    <> "\xff"

data RedeemerItemSpec = RedeemerItemSpec
  { riVer :: Integer
  , riMode :: Integer
  , riStage :: Integer
  , riItemIdx :: Integer
  , riItemCnt :: Integer
  , riTotLen :: Integer
  , riComm :: ByteString
  , riExpTag :: Integer
  , riExpPtr :: Integer
  , riPurpTag :: Integer
  , riPtrIdx :: Integer
  , riDataOff :: Integer
  , riDataLen :: Integer
  , riExMem :: Integer
  , riExSteps :: Integer
  , riTrav :: Maybe (Data, ByteString)
  }

mkInitItemSpec :: Integer -> Integer -> Integer -> Integer -> ByteString -> Integer -> Integer -> RedeemerItemSpec
mkInitItemSpec mode ii ic tl comm et ep =
  RedeemerItemSpec
    { riVer = 1
    , riMode = mode
    , riStage = 0
    , riItemIdx = ii
    , riItemCnt = ic
    , riTotLen = tl
    , riComm = comm
    , riExpTag = et
    , riExpPtr = ep
    , riPurpTag = -1
    , riPtrIdx = -1
    , riDataOff = 0
    , riDataLen = 0
    , riExMem = -1
    , riExSteps = -1
    , riTrav = Nothing
    }

itemCtrlD :: RedeemerItemSpec -> Data
itemCtrlD s =
  Constr
    0
    [ I s.riVer
    , I s.riMode
    , I s.riStage
    , I s.riItemIdx
    , I s.riItemCnt
    , I s.riTotLen
    , B s.riComm
    , I s.riExpTag
    , I s.riExpPtr
    , I s.riPurpTag
    , I s.riPtrIdx
    , I s.riDataOff
    , I s.riDataLen
    , I s.riExMem
    , I s.riExSteps
    , optionD (fst <$> s.riTrav)
    ]

descCtrlD :: RedeemerItemSpec -> Data
descCtrlD s =
  Constr
    0
    [ I s.riVer
    , I s.riMode
    , I s.riStage
    , I s.riItemIdx
    , I s.riItemCnt
    , I s.riTotLen
    , B s.riComm
    , I s.riExpTag
    , I s.riExpPtr
    , I s.riPurpTag
    , I s.riPtrIdx
    , I s.riDataOff
    , I s.riDataLen
    , I s.riExMem
    , I s.riExSteps
    ]

itemDescriptorD :: RedeemerItemSpec -> Data
itemDescriptorD s =
  Constr
    0
    [ I s.riItemIdx
    , I s.riItemCnt
    , I s.riTotLen
    , B s.riComm
    , I s.riPurpTag
    , I s.riPtrIdx
    , I s.riDataOff
    , I s.riDataLen
    , I s.riExMem
    , I s.riExSteps
    ]

encodeItemPrefixModel :: RedeemerItemSpec -> ByteString
encodeItemPrefixModel s =
  "\x90"
    <> cborInt s.riVer
    <> cborInt s.riMode
    <> cborInt s.riStage
    <> cborInt s.riItemIdx
    <> cborInt s.riItemCnt
    <> cborInt s.riTotLen
    <> defBytes s.riComm
    <> cborInt s.riExpTag
    <> cborInt s.riExpPtr
    <> cborInt s.riPurpTag
    <> cborInt s.riPtrIdx
    <> cborInt s.riDataOff
    <> cborInt s.riDataLen
    <> cborInt s.riExMem
    <> cborInt s.riExSteps

encodeItemControlModel :: RedeemerItemSpec -> ByteString
encodeItemControlModel s =
  encodeItemPrefixModel s
    <> case s.riTrav of
      Nothing -> "\xd8\x7a\x80"
      Just (_, travCbor) -> "\xd8\x79\x9f" <> travCbor <> "\xff"

hashItemControlModel :: RedeemerItemSpec -> ByteString
hashItemControlModel s =
  blake2b256 ("MidgardRedeemerItemProofControlV1" <> encodeItemControlModel s)

itemSpanD :: Integer -> Integer -> Data
itemSpanD start len = Constr 0 [I start, I len]

itemWitnessD :: Data -> Maybe Data -> Maybe Data -> Data
itemWitnessD act cp ncp = Constr 0 [act, optionD cp, optionD ncp]

descStepClaimD :: RedeemerItemSpec -> Bool -> Data -> Maybe Data -> RedeemerItemSpec -> Data
descStepClaimD cur openTail cp ncp nxt =
  Constr 0 [descCtrlD cur, boolD openTail, cp, optionD ncp, descCtrlD nxt]

mkRedeemerItemCbor :: Integer -> Integer -> ByteString -> Integer -> Integer -> (ByteString, Integer, Integer)
mkRedeemerItemCbor purposeTag ptrIdx dataCbor mem steps =
  let header = "\x84" <> cborInt purposeTag <> cborInt ptrIdx <> defHeader 0x40 (toInteger (BS.length dataCbor))
      tailBytes = "\x82" <> cborInt mem <> cborInt steps
      full = header <> dataCbor <> tailBytes
   in (full, toInteger (BS.length header), toInteger (BS.length dataCbor))

-- ValidationMachineState & RawScriptSourcesFrame models -----------------------

txProofCommitmentModel :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
txProofCommitmentModel srcKind compact ws lengths =
  let dom =
        if srcKind == 0
          then "MidgardNativeTxProofSourceV1"
          else "MidgardForcedTxProofSourceV1"
   in blake2b256 (dom <> "\x01\x83" <> defBytes compact <> defBytes ws <> defBytes lengths)

hashValidationContextModel :: ByteString -> ByteString
hashValidationContextModel ctx = blake2b256 ("MidgardValidationContextV1" <> ctx)

hashWorkWitnessModel :: Integer -> Integer -> ByteString -> ByteString
hashWorkWitnessModel phaseTag pc wit =
  blake2b256 ("MidgardValidationWorkWitnessV1\x83" <> BS.singleton (fromInteger phaseTag) <> cborInt pc <> serialiseDataBS (B wit))

hashRejectionCodeModel :: Data -> ByteString
hashRejectionCodeModel reason = blake2b256 ("MidgardValidationRejectCodeV1" <> serialiseDataBS reason)

redeemerItemLeafHashModel :: Integer -> Integer -> ByteString -> ByteString
redeemerItemLeafHashModel idx totLen comm =
  blake2b256 ("MidgardRedeemerLeafV1" <> cborInt idx <> cborInt totLen <> defBytes comm)

machineStateD :: ByteString -> ByteString -> Integer -> Integer -> Integer -> ByteString -> Integer -> ByteString -> Data
machineStateD txComm ctxHash srcKind phaseTag pc workRoot verdictTag rejHash =
  Constr
    0
    [ I 1 -- version
    , B (h32 0x10) -- event_key_hash
    , B (h32 0x11) -- tx_id
    , B txComm -- transaction_commitment
    , B ctxHash -- validation_context_hash
    , Constr srcKind [] -- source_kind
    , B (h32 0x12) -- prior_utxo_root
    , Constr phaseTag [] -- phase
    , I pc -- program_counter
    , B workRoot -- work_root
    , I 0 -- execution_cpu
    , I 0 -- execution_memory
    , Constr verdictTag [] -- verdict
    , B rejHash -- rejection_code_hash
    ]

oneStepWitD :: ByteString -> Data -> Data
oneStepWitD witCbor claimedSucc = Constr 0 [B witCbor, claimedSucc]

sampleCompactNormal, sampleWsCompact, sampleLengthsCbor, sampleContextCbor :: ByteString
sampleCompactNormal = BS.replicate 80 0xab
sampleWsCompact = BS.replicate 70 0xcd
sampleLengthsCbor = BS.replicate 12 0xef
sampleContextCbor = BS.replicate 90 0x22

data RawWitnessSpec = RawWitnessSpec
  { rwCompact :: ByteString
  , rwWs :: ByteString
  , rwLengths :: ByteString
  , rwContext :: ByteString
  , rwResInCnt :: Integer
  , rwSigCnt :: Integer
  , rwSigFront :: ByteString
  , rwResPeaks :: [(Integer, ByteString)]
  , rwStage :: Integer
  , rwSrcCnt :: Integer
  , rwSrcPeaks :: [(Integer, ByteString)]
  , rwRedCnt :: Integer
  , rwRedPeaks :: [(Integer, ByteString)]
  , rwReplayCur :: Integer
  , rwReplayRem :: ByteString
  , rwSpendIdx :: Integer
  , rwPurpCnt :: Integer
  , rwPurpPeaks :: [(Integer, ByteString)]
  , rwOutCur :: Integer
  , rwOutCnt :: Integer
  , rwOutPeaks :: [(Integer, ByteString)]
  , rwOutTotCnt :: Integer
  , rwRecvScan :: (Integer, [(Integer, ByteString)], Integer, ByteString, ByteString, [(Integer, ByteString)])
  , rwInlineSrcCnt :: Integer
  , rwRedTotCnt :: Integer
  , rwObsScan :: ByteString
  , rwMintFold :: ByteString
  , rwResSchedHash :: ByteString
  , rwExt :: Maybe ByteString
  }

defaultRawWitnessSpec :: RawWitnessSpec
defaultRawWitnessSpec =
  RawWitnessSpec
    { rwCompact = sampleCompactNormal
    , rwWs = sampleWsCompact
    , rwLengths = sampleLengthsCbor
    , rwContext = sampleContextCbor
    , rwResInCnt = 2
    , rwSigCnt = 1
    , rwSigFront = h32 0x31
    , rwResPeaks = []
    , rwStage = 1
    , rwSrcCnt = 3
    , rwSrcPeaks = []
    , rwRedCnt = 0
    , rwRedPeaks = []
    , rwReplayCur = 0
    , rwReplayRem = h32 0x32
    , rwSpendIdx = 0
    , rwPurpCnt = 0
    , rwPurpPeaks = []
    , rwOutCur = 0
    , rwOutCnt = 0
    , rwOutPeaks = []
    , rwOutTotCnt = 0
    , rwRecvScan = (0, [], 0, "", "", [])
    , rwInlineSrcCnt = 3
    , rwRedTotCnt = 2
    , rwObsScan = "\x83\x00\x40\x00"
    , rwMintFold = "\x8c\x20\x00\x40\x40\x00\x40\x00\x00\x00\x40\x00\x80"
    , rwResSchedHash = h32 0x33
    , rwExt = Nothing
    }

encodeRawWitnessItems :: RawWitnessSpec -> [ByteString]
encodeRawWitnessItems s =
  let (rsCnt, rsPeaks, rCnt, rPrev, rCand, rDescPeaks) = s.rwRecvScan
      recvCbor =
        "\x86"
          <> cborInt rsCnt
          <> encodeFrontierCBOR rsPeaks
          <> cborInt rCnt
          <> defBytes rPrev
          <> defBytes rCand
          <> encodeFrontierCBOR rDescPeaks
      base =
        [ defBytes s.rwCompact
        , defBytes s.rwWs
        , defBytes s.rwLengths
        , defBytes s.rwContext
        , cborInt s.rwResInCnt
        , cborInt s.rwSigCnt
        , defBytes s.rwSigFront
        , encodeFrontierCBOR s.rwResPeaks
        , cborInt s.rwStage
        , cborInt s.rwSrcCnt
        , encodeFrontierCBOR s.rwSrcPeaks
        , cborInt s.rwRedCnt
        , encodeFrontierCBOR s.rwRedPeaks
        , cborInt s.rwReplayCur
        , defBytes s.rwReplayRem
        , cborInt s.rwSpendIdx
        , cborInt s.rwPurpCnt
        , encodeFrontierCBOR s.rwPurpPeaks
        , cborInt s.rwOutCur
        , cborInt s.rwOutCnt
        , encodeFrontierCBOR s.rwOutPeaks
        , cborInt s.rwOutTotCnt
        , recvCbor
        , cborInt s.rwInlineSrcCnt
        , cborInt s.rwRedTotCnt
        , s.rwObsScan
        , s.rwMintFold
        , defBytes s.rwResSchedHash
        ]
   in case s.rwExt of
        Nothing -> base
        Just e -> base <> [defBytes e]

encodeRawWitnessCbor :: RawWitnessSpec -> ByteString
encodeRawWitnessCbor s =
  let xs = encodeRawWitnessItems s
   in defArrayHeader (length xs) <> mconcat xs

rawWitnessDataItems :: RawWitnessSpec -> [Data]
rawWitnessDataItems s =
  let (rsCnt, rsPeaks, rCnt, rPrev, rCand, rDescPeaks) = s.rwRecvScan
      recvD =
        List
          [ I rsCnt
          , List (rawPeakD <$> rsPeaks)
          , I rCnt
          , B rPrev
          , B rCand
          , List (rawPeakD <$> rDescPeaks)
          ]
      obsD = List [I 0, B "", I 0]
      mintD = List [I (-1), I 0, B "", B "", I 0, B "", I 0, I 0, I 0, B "", I 0, List []]
      base =
        [ B s.rwCompact
        , B s.rwWs
        , B s.rwLengths
        , B s.rwContext
        , I s.rwResInCnt
        , I s.rwSigCnt
        , B s.rwSigFront
        , List (rawPeakD <$> s.rwResPeaks)
        , I s.rwStage
        , I s.rwSrcCnt
        , List (rawPeakD <$> s.rwSrcPeaks)
        , I s.rwRedCnt
        , List (rawPeakD <$> s.rwRedPeaks)
        , I s.rwReplayCur
        , B s.rwReplayRem
        , I s.rwSpendIdx
        , I s.rwPurpCnt
        , List (rawPeakD <$> s.rwPurpPeaks)
        , I s.rwOutCur
        , I s.rwOutCnt
        , List (rawPeakD <$> s.rwOutPeaks)
        , I s.rwOutTotCnt
        , recvD
        , I s.rwInlineSrcCnt
        , I s.rwRedTotCnt
        , obsD
        , mintD
        , B s.rwResSchedHash
        ]
   in case s.rwExt of
        Nothing -> base
        Just e -> base <> [B e]

rawFramePrefixModel :: RawWitnessSpec -> ByteString
rawFramePrefixModel s =
  let cnt = maybe 28 (const 29) s.rwExt
   in defArrayHeader cnt <> mconcat (take 8 (encodeRawWitnessItems s))

rawFrameD :: RawWitnessSpec -> Data
rawFrameD s =
  let items = rawWitnessDataItems s
      pref = rawFramePrefixModel s
   in Constr
        0
        [ List items
        , I (toInteger (length items))
        , B pref
        , I (toInteger (BS.length pref))
        , B s.rwCompact
        , B s.rwWs
        , B s.rwLengths
        , B s.rwContext
        ]

-- RedeemerNormalization models ------------------------------------------------

narrowPreimageHashModel :: Data -> Data -> ByteString
narrowPreimageHashModel curCtrl travAct =
  blake2b256 ("MidgardScriptSourcesNarrowActionIdentityV1" <> serialiseDataBS (List [curCtrl, travAct]))

canonicalAuxHashModel :: Data -> ByteString
canonicalAuxHashModel aux =
  blake2b256 ("MidgardScriptSourcesAuxiliaryIdentityV1" <> serialiseDataBS aux)

canonicalItemActionHashModel :: Data -> Data -> Integer -> ByteString
canonicalItemActionHashModel curCtrl itemWit fam =
  case itemWit of
    Constr 0 [itemAct, cp, ncp]
      | fam == 0 || fam == 1 ->
          case itemAct of
            Constr 2 [travAct] -> narrowPreimageHashModel curCtrl travAct
            _ -> error "bad itemAct for narrow"
      | otherwise ->
          blake2b256 ("MidgardScriptSourcesNarrowActionIdentityV1" <> serialiseDataBS (List [curCtrl, itemAct, cp, ncp]))
    _ -> error "bad itemWit"

canonicalActionHashModel :: Data -> Integer -> ByteString
canonicalActionHashModel (Constr 18 [Constr 1 [], curCtrl, itemWit]) fam =
  canonicalItemActionHashModel curCtrl itemWit fam
canonicalActionHashModel _ _ = error "bad aux"

travActionIdModel :: Data -> ByteString
travActionIdModel travAct =
  blake2b256 ("MidgardScriptSourcesTraversalActionIdentityV1" <> serialiseDataBS travAct)

carrierIdModel :: Data -> ByteString
carrierIdModel base =
  blake2b256 ("MidgardScriptSourcesResolutionIdentityV1" <> serialiseDataBS base)

envelopeCommitmentModel ::
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString
envelopeCommitmentModel depId car carId fam auxH actH curPend expNext redCnt redTot bindH travH outH execH setH expDataH =
  blake2b256 $
    "MidgardScriptSourcesRedeemerEnvelopeCommitmentV1\x91\x01"
      <> defBytes depId
      <> cborInt car
      <> defBytes carId
      <> cborInt fam
      <> defBytes auxH
      <> defBytes actH
      <> defBytes curPend
      <> defBytes expNext
      <> cborInt redCnt
      <> cborInt redTot
      <> defBytes bindH
      <> defBytes travH
      <> defBytes outH
      <> defBytes execH
      <> defBytes setH
      <> defBytes expDataH

baseProvenanceIdModel :: Integer -> ByteString -> ByteString -> ByteString
baseProvenanceIdModel car carId envComm =
  blake2b256 ("MidgardScriptSourcesBaseProvenanceIdentityV1\x83" <> cborInt car <> defBytes carId <> defBytes envComm)

preparedResD :: Data
preparedResD =
  let preSt = machineStateD (h32 0x45) (h32 0x46) 0 8 10 (h32 0x47) 0 zero32
      resState = Constr 0 [I 1, preSt, B (h32 0x42), B (h32 0x43)]
   in Constr 0 [I 1, resState, B (h32 0x44)]

winningResD :: Data
winningResD = Constr 0 [I 1]

data EnvelopeSpec = EnvelopeSpec
  { esDepId :: ByteString
  , esCarrier :: Integer
  , esBase :: Data
  , esExpNextDataH :: ByteString
  , esActionFamily :: Integer
  , esAuxHash :: ByteString
  , esActHash :: ByteString
  , esCurPend :: ByteString
  , esExpNext :: ByteString
  , esRedCnt :: Integer
  , esRedTot :: Integer
  , esBinderH :: ByteString
  , esTravH :: ByteString
  , esOuterH :: ByteString
  , esExecH :: ByteString
  , esSettleH :: ByteString
  }

defaultEnvelopeSpec :: EnvelopeSpec
defaultEnvelopeSpec =
  EnvelopeSpec
    { esDepId = h32 0x51
    , esCarrier = 0
    , esBase = preparedResD
    , esExpNextDataH = ""
    , esActionFamily = 4
    , esAuxHash = h32 0x52
    , esActHash = h32 0x53
    , esCurPend = h32 0x54
    , esExpNext = h32 0x55
    , esRedCnt = 1
    , esRedTot = 3
    , esBinderH = h28 0x61
    , esTravH = h28 0x62
    , esOuterH = h28 0x63
    , esExecH = h28 0x64
    , esSettleH = h28 0x65
    }

envelopeCommitmentOf :: EnvelopeSpec -> ByteString
envelopeCommitmentOf e =
  envelopeCommitmentModel
    e.esDepId
    e.esCarrier
    (carrierIdModel e.esBase)
    e.esActionFamily
    e.esAuxHash
    e.esActHash
    e.esCurPend
    e.esExpNext
    e.esRedCnt
    e.esRedTot
    e.esBinderH
    e.esTravH
    e.esOuterH
    e.esExecH
    e.esSettleH
    e.esExpNextDataH

envelopeD :: EnvelopeSpec -> Data
envelopeD e =
  let carId = carrierIdModel e.esBase
      comm = envelopeCommitmentOf e
   in Constr
        0
        [ I 1
        , B "MidgardScriptSourcesRedeemerEnvelopeV1"
        , B e.esDepId
        , I e.esCarrier
        , e.esBase
        , B carId
        , B e.esExpNextDataH
        , I e.esActionFamily
        , B e.esAuxHash
        , B e.esActHash
        , B e.esCurPend
        , B e.esExpNext
        , I e.esRedCnt
        , I e.esRedTot
        , B e.esBinderH
        , B e.esTravH
        , B e.esOuterH
        , B e.esExecH
        , B e.esSettleH
        , B comm
        ]

outerNormD :: EnvelopeSpec -> ByteString -> ByteString -> Data -> Data -> Data
outerNormD e travActId nextPrefix travCtrl tmpl =
  let provId = baseProvenanceIdModel e.esCarrier (carrierIdModel e.esBase) (envelopeCommitmentOf e)
   in Constr
        0
        [ I 1
        , B "MidgardScriptSourcesOuterNormalizedV1"
        , B e.esDepId
        , B provId
        , B e.esBinderH
        , B e.esTravH
        , B e.esOuterH
        , B e.esExecH
        , B e.esSettleH
        , I e.esActionFamily
        , B e.esActHash
        , B travActId
        , B e.esCurPend
        , B e.esExpNext
        , I e.esRedCnt
        , I e.esRedTot
        , B nextPrefix
        , travCtrl
        , tmpl
        ]

attestedStateD :: EnvelopeSpec -> ByteString -> ByteString -> Data
attestedStateD e travActId actualNext =
  let provId = baseProvenanceIdModel e.esCarrier (carrierIdModel e.esBase) (envelopeCommitmentOf e)
   in Constr
        0
        [ I 1
        , B "MidgardScriptSourcesRedeemerExecutionAttestedV1"
        , B e.esDepId
        , B provId
        , B e.esBinderH
        , B e.esTravH
        , B e.esOuterH
        , B e.esExecH
        , B e.esSettleH
        , I e.esActionFamily
        , B e.esActHash
        , B travActId
        , B e.esCurPend
        , B e.esExpNext
        , B actualNext
        , I e.esRedCnt
        , I e.esRedTot
        ]

foldMapTmplModel :: Integer -> Integer -> Integer -> Integer -> Integer -> Data
foldMapTmplModel ver stage start len off =
  Constr
    0
    [ B ("\x89" <> cborInt ver <> cborInt stage <> cborInt start <> cborInt len <> cborInt off)
    , B "\xd8\x7a\x80\xd8\x7a\x80\xd8\x7a\x80"
    ]

finalizeFrameTmplModel :: Integer -> Integer -> Integer -> Integer -> Data
finalizeFrameTmplModel ver start len off =
  Constr
    1
    [ B ("\x89" <> cborInt ver)
    , B (cborInt start <> cborInt len <> cborInt off)
    , B "\xd8\x7a\x80\xd8\x7a\x80"
    ]
