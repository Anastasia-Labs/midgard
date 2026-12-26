{-# LANGUAGE OverloadedStrings #-}

{- | Independent pure Haskell models, fixtures, and TypeScript-twin golden
vectors for K159 ("Midgard.Lib.Cek.Staged.Arm",
"Midgard.Lib.Cek.Staged.Product", and "Midgard.Lib.Cek.Staged.Loops").

Every expected value passed to 'Testing.Probe.Returns' in "Kernels.CekStaged2"
is computed from these independent specifications or copied verbatim from the
Aiken golden suites — never from the Plutarch port.
-}
module Kernels.CekStaged2Model (
  -- * Primitives, CBOR & hex
  blake,
  sha256,
  sha3_256,
  blake2b224,
  keccak256,
  ripemd160,
  serialiseD,
  deserialiseD,
  hexBS,
  hexData,
  cborUint,
  cborBytes,
  boolD,
  optD,
  intToBE,
  beToInt,
  intToLE,
  leToInt,

  -- * Chunk trees, staging & reference inputs
  chunkBytesM,
  chunkRootModel,
  flatRootModel,
  flatRootOfPiecesModel,
  patternBytes,
  textBytes,
  flipLastByte,
  chunksOf,
  chunksOfPieces,
  runsOf,
  refOf,
  runDatum,
  stagingInput,
  otherInput,
  StagingM (..),
  stageOperands,
  stagePieces,
  noStaging,
  stagingTx,

  -- * Semantic constants & Data summaries
  integerTypeCborM,
  bytesTypeCborM,
  stringTypeCborM,
  booleanTypeCborM,
  dataTypeCborM,
  indicesTypeCborM,
  emptyDataListRootM,
  emptyEnvRootM,
  emptyContRootM,
  errorTermRootM,
  bytesMemoryModel,
  bytesDataCborLengthModel,
  bytesDataSummaryModel,
  integerMemoryModel,
  canonicalOfInt,
  canonicalD,
  magnitudeWordsModel,
  integerLeafModel,
  semanticBytesVal,
  semanticPiecesVal,
  semanticIntCborVal,
  semanticIntVal,
  smallIntResultModel,
  boolResultModel,
  zeroIntModel,
  dataSummaryModel,
  emptyDataListSummaryModel,
  prependDataListSummaryModel,
  listDataNodeHashModel,
  indicesSemanticVal,
  suffixesModel,

  -- * Arm & loop witness / bound constructors
  int64MinM,
  int64MaxM,
  topInt,
  bottomInt,
  pastTopInt,
  pastTopCbor,
  pastBottomCbor,
  overBandCbor,
  magnitudeInt,
  inlineOp,
  stagedOp,
  bytesLeafOp,
  intLeafOp,
  smallIntOp,
  stagedMaterialD,
  armInputsD,
  builtinSuccessWitD,
  builtinFailureWitD,
  semanticRootsD,
  machineStateD,
  preMachineStateD,
  exactStateModel,
  coreBoundD,
  armBoundWith,
  loopCursorD,
  productStateD,
  carryD,
  serialiseStateD,
  serialiseHopD,
  writeBitsStartD,
  writeBitsHopD,
  writeBitsStateD,
  writeBitsWalkD,

  -- * Budget models & signature vectors
  budgetD,
  divisionBudgetModel,
  signatureBudgetModel,
  integerToBytesBudgetModel,
  writeBitsBudgetModel,
  ed25519Key,
  schnorrKey,
  onCurveKey,
  offCurveKey,
  ed25519Sig9216,
  ed25519Sig65536,
  schnorrSig9216,
  schnorrSig65536,
) where

import Codec.Serialise qualified as Serialise
import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy qualified as LBS
import Data.Word (Word8)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Testing.Tx (Tx (..), adaValue, emptyTx)

-- Primitives, CBOR & hex -------------------------------------------------------

blake, sha256, sha3_256, blake2b224, keccak256, ripemd160 :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin
sha256 = Builtins.fromBuiltin . Builtins.sha2_256 . Builtins.toBuiltin
sha3_256 = Builtins.fromBuiltin . Builtins.sha3_256 . Builtins.toBuiltin
blake2b224 = Builtins.fromBuiltin . Builtins.blake2b_224 . Builtins.toBuiltin
keccak256 = Builtins.fromBuiltin . Builtins.keccak_256 . Builtins.toBuiltin
ripemd160 = Builtins.fromBuiltin . Builtins.ripemd_160 . Builtins.toBuiltin

serialiseD :: Data -> ByteString
serialiseD = LBS.toStrict . Serialise.serialise

deserialiseD :: ByteString -> Data
deserialiseD = Serialise.deserialise . LBS.fromStrict

hexBS :: ByteString -> ByteString
hexBS h = case Base16.decode h of
  Right bs -> bs
  Left err -> error ("hexBS: " <> err)

hexData :: ByteString -> Data
hexData = deserialiseD . hexBS

intToBEFixed :: Int -> Integer -> ByteString
intToBEFixed k n = BS.pack [fromInteger ((n `shiftR` (8 * (k - 1 - i))) .&. 0xff) | i <- [0 .. k - 1]]

intToBE :: Integer -> ByteString
intToBE 0 = BS.empty
intToBE n = BS.reverse (go n)
  where
    go 0 = BS.empty
    go m = BS.cons (fromInteger (m .&. 0xff)) (go (m `shiftR` 8))

beToInt :: ByteString -> Integer
beToInt = BS.foldl' (\acc b -> (acc `shiftL` 8) + toInteger b) 0

intToLE :: Integer -> ByteString
intToLE = BS.reverse . intToBE

leToInt :: ByteString -> Integer
leToInt = beToInt . BS.reverse

cborUint :: Integer -> ByteString
cborUint n
  | n < 0 = error "cborUint: negative"
  | n < 24 = BS.singleton (fromInteger n)
  | n < 256 = BS.pack [0x18, fromInteger n]
  | n < 65536 = BS.pack [0x19, fromInteger (n `div` 256), fromInteger (n `mod` 256)]
  | n < 4294967296 = BS.cons 0x1a (intToBEFixed 4 n)
  | otherwise = BS.cons 0x1b (intToBEFixed 8 n)

cborBytes :: ByteString -> ByteString
cborBytes bs =
  let len = toInteger (BS.length bs)
      hd
        | len < 24 = BS.singleton (fromInteger (0x40 + len))
        | len < 256 = BS.pack [0x58, fromInteger len]
        | len < 65536 = BS.pack [0x59, fromInteger (len `div` 256), fromInteger (len `mod` 256)]
        | otherwise = BS.cons 0x5a (intToBEFixed 4 len)
   in hd <> bs

boolD :: Bool -> Data
boolD False = Constr 0 []
boolD True = Constr 1 []

optD :: Maybe Data -> Data
optD Nothing = Constr 1 []
optD (Just d) = Constr 0 [d]

-- Chunk trees, staging & reference inputs --------------------------------------

chunkBytesM :: Int
chunkBytesM = 4095

chunkRootModel :: ByteString -> ByteString
chunkRootModel bs
  | BS.length bs > chunkBytesM = error "chunkRootModel: chunk too long"
  | otherwise = blake ("MidgardCekBlobChunkV1" <> cborBytes bs)

branchRootModel :: ByteString -> ByteString -> Integer -> ByteString
branchRootModel l r len =
  blake ("MidgardCekBlobBranchV1\x83\x58\x20" <> l <> "\x58\x20" <> r <> cborUint len)

foldFlatTree :: [ByteString] -> Integer -> Integer -> ByteString
foldFlatTree [only] _ _ = only
foldFlatTree nodes width total = foldFlatTree (step 0 nodes) (width * 2) total
  where
    step _ [] = []
    step _ [x] = [x]
    step start (l : r : rest) =
      let next = start + width * 2
          end' = min next total
       in branchRootModel l r (end' - start) : step next rest

flatRootModel :: ByteString -> ByteString
flatRootModel bs
  | BS.length bs <= chunkBytesM = chunkRootModel bs
  | otherwise =
      let chunks = chunksOf bs
       in foldFlatTree (map chunkRootModel chunks) (toInteger chunkBytesM) (toInteger (BS.length bs))

flatRootOfPiecesModel :: [ByteString] -> ByteString
flatRootOfPiecesModel = flatRootModel . BS.concat

patternBytes :: Int -> Int -> ByteString
patternBytes len shift =
  BS.pack [fromIntegral ((i + shift) `mod` 256) | i <- [0 .. len - 1]]

textBytes :: Int -> ByteString
textBytes len = BS.take len (BS.concat (replicate ((len `div` 20) + 1) "staged operand text "))

flipLastByte :: ByteString -> ByteString
flipLastByte bs
  | BS.null bs = error "flipLastByte: empty"
  | otherwise = BS.init bs <> BS.singleton (BS.last bs + 1)

chunksOf :: ByteString -> [ByteString]
chunksOf bs
  | BS.null bs = []
  | BS.length bs <= chunkBytesM = [bs]
  | otherwise = let (h, t) = BS.splitAt chunkBytesM bs in h : chunksOf t

chunksOfPieces :: [ByteString] -> [ByteString]
chunksOfPieces = chunksOf . BS.concat

runsOf :: [ByteString] -> [[ByteString]]
runsOf [] = []
runsOf (a : b : c : rest) = [a, b, c] : runsOf rest
runsOf short = [short]

-- | Deterministic TxOutRef whose bytes preserve ledger ordering for ascending seeds.
refOf :: Integer -> TxOutRef
refOf seed =
  let hi = fromInteger ((seed `shiftR` 8) .&. 0xff)
      lo = fromInteger (seed .&. 0xff)
   in TxOutRef (TxId (toBuiltin (BS.replicate 30 0 <> BS.pack [hi, lo]))) seed

dummyOut :: OutputDatum -> TxOut
dummyOut dat =
  TxOut
    { txOutAddress = Address (PubKeyCredential (PubKeyHash (toBuiltin (BS.replicate 28 7)))) Nothing
    , txOutValue = adaValue 2_000_000
    , txOutDatum = dat
    , txOutReferenceScript = Nothing
    }

runDatum :: [ByteString] -> Data
runDatum chunks = Constr 0 [List (map B chunks)]

stagingInput :: Integer -> [ByteString] -> TxInInfo
stagingInput seed chunks = TxInInfo (refOf seed) (dummyOut (OutputDatum (Datum (toBuiltin (runDatum chunks)))))

otherInput :: Integer -> TxInInfo
otherInput seed = TxInInfo (refOf seed) (dummyOut NoOutputDatum)

data StagingM = StagingM
  { stRefInputs :: [TxInInfo]
  , stRefs :: [Data]
  , stOperands :: [[Integer]]
  }

stagePieces :: [[ByteString]] -> StagingM
stagePieces operands =
  let go _ [] = ([], [])
      go next (ps : rest) =
        let runs =
              case chunksOfPieces ps of
                [] -> [[BS.empty]]
                cs -> runsOf cs
            cnt = toInteger (length runs)
            inps = zipWith (\i r -> stagingInput (10 + next + i) r) [0 ..] runs
            (laterInps, laterIdxs) = go (next + cnt) rest
         in (inps <> laterInps, [next .. next + cnt - 1] : laterIdxs)
      (inps, idxs) = go 0 operands
   in StagingM
        { stRefInputs = otherInput 1 : inps
        , stRefs = map (toData . txInInfoOutRef) inps
        , stOperands = idxs
        }

stageOperands :: [ByteString] -> StagingM
stageOperands = stagePieces . map (: [])

noStaging :: StagingM
noStaging = StagingM [] [] []

stagingTx :: StagingM -> Tx
stagingTx st = emptyTx {referenceInputs = stRefInputs st}

-- Semantic constants & Data summaries ------------------------------------------

integerTypeCborM, bytesTypeCborM, stringTypeCborM, booleanTypeCborM, dataTypeCborM, indicesTypeCborM :: ByteString
integerTypeCborM = "\x9f\x00\xff"
bytesTypeCborM = "\x9f\x01\xff"
stringTypeCborM = "\x9f\x02\xff"
booleanTypeCborM = "\x9f\x04\xff"
dataTypeCborM = "\x9f\x08\xff"
indicesTypeCborM = "\x9f\x05\x00\xff"

emptyDataListRootM :: ByteString
emptyDataListRootM = blake "MidgardCekDataListNodeV1\x80"

emptyEnvRootM :: ByteString
emptyEnvRootM = blake "MidgardCekEnvironmentNodeV1\x81\x00"

emptyContRootM :: ByteString
emptyContRootM = blake "MidgardCekContinuationNodeV1\x81\x00"

errorTermRootM :: ByteString
errorTermRootM = blake "MidgardCekTermNodeV1\x81\x06"

bytesMemoryModel :: Integer -> Integer
bytesMemoryModel 0 = 1
bytesMemoryModel n = (n - 1) `div` 8 + 1

bytesDataCborLengthModel :: Integer -> Integer
bytesDataCborLengthModel len
  | len < 24 = 1 + len
  | len <= 64 = 2 + len
  | otherwise =
      let full = len `div` 64
          rem' = len `mod` 64
          tailLen
            | rem' == 0 = 0
            | rem' < 24 = 1 + rem'
            | otherwise = 2 + rem'
       in 2 + 66 * full + tailLen

bytesDataSummaryModel :: Integer -> ByteString -> Data
bytesDataSummaryModel len root =
  let cborLen = bytesDataCborLengthModel len
      mem = 4 + bytesMemoryModel len
      nodeRoot =
        blake $
          "MidgardCekDataNodeV1\x85\x05\x58\x20"
            <> root
            <> cborUint len
            <> cborUint cborLen
            <> cborUint mem
   in Constr 0 [B nodeRoot, I cborLen, I mem]

integerMemoryModel :: Integer -> Integer
integerMemoryModel n =
  let mag = abs n
   in if mag == 0
        then 1
        else
          let bitLen = go 0 mag
              go acc 0 = acc
              go acc m = go (acc + 1) (m `shiftR` 1)
           in (bitLen - 1) `div` 64 + 1

canonicalOfInt :: Integer -> (Bool, ByteString)
canonicalOfInt n
  | n >= 0 = (False, intToBE n)
  | otherwise = (True, intToBE ((-n) - 1))

canonicalD :: (Bool, ByteString) -> Data
canonicalD (neg, arg) = Constr 0 [boolD neg, B arg]

magnitudeWordsModel :: (Bool, ByteString) -> Integer
magnitudeWordsModel (neg, arg) =
  let len = toInteger (BS.length arg)
   in if neg && len `mod` 8 == 0 && BS.all (== 0xff) arg
        then len `div` 8 + 1
        else
          if len == 0
            then 1
            else (len + 7) `div` 8

integerLeafModel :: ByteString -> Integer -> Integer -> Data
integerLeafModel cborRoot cborLen words' =
  let mem = 4 + words'
      nodeRoot =
        blake $
          "MidgardCekDataNodeV1\x84\x04\x58\x20"
            <> cborRoot
            <> cborUint cborLen
            <> cborUint mem
   in Constr 0 [B nodeRoot, I cborLen, I mem]

semanticPiecesVal :: [ByteString] -> Bool -> Data
semanticPiecesVal pieces isStr =
  let len = sum (map (toInteger . BS.length) pieces)
      typeCbor = if isStr then stringTypeCborM else bytesTypeCborM
      mem = if isStr then len `quot` 4 else bytesMemoryModel len
   in Constr 1 [B typeCbor, bytesDataSummaryModel len (flatRootOfPiecesModel pieces), I mem]

semanticBytesVal :: ByteString -> Bool -> Data
semanticBytesVal bs = semanticPiecesVal [bs]

semanticIntCborVal :: ByteString -> Integer -> Data
semanticIntCborVal intCbor words' =
  Constr
    1
    [ B integerTypeCborM
    , integerLeafModel (flatRootModel intCbor) (toInteger (BS.length intCbor)) words'
    , I words'
    ]

semanticIntVal :: Integer -> Data
semanticIntVal n =
  let intCbor = serialiseD (I n)
      words' = magnitudeWordsModel (canonicalOfInt n)
   in semanticIntCborVal intCbor words'

smallIntResultModel :: Integer -> Data
smallIntResultModel n =
  let intCbor = serialiseD (I n)
   in Constr 1 [B integerTypeCborM, integerLeafModel (flatRootModel intCbor) (toInteger (BS.length intCbor)) 1, I 1]

boolResultModel :: Bool -> Data
boolResultModel b =
  let tag :: Word8
      tag = if b then 1 else 0
      root =
        blake $
          "MidgardCekDataNodeV1\x86\x00"
            <> BS.singleton tag
            <> "\x00\x58\x20"
            <> emptyDataListRootM
            <> "\x03\x04"
   in Constr 1 [B booleanTypeCborM, Constr 0 [B root, I 3, I 4], I 1]

zeroIntModel :: Data
zeroIntModel = smallIntResultModel 0

emptyDataListSummaryModel :: Data
emptyDataListSummaryModel = Constr 0 [B emptyDataListRootM, I 0, I 0, I 0]

prependDataListSummaryModel :: Data -> Data -> Data
prependDataListSummaryModel (Constr 0 [B hRoot, I hCbor, I hMem]) (Constr 0 [B tRoot, I tLen, I tPay, I tMem]) =
  let len' = tLen + 1
      pay' = hCbor + tPay
      mem' = hMem + tMem
      root' =
        blake $
          "MidgardCekDataListNodeV1\x87\x58\x20"
            <> hRoot
            <> cborUint hCbor
            <> cborUint hMem
            <> "\x58\x20"
            <> tRoot
            <> cborUint len'
            <> cborUint pay'
            <> cborUint mem'
   in Constr 0 [B root', I len', I pay', I mem']
prependDataListSummaryModel _ _ = error "prependDataListSummaryModel: bad shape"

listDataNodeHashModel :: Integer -> ByteString -> Integer -> Integer -> ByteString
listDataNodeHashModel cnt root cborLen mem =
  blake $
    "MidgardCekDataNodeV1\x85\x03"
      <> cborUint cnt
      <> "\x58\x20"
      <> root
      <> cborUint cborLen
      <> cborUint mem

dataSummaryModel :: Data -> Data
dataSummaryModel (I n) =
  let intCbor = serialiseD (I n)
      words' = integerMemoryModel n
   in integerLeafModel (flatRootModel intCbor) (toInteger (BS.length intCbor)) words'
dataSummaryModel (B bs) = bytesDataSummaryModel (toInteger (BS.length bs)) (flatRootModel bs)
dataSummaryModel (List xs) =
  let seqSum = foldr (prependDataListSummaryModel . dataSummaryModel) emptyDataListSummaryModel xs
   in case seqSum of
        Constr 0 [B itemsRoot, I itemsCount, I payloadCbor, I itemsMem] ->
          let cborLen = if itemsCount == 0 then 1 else 2 + payloadCbor
              mem = 4 + itemsMem
              root = listDataNodeHashModel itemsCount itemsRoot cborLen mem
           in Constr 0 [B root, I cborLen, I mem]
        _ -> error "dataSummaryModel: bad list seq"
dataSummaryModel _ = error "dataSummaryModel: only I/B/List needed"

suffixesModel :: [Integer] -> [Data]
suffixesModel [] = [emptyDataListSummaryModel]
suffixesModel (x : xs) =
  let ts = suffixesModel xs
   in case ts of
        (t : _) -> prependDataListSummaryModel (dataSummaryModel (I x)) t : ts
        [] -> error "unreachable"

indicesSemanticVal :: [Integer] -> Data
indicesSemanticVal xs =
  let summary = dataSummaryModel (List (map I xs))
      mem = toInteger (length xs)
   in Constr 1 [B indicesTypeCborM, summary, I mem]

-- Arm & loop constructors ------------------------------------------------------

int64MinM, int64MaxM :: Integer
int64MinM = -9223372036854775808
int64MaxM = 9223372036854775807

topInt, bottomInt, pastTopInt :: Integer
topInt = (2 :: Integer) ^ (262143 :: Int) - 1
bottomInt = -((2 :: Integer) ^ (262143 :: Int))
pastTopInt = (2 :: Integer) ^ (262143 :: Int)

encodeIndefBignum :: Word8 -> ByteString -> ByteString
encodeIndefBignum tagByte arg =
  BS.pack [tagByte, 0x5f] <> go arg <> "\xff"
  where
    go bs
      | BS.null bs = BS.empty
      | BS.length bs >= 64 =
          let (h, t) = BS.splitAt 64 bs
           in "\x58\x40" <> h <> go t
      | otherwise = cborBytes bs

pastTopCbor, pastBottomCbor, overBandCbor :: ByteString
pastTopCbor = encodeIndefBignum 0xc2 (BS.cons 0x80 (BS.replicate 32767 0))
pastBottomCbor = encodeIndefBignum 0xc3 (BS.cons 0x80 (BS.replicate 32767 0))
overBandCbor = encodeIndefBignum 0xc2 (BS.cons 0x01 (BS.replicate 32768 0))

magnitudeInt :: Int -> Int -> Integer
magnitudeInt len shift = beToInt (BS.cons 0x5a (patternBytes (len - 1) shift))

inlineOp :: ByteString -> Data
inlineOp bs = Constr 0 [B bs]

stagedOp :: Integer -> Data
stagedOp idx = Constr 1 [I idx]

bytesLeafOp :: ByteString -> Data
bytesLeafOp bs = Constr 2 [B (flatRootModel bs), I (toInteger (BS.length bs))]

intLeafOp :: Integer -> Data
intLeafOp n =
  let intCbor = serialiseD (I n)
   in Constr 3 [B (flatRootModel intCbor), I (toInteger (BS.length intCbor)), I (magnitudeWordsModel (canonicalOfInt n))]

smallIntOp :: Integer -> Data
smallIntOp n = Constr 4 [I n]

stagedMaterialD :: StagingM -> [Data] -> Data
stagedMaterialD st srcs =
  Constr
    0
    [ Constr 0 [List (stRefs st), List (map (List . map I) (stOperands st))]
    , List srcs
    ]

armInputsD :: [[ByteString]] -> [[Integer]] -> Data
armInputsD runs operands =
  Constr
    0
    [ I 0
    , List []
    , Map []
    , boolResultModel False
    , List (map (List . map B) runs)
    , List (map (List . map I) operands)
    ]

builtinSuccessWitD :: Integer -> [Data] -> Data -> Data -> Data
builtinSuccessWitD tag args res mat = Constr 31 [I tag, List args, res, mat]

builtinFailureWitD :: Integer -> [Data] -> Data -> Data
builtinFailureWitD tag args mat = Constr 36 [I tag, List args, mat]

semanticRootsD :: ByteString -> [Data] -> Data -> Data
semanticRootsD resRoot args res =
  Constr
    0
    [ Constr 0 [B BS.empty, I (toInteger (length args)), B resRoot, B BS.empty]
    , List args
    , res
    ]

machineStateD :: Integer -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data
machineStateD mode idx focus env cont aux cpu mem =
  Constr 0 [I mode, I idx, B focus, B env, B cont, I aux, I cpu, I mem]

preMachineStateD :: Data
preMachineStateD = machineStateD 3 7 (BS.replicate 32 0x11) emptyEnvRootM (BS.replicate 32 0x22) 0 1000 50

exactStateModel :: Data -> Integer -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Data
exactStateModel (Constr 0 [_, I idx, _, _, _, _, I cpu, I mem]) mode focus env cont aux dCpu dMem =
  machineStateD mode idx focus env cont aux (cpu + dCpu) (mem + dMem)
exactStateModel _ _ _ _ _ _ _ _ = error "exactStateModel: bad pre"

coreBoundD :: Data -> Data -> ByteString -> Integer -> Integer -> Integer -> Data -> Data
coreBoundD pre post witHash grp arm prog facts =
  Constr 0 [Constr 0 [], pre, post, B witHash, I arm, I grp, I prog, facts]

armBoundWith :: Data -> Data -> (Data, Data)
armBoundWith wit facts =
  let bound = coreBoundD preMachineStateD preMachineStateD (blake (serialiseD wit)) 5 31 3 facts
   in (bound, wit)

loopCursorD :: Maybe (Integer, Data) -> Data
loopCursorD Nothing = Constr 1 []
loopCursorD (Just (cur, st)) = Constr 0 [Constr 0 [I cur, st]]

productStateD :: Integer -> Integer -> Integer -> Integer -> Data
productStateD carry borrow ord inc = Constr 0 [I carry, I borrow, I ord, I inc]

carryD :: TxOutRef -> Integer -> Data
carryD ref off = Constr 0 [toData ref, I off]

serialiseStateD :: Data -> ByteString -> Data -> Maybe Data -> Data
serialiseStateD frame stackRoot frontier carry = Constr 0 [frame, B stackRoot, frontier, optD carry]

serialiseHopD :: [TxOutRef] -> [Integer] -> [Data] -> ByteString -> Data
serialiseHopD refs order restore base =
  Constr 0 [List (map toData refs), List (map I order), List restore, B base]

writeBitsStartD :: ByteString -> Integer -> ByteString -> Data
writeBitsStartD inp cnt root = Constr 0 [B inp, I cnt, B root]

writeBitsHopD :: Maybe Data -> [Integer] -> Data -> Data
writeBitsHopD mStart items tailSum = Constr 0 [optD mStart, List (map I items), tailSum]

writeBitsStateD :: ByteString -> ByteString -> Integer -> Data
writeBitsStateD out root cnt = Constr 0 [B out, B root, I cnt]

writeBitsWalkD :: Integer -> ByteString -> Data
writeBitsWalkD len root = Constr 0 [I len, B root]

-- Budgets & fixed signature vectors --------------------------------------------

budgetD :: Integer -> Integer -> Data
budgetD cpu mem = Constr 0 [I cpu, I mem]

divisionBudgetModel :: Integer -> Integer -> Integer -> Data
divisionBudgetModel tag x y =
  let a = max x y
      b = min x y
      cpu
        | x < y && (tag == 4 || tag == 5) = 85848
        | otherwise = max 85848 (123203 + 1716 * a + 7305 * b + 57 * a * a + 960 * a * b - 900 * b * b)
      mem = if tag <= 4 then max 1 (x - y) else y
   in budgetD cpu mem

signatureBudgetModel :: Integer -> Integer -> Data
signatureBudgetModel 21 msgMem = budgetD (53384111 + msgMem * 14333) 10
signatureBudgetModel 52 _ = budgetD 43053543 10
signatureBudgetModel 53 msgMem = budgetD (43574283 + msgMem * 26308) 10
signatureBudgetModel _ _ = error "signatureBudgetModel: bad tag"

widthCostSizeModel :: Integer -> Integer
widthCostSizeModel w
  | w <= 0 = 0
  | otherwise = (w - 1) `div` 8 + 1

integerToBytesBudgetModel :: Integer -> Integer -> Data
integerToBytesBudgetModel width inpMem =
  let y = widthCostSizeModel width
      z = inpMem
      cpu = 1293828 + 28716 * z + 63 * z * z
      mem = if y == 0 then z else y
   in budgetD cpu mem

writeBitsBudgetModel :: Integer -> Integer -> Data
writeBitsBudgetModel inpMem idxCount =
  budgetD (281145 + 18848 * idxCount) inpMem

ed25519Key, schnorrKey, onCurveKey, offCurveKey :: ByteString
ed25519Key = hexBS "ea4a6c63e29c520abef5507b132ec5f9954776aebebe7b92421eea691446d22c"
schnorrKey = hexBS "56b328b30c8bf5839e24058747879408bdb36241dc9c2e7c619faa12b2920967"
onCurveKey = BS.replicate 31 0 <> "\x01"
offCurveKey = BS.replicate 32 0xff

ed25519Sig9216, ed25519Sig65536, schnorrSig9216, schnorrSig65536 :: ByteString
ed25519Sig9216 = hexBS "d961b8397dbf30f76137bd920c359287df486c4cc3429ac75d66c07ed190ee71f35222fdd9d67e7418ab5b6c93099e6ffa30f5ffb50460695f1239386e9b030d"
ed25519Sig65536 = hexBS "04ed5fc52f4a8159c2ad55d0e9f0ff67c4f3164646bd7c34ca24ffcd4b1d893d9dfab324d99afc373aa9cca144cd681fc43c94fff1449567fcf8c6ad57704807"
schnorrSig9216 = hexBS "66e5eecf14219364f9540e4f1dbd92696b35baec085c75995e0f2cbe34f9668e7809385bdb78b1f74d522e2bdebbaca97625af6f261f4a78771141bea1b6bbcf"
schnorrSig65536 = hexBS "5f88e4bb68977fe0cc5f49a5583e4c14d45767ff6f031dfbd46a664dccb7009b464344b921a72ec1c44edd9ae892654d683d3e67fe3cf7149e74aa20c22c17ca"
