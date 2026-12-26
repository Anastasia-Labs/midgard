{-# LANGUAGE OverloadedStrings #-}

{- | Independent pure Haskell models and transaction fixtures for K158
("Midgard.Lib.Cek.SemanticChain", "Midgard.Lib.Cek.Staged.Blob", and
"Midgard.Lib.Cek.Staged.Integer").

Every expected value passed to 'Testing.Probe.Returns' in "Kernels.CekStaged1"
is computed from these independent specifications, never from the Plutarch port.
-}
module Kernels.CekStaged1Model (
  -- * Primitives & hashing
  blake,
  serialiseD,
  cborUint,
  cborBytes,
  boolD,
  ordD,
  intToBE,
  beToInt,

  -- * Flat chunk-tree & staged blob models
  chunkBytesM,
  chunkRootModel,
  branchRootModel,
  flatRootModel,
  flatRootOfPiecesModel,
  patternBytes,
  patternChunks,
  patternPieces,
  runsOf,
  refOf,
  runDatum,
  stagingInput,
  otherInput,
  stagedInputsAndRefs,
  stagingTx,

  -- * Canonical integer CBOR & 512-byte limb models
  limbBytesM,
  limbBaseM,
  canonicalOfInt,
  canonicalD,
  encodeCanonicalIntModel,
  encodeIntPiecesModel,
  magnitudeWordsModel,
  integerLeafModel,
  toLimbsModel,
  fromLimbsModel,
  addLimbsModel,
  subLimbsModel,
  cmpMagModel,
  signedOfInt,
  signedD,
  addSignedModel,
  subSignedModel,
  productColsModel,
  carryColsModel,
  mulLimbsModel,
  intCborFromMagModel,
  compareCanonicalModel,
  countingInt,
  repeatedInt,
  bytePower,
  largestInt,
  smallestInt,
  magnitudeInt,
  withByteAt,

  -- * Semantic chain, witness & tx fixtures
  threadPolicyCs,
  threadPolicyBS,
  proverPkh,
  proverBS,
  inScriptHash,
  inScriptBS,
  nextScriptHash,
  nextScriptBS,
  dispScriptHash,
  dispScriptBS,
  threadTokenName,
  ownRefV3,
  ownRefD,
  coreGroupModel,
  semanticGroupModel,
  dummyMachineStateD,
  coreBoundD,
  stepDatumD,
  armActionD,
  loopActionD,
  sampleValWitnesses,
  sampleSemRootsD,
  sampleMapProjD,
  validSelectionAuxD,
  mkContinueCoreTx,
  mkContinueLoopTx,
  mkSelectionDispatchTx,
  sampleSemanticDatumD,
  sampleSelectionActionD,
) where

import Codec.Serialise qualified as Serialise
import Data.Bits (shiftL, shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Word (Word8)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  Value,
  toBuiltin,
  toData,
 )
import PlutusTx.Builtins qualified as Builtins
import Testing.Tx (Tx (..), adaValue, value)

-- Primitives & hashing ---------------------------------------------------------

blake :: ByteString -> ByteString
blake = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

serialiseD :: Data -> ByteString
serialiseD = LBS.toStrict . Serialise.serialise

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

ordD :: Ordering -> Data
ordD LT = Constr 0 []
ordD EQ = Constr 1 []
ordD GT = Constr 2 []

intToBE :: Integer -> ByteString
intToBE n
  | n < 0 = error "intToBE: negative"
  | n == 0 = BS.empty
  | otherwise = BS.pack (reverse (go n))
  where
    go 0 = []
    go k = fromInteger (k .&. 0xff) : go (k `shiftR` 8)

intToBEFixed :: Int -> Integer -> ByteString
intToBEFixed w n =
  let raw = intToBE n
      pad = w - BS.length raw
   in if pad < 0 then error "intToBEFixed: overflow" else BS.replicate pad 0 <> raw

beToInt :: ByteString -> Integer
beToInt = BS.foldl' (\acc b -> (acc `shiftL` 8) + toInteger b) 0

-- Flat chunk-tree & staged blob models -----------------------------------------

chunkBytesM :: Int
chunkBytesM = 4095

chunkRootModel :: ByteString -> ByteString
chunkRootModel chunk
  | BS.length chunk > chunkBytesM = error "chunkRootModel: over 4095"
  | otherwise = blake ("MidgardCekBlobChunkV1" <> cborBytes chunk)

branchRootModel :: ByteString -> ByteString -> Integer -> ByteString
branchRootModel l r len =
  blake ("MidgardCekBlobBranchV1\x83\x58\x20" <> l <> "\x58\x20" <> r <> cborUint len)

foldTreeModel :: [ByteString] -> Integer -> Integer -> ByteString
foldTreeModel [r] _ _ = r
foldTreeModel nodes width total = foldTreeModel (pairUp 0 nodes) (width * 2) total
  where
    pairUp _ [] = []
    pairUp _ [x] = [x]
    pairUp start (l : r : rest) =
      let next = start + width * 2
          end = min next total
       in branchRootModel l r (end - start) : pairUp next rest

splitChunks :: Int -> ByteString -> [ByteString]
splitChunks sz bs
  | BS.null bs = []
  | otherwise = let (h, t) = BS.splitAt sz bs in h : splitChunks sz t

flatRootModel :: ByteString -> ByteString
flatRootModel bs
  | BS.length bs <= chunkBytesM = chunkRootModel bs
  | otherwise =
      let chunks = splitChunks chunkBytesM bs
       in foldTreeModel (map chunkRootModel chunks) (toInteger chunkBytesM) (toInteger (BS.length bs))

flatRootOfPiecesModel :: [ByteString] -> ByteString
flatRootOfPiecesModel ps =
  let full = BS.concat ps
   in flatRootModel full

patternBytes :: Int -> Int -> ByteString
patternBytes len shift =
  BS.pack [fromIntegral ((i + shift) `mod` 256) | i <- [0 .. len - 1]]

patternChunks :: Int -> Int -> [ByteString]
patternChunks len shift
  | len <= chunkBytesM = [patternBytes len shift]
  | otherwise = patternBytes chunkBytesM shift : patternChunks (len - chunkBytesM) ((shift + chunkBytesM) `mod` 256)

patternPieces :: Int -> Int -> [ByteString]
patternPieces len shift
  | len <= 65536 = [patternBytes len shift]
  | otherwise = patternBytes 65536 shift : patternPieces (len - 65536) shift

runsOf :: [ByteString] -> [[ByteString]]
runsOf [] = []
runsOf xs = let (h, t) = splitAt 3 xs in h : runsOf t

refOf :: Integer -> TxOutRef
refOf seed = TxOutRef (TxId (toBuiltin (BS.replicate 31 0x10 <> BS.singleton (fromInteger seed)))) seed

runDatum :: [ByteString] -> Data
runDatum chunks = Constr 0 [List (map B chunks)]

stagingOutput :: OutputDatum -> TxOut
stagingOutput dat =
  TxOut
    { txOutAddress = Address (PubKeyCredential (PubKeyHash (toBuiltin (BS.replicate 28 7)))) Nothing
    , txOutValue = adaValue 2_000_000
    , txOutDatum = dat
    , txOutReferenceScript = Nothing
    }

stagingInput :: Integer -> [ByteString] -> TxInInfo
stagingInput seed chunks = TxInInfo (refOf seed) (stagingOutput (OutputDatum (Datum (Builtins.mkI 0 `seq` Builtins.dataToBuiltinData (runDatum chunks)))))

otherInput :: Integer -> TxInInfo
otherInput seed = TxInInfo (refOf seed) (stagingOutput NoOutputDatum)

stagedInputsAndRefs :: [[ByteString]] -> ([TxInInfo], [TxOutRef])
stagedInputsAndRefs runs =
  let seeds = [10 .. 10 + toInteger (length runs) - 1]
      stagings = zipWith stagingInput seeds runs
      interleaved = concatMap (\inp@(TxInInfo (TxOutRef _ s) _) -> [inp, otherInput (100 + s)]) stagings ++ [otherInput 200]
   in (otherInput 1 : interleaved, map refOf seeds)

stagingTx :: [TxInInfo] -> Tx -> Tx
stagingTx refInps tx = tx {referenceInputs = refInps}

-- Canonical integer CBOR & 512-byte limb models --------------------------------

limbBytesM :: Int
limbBytesM = 512

limbBaseM :: Integer
limbBaseM = 2 ^ (8 * limbBytesM)

canonicalOfInt :: Integer -> (Bool, ByteString)
canonicalOfInt n
  | n < 0 = (True, intToBE (-n - 1))
  | otherwise = (False, intToBE n)

canonicalD :: (Bool, ByteString) -> Data
canonicalD (neg, arg) = Constr 0 [boolD neg, B arg]

encodeCanonicalIntModel :: (Bool, ByteString) -> ByteString
encodeCanonicalIntModel (neg, arg) =
  let sz = BS.length arg
   in if sz <= 8
        then
          let v = beToInt arg
              n = if neg then -v - 1 else v
           in serialiseD (I n)
        else
          let tag = if neg then 0xc3 else 0xc2
           in if sz <= 64
                then BS.cons tag (cborBytes arg)
                else
                  let segs = splitChunks 64 arg
                   in BS.pack [tag, 0x5f] <> BS.concat (map cborBytes segs) <> "\xff"

encodeIntPiecesModel :: (Bool, ByteString) -> [ByteString]
encodeIntPiecesModel ci@(neg, arg) =
  let sz = BS.length arg
   in if sz <= 64
        then [encodeCanonicalIntModel ci]
        else
          let full = (sz - 1) `div` 64
              lastLen = sz - 64 * full
              opening = if neg then "\xc3\x5f" else "\xc2\x5f"
              segAt i = "\x58\x40" <> BS.take 64 (BS.drop (64 * i) arg)
              go i
                | full - i >= 8 = BS.concat [segAt (i + k) | k <- [0 .. 7]] : go (i + 8)
                | i < full = segAt i : go (i + 1)
                | otherwise = [cborBytes (BS.take lastLen (BS.drop (64 * full) arg)) <> "\xff"]
           in opening : go 0

magnitudeWordsModel :: (Bool, ByteString) -> Integer
magnitudeWordsModel (neg, arg) =
  let sz = toInteger (BS.length arg)
   in if neg && sz `mod` 8 == 0 && BS.all (== 0xff) arg
        then sz `div` 8 + 1
        else if sz == 0 then 1 else (sz + 7) `div` 8

integerLeafModel :: ByteString -> Integer -> Integer -> Data
integerLeafModel cborRoot cborLen words' =
  let mem = 4 + words'
      root = blake ("MidgardCekDataNodeV1\x84\x04" <> cborBytes cborRoot <> cborUint cborLen <> cborUint mem)
   in Constr 0 [B root, I cborLen, I mem]

toLimbsModel :: ByteString -> [Integer]
toLimbsModel bs = go (BS.length bs)
  where
    go end
      | end > limbBytesM = beToInt (BS.take limbBytesM (BS.drop (end - limbBytesM) bs)) : go (end - limbBytesM)
      | end > 0 = [beToInt (BS.take end bs)]
      | otherwise = []

fromLimbsModel :: [Integer] -> ByteString
fromLimbsModel limbs =
  case dropWhile (== 0) (reverse limbs) of
    [] -> BS.empty
    (top : rest) -> intToBE top <> BS.concat (map (intToBEFixed limbBytesM) rest)

intOfLimbs :: [Integer] -> Integer
intOfLimbs = foldr (\x acc -> x + limbBaseM * acc) 0

limbsOfInt :: Integer -> [Integer]
limbsOfInt n
  | n < 0 = error "limbsOfInt: negative"
  | n == 0 = []
  | otherwise = let (q, r) = n `quotRem` limbBaseM in r : limbsOfInt q

addLimbsModel :: [Integer] -> [Integer] -> [Integer]
addLimbsModel l r = limbsOfInt (intOfLimbs l + intOfLimbs r)

subLimbsModel :: [Integer] -> [Integer] -> [Integer]
subLimbsModel l r =
  let d = intOfLimbs l - intOfLimbs r
   in if d < 0 then error "subLimbsModel: underflow" else limbsOfInt d

cmpMagModel :: [Integer] -> [Integer] -> Ordering
cmpMagModel l r = compare (intOfLimbs l) (intOfLimbs r)

signedOfInt :: Integer -> (Bool, [Integer])
signedOfInt n
  | n < 0 = (True, limbsOfInt (-n))
  | otherwise = (False, limbsOfInt n)

signedD :: (Bool, [Integer]) -> Data
signedD (neg, limbs) = Constr 0 [boolD neg, List (map I limbs)]

intOfSigned :: (Bool, [Integer]) -> Integer
intOfSigned (neg, mag) = if neg then -(intOfLimbs mag) else intOfLimbs mag

addSignedModel :: (Bool, [Integer]) -> (Bool, [Integer]) -> (Bool, [Integer])
addSignedModel l r = signedOfInt (intOfSigned l + intOfSigned r)

subSignedModel :: (Bool, [Integer]) -> (Bool, [Integer]) -> (Bool, [Integer])
subSignedModel l r = signedOfInt (intOfSigned l - intOfSigned r)

productColsModel :: [Integer] -> [Integer] -> [Integer]
productColsModel [] _ = []
productColsModel (x : xs) r =
  case map (x *) r of
    (low : high) -> low : addCols high (productColsModel xs r)
    [] -> error "productColsModel: empty right"
  where
    addCols [] b = b
    addCols a [] = a
    addCols (a : as) (b : bs) = (a + b) : addCols as bs

carryColsModel :: [Integer] -> Integer -> [Integer]
carryColsModel cols carry = limbsOfInt (intOfLimbs cols + carry)

mulLimbsModel :: [Integer] -> [Integer] -> [Integer]
mulLimbsModel l r = limbsOfInt (intOfLimbs l * intOfLimbs r)

intCborFromMagModel :: (Bool, [Integer]) -> ByteString
intCborFromMagModel sl = encodeCanonicalIntModel (canonicalOfInt (intOfSigned sl))

compareCanonicalModel :: (Bool, ByteString) -> (Bool, ByteString) -> Ordering
compareCanonicalModel (ln, la) (rn, ra) =
  let toInt neg arg = if neg then -(beToInt arg) - 1 else beToInt arg
   in compare (toInt ln la) (toInt rn ra)

countingInt :: Int -> Integer
countingInt sz = beToInt (BS.pack [fromIntegral ((i `mod` 255) + 1) | i <- [sz, sz - 1 .. 1]])

repeatedInt :: Int -> Word8 -> Integer
repeatedInt sz b = beToInt (BS.replicate sz b)

bytePower :: Int -> Integer
bytePower bytes = 1 `shiftL` (8 * bytes)

largestInt :: Integer
largestInt = (1 `shiftL` 262143) - 1

smallestInt :: Integer
smallestInt = -(1 `shiftL` 262143)

magnitudeInt :: Int -> Integer
magnitudeInt sz = beToInt (BS.cons 1 (BS.pack [fromIntegral (i `mod` 256) | i <- [0 .. sz - 2]]))

withByteAt :: ByteString -> Int -> Word8 -> ByteString
withByteAt bs at v = BS.take at bs <> BS.singleton v <> BS.drop (at + 1) bs

-- Semantic chain, witness & tx fixtures ----------------------------------------

threadPolicyBS, proverBS, inScriptBS, nextScriptBS, dispScriptBS :: ByteString
threadPolicyBS = BS.replicate 28 0x11
proverBS = BS.replicate 28 0x22
inScriptBS = BS.replicate 28 0x33
nextScriptBS = BS.replicate 28 0x44
dispScriptBS = BS.replicate 28 0x55

threadPolicyCs :: CurrencySymbol
threadPolicyCs = CurrencySymbol (toBuiltin threadPolicyBS)

proverPkh :: PubKeyHash
proverPkh = PubKeyHash (toBuiltin proverBS)

inScriptHash, nextScriptHash, dispScriptHash :: ScriptHash
inScriptHash = ScriptHash (toBuiltin inScriptBS)
nextScriptHash = ScriptHash (toBuiltin nextScriptBS)
dispScriptHash = ScriptHash (toBuiltin dispScriptBS)

threadTokenName :: TokenName
threadTokenName = TokenName (toBuiltin ("t01" :: ByteString))

ownRefV3 :: TxOutRef
ownRefV3 = TxOutRef (TxId (toBuiltin (BS.replicate 32 0xaa))) 0

ownRefD :: Data
ownRefD = toData ownRefV3

coreGroupModel :: Integer -> Integer -> Maybe Integer -> Integer
coreGroupModel mode arm mTag = case mode of
  0 | (arm >= 0 && arm <= 10) || arm == 40 -> 0
  1 | arm == 41 -> 11
  1 | arm >= 13 && arm <= 27 -> 1
  2 | arm == 11 || arm == 12 -> 1
  6 | arm == 28 -> 1
  7 | arm == 29 -> 1
  8 | arm >= 33 && arm <= 35 -> 2
  3 -> case arm of
    30 -> case mTag of
      Just tag
        | tag > 86 -> 13
        | tag >= 29 && tag <= 69 && tag /= 52 && tag /= 53 -> 4
        | otherwise -> 3
      Nothing -> error "coreGroupModel: missing tag"
    31 -> 5
    32 -> 6
    36 -> 7
    37 -> 8
    38 -> case mTag of
      Just tag
        | tag == 59 || tag == 66 -> 12
        | tag > 86 -> 14
        | otherwise -> 9
      Nothing -> error "coreGroupModel: missing tag"
    39 -> 10
    _ -> error "coreGroupModel: invalid builtin arm"
  _ -> error "coreGroupModel: invalid mode/arm"

semanticGroupModel :: Integer -> Maybe Integer
semanticGroupModel tag
  | tag == 29 || tag == 30 = Just 0
  | tag `elem` [31, 32, 35] = Just 1
  | tag == 33 || tag == 34 = Just 2
  | tag == 36 = Just 3
  | tag == 37 || tag == 42 = Just 4
  | tag == 51 = Just 10
  | tag >= 47 && tag <= 50 = Just 6
  | tag `elem` [39, 40, 41, 44, 45, 46] = Just 5
  | tag >= 2 && tag <= 6 = Just 9
  | tag >= 0 && tag <= 9 = Just 8
  | (tag >= 10 && tag <= 25) || tag `elem` [53, 71, 72, 75, 76, 77, 78, 79, 84, 85, 86] = Just 7
  | tag `elem` [73, 74, 82, 83] = Just 11
  | tag == 80 = Just 12
  | otherwise = Nothing

h32 :: Word8 -> ByteString
h32 b = BS.replicate 32 b

dummyMachineStateD :: Data
dummyMachineStateD =
  Constr 0 [I 0, I 0, B (h32 1), B (h32 2), B (h32 3), I 0, I 100, I 100]

coreBoundD :: ByteString -> Integer -> Integer -> Integer -> Data -> Data
coreBoundD witHash arm grp prog facts =
  Constr 0 [I 0, dummyMachineStateD, dummyMachineStateD, B witHash, I arm, I grp, I prog, facts]

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mBound =
  Constr 0 [B prover, maybe (Constr 1 []) (\b -> Constr 0 [b]) mBound]

armActionD :: Integer -> Integer -> Data -> Data
armActionD inIdx outIdx wit = Constr 0 [I inIdx, I outIdx, wit]

loopActionD :: Integer -> Integer -> Data -> Integer -> Data
loopActionD inIdx outIdx wit end = Constr 0 [I inIdx, I outIdx, wit, I end]

sampleValWitnesses :: [Data]
sampleValWitnesses =
  [ Constr 0 [Constr 0 [B "\x9f\x00\xff", B "\x01"]]
  , Constr 1 [B "\x9f\x08\xff", Constr 0 [B (h32 9), I 2, I 5], I 5]
  , Constr 2 [B (h32 8)]
  , Constr 3 [B (h32 7)]
  ]

sampleSemRootsD :: Data
sampleSemRootsD =
  Constr
    0
    [ Constr 0 [B (h32 4), I 1, B (h32 5), B (h32 6)]
    , List [head sampleValWitnesses]
    , sampleValWitnesses !! 2
    ]

sampleMapProjD :: Data
sampleMapProjD =
  Constr 0 [List [sampleValWitnesses !! 1], sampleValWitnesses !! 3, Constr 0 [I 10, I 20]]

validSelectionAuxD :: Data
validSelectionAuxD =
  Constr
    11
    [ I 0 -- execution_index
    , I 3 -- language_tag
    , I 0 -- purpose_kind
    , I 0 -- purpose_index
    , B (BS.replicate 28 0x77) -- script_hash
    , B (h32 0x12) -- subject
    , List [B (h32 0x13)] -- purpose_siblings
    , I 0 -- source_index
    , I 0 -- origin_kind
    , B (h32 0x14) -- source_key
    , I 100 -- script_total_length
    , B (h32 0x15) -- script_item_commitment
    , List [B (h32 0x16)] -- source_siblings
    , B (h32 0x17) -- redeemer_leaf
    , List [B (h32 0x18)] -- execution_siblings
    , Constr
        0
        [ I 1 -- version
        , I 0 -- field_index
        , I 0 -- item_index
        , I 100 -- total_length
        , I 0 -- chunk_index
        , B "\xaa\xbb" -- chunk
        , List [Constr 0 [I 0, B (h32 0x19)]] -- frontier
        , List [B (h32 0x1a)] -- siblings
        ]
    ]

threadVal :: Integer -> Value
threadVal lov = value lov [(threadPolicyCs, threadTokenName, 1)]

scriptAddr :: ScriptHash -> Address
scriptAddr sh = Address (ScriptCredential sh) Nothing

mkThreadIn :: TxOutRef -> ScriptHash -> Integer -> Data -> TxInInfo
mkThreadIn ref sh lov dat =
  TxInInfo
    ref
    TxOut
      { txOutAddress = scriptAddr sh
      , txOutValue = threadVal lov
      , txOutDatum = OutputDatum (Datum (Builtins.dataToBuiltinData dat))
      , txOutReferenceScript = Nothing
      }

mkThreadOut :: ScriptHash -> Integer -> Data -> TxOut
mkThreadOut sh lov dat =
  TxOut
    { txOutAddress = scriptAddr sh
    , txOutValue = threadVal lov
    , txOutDatum = OutputDatum (Datum (Builtins.dataToBuiltinData dat))
    , txOutReferenceScript = Nothing
    }

mkContinueCoreTx ::
  ScriptHash ->
  Integer ->
  Integer ->
  Integer ->
  Data ->
  Data ->
  [PubKeyHash] ->
  [TxInInfo] ->
  Tx ->
  Tx
mkContinueCoreTx outSh inLov outLov feeVal inDat outDat sigs extraInps tx =
  tx
    { inputs = mkThreadIn ownRefV3 inScriptHash inLov inDat : extraInps
    , outputs = [mkThreadOut outSh outLov outDat]
    , fee = feeVal
    , signatories = sigs
    }

mkContinueLoopTx ::
  ScriptHash ->
  Integer ->
  Integer ->
  Integer ->
  Data ->
  Data ->
  [PubKeyHash] ->
  [TxInInfo] ->
  Tx ->
  Tx
mkContinueLoopTx = mkContinueCoreTx

sampleValidationStateD :: Data
sampleValidationStateD =
  Constr
    0
    [ I 1 -- machine_version
    , B (h32 1) -- event_key_hash
    , B (h32 2) -- transaction_id
    , B (h32 3) -- transaction_commitment
    , B (h32 4) -- validation_context_hash
    , Constr 0 [] -- source_kind: Normal
    , B (h32 5) -- prior_ledger_root
    , Constr 11 [] -- phase: Cek
    , I 0 -- program_counter
    , B (h32 6) -- work_root
    , I 100 -- execution_cpu
    , I 200 -- execution_memory
    , Constr 0 [] -- verdict: Pending
    , B (h32 7) -- rejection_code_hash
    ]

sampleSemanticDatumD :: Data
sampleSemanticDatumD =
  let resState = Constr 0 [I 1, sampleValidationStateD, B (h32 8), B (h32 9)]
      prep = Constr 0 [I 1, resState, B (h32 10)]
   in Constr 0 [B proverBS, Constr 0 [prep]]

sampleSelectionActionD :: Data
sampleSelectionActionD =
  let trans = Constr 0 [B BS.empty, sampleValidationStateD]
   in Constr 0 [I 0, I 0, trans, I 99, List [I 0], I (-1)]

mkSelectionDispatchTx :: [TxInInfo] -> [(ScriptPurpose, Data)] -> Tx -> Tx
mkSelectionDispatchTx inps reds tx =
  tx
    { inputs = inps
    , redeemers = reds
    }
