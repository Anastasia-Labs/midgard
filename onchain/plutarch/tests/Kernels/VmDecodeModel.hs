{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell golden models, fixtures, and CBOR/Merkle encoders for
@Kernels.VmDecode@ (@K085-vm-decode@). Does not import any module under test.
-}
module Kernels.VmDecodeModel (
  -- * Primitives & CBOR
  blake2b256,
  blake2b224,
  serialiseDataBS,
  cborInt,
  defBytes,
  optionD,
  h28,
  h32,

  -- * Fields & certificates
  F (..),
  field,
  fCount,
  fTotal,
  fHeaderWidth,
  fOffsets,
  fExtentOf,
  fWaypoints,
  grammarH,
  otherH,
  grammarCertName,
  grammarCompleteD,
  grammarInProgressD,
  grammarCertIn,
  walkRouteD,
  certRouteD,

  -- * Canonical item constructors
  inputItem,
  addrWitnessItem,
  boundedItemCommitment,

  -- * Field fixtures
  f0,
  f1,
  f2,
  f3,
  f4,
  f5,
  f6,
  f7,
  f8,
  f2BigChunked,
  f2Many,
  f2Oversized,
  f5WithEmpty,
  f6LargeTier3,
  f7BadOrder,
  f7Duplicate,
  f0BadOrder,
  f0Duplicate,
  f2Trailing,

  -- * Compact transaction & machine state fixtures
  TxFixture (..),
  mkTxFixture,
  canonicalArgHeaderSize,
  fieldItemEncodedLen,
  hashWorkWitness,
  hashRejectionCode,
  hashValidationContext,
  encodeFieldScanW,
  encodeFieldScanWIndef,
  encodeCompactBindingW,
  encodeTerminalRejW,
  StateSpec (..),
  stateD,
  transitionD,
  controlD,
  sourceD,
  observationD,
  proofD,
  noAuxD,
  fieldItemAuxD,
  otherAuxD,
  resolutionStateD,
  preparedStateD,
  itemSummaryD,
  fixedItemSummaryD,
  payloadResultD,
  wholeItemD,
  defaultCtxCbor,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  Source (..),
  arrayHeader,
  be,
  boolD,
  bs,
  encItem,
  fieldOf,
  zero32,
 )
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  ScriptHash (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import PlutusTx.Builtins qualified as Builtins
import Testing.Tx (adaValue, value)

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

-- Fields & grammar certificates -----------------------------------------------

data F = F {fItems :: [ByteString], fBytes :: ByteString}

field :: [ByteString] -> F
field is = F is (fieldOf is)

fSize :: ByteString -> Integer
fSize = toInteger . BS.length

fCount, fTotal, fHeaderWidth :: F -> Integer
fCount f = toInteger (length f.fItems)
fTotal f = fSize f.fBytes
fHeaderWidth f = fSize (arrayHeader (length f.fItems))

fOffsets :: F -> [Integer]
fOffsets f = scanl (+) (fHeaderWidth f) (fSize . encItem <$> f.fItems)

fExtentOf :: F -> Integer -> (Integer, Integer)
fExtentOf f i =
  let item = f.fItems !! fromInteger i
   in (fOffsets f !! fromInteger i + fSize (encItem item) - fSize item, fSize item)

fWaypoints :: F -> ByteString
fWaypoints f = mconcat [be 2 (fOffsets f !! fromInteger i) | i <- [0, 16 .. fCount f - 1]]

grammarH, otherH, certOwner :: ByteString
grammarH = h28 0x55
otherH = h28 0x56
certOwner = h28 0x66

grammarCertName :: TokenName
grammarCertName = TokenName "MIDGARD_FIELD_GRAMMAR_CERT"

grammarCompleteD :: ByteString -> Integer -> F -> Data
grammarCompleteD txId fi f =
  Constr 1 [B certOwner, B txId, I fi, B (blake2b256 f.fBytes), I (fTotal f), I (fCount f), B (fWaypoints f)]

grammarInProgressD :: ByteString -> Integer -> F -> Data
grammarInProgressD txId fi f =
  Constr 0 [B certOwner, B txId, I fi, B (blake2b256 f.fBytes), I (fTotal f), B zero32, B (fWaypoints f)]

grammarCertIn :: ByteString -> Integer -> Data -> TxInInfo
grammarCertIn pol qty d =
  TxInInfo
    (TxOutRef (TxId (toBuiltin (h32 0x50))) 0)
    ( TxOut
        (Address (ScriptCredential (ScriptHash (toBuiltin pol))) Nothing)
        (if qty == 0 then adaValue 2_000_000 else value 2_000_000 [(CurrencySymbol (toBuiltin pol), grammarCertName, qty)])
        (OutputDatum (Datum (dataToBuiltinData d)))
        Nothing
    )

walkRouteD :: Data
walkRouteD = Constr 0 []

certRouteD :: Integer -> Data
certRouteD idx = Constr 1 [I idx]

-- Canonical item constructors -------------------------------------------------

-- | 38-byte spend/reference input payload: @[h32, uint16]@.
inputItem :: Word8 -> Integer -> ByteString
inputItem b outIdx = "\x82\x58\x20" <> h32 b <> "\x19" <> be 2 outIdx

-- | 101-byte address witness payload: @[vkey32, sig64]@.
addrWitnessItem :: ByteString -> ByteString -> ByteString
addrWitnessItem vkey sig = "\x82\x58\x20" <> vkey <> "\x58\x40" <> sig

-- | Independent @bounded_item_v1.from_bytes@ model.
boundedItemCommitment :: Integer -> Integer -> ByteString -> ByteString
boundedItemCommitment fieldIdx itemIdx payload =
  let chunks = splitChunks payload
      leafHashes = [hashChunk chunkIdx c | (chunkIdx, c) <- zip [0 ..] chunks]
      frontierRoot = merkleFrontierCommitment leafHashes
   in blake2b256
        ( "MidgardBoundedItemCommitmentV1\x85\x01"
            <> cborInt fieldIdx
            <> cborInt itemIdx
            <> cborInt (toInteger (BS.length payload))
            <> defBytes frontierRoot
        )
  where
    splitChunks b
      | BS.null b = [""]
      | otherwise = go b
      where
        go x
          | BS.length x <= 4095 = [x]
          | otherwise = BS.take 4095 x : go (BS.drop 4095 x)
    hashChunk ci c =
      blake2b256
        ( "MidgardBoundedItemChunkV1\x85\x01"
            <> cborInt fieldIdx
            <> cborInt itemIdx
            <> cborInt ci
            <> defBytes c
        )
    merkleBranch l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)
    merkleFrontierCommitment hs =
      let push :: [(Integer, ByteString)] -> (Integer, ByteString) -> [(Integer, ByteString)]
          push [] p = [p]
          push ((h, prev) : rest) (h', cur)
            | h == h' = push rest (h + 1, merkleBranch prev cur)
            | otherwise = (h', cur) : (h, prev) : rest
          peaks = foldl (\acc leaf -> push acc (0, leaf)) [] hs
       in blake2b256
            ( "MidgardValidationMerkleFrontierV1"
                <> cborInt (toInteger (length hs))
                <> arrayHeader (length peaks)
                <> mconcat ["\x82" <> cborInt h <> defBytes p | (h, p) <- peaks]
            )

-- Field fixtures --------------------------------------------------------------

-- Sort address witness items strictly by (blake2b_224(vkey), payload)
sortedAddrWitnesses :: [ByteString]
sortedAddrWitnesses =
  let raw =
        [ addrWitnessItem (h32 0x11) (bs 64 0xaa)
        , addrWitnessItem (h32 0x22) (bs 64 0xbb)
        , addrWitnessItem (h32 0x22) (bs 64 0xcc) -- same vkey, higher sig
        ]
      keyOf w = (blake2b224 (BS.take 32 (BS.drop 3 w)), w)
   in sortBy (comparing keyOf) raw

f0, f1, f2, f3, f4, f5, f6, f7, f8 :: F
f0 = field [inputItem 0x01 0, inputItem 0x02 5, inputItem 0x03 10]
f1 = field [inputItem 0x10 1, inputItem 0x20 2]
f2 = field [bs 5 0x01, bs 24 0x02, bs 300 0x03]
f3 = field [h28 0x31, h28 0x32]
f4 = field [h28 0x41]
f5 = field []
f6 = field [bs 3 0x61, "", bs 25 0x62]
f7 = field sortedAddrWitnesses
f8 = field [bs 40 0x81]

-- Multi-chunk (> 4095 B) single item for chunk & commitment tests
f2BigChunked :: F
f2BigChunked = field [bs 4500 0x2a, bs 20 0x2b]

-- 40 variable-width items (waypoints at 0, 16, 32)
f2Many :: F
f2Many = field [bs (n `mod` 37 + (if even n then 0 else 250)) (fromIntegral n) | n <- [0 .. 39 :: Int]]

-- Oversized output (> 16,384 bytes -> FieldItemWidthIllegal on field 2)
f2Oversized :: F
f2Oversized = field [bs 16_385 0x2f]

-- Mint field with an empty item (length 0 -> FieldItemWidthIllegal on field 5)
f5WithEmpty :: F
f5WithEmpty = field [bs 10 0x51, ""]

-- Large tier-3 (> 15,148 bytes) variable-width field (script witnesses)
f6LargeTier3 :: F
f6LargeTier3 = field [bs 500 (fromIntegral n) | n <- [1 .. 40 :: Int]]

-- Bad-order & duplicate fixed-stride fixtures
f7BadOrder, f7Duplicate, f0BadOrder, f0Duplicate, f2Trailing :: F
f7BadOrder = field (reverse sortedAddrWitnesses)
f7Duplicate = field [head sortedAddrWitnesses, head sortedAddrWitnesses]
f0BadOrder = field [inputItem 0x05 1, inputItem 0x01 0]
f0Duplicate = field [inputItem 0x04 2, inputItem 0x04 2]
f2Trailing = F f2.fItems (f2.fBytes <> "\x40")

-- Compact transaction & machine state fixtures --------------------------------

data TxFixture = TxFixture
  { fxSourceKind :: Integer
  , fxFields :: [(Integer, F)]
  , fxBodyCbor :: ByteString
  , fxCompactCbor :: ByteString
  , fxWitnessSetCbor :: ByteString
  , fxLengthsCbor :: ByteString
  , fxTxId :: ByteString
  , fxTxComm :: ByteString
  , fxSource :: Source
  }

mkTxFixture :: Integer -> [(Integer, F)] -> Maybe [Integer] -> TxFixture
mkTxFixture srcKind fs overrideLens =
  let getF i = maybe (field []) id (lookup i fs)
      comm i = blake2b256 (getF i).fBytes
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
          <> defBytes zero32
          <> defBytes zero32
          <> (if srcKind == 1 then "\x18\xff" else "\x01")
      wsCbor = "\x83" <> defBytes (comm 7) <> defBytes (comm 6) <> defBytes (comm 8)
      wsHash = blake2b256 wsCbor
      compactCbor =
        if srcKind == 1
          then "\x83\x01" <> bodyCbor <> defBytes wsHash
          else "\x84\x01" <> bodyCbor <> defBytes wsHash <> "\x01"
      -- Lengths order in CBOR: 0,1,2,3,4,5,6(script),7(addr),8(redeemers)
      defaultLens = [fTotal (getF i) | i <- [0 .. 8]]
      lens = maybe defaultLens id overrideLens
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
        , fxFields = [(i, getF i) | i <- [0 .. 8]]
        , fxBodyCbor = bodyCbor
        , fxCompactCbor = compactCbor
        , fxWitnessSetCbor = wsCbor
        , fxLengthsCbor = lengthsCbor
        , fxTxId = txId
        , fxTxComm = txComm
        , fxSource = src
        }

canonicalArgHeaderSize :: Integer -> Integer
canonicalArgHeaderSize v
  | v < 24 = 1
  | v < 256 = 2
  | v < 65_536 = 3
  | v < 4_294_967_296 = 5
  | otherwise = 9

fieldItemEncodedLen :: Integer -> Integer -> Maybe Integer
fieldItemEncodedLen fi len
  | fi == 5 && len == 0 = Nothing
  | fi == 2 && len > 16_384 = Nothing
  | otherwise = Just (canonicalArgHeaderSize len + len)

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

encodeFieldScanWIndef :: ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString
encodeFieldScanWIndef compact ws lengths ctx fi ii ci cnt enc =
  "\x9f" <> BS.drop 1 (encodeFieldScanW compact ws lengths ctx fi ii ci cnt enc) <> "\xff"

encodeCompactBindingW :: ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString -> ByteString
encodeCompactBindingW txId comm compact ws lengths ctx =
  "\x86" <> defBytes txId <> defBytes comm <> defBytes compact <> defBytes ws <> defBytes lengths <> defBytes ctx

encodeTerminalRejW :: Data -> ByteString -> ByteString
encodeTerminalRejW reason priorRoot =
  "\x84\x02" <> serialiseDataBS reason <> defBytes priorRoot <> "\x41\x80"

defaultCtxCbor :: ByteString
defaultCtxCbor =
  serialiseDataBS $ List [I 1, B "midgard-consensus-v1", I 1_700_000_020_000, I 1, I 44, I 155_381, I 86_400]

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

controlD :: ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> Data
controlD compact ws lengths ctx fi ii ci cnt enc =
  Constr 0 [B compact, B ws, B lengths, B ctx, I fi, I ii, I ci, I cnt, I enc]

sourceD :: ByteString -> Integer -> Data
sourceD comm len = Constr 0 [B comm, I len]

observationD :: Integer -> Integer -> Bool -> Data
observationD cnt len orderOk = Constr 0 [I cnt, I len, boolD orderOk]

proofD :: Integer -> Bool -> Integer -> Data
proofD activeCnt valid nextLen = Constr 0 [I activeCnt, boolD valid, I nextLen]

noAuxD :: Data
noAuxD = Constr 0 []

fieldItemAuxD :: Data -> Data
fieldItemAuxD carriage = Constr 28 [carriage]

otherAuxD :: Data
otherAuxD = Constr 1 [I 0, I 0, Constr 0 [B ""]]

resolutionStateD :: Data -> ByteString -> ByteString -> Data
resolutionStateD pre opHigh chalHigh = Constr 0 [I 1, pre, B opHigh, B chalHigh]

preparedStateD :: Data -> ByteString -> Data
preparedStateD res evHash = Constr 0 [I 1, res, B evHash]

itemSummaryD :: Integer -> Integer -> ByteString -> Integer -> Integer -> Data
itemSummaryD cnt len payload fi ii = Constr 0 [I cnt, I len, B payload, I fi, I ii]

fixedItemSummaryD :: Integer -> Integer -> ByteString -> Integer -> Data
fixedItemSummaryD cnt len payload ii = Constr 0 [I cnt, I len, B payload, I ii]

payloadResultD :: Integer -> ByteString -> Data
payloadResultD cnt payload = Constr 0 [I cnt, B payload]

-- | Hand-built @MachineFieldItemV1@ wrapping a @Whole@ @FieldViewV1@ directly.
wholeItemD :: ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> Data
wholeItemD bytes count stride fi ii offset len =
  Constr 0 [Constr 0 [B bytes, I count, I stride], I fi, I ii, I offset, I len]
