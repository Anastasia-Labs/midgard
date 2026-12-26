{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell golden models, fixtures, and CBOR/Merkle encoders for
@Kernels.VmWitness1@ (@K089-vm-witness@). Does not import any module under test.
-}
module Kernels.VmWitness1Model (
  -- * Primitives & CBOR
  blake2b256,
  serialiseDataBS,
  cborInt,
  defBytes,
  optionD,
  h28,
  h32,
  emptyFieldComm,

  -- * Validation Merkle frontiers
  buildPeaks,
  encodeFrontierCBOR,
  frontierCommitment,
  peaksD,

  -- * Resolution schedule
  emptySchedHashModel,
  schedNodeHashModel,
  encodeMidgardTxInputModel,
  txInputD,
  txScheduleHashModel,

  -- * Compact tx & ValidationMachineStateV1 fixtures
  F (..),
  field,
  TxFixture (..),
  mkTxFixture,
  defaultCtxCbor,
  hashValidationContext,
  hashWorkWitness,
  StateSpec (..),
  stateD,
  transitionD,
  verifiedViewD,
  wsCompactD,

  -- * Section 1: InputSets
  InputSetsSpec (..),
  mkInputSetsSpec,
  inputSetsD,
  encodeInputSetsModel,

  -- * Section 2: Signatures
  SignaturesSpec (..),
  mkSignaturesSpec,
  signaturesD,
  encodeSignaturesModel,

  -- * Section 3: Phase-A native scripts
  PhaseANativeSpec (..),
  mkPhaseANativeSpec,
  phaseANativeD,
  encodePhaseANativeModel,

  -- * Section 4: Phase-A script preconditions
  PreconditionsSpec (..),
  mkPreconditionsSpec,
  preconditionsD,
  encodePreconditionsModel,

  -- * Section 5: Resolve-inputs initial
  encodeResolveInitialModel,

  -- * Section 6: NativeScriptsControlV1 & ScriptSourcesControlV1
  NativeControlSpec (..),
  mkDefaultNativeControl,
  nativeControlD,
  encodeNativeControlModel,
  scriptSourcesControlD,

  -- * Section 7: ValueAccumulator & ValueAndMintControl
  ValueAccSpec (..),
  initValueAccSpec,
  valueAccD,
  encodeValueAccModel,
  ValueAndMintSpec (..),
  mkValueAndMintSpec,
  valueAndMintD,
  encodeValueAndMintControlModel,
  encodeValueAndMintWitnessModel,

  -- * Section 8: CekWitnessControl
  CekWitnessSpec (..),
  mkCekWitnessSpec,
  cekWitnessD,
  encodeCekWitnessModel,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word8)
import Kernels.NativeTxSupport (
  arrayHeader,
  be,
  bs,
  fieldOf,
  zero32,
 )
import PlutusLedgerApi.V3 (Data (..))
import PlutusTx.Builtins qualified as Builtins

-- Primitives & CBOR -----------------------------------------------------------

blake2b256 :: ByteString -> ByteString
blake2b256 = Builtins.fromBuiltin . Builtins.blake2b_256 . Builtins.toBuiltin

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

emptyFieldComm :: ByteString
emptyFieldComm = blake2b256 "\x80"

-- Validation Merkle frontiers -------------------------------------------------

merkleBranch :: ByteString -> ByteString -> ByteString
merkleBranch l r = blake2b256 ("MidgardValidationMerkleBranchV1" <> l <> r)

buildPeaks :: [ByteString] -> [(Integer, ByteString)]
buildPeaks = foldl (\acc leaf -> push acc (0, leaf)) []
  where
    push [] p = [p]
    push ((h, prev) : rest) (h', cur)
      | h == h' = push rest (h + 1, merkleBranch prev cur)
      | otherwise = (h', cur) : (h, prev) : rest

encodeFrontierCBOR :: [(Integer, ByteString)] -> ByteString
encodeFrontierCBOR peaks =
  arrayHeader (length peaks) <> mconcat ["\x82" <> cborInt h <> defBytes p | (h, p) <- peaks]

frontierCommitment :: Integer -> [(Integer, ByteString)] -> ByteString
frontierCommitment cnt peaks =
  blake2b256 ("MidgardValidationMerkleFrontierV1" <> cborInt cnt <> encodeFrontierCBOR peaks)

peaksD :: [(Integer, ByteString)] -> Data
peaksD ps = List [Constr 0 [I h, B p] | (h, p) <- ps]

-- Resolution schedule ---------------------------------------------------------

emptySchedHashModel :: ByteString
emptySchedHashModel = blake2b256 "MidgardInputResolutionScheduleV1"

schedNodeHashModel :: Integer -> Integer -> ByteString -> ByteString -> ByteString
schedNodeHashModel srcKind itemIdx key nextHash =
  blake2b256 ("MidgardInputResolutionScheduleV1" <> cborInt srcKind <> cborInt itemIdx <> defBytes key <> nextHash)

encodeMidgardTxInputModel :: ByteString -> Integer -> ByteString
encodeMidgardTxInputModel txId outIdx = "\x82\x58\x20" <> txId <> "\x19" <> be 2 outIdx

txInputD :: ByteString -> Integer -> Data
txInputD txId outIdx = Constr 0 [B txId, I outIdx]

-- | Models @aiken-lang-stdlib@'s right-fold insertion @list.sort@, which places
-- equal-key later elements before earlier elements (@compare(e, x) == Less@).
txScheduleHashModel :: [(ByteString, Integer)] -> [(ByteString, Integer)] -> ByteString
txScheduleHashModel spends refs =
  let sItems = [(0 :: Integer, idx, encodeMidgardTxInputModel tid oi) | (idx, (tid, oi)) <- zip [0 ..] spends]
      rItems = [(1 :: Integer, idx, encodeMidgardTxInputModel tid oi) | (idx, (tid, oi)) <- zip [0 ..] refs]
      ins e [] = [e]
      ins e@(_, _, ek) (x@(_, _, xk) : xs)
        | ek < xk = e : x : xs
        | otherwise = x : ins e xs
      sorted = foldr ins [] (sItems <> rItems)
   in foldr (\(sk, ii, k) acc -> schedNodeHashModel sk ii k acc) emptySchedHashModel sorted

-- Compact tx & ValidationMachineStateV1 fixtures ------------------------------

data F = F {fItems :: [ByteString], fBytes :: ByteString}

field :: [ByteString] -> F
field is = F is (fieldOf is)

data TxFixture = TxFixture
  { fxSourceKind :: Integer
  , fxFieldComms :: [ByteString]
  , fxCompactCbor :: ByteString
  , fxWitnessSetCbor :: ByteString
  , fxWitnessSetHash :: ByteString
  , fxLengthsCbor :: ByteString
  , fxTxId :: ByteString
  , fxTxComm :: ByteString
  }

mkTxFixture :: Integer -> [(Integer, F)] -> TxFixture
mkTxFixture srcKind fs =
  let getF i = maybe (field []) id (lookup i fs)
      comms = [blake2b256 (getF i).fBytes | i <- [0 .. 8]]
      bodyCbor =
        "\x8c"
          <> defBytes (comms !! 0)
          <> defBytes (comms !! 1)
          <> defBytes (comms !! 2)
          <> cborInt 200_000
          <> cborInt (-1)
          <> cborInt (-1)
          <> defBytes (comms !! 3)
          <> defBytes (comms !! 4)
          <> defBytes (comms !! 5)
          <> defBytes zero32
          <> defBytes zero32
          <> (if srcKind == 1 then "\x18\xff" else "\x01")
      wsCbor = "\x83" <> defBytes (comms !! 7) <> defBytes (comms !! 6) <> defBytes (comms !! 8)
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
   in TxFixture
        { fxSourceKind = srcKind
        , fxFieldComms = comms
        , fxCompactCbor = compactCbor
        , fxWitnessSetCbor = wsCbor
        , fxWitnessSetHash = wsHash
        , fxLengthsCbor = lengthsCbor
        , fxTxId = txId
        , fxTxComm = txComm
        }

defaultCtxCbor :: ByteString
defaultCtxCbor =
  serialiseDataBS $ List [I 1, B "midgard-consensus-v1", I 1_700_000_020_000, I 1, I 44, I 155_381, I 86_400]

hashValidationContext :: ByteString -> ByteString
hashValidationContext c = blake2b256 ("MidgardValidationContextV1" <> c)

hashWorkWitness :: Integer -> Integer -> ByteString -> ByteString
hashWorkWitness phase pc w =
  blake2b256 ("MidgardValidationWorkWitnessV1\x83" <> cborInt phase <> cborInt pc <> serialiseDataBS (B w))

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

verifiedViewD :: TxFixture -> Data
verifiedViewD fx =
  let c = fx.fxFieldComms
      bodyD =
        Constr
          0
          [ B (c !! 0)
          , B (c !! 1)
          , B (c !! 2)
          , I 200_000
          , I (-1)
          , I (-1)
          , B (c !! 3)
          , B (c !! 4)
          , B (c !! 5)
          , B zero32
          , B zero32
          , I (if fx.fxSourceKind == 1 then 255 else 1)
          ]
      tcD = Constr 0 [bodyD, B fx.fxWitnessSetHash, if fx.fxSourceKind == 1 then optionD Nothing else optionD (Just (I 1))]
   in Constr 0 [B fx.fxTxId, I 1, tcD]

wsCompactD :: TxFixture -> Data
wsCompactD fx =
  let c = fx.fxFieldComms
   in Constr 0 [B (c !! 7), B (c !! 6), B (c !! 8)]

-- Section 1: InputSets --------------------------------------------------------

data InputSetsSpec = InputSetsSpec
  { isCompact :: ByteString
  , isWs :: ByteString
  , isLengths :: ByteString
  , isCtx :: ByteString
  , isSpendCnt :: Integer
  , isRefCnt :: Integer
  , isSpendSeen :: Integer
  , isRefSeen :: Integer
  , isLastKey :: ByteString
  , isLastField :: Integer
  , isLastItem :: Integer
  , isCachedHead :: ByteString
  , isResSched :: ByteString
  }

mkInputSetsSpec :: TxFixture -> InputSetsSpec
mkInputSetsSpec fx =
  InputSetsSpec
    { isCompact = fx.fxCompactCbor
    , isWs = fx.fxWitnessSetCbor
    , isLengths = fx.fxLengthsCbor
    , isCtx = defaultCtxCbor
    , isSpendCnt = 2
    , isRefCnt = 1
    , isSpendSeen = 1
    , isRefSeen = 0
    , isLastKey = encodeMidgardTxInputModel (h32 0x02) 5
    , isLastField = 0
    , isLastItem = 1
    , isCachedHead = ""
    , isResSched = h32 0x77
    }

inputSetsD :: InputSetsSpec -> Data
inputSetsD c =
  Constr
    0
    [ B c.isCompact
    , B c.isWs
    , B c.isLengths
    , B c.isCtx
    , I c.isSpendCnt
    , I c.isRefCnt
    , I c.isSpendSeen
    , I c.isRefSeen
    , B c.isLastKey
    , I c.isLastField
    , I c.isLastItem
    , B c.isCachedHead
    , B c.isResSched
    ]

encodeInputSetsModel :: InputSetsSpec -> ByteString
encodeInputSetsModel c =
  "\x8d"
    <> defBytes c.isCompact
    <> defBytes c.isWs
    <> defBytes c.isLengths
    <> defBytes c.isCtx
    <> cborInt c.isSpendCnt
    <> cborInt c.isRefCnt
    <> cborInt c.isSpendSeen
    <> cborInt c.isRefSeen
    <> defBytes c.isLastKey
    <> cborInt c.isLastField
    <> cborInt c.isLastItem
    <> defBytes c.isCachedHead
    <> defBytes c.isResSched

-- Section 2: Signatures -------------------------------------------------------

data SignaturesSpec = SignaturesSpec
  { sgCompact :: ByteString
  , sgWs :: ByteString
  , sgLengths :: ByteString
  , sgCtx :: ByteString
  , sgResSched :: ByteString
  , sgStage :: Integer
  , sgAddrCnt :: Integer
  , sgReqCnt :: Integer
  , sgAddrSeen :: Integer
  , sgReqSeen :: Integer
  , sgPrevSigner :: ByteString
  , sgSignerCnt :: Integer
  , sgSignerPeaks :: [(Integer, ByteString)]
  , sgFirstInv :: Integer
  }

mkSignaturesSpec :: TxFixture -> SignaturesSpec
mkSignaturesSpec fx =
  SignaturesSpec
    { sgCompact = fx.fxCompactCbor
    , sgWs = fx.fxWitnessSetCbor
    , sgLengths = fx.fxLengthsCbor
    , sgCtx = defaultCtxCbor
    , sgResSched = h32 0x77
    , sgStage = 0
    , sgAddrCnt = 2
    , sgReqCnt = 1
    , sgAddrSeen = 1
    , sgReqSeen = 0
    , sgPrevSigner = h28 0x21
    , sgSignerCnt = 1
    , sgSignerPeaks = buildPeaks [h32 0xa1]
    , sgFirstInv = -1
    }

signaturesD :: SignaturesSpec -> Data
signaturesD c =
  Constr
    0
    [ B c.sgCompact
    , B c.sgWs
    , B c.sgLengths
    , B c.sgCtx
    , B c.sgResSched
    , I c.sgStage
    , I c.sgAddrCnt
    , I c.sgReqCnt
    , I c.sgAddrSeen
    , I c.sgReqSeen
    , B c.sgPrevSigner
    , I c.sgSignerCnt
    , peaksD c.sgSignerPeaks
    , I c.sgFirstInv
    ]

encodeSignaturesModel :: SignaturesSpec -> ByteString
encodeSignaturesModel c =
  "\x8e"
    <> defBytes c.sgCompact
    <> defBytes c.sgWs
    <> defBytes c.sgLengths
    <> defBytes c.sgCtx
    <> defBytes c.sgResSched
    <> cborInt c.sgStage
    <> cborInt c.sgAddrCnt
    <> cborInt c.sgReqCnt
    <> cborInt c.sgAddrSeen
    <> cborInt c.sgReqSeen
    <> defBytes c.sgPrevSigner
    <> cborInt c.sgSignerCnt
    <> encodeFrontierCBOR c.sgSignerPeaks
    <> cborInt c.sgFirstInv

-- Section 3: Phase-A native scripts -------------------------------------------

data PhaseANativeSpec = PhaseANativeSpec
  { pnCompact :: ByteString
  , pnWs :: ByteString
  , pnLengths :: ByteString
  , pnCtx :: ByteString
  , pnResSched :: ByteString
  , pnStage :: Integer
  , pnScriptCnt :: Integer
  , pnScriptSeen :: Integer
  , pnContainsNonNat :: Integer
  , pnItemLen :: Integer
  , pnItemComm :: ByteString
  , pnCursor :: Integer
  , pnStackRoot :: ByteString
  , pnStackDepth :: Integer
  , pnNodeCnt :: Integer
  , pnResult :: Integer
  , pnSignerCnt :: Integer
  , pnSignerPeaks :: [(Integer, ByteString)]
  , pnContCbor :: ByteString
  , pnPurpKind :: Integer
  , pnPurpIdx :: Integer
  }

mkPhaseANativeSpec :: TxFixture -> PhaseANativeSpec
mkPhaseANativeSpec fx =
  PhaseANativeSpec
    { pnCompact = fx.fxCompactCbor
    , pnWs = fx.fxWitnessSetCbor
    , pnLengths = fx.fxLengthsCbor
    , pnCtx = defaultCtxCbor
    , pnResSched = h32 0x77
    , pnStage = 1
    , pnScriptCnt = 2
    , pnScriptSeen = 0
    , pnContainsNonNat = 0
    , pnItemLen = 64
    , pnItemComm = h32 0x55
    , pnCursor = 12
    , pnStackRoot = h32 0x66
    , pnStackDepth = 2
    , pnNodeCnt = 3
    , pnResult = -1
    , pnSignerCnt = 2
    , pnSignerPeaks = buildPeaks [h32 0xa1, h32 0xa2]
    , pnContCbor = ""
    , pnPurpKind = -1
    , pnPurpIdx = -1
    }

phaseANativeD :: PhaseANativeSpec -> Data
phaseANativeD c =
  Constr
    0
    [ B c.pnCompact
    , B c.pnWs
    , B c.pnLengths
    , B c.pnCtx
    , B c.pnResSched
    , I c.pnStage
    , I c.pnScriptCnt
    , I c.pnScriptSeen
    , I c.pnContainsNonNat
    , I c.pnItemLen
    , B c.pnItemComm
    , I c.pnCursor
    , B c.pnStackRoot
    , I c.pnStackDepth
    , I c.pnNodeCnt
    , I c.pnResult
    , I c.pnSignerCnt
    , peaksD c.pnSignerPeaks
    , B c.pnContCbor
    , I c.pnPurpKind
    , I c.pnPurpIdx
    ]

-- | Indefinite array @9f .. ff@ with Plutus Data @serialiseData (B ..)@ for byte strings.
encodePhaseANativeModel :: PhaseANativeSpec -> ByteString
encodePhaseANativeModel c =
  "\x9f"
    <> serialiseDataBS (B c.pnCompact)
    <> serialiseDataBS (B c.pnWs)
    <> serialiseDataBS (B c.pnLengths)
    <> serialiseDataBS (B c.pnCtx)
    <> serialiseDataBS (B c.pnResSched)
    <> cborInt c.pnStage
    <> cborInt c.pnScriptCnt
    <> cborInt c.pnScriptSeen
    <> cborInt c.pnContainsNonNat
    <> cborInt c.pnItemLen
    <> serialiseDataBS (B c.pnItemComm)
    <> cborInt c.pnCursor
    <> serialiseDataBS (B c.pnStackRoot)
    <> cborInt c.pnStackDepth
    <> cborInt c.pnNodeCnt
    <> cborInt c.pnResult
    <> cborInt c.pnSignerCnt
    <> "\x82"
    <> encodeFrontierCBOR c.pnSignerPeaks
    <> serialiseDataBS (B c.pnContCbor)
    <> cborInt c.pnPurpKind
    <> cborInt c.pnPurpIdx
    <> "\xff"

-- Section 4: Phase-A script preconditions -------------------------------------

data PreconditionsSpec = PreconditionsSpec
  { prCompact :: ByteString
  , prWs :: ByteString
  , prLengths :: ByteString
  , prCtx :: ByteString
  , prResSched :: ByteString
  , prSignerCnt :: Integer
  , prSignerComm :: ByteString
  , prContainsNonNat :: Integer
  , prObsCnt :: Integer
  , prObsSeen :: Integer
  , prPrevObs :: ByteString
  }

mkPreconditionsSpec :: TxFixture -> PreconditionsSpec
mkPreconditionsSpec fx =
  PreconditionsSpec
    { prCompact = fx.fxCompactCbor
    , prWs = fx.fxWitnessSetCbor
    , prLengths = fx.fxLengthsCbor
    , prCtx = defaultCtxCbor
    , prResSched = h32 0x77
    , prSignerCnt = 2
    , prSignerComm = h32 0x88
    , prContainsNonNat = 1
    , prObsCnt = 3
    , prObsSeen = 1
    , prPrevObs = h28 0x31
    }

preconditionsD :: PreconditionsSpec -> Data
preconditionsD c =
  Constr
    0
    [ B c.prCompact
    , B c.prWs
    , B c.prLengths
    , B c.prCtx
    , B c.prResSched
    , I c.prSignerCnt
    , B c.prSignerComm
    , I c.prContainsNonNat
    , I c.prObsCnt
    , I c.prObsSeen
    , B c.prPrevObs
    ]

-- | Wire order: @previous_observer@ precedes @observer_count@ and @observer_seen@.
encodePreconditionsModel :: PreconditionsSpec -> ByteString
encodePreconditionsModel c =
  "\x8b"
    <> defBytes c.prCompact
    <> defBytes c.prWs
    <> defBytes c.prLengths
    <> defBytes c.prCtx
    <> defBytes c.prResSched
    <> cborInt c.prSignerCnt
    <> defBytes c.prSignerComm
    <> cborInt (if c.prContainsNonNat == 1 then 1 else 0)
    <> defBytes c.prPrevObs
    <> cborInt c.prObsCnt
    <> cborInt c.prObsSeen

-- Section 5: Resolve-inputs initial -------------------------------------------

encodeResolveInitialModel ::
  ByteString ->
  ByteString ->
  ByteString ->
  ByteString ->
  Integer ->
  ByteString ->
  Integer ->
  ByteString ->
  ByteString ->
  ByteString
encodeResolveInitialModel compact ws lengths ctx cursor remSched sigCnt sigComm resSched =
  "\x8a"
    <> defBytes compact
    <> defBytes ws
    <> defBytes lengths
    <> defBytes ctx
    <> cborInt cursor
    <> defBytes remSched
    <> cborInt sigCnt
    <> defBytes sigComm
    <> "\x41\x00"
    <> defBytes resSched

-- Section 6: NativeScriptsControlV1 & ScriptSourcesControlV1 ------------------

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

mkDefaultNativeControl :: TxFixture -> NativeControlSpec
mkDefaultNativeControl fx =
  let signerPeaks = buildPeaks [h32 0xa1, h32 0xa2]
   in NativeControlSpec
        { ncCompactCbor = fx.fxCompactCbor
        , ncWitnessSetCbor = fx.fxWitnessSetCbor
        , ncLengthsCbor = fx.fxLengthsCbor
        , ncContextCbor = defaultCtxCbor
        , ncResolvedInputCount = 2
        , ncSpendInputCount = 1
        , ncResolvedItemPeaks = buildPeaks [h32 0x11, h32 0x12]
        , ncSignerCount = 2
        , ncSignerFrontierCommitment = frontierCommitment 2 signerPeaks
        , ncSourceCount = 1
        , ncSourcePeaks = buildPeaks [h32 0x21]
        , ncRedeemerCount = 1
        , ncRedeemerPeaks = buildPeaks [h32 0x31]
        , ncPurposeCount = 2
        , ncPurposePeaks = buildPeaks [h32 0x41, h32 0x42]
        , ncOutputCount = 1
        , ncOutputPeaks = buildPeaks [h32 0x51]
        , ncOutputDescriptorPeaks = buildPeaks [h32 0x52]
        , ncMintCount = 1
        , ncMintPeaks = buildPeaks [h32 0x61]
        , ncExecutionCount = 2
        , ncExecutionPeaks = buildPeaks [h32 0x71, h32 0x72]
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

-- | Build a 31-field @ScriptSourcesControlV1@ matching @NativeControlSpec@ (with @output_proof = None@).
scriptSourcesControlD :: NativeControlSpec -> Data
scriptSourcesControlD c =
  let recvScanD = Constr 0 [I 0, peaksD [], I 0, B "", B "", peaksD c.ncOutputDescriptorPeaks]
      obsScanD = Constr 0 [I 0, I 0, B ""]
      discD =
        Constr
          0
          [ I 0
          , I 0
          , I 0
          , I 0
          , I 0
          , B ""
          , B ""
          , I (-1)
          , I (-1)
          , B zero32
          , I 0
          , I 0
          , B zero32
          , I c.ncExecutionCount
          , peaksD c.ncExecutionPeaks
          ]
      mintFoldD =
        Constr
          0
          [ I 0
          , I 0
          , B ""
          , B ""
          , I 0
          , B zero32
          , I 0
          , I 0
          , I 0
          , B ""
          , I c.ncMintCount
          , peaksD c.ncMintPeaks
          ]
   in Constr
        0
        [ B c.ncCompactCbor -- 0
        , B c.ncWitnessSetCbor -- 1
        , B c.ncLengthsCbor -- 2
        , B c.ncContextCbor -- 3
        , I c.ncResolvedInputCount -- 4
        , I c.ncSignerCount -- 5
        , B c.ncSignerFrontierCommitment -- 6
        , peaksD c.ncResolvedItemPeaks -- 7
        , I 11 -- 8: stage
        , I c.ncSourceCount -- 9
        , peaksD c.ncSourcePeaks -- 10
        , I c.ncRedeemerCount -- 11
        , peaksD c.ncRedeemerPeaks -- 12
        , I 0 -- 13: replay_cursor
        , B emptySchedHashModel -- 14: replay_remaining_schedule_hash
        , I c.ncSpendInputCount -- 15: spend_index
        , I c.ncPurposeCount -- 16
        , peaksD c.ncPurposePeaks -- 17
        , I 0 -- 18: output_cursor
        , I c.ncOutputCount -- 19
        , peaksD c.ncOutputPeaks -- 20
        , I c.ncOutputCount -- 21: output_total_count
        , recvScanD -- 22
        , I c.ncSourceCount -- 23: inline_source_count
        , I c.ncRedeemerCount -- 24: redeemer_total_count
        , obsScanD -- 25
        , discD -- 26
        , optionD Nothing -- 27: output_proof = None
        , B "" -- 28: pending_source_cbor
        , mintFoldD -- 29
        , B c.ncResolutionScheduleHash -- 30
        ]

-- Section 7: ValueAccumulator & ValueAndMintControl ---------------------------

data ValueAccSpec = ValueAccSpec
  { vaLove :: Integer
  , vaRoot :: ByteString
  , vaEntries :: Integer
  , vaNonzero :: Integer
  }

initValueAccSpec :: ValueAccSpec
initValueAccSpec = ValueAccSpec 0 zero32 0 0

valueAccD :: ValueAccSpec -> Data
valueAccD a = Constr 0 [I a.vaLove, B a.vaRoot, I a.vaEntries, I a.vaNonzero]

encodeValueAccModel :: ValueAccSpec -> ByteString
encodeValueAccModel a =
  "\x84" <> cborInt a.vaLove <> defBytes a.vaRoot <> cborInt a.vaEntries <> cborInt a.vaNonzero

data ValueAndMintSpec = ValueAndMintSpec
  { vmNatCtrl :: NativeControlSpec
  , vmStage :: Integer
  , vmReplaySched :: ByteString
  , vmReplayCur :: Integer
  , vmReplayAssetCur :: Integer
  , vmReplayValHash :: ByteString
  , vmReplayRemSched :: ByteString
  , vmOutCur :: Integer
  , vmOutAssetCur :: Integer
  , vmMintCur :: Integer
  , vmAcc :: ValueAccSpec
  }

mkValueAndMintSpec :: NativeControlSpec -> ValueAndMintSpec
mkValueAndMintSpec nc =
  ValueAndMintSpec
    { vmNatCtrl = nc
    , vmStage = 2
    , vmReplaySched = h32 0x81
    , vmReplayCur = 1
    , vmReplayAssetCur = 3
    , vmReplayValHash = h32 0x82
    , vmReplayRemSched = h32 0x83
    , vmOutCur = 2
    , vmOutAssetCur = 4
    , vmMintCur = 1
    , vmAcc = ValueAccSpec (-500_000) (h32 0x84) 5 3
    }

valueAndMintD :: ValueAndMintSpec -> Data
valueAndMintD c =
  Constr
    0
    [ nativeControlD c.vmNatCtrl
    , I c.vmStage
    , B c.vmReplaySched
    , I c.vmReplayCur
    , I c.vmReplayAssetCur
    , B c.vmReplayValHash
    , B c.vmReplayRemSched
    , I c.vmOutCur
    , I c.vmOutAssetCur
    , I c.vmMintCur
    , valueAccD c.vmAcc
    ]

encodeValueAndMintControlModel :: ValueAndMintSpec -> ByteString
encodeValueAndMintControlModel c =
  "\x8b"
    <> defBytes (encodeNativeControlModel c.vmNatCtrl)
    <> cborInt c.vmStage
    <> defBytes c.vmReplaySched
    <> cborInt c.vmReplayCur
    <> cborInt c.vmReplayAssetCur
    <> defBytes c.vmReplayValHash
    <> defBytes c.vmReplayRemSched
    <> cborInt c.vmOutCur
    <> cborInt c.vmOutAssetCur
    <> cborInt c.vmMintCur
    <> defBytes (encodeValueAccModel c.vmAcc)

encodeValueAndMintWitnessModel :: NativeControlSpec -> ByteString
encodeValueAndMintWitnessModel nc =
  encodeValueAndMintControlModel
    ValueAndMintSpec
      { vmNatCtrl = nc
      , vmStage = 0
      , vmReplaySched = emptySchedHashModel
      , vmReplayCur = 0
      , vmReplayAssetCur = 0
      , vmReplayValHash = zero32
      , vmReplayRemSched = emptySchedHashModel
      , vmOutCur = 0
      , vmOutAssetCur = 0
      , vmMintCur = 0
      , vmAcc = initValueAccSpec
      }

-- Section 8: CekWitnessControl ------------------------------------------------

data CekWitnessSpec = CekWitnessSpec
  { ckNatCtrl :: NativeControlSpec
  , ckCtxCtrl :: ByteString
  , ckExecCur :: Integer
  , ckCompCpu :: Integer
  , ckCompMem :: Integer
  , ckActiveHash :: ByteString
  , ckProgHash :: ByteString
  , ckCpuLim :: Integer
  , ckMemLim :: Integer
  , ckPurpKind :: Integer
  , ckPurpIdx :: Integer
  }

mkCekWitnessSpec :: NativeControlSpec -> CekWitnessSpec
mkCekWitnessSpec nc =
  CekWitnessSpec
    { ckNatCtrl = nc
    , ckCtxCtrl = ""
    , ckExecCur = 1
    , ckCompCpu = 500
    , ckCompMem = 200
    , ckActiveHash = h32 0x44
    , ckProgHash = h28 0x55
    , ckCpuLim = 1_000_000
    , ckMemLim = 500_000
    , ckPurpKind = 2
    , ckPurpIdx = 3
    }

cekWitnessD :: CekWitnessSpec -> Data
cekWitnessD c =
  Constr
    0
    [ nativeControlD c.ckNatCtrl
    , B c.ckCtxCtrl
    , I c.ckExecCur
    , I c.ckCompCpu
    , I c.ckCompMem
    , B c.ckActiveHash
    , B c.ckProgHash
    , I c.ckCpuLim
    , I c.ckMemLim
    , I c.ckPurpKind
    , I c.ckPurpIdx
    ]

encodeCekWitnessModel :: CekWitnessSpec -> ByteString
encodeCekWitnessModel c =
  "\x8b"
    <> defBytes (encodeNativeControlModel c.ckNatCtrl)
    <> defBytes c.ckCtxCtrl
    <> cborInt c.ckExecCur
    <> cborInt c.ckCompCpu
    <> cborInt c.ckCompMem
    <> defBytes c.ckActiveHash
    <> defBytes c.ckProgHash
    <> cborInt c.ckCpuLim
    <> cborInt c.ckMemLim
    <> cborInt c.ckPurpKind
    <> cborInt c.ckPurpIdx
