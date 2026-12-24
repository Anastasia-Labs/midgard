{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell oracle, Blake2b-224 trace stepper, and transaction
fixtures for @Validators.FaultProofs.ValidationTraceSsEarly@ (all 7 real
ScriptSources stage-0 / stage-1 semantic validators + monolithic stage-0/1/2
direct checks). Does not import any module under test.
-}
module Validators.FaultProofs.ValidationTraceSsEarlyModel (
  -- * Versioned script & redeemer items
  mkVersionedScript,
  payloadOffsetFor,
  inlineSourceLeafHashM,
  txProofCommitmentFor,

  -- * Independent Blake2b-224 trace model
  B224Ctrl (..),
  b224Initial,
  b224StepBlock,
  b224StepAdvance,
  b224Digest,
  b224Data,
  b224Cbor,
  mkInlineHashSpec,

  -- * ScriptSources stage-0/1/2 fixtures
  mkEarlyTx,
  EarlyTx (..),
  mkStage0Spec,
  mkStage1Spec,
  mkStage2Spec,
  mkSsState,
  mkSsTransition,
  mkStage0RejectPost,
  mkStage1RejectPost,

  -- * Auxiliary witnesses & grammar cert refs
  hashBlockAuxD,
  redeemerBeginAuxD,
  redeemerStepAuxD,
  walkRouteD,
  certRouteD,
  mkGrammarCertRef,
  grammarRef0,
  sem2Params,
  sem4Params,
  mkEarlySpendTx,
) where

import Data.Bits (rotateR, shiftL, shiftR, xor, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Word (Word64)
import Kernels.NativeTxSupport (fieldOf)
import Kernels.VmSsRedeemerModel (
  boundedCommitmentModel,
  cborInt,
  defBytes,
 )
import Kernels.VmWitness1Model (
  StateSpec (..),
  blake2b256,
  defaultCtxCbor,
  emptySchedHashModel,
  h32,
  hashWorkWitness,
  stateD,
  transitionD,
 )
import Kernels.VmWitness2Model (
  InlineHashSpec (..),
  SsSpec (..),
  emptyDiscoverySpec,
  emptyMintFoldSpec,
  emptyObserverSpec,
  emptyReceiveSpec,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseScriptSources,
  phaseTerminal,
  verdictPending,
  verdictRejected,
 )
import PlutusLedgerApi.V3 (Data (..), TxId (..), TxInInfo (..), TxOutRef (..), toBuiltin)
import Testing.Tx (Tx)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  awardH,
  certPolicy,
  ctxHash,
  encodeTerminalRejW,
  hashOneStepEvidence,
  hashRejectionCode,
  hashState,
  mkSpendTx,
  opHighOther,
  preparedStateD,
  priorRoot,
  proverVkh,
  resolutionStateD,
  stepDatumD,
  threadPolicy,
  winningStateD,
 )

-- Versioned script & redeemer items -------------------------------------------

-- | Canonical CBOR @[language_tag, payload_bytes]@ witness script item.
mkVersionedScript :: Integer -> ByteString -> ByteString
mkVersionedScript lang payload = "\x82" <> cborInt lang <> defBytes payload

-- | Byte offset of @payload@ inside @mkVersionedScript lang payload@.
payloadOffsetFor :: Integer -> ByteString -> Integer
payloadOffsetFor lang payload =
  toInteger (BS.length ("\x82" <> cborInt lang <> defBytes payload) - BS.length payload)

-- | @script_proof_v1.inline_source_leaf_hash@.
inlineSourceLeafHashM :: Integer -> Integer -> ByteString -> Integer -> ByteString -> ByteString
inlineSourceLeafHashM srcIdx lang scriptHash itemLen itemComm =
  blake2b256
    ( "MidgardInlineScriptSourceLeafV1"
        <> cborInt srcIdx
        <> cborInt lang
        <> "\x58\x1c"
        <> scriptHash
        <> cborInt itemLen
        <> "\x58\x20"
        <> itemComm
    )

-- | @tx_proof_commitment_v1@ for normal (0) or forced (1) source kind.
txProofCommitmentFor :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
txProofCommitmentFor kind compact ws lengths =
  let dom =
        if kind == 0
          then "MidgardNativeTxProofSourceV1\x01\x83"
          else "MidgardForcedTxProofSourceV1\x01\x83"
   in blake2b256 (dom <> defBytes compact <> defBytes ws <> defBytes lengths)

-- Independent Blake2b-224 trace stepper ---------------------------------------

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

initWorking224 :: ByteString -> Integer -> Bool -> ByteString
initWorking224 cv compressed isFinal =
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

setAt :: Int -> a -> [a] -> [a]
setAt i v xs = take i xs <> [v] <> drop (i + 1) xs

applyRound :: ByteString -> ByteString -> Int -> ByteString
applyRound wv blk rnd =
  let v0 = bsToWords wv
      m = bsToWords blk
      s = sigmaM !! (rnd `mod` 10)
      step (ia, ib, ic, id', ix, iy) v =
        let (na, nb, nc, nd) = mixG (v !! ia) (v !! ib) (v !! ic) (v !! id') (m !! (s !! ix)) (m !! (s !! iy))
         in setAt ia na (setAt ib nb (setAt ic nc (setAt id' nd v)))
   in wordsToBS $
        foldl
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

foldCV :: ByteString -> ByteString -> ByteString
foldCV cv wv =
  let h = bsToWords cv
      v = bsToWords wv
   in wordsToBS [h !! i `xor` (v !! i) `xor` (v !! (i + 8)) | i <- [0 .. 7]]

data B224Ctrl = B224Ctrl
  { bStage :: Integer
  , bCursor :: Integer
  , bTotalLen :: Integer
  , bCv :: ByteString
  , bActiveBlock :: ByteString
  , bActiveLen :: Integer
  , bWorking :: ByteString
  , bRound :: Integer
  }

b224Initial :: Integer -> B224Ctrl
b224Initial tot = B224Ctrl 0 0 tot initChaining224 "" 0 "" 0

b224StepBlock :: B224Ctrl -> ByteString -> B224Ctrl
b224StepBlock c blk =
  let blkLen = toInteger (BS.length blk)
      padded = blk <> BS.replicate (128 - BS.length blk) 0
      compressed = c.bCursor + blkLen
      isFinal = compressed == c.bTotalLen
   in c
        { bStage = 1
        , bActiveBlock = padded
        , bActiveLen = blkLen
        , bWorking = initWorking224 c.bCv compressed isFinal
        , bRound = 0
        }

b224StepAdvance :: B224Ctrl -> B224Ctrl
b224StepAdvance c
  | c.bStage == 1 =
      let nextR = c.bRound + 1
       in c
            { bStage = if nextR == 12 then 2 else 1
            , bWorking = applyRound c.bWorking c.bActiveBlock (fromInteger c.bRound)
            , bRound = nextR
            }
  | c.bStage == 2 =
      let nextCur = c.bCursor + c.bActiveLen
       in B224Ctrl
            { bStage = if nextCur == c.bTotalLen then 3 else 0
            , bCursor = nextCur
            , bTotalLen = c.bTotalLen
            , bCv = foldCV c.bCv c.bWorking
            , bActiveBlock = ""
            , bActiveLen = 0
            , bWorking = ""
            , bRound = 0
            }
  | otherwise = error "b224StepAdvance: invalid stage"

b224Digest :: B224Ctrl -> ByteString
b224Digest c = BS.take 28 c.bCv

b224Data :: B224Ctrl -> Data
b224Data c =
  Constr
    0
    [ I 1
    , I c.bStage
    , I c.bCursor
    , I c.bTotalLen
    , B c.bCv
    , B c.bActiveBlock
    , I c.bActiveLen
    , B c.bWorking
    , I c.bRound
    ]

-- | Canonical Plutus Data CBOR encoding of @Blake2bTraceControlV1@ (matches @cbor.serialise@).
b224Cbor :: B224Ctrl -> ByteString
b224Cbor c =
  "\x89\x01"
    <> cborInt c.bStage
    <> cborInt c.bCursor
    <> cborInt c.bTotalLen
    <> encodePlutusBS c.bCv
    <> encodePlutusBS c.bActiveBlock
    <> cborInt c.bActiveLen
    <> encodePlutusBS c.bWorking
    <> cborInt c.bRound
  where
    encodePlutusBS bs
      | BS.length bs <= 64 = defBytes bs
      | otherwise =
          let (a, b) = BS.splitAt 64 bs
           in "\x5f" <> defBytes a <> defBytes b <> "\xff"

mkInlineHashSpec :: Integer -> Integer -> Integer -> ByteString -> B224Ctrl -> InlineHashSpec
mkInlineHashSpec srcIdx inlCnt lang payload hc =
  let item = mkVersionedScript lang payload
      payOff = payloadOffsetFor lang payload
      payLen = toInteger (BS.length payload)
      itemLen = toInteger (BS.length item)
   in InlineHashSpec
        { ihVersion = 1
        , ihSrcIdx = srcIdx
        , ihInlCnt = inlCnt
        , ihLang = lang
        , ihPayOff = payOff
        , ihPayLen = payLen
        , ihItemLen = itemLen
        , ihItemComm = boundedCommitmentModel 6 srcIdx item
        , ihHashCtrlD = b224Data hc
        , ihHashCtrlCbor = b224Cbor hc
        }

-- Native transaction & ScriptSources control fixtures -------------------------

data EarlyTx = EarlyTx
  { etFixture :: SF.TxFixture
  , etSourceKind :: Integer
  , etCompact :: ByteString
  , etWs :: ByteString
  , etLengths :: ByteString
  , etTxComm :: ByteString
  , etScriptField :: ByteString
  , etRedeemerField :: ByteString
  }

mkEarlyTx :: Integer -> [ByteString] -> [ByteString] -> EarlyTx
mkEarlyTx sourceKind scripts redeemers =
  let spec = SF.baseBody {SF.bScriptWits = scripts, SF.bRedeemers = redeemers}
      tf = SF.mkTxFixture spec
      compact = if sourceKind == 0 then tf.tfCompactNormal else tf.tfCompactForced
      ws = tf.tfWitnessSetCbor
      lengths = tf.tfLengthsCbor
   in EarlyTx
        { etFixture = tf
        , etSourceKind = sourceKind
        , etCompact = compact
        , etWs = ws
        , etLengths = lengths
        , etTxComm = txProofCommitmentFor sourceKind compact ws lengths
        , etScriptField = fieldOf scripts
        , etRedeemerField = fieldOf redeemers
        }

mkStage0Spec :: EarlyTx -> SsSpec
mkStage0Spec et =
  SsSpec
    { ssCompact = et.etCompact
    , ssWs = et.etWs
    , ssLengths = et.etLengths
    , ssCtx = defaultCtxCbor
    , ssResInCnt = 1
    , ssSigCnt = 0
    , ssSigComm = h32 0xaa
    , ssResPeaks = []
    , ssStage = 0
    , ssSrcCnt = 0
    , ssSrcPeaks = []
    , ssRedCnt = 0
    , ssRedPeaks = []
    , ssReplayCur = 0
    , ssReplayRem = emptySchedHashModel
    , ssSpendIdx = 0
    , ssPurpCnt = 0
    , ssPurpPeaks = []
    , ssOutCur = 0
    , ssOutCnt = 0
    , ssOutPeaks = []
    , ssOutTot = 0
    , ssRecvScan = emptyReceiveSpec
    , ssInlCnt = 0
    , ssRedTot = 0
    , ssObsScan = emptyObserverSpec
    , ssDiscovery = emptyDiscoverySpec
    , ssOutProof = Nothing
    , ssPending = ""
    , ssMintFold = emptyMintFoldSpec
    , ssResSched = h32 0xdd
    }

mkStage1Spec :: EarlyTx -> SsSpec
mkStage1Spec et = (mkStage0Spec et) {ssStage = 1}

mkStage2Spec :: EarlyTx -> SsSpec
mkStage2Spec et = (mkStage0Spec et) {ssStage = 2}

mkSsState :: EarlyTx -> Integer -> ByteString -> StateSpec
mkSsState et pc workCbor =
  StateSpec
    { stTxId = et.etFixture.tfTxId
    , stTxComm = et.etTxComm
    , stCtxHash = ctxHash
    , stSourceKind = et.etSourceKind
    , stPriorRoot = priorRoot
    , stPhase = phaseScriptSources
    , stPc = pc
    , stWorkRoot = hashWorkWitness phaseScriptSources pc workCbor
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

mkSsTransition :: EarlyTx -> Integer -> ByteString -> ByteString -> (StateSpec, StateSpec, Data)
mkSsTransition et pc preWork postWork =
  let pre = mkSsState et pc preWork
      post = mkSsState et (pc + 1) postWork
   in (pre, post, transitionD preWork (stateD post))

mkStage0RejectPost :: EarlyTx -> Integer -> Integer -> StateSpec
mkStage0RejectPost et pc scriptIdx =
  let reason = Constr 9 [I scriptIdx]
      rejW = encodeTerminalRejW reason priorRoot
   in StateSpec
        { stTxId = et.etFixture.tfTxId
        , stTxComm = et.etTxComm
        , stCtxHash = ctxHash
        , stSourceKind = et.etSourceKind
        , stPriorRoot = priorRoot
        , stPhase = phaseTerminal
        , stPc = pc + 1
        , stWorkRoot = hashWorkWitness phaseTerminal (pc + 1) rejW
        , stVerdict = verdictRejected
        , stRejHash = hashRejectionCode reason
        }

mkStage1RejectPost :: EarlyTx -> Integer -> Integer -> StateSpec
mkStage1RejectPost et pc redIdx =
  let reason = Constr 24 [I redIdx]
      rejW = encodeTerminalRejW reason priorRoot
   in StateSpec
        { stTxId = et.etFixture.tfTxId
        , stTxComm = et.etTxComm
        , stCtxHash = ctxHash
        , stSourceKind = et.etSourceKind
        , stPriorRoot = priorRoot
        , stPhase = phaseTerminal
        , stPc = pc + 1
        , stWorkRoot = hashWorkWitness phaseTerminal (pc + 1) rejW
        , stVerdict = verdictRejected
        , stRejHash = hashRejectionCode reason
        }

-- Auxiliary witnesses, routes, grammar certs & L1 tx builder ------------------

hashBlockAuxD :: Data -> Maybe Data -> Data
hashBlockAuxD cp mNext = Constr 32 [cp, maybe (Constr 1 []) (\n -> Constr 0 [n]) mNext]

redeemerBeginAuxD :: Data -> Data
redeemerBeginAuxD carriage = Constr 27 [carriage]

redeemerStepAuxD :: Data -> Data -> Data
redeemerStepAuxD itemCtrl itemWit = Constr 18 [Constr 1 [], itemCtrl, itemWit]

walkRouteD :: Data
walkRouteD = Constr 0 []

certRouteD :: Integer -> Data
certRouteD refIdx = Constr 1 [I refIdx]

grammarRef0 :: TxOutRef
grammarRef0 = TxOutRef (TxId (toBuiltin (h32 0x04))) 0

mkGrammarCertRef :: EarlyTx -> Integer -> [ByteString] -> TxInInfo
mkGrammarCertRef et fieldIdx items =
  TxInInfo grammarRef0 (SF.grammarCertOut et.etFixture.tfTxId fieldIdx items)

sem2Params, sem4Params :: [Data]
sem2Params = [B awardH, B threadPolicy]
sem4Params = [B awardH, B threadPolicy, B certPolicy, B SF.grammarPolicy]

mkEarlySpendTx ::
  (StateSpec, StateSpec, Data) ->
  Data ->
  Data ->
  [TxInInfo] ->
  [TxInInfo] ->
  Tx
mkEarlySpendTx (pre, post, trans) aux red extraIns refs =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
   in mkSpendTx
        (Just (stepDatumD proverVkh (Just prep)))
        awardH
        (Just (stepDatumD proverVkh (Just winningStateD)))
        red
        inLov
        outLov
        preprodTesting.maxDisputeMoveFeeLovelace
        []
        extraIns
        refs
