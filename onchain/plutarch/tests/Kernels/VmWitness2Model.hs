{-# LANGUAGE OverloadedStrings #-}

{- | Independent Haskell golden oracle and fixtures for @K090-vm-witness@
("Midgard.FaultProof.ValidationMachine.WitnessScriptSources").
-}
module Kernels.VmWitness2Model (
  -- * Script-sources sub-control models
  ObserverSpec (..),
  emptyObserverSpec,
  observerD,
  encodeObserverM,
  ReceiveSpec (..),
  emptyReceiveSpec,
  receiveD,
  encodeReceiveM,
  MintFoldSpec (..),
  emptyMintFoldSpec,
  mintFoldD,
  encodeMintFoldM,
  DiscoverySpec (..),
  emptyDiscoverySpec,
  discoveryD,
  encodeBitmapM,
  encodeDiscoveryM,
  resetDiscoveryM,
  InlineHashSpec (..),
  inlineHashD,
  encodeInlineHashM,

  -- * Script-sources full control models
  SsSpec (..),
  mkBaseSsSpec,
  ssControlD,
  encodeSs28M,
  encodeSsPendingM,
  encodeSsOutputProofM,
  encodeSsRedeemerItemM,
  encodeSsDiscoveryM,
  exactSsControlM,
  ssDataItemsM,

  -- * Shared test fixtures
  sampleTxFx,
  samplePreStateD,
  sampleInlineHash,
  sampleBlake224Cbor,
) where

import Data.Bits (shiftR, (.&.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.LoProof1Model (
  blake224FinalCV,
  deserialiseD,
  mkBlake224Ctrl,
 )
import Kernels.VmWitness1Model (
  StateSpec (..),
  TxFixture (..),
  buildPeaks,
  cborInt,
  defBytes,
  defaultCtxCbor,
  emptySchedHashModel,
  encodeFrontierCBOR,
  h32,
  hashValidationContext,
  mkTxFixture,
  optionD,
  peaksD,
  stateD,
 )
import PlutusLedgerApi.V3 (Data (..))

-- Helpers ----------------------------------------------------------------------

encodeBitmapM :: Integer -> ByteString
encodeBitmapM n
  | n < 0 = error "encodeBitmapM: negative"
  | n == 0 = ""
  | otherwise = BS.pack (reverse (go n))
  where
    go 0 = []
    go x = fromInteger (x .&. 0xff) : go (x `shiftR` 8)

-- Observer & receive purpose scans ---------------------------------------------

data ObserverSpec = ObserverSpec
  { obsTotal :: Integer
  , obsSeen :: Integer
  , obsPrev :: ByteString
  }

emptyObserverSpec :: ObserverSpec
emptyObserverSpec = ObserverSpec 0 0 ""

observerD :: ObserverSpec -> Data
observerD o = Constr 0 [I o.obsTotal, I o.obsSeen, B o.obsPrev]

-- Wire order in Aiken: [total_count, previous_hash, seen]!
encodeObserverM :: ObserverSpec -> ByteString
encodeObserverM o =
  "\x83" <> cborInt o.obsTotal <> defBytes o.obsPrev <> cborInt o.obsSeen

data ReceiveSpec = ReceiveSpec
  { rcvSrcCnt :: Integer
  , rcvSrcPeaks :: [(Integer, ByteString)]
  , rcvCnt :: Integer
  , rcvPrev :: ByteString
  , rcvCand :: ByteString
  , rcvDescPeaks :: [(Integer, ByteString)]
  }

emptyReceiveSpec :: ReceiveSpec
emptyReceiveSpec = ReceiveSpec 0 [] 0 "" "" []

receiveD :: ReceiveSpec -> Data
receiveD r =
  Constr
    0
    [ I r.rcvSrcCnt
    , peaksD r.rcvSrcPeaks
    , I r.rcvCnt
    , B r.rcvPrev
    , B r.rcvCand
    , peaksD r.rcvDescPeaks
    ]

encodeReceiveM :: ReceiveSpec -> ByteString
encodeReceiveM r =
  "\x86"
    <> cborInt r.rcvSrcCnt
    <> encodeFrontierCBOR r.rcvSrcPeaks
    <> cborInt r.rcvCnt
    <> defBytes r.rcvPrev
    <> defBytes r.rcvCand
    <> encodeFrontierCBOR r.rcvDescPeaks

-- Mint fold & script discovery -------------------------------------------------

data MintFoldSpec = MintFoldSpec
  { mfPolCnt :: Integer
  , mfPolCur :: Integer
  , mfPrevPol :: ByteString
  , mfActPol :: ByteString
  , mfItemLen :: Integer
  , mfItemComm :: ByteString
  , mfItemCur :: Integer
  , mfAssetsRem :: Integer
  , mfPolAssetCur :: Integer
  , mfPrevAsset :: ByteString
  , mfAssetCnt :: Integer
  , mfAssetPeaks :: [(Integer, ByteString)]
  }

emptyMintFoldSpec :: MintFoldSpec
emptyMintFoldSpec = MintFoldSpec (-1) 0 "" "" 0 "" 0 0 0 "" 0 []

mintFoldD :: MintFoldSpec -> Data
mintFoldD m =
  Constr
    0
    [ I m.mfPolCnt
    , I m.mfPolCur
    , B m.mfPrevPol
    , B m.mfActPol
    , I m.mfItemLen
    , B m.mfItemComm
    , I m.mfItemCur
    , I m.mfAssetsRem
    , I m.mfPolAssetCur
    , B m.mfPrevAsset
    , I m.mfAssetCnt
    , peaksD m.mfAssetPeaks
    ]

encodeMintFoldM :: MintFoldSpec -> ByteString
encodeMintFoldM m =
  "\x8c"
    <> cborInt m.mfPolCnt
    <> cborInt m.mfPolCur
    <> defBytes m.mfPrevPol
    <> defBytes m.mfActPol
    <> cborInt m.mfItemLen
    <> defBytes m.mfItemComm
    <> cborInt m.mfItemCur
    <> cborInt m.mfAssetsRem
    <> cborInt m.mfPolAssetCur
    <> defBytes m.mfPrevAsset
    <> cborInt m.mfAssetCnt
    <> encodeFrontierCBOR m.mfAssetPeaks

data DiscoverySpec = DiscoverySpec
  { dsPurpCur :: Integer
  , dsSrcCur :: Integer
  , dsRedCur :: Integer
  , dsCurKind :: Integer
  , dsCurIdx :: Integer
  , dsCurSh :: ByteString
  , dsCurSub :: ByteString
  , dsMatchSrc :: Integer
  , dsMatchLang :: Integer
  , dsMatchLeaf :: ByteString
  , dsInlBmp :: Integer
  , dsRedBmp :: Integer
  , dsRedHash :: ByteString
  , dsExecCnt :: Integer
  , dsExecPeaks :: [(Integer, ByteString)]
  }

emptyDiscoverySpec :: DiscoverySpec
emptyDiscoverySpec = DiscoverySpec 0 0 0 (-1) (-1) "" "" (-1) (-1) "" 0 0 "" 0 []

discoveryD :: DiscoverySpec -> Data
discoveryD d =
  Constr
    0
    [ I d.dsPurpCur
    , I d.dsSrcCur
    , I d.dsRedCur
    , I d.dsCurKind
    , I d.dsCurIdx
    , B d.dsCurSh
    , B d.dsCurSub
    , I d.dsMatchSrc
    , I d.dsMatchLang
    , B d.dsMatchLeaf
    , I d.dsInlBmp
    , I d.dsRedBmp
    , B d.dsRedHash
    , I d.dsExecCnt
    , peaksD d.dsExecPeaks
    ]

encodeDiscoveryM :: DiscoverySpec -> ByteString
encodeDiscoveryM d =
  "\x8f"
    <> cborInt d.dsPurpCur
    <> cborInt d.dsSrcCur
    <> cborInt d.dsRedCur
    <> cborInt d.dsCurKind
    <> cborInt d.dsCurIdx
    <> defBytes d.dsCurSh
    <> defBytes d.dsCurSub
    <> cborInt d.dsMatchSrc
    <> cborInt d.dsMatchLang
    <> defBytes d.dsMatchLeaf
    <> defBytes (encodeBitmapM d.dsInlBmp)
    <> defBytes (encodeBitmapM d.dsRedBmp)
    <> defBytes d.dsRedHash
    <> cborInt d.dsExecCnt
    <> encodeFrontierCBOR d.dsExecPeaks

resetDiscoveryM :: DiscoverySpec -> DiscoverySpec
resetDiscoveryM d =
  d
    { dsSrcCur = 0
    , dsRedCur = 0
    , dsCurKind = -1
    , dsCurIdx = -1
    , dsCurSh = ""
    , dsCurSub = ""
    , dsMatchSrc = -1
    , dsMatchLang = -1
    , dsMatchLeaf = ""
    , dsRedHash = ""
    }

-- Inline source hash control ---------------------------------------------------

data InlineHashSpec = InlineHashSpec
  { ihVersion :: Integer
  , ihSrcIdx :: Integer
  , ihInlCnt :: Integer
  , ihLang :: Integer
  , ihPayOff :: Integer
  , ihPayLen :: Integer
  , ihItemLen :: Integer
  , ihItemComm :: ByteString
  , ihHashCtrlD :: Data
  , ihHashCtrlCbor :: ByteString
  }

inlineHashD :: InlineHashSpec -> Data
inlineHashD h =
  Constr
    0
    [ I h.ihVersion
    , I h.ihSrcIdx
    , I h.ihInlCnt
    , I h.ihLang
    , I h.ihPayOff
    , I h.ihPayLen
    , I h.ihItemLen
    , B h.ihItemComm
    , h.ihHashCtrlD
    ]

encodeInlineHashM :: InlineHashSpec -> ByteString
encodeInlineHashM h =
  "\x89\x01"
    <> cborInt h.ihSrcIdx
    <> cborInt h.ihInlCnt
    <> cborInt h.ihLang
    <> cborInt h.ihPayOff
    <> cborInt h.ihPayLen
    <> cborInt h.ihItemLen
    <> defBytes h.ihItemComm
    <> defBytes h.ihHashCtrlCbor

-- Script-sources full control --------------------------------------------------

data SsSpec = SsSpec
  { ssCompact :: ByteString
  , ssWs :: ByteString
  , ssLengths :: ByteString
  , ssCtx :: ByteString
  , ssResInCnt :: Integer
  , ssSigCnt :: Integer
  , ssSigComm :: ByteString
  , ssResPeaks :: [(Integer, ByteString)]
  , ssStage :: Integer
  , ssSrcCnt :: Integer
  , ssSrcPeaks :: [(Integer, ByteString)]
  , ssRedCnt :: Integer
  , ssRedPeaks :: [(Integer, ByteString)]
  , ssReplayCur :: Integer
  , ssReplayRem :: ByteString
  , ssSpendIdx :: Integer
  , ssPurpCnt :: Integer
  , ssPurpPeaks :: [(Integer, ByteString)]
  , ssOutCur :: Integer
  , ssOutCnt :: Integer
  , ssOutPeaks :: [(Integer, ByteString)]
  , ssOutTot :: Integer
  , ssRecvScan :: ReceiveSpec
  , ssInlCnt :: Integer
  , ssRedTot :: Integer
  , ssObsScan :: ObserverSpec
  , ssDiscovery :: DiscoverySpec
  , ssOutProof :: Maybe (Data, ByteString)
  , ssPending :: ByteString
  , ssMintFold :: MintFoldSpec
  , ssResSched :: ByteString
  }

mkBaseSsSpec :: TxFixture -> Integer -> SsSpec
mkBaseSsSpec fx st =
  SsSpec
    { ssCompact = fx.fxCompactCbor
    , ssWs = fx.fxWitnessSetCbor
    , ssLengths = fx.fxLengthsCbor
    , ssCtx = defaultCtxCbor
    , ssResInCnt = 1
    , ssSigCnt = 0
    , ssSigComm = h32 0xaa
    , ssResPeaks = buildPeaks [h32 0x10]
    , ssStage = st
    , ssSrcCnt = 1
    , ssSrcPeaks = buildPeaks [h32 0x20]
    , ssRedCnt = 1
    , ssRedPeaks = buildPeaks [h32 0x30]
    , ssReplayCur = 1
    , ssReplayRem = emptySchedHashModel
    , ssSpendIdx = 1
    , ssPurpCnt = 1
    , ssPurpPeaks = buildPeaks [h32 0x40]
    , ssOutCur = 0
    , ssOutCnt = 0
    , ssOutPeaks = []
    , ssOutTot = 0
    , ssRecvScan = emptyReceiveSpec
    , ssInlCnt = 1
    , ssRedTot = 1
    , ssObsScan = emptyObserverSpec
    , ssDiscovery = emptyDiscoverySpec
    , ssOutProof = Nothing
    , ssPending = ""
    , ssMintFold = emptyMintFoldSpec
    , ssResSched = emptySchedHashModel
    }

ssControlD :: SsSpec -> Data
ssControlD c =
  Constr
    0
    [ B c.ssCompact
    , B c.ssWs
    , B c.ssLengths
    , B c.ssCtx
    , I c.ssResInCnt
    , I c.ssSigCnt
    , B c.ssSigComm
    , peaksD c.ssResPeaks
    , I c.ssStage
    , I c.ssSrcCnt
    , peaksD c.ssSrcPeaks
    , I c.ssRedCnt
    , peaksD c.ssRedPeaks
    , I c.ssReplayCur
    , B c.ssReplayRem
    , I c.ssSpendIdx
    , I c.ssPurpCnt
    , peaksD c.ssPurpPeaks
    , I c.ssOutCur
    , I c.ssOutCnt
    , peaksD c.ssOutPeaks
    , I c.ssOutTot
    , receiveD c.ssRecvScan
    , I c.ssInlCnt
    , I c.ssRedTot
    , observerD c.ssObsScan
    , discoveryD c.ssDiscovery
    , optionD (fmap fst c.ssOutProof)
    , B c.ssPending
    , mintFoldD c.ssMintFold
    , B c.ssResSched
    ]

encodeSsBodyM :: Integer -> SsSpec -> ByteString
encodeSsBodyM st c =
  defBytes c.ssCompact
    <> defBytes c.ssWs
    <> defBytes c.ssLengths
    <> defBytes c.ssCtx
    <> cborInt c.ssResInCnt
    <> cborInt c.ssSigCnt
    <> defBytes c.ssSigComm
    <> encodeFrontierCBOR c.ssResPeaks
    <> cborInt st
    <> cborInt c.ssSrcCnt
    <> encodeFrontierCBOR c.ssSrcPeaks
    <> cborInt c.ssRedCnt
    <> encodeFrontierCBOR c.ssRedPeaks
    <> cborInt c.ssReplayCur
    <> defBytes c.ssReplayRem
    <> cborInt c.ssSpendIdx
    <> cborInt c.ssPurpCnt
    <> encodeFrontierCBOR c.ssPurpPeaks
    <> cborInt c.ssOutCur
    <> cborInt c.ssOutCnt
    <> encodeFrontierCBOR c.ssOutPeaks
    <> cborInt c.ssOutTot
    <> encodeReceiveM c.ssRecvScan
    <> cborInt c.ssInlCnt
    <> cborInt c.ssRedTot
    <> encodeObserverM c.ssObsScan
    <> encodeMintFoldM c.ssMintFold
    <> defBytes c.ssResSched

encodeSs28M :: SsSpec -> ByteString
encodeSs28M c = "\x98\x1c" <> encodeSsBodyM c.ssStage c

encodeSsPendingM :: SsSpec -> ByteString -> ByteString
encodeSsPendingM c pend = "\x98\x1d" <> encodeSsBodyM 0 c <> defBytes pend

encodeSsOutputProofM :: SsSpec -> ByteString -> ByteString
encodeSsOutputProofM c opCbor = "\x98\x1d" <> encodeSsBodyM 5 c <> defBytes opCbor

encodeSsRedeemerItemM :: SsSpec -> ByteString -> ByteString
encodeSsRedeemerItemM c hash = "\x98\x1d" <> encodeSsBodyM 1 c <> defBytes hash

encodeSsDiscoveryM :: SsSpec -> Integer -> DiscoverySpec -> ByteString
encodeSsDiscoveryM c st disc = "\x98\x1d" <> encodeSsBodyM st c <> defBytes (encodeDiscoveryM disc)

exactSsControlM :: SsSpec -> ByteString
exactSsControlM c
  | c.ssStage == 0 && not (BS.null c.ssPending) = encodeSsPendingM c c.ssPending
  | c.ssStage == 1 && not (BS.null c.ssPending) = encodeSsRedeemerItemM c c.ssPending
  | c.ssStage == 5 = case c.ssOutProof of
      Nothing -> encodeSs28M c
      Just (_, opCbor) -> encodeSsOutputProofM c opCbor
  | c.ssStage < 8 = encodeSs28M c
  | otherwise = encodeSsDiscoveryM c c.ssStage c.ssDiscovery

ssDataItemsM :: SsSpec -> [Data]
ssDataItemsM c = case deserialiseD (encodeSs28M c) of
  List xs -> xs
  _ -> error "ssDataItemsM: expected CBOR list"

-- Shared fixtures --------------------------------------------------------------

sampleTxFx :: TxFixture
sampleTxFx = mkTxFixture 0 []

samplePreStateD :: TxFixture -> Integer -> Data
samplePreStateD fx phase =
  stateD
    StateSpec
      { stTxId = fx.fxTxId
      , stTxComm = fx.fxTxComm
      , stCtxHash = hashValidationContext defaultCtxCbor
      , stSourceKind = fx.fxSourceKind
      , stPriorRoot = h32 0x55
      , stPhase = phase
      , stPc = 0
      , stWorkRoot = h32 0x66
      , stVerdict = 0
      , stRejHash = ""
      }

-- Encode a terminal Blake2b-224 control matching blake2b-trace-v1.ak canonical CBOR.
sampleBlake224Cbor :: Integer -> ByteString -> (Data, ByteString)
sampleBlake224Cbor tot msg =
  let cv = blake224FinalCV msg
      (cD, _) = mkBlake224Ctrl 3 tot tot cv "" 0 "" 0
      cbor = "\x89\x01\x03" <> cborInt tot <> cborInt tot <> "\x58\x40" <> cv <> "\x40\x00\x40\x00"
   in (cD, cbor)

sampleInlineHash :: InlineHashSpec
sampleInlineHash =
  let (hcD, hcCbor) = sampleBlake224Cbor 4 "\x03\x6b\x6b\x6b"
   in InlineHashSpec
        { ihVersion = 1
        , ihSrcIdx = 1
        , ihInlCnt = 2
        , ihLang = 3
        , ihPayOff = 3
        , ihPayLen = 3
        , ihItemLen = 6
        , ihItemComm = h32 0x77
        , ihHashCtrlD = hcD
        , ihHashCtrlCbor = hcCbor
        }
