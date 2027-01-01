{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Independent pure-Haskell golden models and fixtures for
@Validators.FaultProofs.ValidationTraceCekContextBatch1@ (P092 + P121: all 11
CEK context finalization and redeemer-selection validators, plus direct runtime
tests of @WitnessCekContext@ and @CekContext@).
-}
module Validators.FaultProofs.ValidationTraceCekContextBatch1Model (
  -- * Primitives & CBOR
  blake2b256,
  serialiseDataBS,
  cborInt,
  defBytes,
  h28,
  h32,
  optionD,

  -- * Shared identities & transaction fixtures
  ownScriptH,
  proverVkh,
  threadPolicy,
  threadCs,
  threadTok,
  ownRef,
  siblingRef,
  scriptAddr,
  stepDatumD,
  checkValidator,

  -- * CEK DataSummaryV1 & DataSequenceSummaryV1 models
  SummaryM (..),
  SeqSummaryM (..),
  summaryD,
  seqSummaryD,
  encodeSummaryCbor,
  encodeSeqSummaryCbor,
  emptyDataSummaryM,
  emptyDataListSummaryM,
  emptyDataPairSummaryM,
  bytesSummaryM,
  intSummaryM,
  prependListSummaryM,
  prependPairSummaryM,
  smallConstrSummaryM,
  listDataSummaryM,
  mapDataSummaryM,
  txOutRefSummaryM,
  scriptPurposeSummaryM,
  cardanoSpendScriptInfoM,
  sampleDescriptorCbor,

  -- * Script proof & Merkle models
  txInputCbor,
  resolvedItemLeafModel,
  outputDescriptorLeafModel,
  signerLeafModel,
  redeemerItemLeafModel,
  purposeLeafUncheckedModel,
  executionLeafUncheckedModel,
  mintAssetLeafModel,
  initialItemControlHashModel,

  -- * CekContext & witness control models
  CekContextSpec (..),
  defaultCekContextSpec,
  cekContextD,
  encodeCekContextCbor,
  CekRedeemerCtrlSpec (..),
  initialRedeemerCtrlSpec,
  cekRedeemerCtrlD,
  hashCekRedeemerCtrlModel,
  hashCekContextPartsModel,
  hashCekTxInfoAssemblyModel,
  hashCekFinalContextModel,

  -- * Chain / staging / pending wire constructors
  NativeFactsSpec (..),
  defaultNativeFactsSpec,
  nativeFactsD,
  nativeScriptsCtrlD,
  cekWitnessCtrlD,
  contextBoundD,
  contextStagedD,
  contextVerifiedContinueD,
  finalizationPendingD,
  redeemerSelectionPendingD,
  redeemerPurposePendingD,
  redeemerInitialPendingD,
  verifyContextRedeemerD,

  -- * Direct CekContext step golden helpers
  finalizeObserverItemsModel,
  prependObserverItemModel,
  prependMintAssetModel,
  txInfoTailFieldsModel,
  txInfoFromTailModel,
  seedHashModel,
) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Kernels.VmSsRedeemerModel (
  blake2b256,
  cborInt,
  defBytes,
  h28,
  h32,
  optionD,
  peakD,
  serialiseDataBS,
 )
import Kernels.VmWitness1Model (
  TxFixture (..),
  buildPeaks,
  defaultCtxCbor,
  encodeMidgardTxInputModel,
  frontierCommitment,
  mkTxFixture,
 )
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxOutRef (..),
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (
  Case (..),
  Expect (..),
  differentialPort,
 )
import Testing.Tx (
  Tx (..),
  emptyTx,
  mintingContext,
  rewardingContext,
 )

-- Shared identities & transaction fixtures ------------------------------------

ownScriptH, proverVkh, threadPolicy :: ByteString
ownScriptH = h28 0xa0
proverVkh = h28 0xc0
threadPolicy = h28 0xc9

threadCs :: CurrencySymbol
threadCs = CurrencySymbol (toBuiltin threadPolicy)

threadTok :: TokenName
threadTok = TokenName (toBuiltin ("ctx-thread" :: ByteString))

ownRef, siblingRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0xc1))) 0
siblingRef = TxOutRef (TxId (toBuiltin (h32 0xc2))) 0

scriptAddr :: ByteString -> Address
scriptAddr h = Address (ScriptCredential (ScriptHash (toBuiltin h))) Nothing

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mState = Constr 0 [B prover, optionD mState]

elseCases :: [Data] -> [Case]
elseCases ps =
  let mintTx = emptyTx {mint = [(threadCs, threadTok, 1)], redeemers = [(Minting threadCs, I 0)]}
      wCred = ScriptCredential (ScriptHash (toBuiltin ownScriptH))
      wdrlTx = emptyTx {withdrawals = [(wCred, 0)], redeemers = [(Rewarding wCred, I 0)]}
   in [ Case
          { name = "else: minting rejected"
          , params = ps
          , scriptContext = mintingContext mintTx threadCs
          , expect = Reject
          }
      , Case
          { name = "else: rewarding rejected"
          , params = ps
          , scriptContext = rewardingContext wdrlTx wCred
          , expect = Reject
          }
      ]

checkValidator ::
  String ->
  [Data] ->
  [Case] ->
  TestTree
checkValidator title ps spendCases =
  testGroup
    title
    [ differentialPort (T.pack ("fraud_proofs/validation_trace/" <> title <> ".spend")) spendCases
    , differentialPort (T.pack ("fraud_proofs/validation_trace/" <> title <> ".else")) (elseCases ps)
    ]

-- CEK DataSummaryV1 & DataSequenceSummaryV1 models ----------------------------

data SummaryM = SummaryM
  { smRoot :: ByteString
  , smCborLen :: Integer
  , smMemory :: Integer
  }
  deriving stock (Eq, Show)

data SeqSummaryM = SeqSummaryM
  { sqRoot :: ByteString
  , sqLength :: Integer
  , sqPayloadLen :: Integer
  , sqMemory :: Integer
  }
  deriving stock (Eq, Show)

summaryD :: SummaryM -> Data
summaryD s = Constr 0 [B s.smRoot, I s.smCborLen, I s.smMemory]

seqSummaryD :: SeqSummaryM -> Data
seqSummaryD s = Constr 0 [B s.sqRoot, I s.sqLength, I s.sqPayloadLen, I s.sqMemory]

encodeSummaryCbor :: SummaryM -> ByteString
encodeSummaryCbor s = "\x83" <> defBytes s.smRoot <> cborInt s.smCborLen <> cborInt s.smMemory

encodeSeqSummaryCbor :: SeqSummaryM -> ByteString
encodeSeqSummaryCbor s =
  "\x84" <> defBytes s.sqRoot <> cborInt s.sqLength <> cborInt s.sqPayloadLen <> cborInt s.sqMemory

emptyDataSummaryM :: SummaryM
emptyDataSummaryM = SummaryM "" 0 0

emptyDataListSummaryM :: SeqSummaryM
emptyDataListSummaryM =
  SeqSummaryM
    { sqRoot = blake2b256 "MidgardCekDataListNodeV1\x80"
    , sqLength = 0
    , sqPayloadLen = 0
    , sqMemory = 0
    }

emptyDataPairSummaryM :: SeqSummaryM
emptyDataPairSummaryM =
  SeqSummaryM
    { sqRoot = blake2b256 "MidgardCekDataPairNodeV1\x80"
    , sqLength = 0
    , sqPayloadLen = 0
    , sqMemory = 0
    }

blobRootM :: ByteString -> ByteString
blobRootM bs = blake2b256 ("MidgardCekBlobChunkV1" <> defBytes bs)

bytesMemoryM :: Integer -> Integer
bytesMemoryM n
  | n <= 0 = 1
  | otherwise = ((n - 1) `div` 8) + 1

intMemoryM :: Integer -> Integer
intMemoryM n
  | n == 0 = 1
  | otherwise =
      let absN = abs n
          go x acc = if x < 18_446_744_073_709_551_616 then acc else go (x `div` 18_446_744_073_709_551_616) (acc + 1)
       in go absN 1

bytesCborLenM :: Integer -> Integer
bytesCborLenM n
  | n <= 23 = 1 + n
  | n <= 64 = 2 + n
  | otherwise = error "bytesCborLenM: chunked bytes not needed in fixture"

bytesSummaryM :: ByteString -> SummaryM
bytesSummaryM bs =
  let n = toInteger (BS.length bs)
      cLen = bytesCborLenM n
      mem = 4 + bytesMemoryM n
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x85\x05"
              <> defBytes (blobRootM bs)
              <> cborInt n
              <> cborInt cLen
              <> cborInt mem
          )
   in SummaryM root cLen mem

intSummaryM :: Integer -> SummaryM
intSummaryM n =
  let raw = serialiseDataBS (I n)
      cLen = toInteger (BS.length raw)
      mem = 4 + intMemoryM n
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x84\x04"
              <> defBytes (blobRootM raw)
              <> cborInt cLen
              <> cborInt mem
          )
   in SummaryM root cLen mem

prependListSummaryM :: SummaryM -> SeqSummaryM -> SeqSummaryM
prependListSummaryM item tl =
  let nextLen = tl.sqLength + 1
      nextPayload = item.smCborLen + tl.sqPayloadLen
      nextMem = item.smMemory + tl.sqMemory
      root =
        blake2b256
          ( "MidgardCekDataListNodeV1\x87"
              <> defBytes item.smRoot
              <> cborInt item.smCborLen
              <> cborInt item.smMemory
              <> defBytes tl.sqRoot
              <> cborInt nextLen
              <> cborInt nextPayload
              <> cborInt nextMem
          )
   in SeqSummaryM root nextLen nextPayload nextMem

prependPairSummaryM :: SummaryM -> SummaryM -> SeqSummaryM -> SeqSummaryM
prependPairSummaryM k v tl =
  let nextLen = tl.sqLength + 1
      nextPayload = k.smCborLen + v.smCborLen + tl.sqPayloadLen
      nextMem = k.smMemory + v.smMemory + tl.sqMemory
      root =
        blake2b256
          ( "MidgardCekDataPairNodeV1\x8a"
              <> defBytes k.smRoot
              <> cborInt k.smCborLen
              <> cborInt k.smMemory
              <> defBytes v.smRoot
              <> cborInt v.smCborLen
              <> cborInt v.smMemory
              <> defBytes tl.sqRoot
              <> cborInt nextLen
              <> cborInt nextPayload
              <> cborInt nextMem
          )
   in SeqSummaryM root nextLen nextPayload nextMem

smallConstrSummaryM :: Integer -> [SummaryM] -> SummaryM
smallConstrSummaryM tag items =
  let seqS = foldr prependListSummaryM emptyDataListSummaryM items
      cborHeadLen = if tag < 7 then 2 else 3
      cborLen = cborHeadLen + (if seqS.sqLength == 0 then 1 else 2 + seqS.sqPayloadLen)
      mem = 4 + seqS.sqMemory
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x86\x00"
              <> cborInt tag
              <> cborInt seqS.sqLength
              <> defBytes seqS.sqRoot
              <> cborInt cborLen
              <> cborInt mem
          )
   in SummaryM root cborLen mem

listDataSummaryM :: SeqSummaryM -> SummaryM
listDataSummaryM s =
  let cborLen = if s.sqLength == 0 then 1 else 2 + s.sqPayloadLen
      mem = 4 + s.sqMemory
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x85\x03"
              <> cborInt s.sqLength
              <> defBytes s.sqRoot
              <> cborInt cborLen
              <> cborInt mem
          )
   in SummaryM root cborLen mem

mapDataSummaryM :: SeqSummaryM -> SummaryM
mapDataSummaryM s =
  let headLen
        | s.sqLength <= 23 = 1
        | s.sqLength <= 255 = 2
        | s.sqLength <= 65_535 = 3
        | otherwise = 5
      cborLen = headLen + s.sqPayloadLen
      mem = 4 + s.sqMemory
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x85\x02"
              <> cborInt s.sqLength
              <> defBytes s.sqRoot
              <> cborInt cborLen
              <> cborInt mem
          )
   in SummaryM root cborLen mem

txInputCbor :: ByteString -> Integer -> ByteString
txInputCbor = encodeMidgardTxInputModel

txOutRefSummaryM :: ByteString -> Integer -> SummaryM
txOutRefSummaryM txHash outIdx =
  smallConstrSummaryM 0 [bytesSummaryM txHash, intSummaryM outIdx]

scriptPurposeSummaryM :: Integer -> ByteString -> ByteString -> Integer -> Bool -> Maybe SummaryM
scriptPurposeSummaryM purpKind sh txHash outIdx midgard
  | BS.length sh /= 28 = Nothing
  | purpKind == 0 =
      let refS = txOutRefSummaryM txHash outIdx
       in Just $
            if midgard
              then smallConstrSummaryM 1 [bytesSummaryM sh, refS]
              else smallConstrSummaryM 1 [refS]
  | purpKind == 1 = Just (smallConstrSummaryM 0 [bytesSummaryM sh])
  | purpKind == 2 =
      let inner = if midgard then bytesSummaryM sh else smallConstrSummaryM 1 [bytesSummaryM sh]
       in Just (smallConstrSummaryM 2 [inner])
  | purpKind == 3 && midgard = Just (smallConstrSummaryM 3 [bytesSummaryM sh])
  | otherwise = Nothing

cardanoSpendScriptInfoM :: ByteString -> Integer -> SummaryM -> SummaryM
cardanoSpendScriptInfoM txHash outIdx spendDatumSum =
  smallConstrSummaryM 1 [txOutRefSummaryM txHash outIdx, spendDatumSum]

-- | Canonical @LedgerOutputCommitmentV1@ CBOR bytes for @outputIndex@.
sampleDescriptorCbor :: Integer -> SummaryM -> SummaryM -> SummaryM -> ByteString
sampleDescriptorCbor outIdx cardanoOut midgardOut spendDatum =
  "\x90"
    <> cborInt 1
    <> cborInt outIdx
    <> cborInt 40
    <> defBytes (h32 0x71)
    <> defBytes ("\x61" <> h28 0x72)
    <> cborInt 2_000_000
    <> cborInt 0
    <> defBytes (frontierCommitment 0 [])
    <> cborInt 5
    <> cborInt (-1)
    <> defBytes ""
    <> cborInt 0
    <> defBytes ""
    <> encodeSummaryCbor cardanoOut
    <> encodeSummaryCbor midgardOut
    <> encodeSummaryCbor spendDatum

-- Script proof & Merkle models ------------------------------------------------

resolvedItemLeafModel :: Integer -> Integer -> ByteString -> ByteString -> ByteString
resolvedItemLeafModel srcKind idx key desc =
  blake2b256 ("MidgardResolvedContextItemLeafV1" <> cborInt srcKind <> cborInt idx <> defBytes key <> defBytes desc)

outputDescriptorLeafModel :: Integer -> ByteString -> ByteString
outputDescriptorLeafModel idx desc =
  blake2b256 ("MidgardOutputDescriptorLeafV1" <> cborInt idx <> defBytes desc)

signerLeafModel :: ByteString -> ByteString
signerLeafModel h = blake2b256 ("MidgardSignerLeafV1" <> defBytes h)

redeemerItemLeafModel :: Integer -> Integer -> ByteString -> ByteString
redeemerItemLeafModel idx len comm =
  blake2b256 ("MidgardRedeemerLeafV1" <> cborInt idx <> cborInt len <> defBytes comm)

purposeLeafUncheckedModel :: Integer -> Integer -> ByteString -> ByteString -> ByteString
purposeLeafUncheckedModel pk piIdx sh subj =
  blake2b256 ("MidgardScriptPurposeLeafV1" <> cborInt pk <> cborInt piIdx <> defBytes sh <> defBytes subj)

executionLeafUncheckedModel :: Integer -> ByteString -> ByteString -> ByteString -> ByteString
executionLeafUncheckedModel lang purpLeaf srcLeaf redLeaf =
  blake2b256 ("MidgardScriptExecutionLeafV1" <> cborInt lang <> defBytes purpLeaf <> defBytes srcLeaf <> defBytes redLeaf)

mintAssetLeafModel :: ByteString -> ByteString -> Integer -> ByteString
mintAssetLeafModel pol name qty =
  blake2b256 ("MidgardMintAssetLeafV1" <> defBytes pol <> defBytes name <> cborInt qty)

purposeKindToRedeemerTagModel :: Integer -> Integer
purposeKindToRedeemerTagModel 0 = 0
purposeKindToRedeemerTagModel 1 = 1
purposeKindToRedeemerTagModel 2 = 3
purposeKindToRedeemerTagModel 3 = 6
purposeKindToRedeemerTagModel _ = error "unsupported purposeKind"

initialItemControlHashModel :: Integer -> Integer -> Integer -> Integer -> ByteString -> Integer -> Integer -> ByteString
initialItemControlHashModel mode itemIdx itemCnt totLen comm purpKind purpIdx =
  blake2b256
    ( "MidgardRedeemerItemProofControlV1\x90\x01"
        <> cborInt mode
        <> "\x00"
        <> cborInt itemIdx
        <> cborInt itemCnt
        <> cborInt totLen
        <> defBytes comm
        <> cborInt (purposeKindToRedeemerTagModel purpKind)
        <> cborInt purpIdx
        <> "\x20\x20\x00\x00\x20\x20\xd8\x7a\x80"
    )

-- CekContext & witness control models -----------------------------------------

data CekContextSpec = CekContextSpec
  { ccStage :: Integer
  , ccLangTag :: Integer
  , ccProgTermRoot :: ByteString
  , ccPurpKind :: Integer
  , ccPurpIdx :: Integer
  , ccScriptHash :: ByteString
  , ccSubject :: ByteString
  , ccRedeemerLeaf :: ByteString
  , ccRedCtxCtrlHash :: ByteString
  , ccExecMemLimit :: Integer
  , ccExecCpuLimit :: Integer
  , ccRefItems :: SeqSummaryM
  , ccSpendItems :: SeqSummaryM
  , ccOutputItems :: SeqSummaryM
  , ccSignerItems :: SeqSummaryM
  , ccObsCount :: Integer
  , ccObsItems :: SeqSummaryM
  , ccPrevObs :: ByteString
  , ccObsSummary :: SummaryM
  , ccMintCursor :: Integer
  , ccCurMintPolicy :: ByteString
  , ccCurMintAssets :: SeqSummaryM
  , ccMintPolicies :: SeqSummaryM
  , ccMintSummary :: SummaryM
  }

defaultCekContextSpec :: CekContextSpec
defaultCekContextSpec =
  CekContextSpec
    { ccStage = 0
    , ccLangTag = 3
    , ccProgTermRoot = h32 0x10
    , ccPurpKind = 1
    , ccPurpIdx = 0
    , ccScriptHash = h28 0x20
    , ccSubject = ""
    , ccRedeemerLeaf = h32 0x30
    , ccRedCtxCtrlHash = ""
    , ccExecMemLimit = 0
    , ccExecCpuLimit = 0
    , ccRefItems = emptyDataListSummaryM
    , ccSpendItems = emptyDataListSummaryM
    , ccOutputItems = emptyDataListSummaryM
    , ccSignerItems = emptyDataListSummaryM
    , ccObsCount = 0
    , ccObsItems = emptyDataPairSummaryM
    , ccPrevObs = ""
    , ccObsSummary = emptyDataSummaryM
    , ccMintCursor = 0
    , ccCurMintPolicy = ""
    , ccCurMintAssets = emptyDataPairSummaryM
    , ccMintPolicies = emptyDataPairSummaryM
    , ccMintSummary = emptyDataSummaryM
    }

cekContextD :: CekContextSpec -> Data
cekContextD c =
  Constr
    0
    [ I c.ccStage
    , I c.ccLangTag
    , B c.ccProgTermRoot
    , I c.ccPurpKind
    , I c.ccPurpIdx
    , B c.ccScriptHash
    , B c.ccSubject
    , B c.ccRedeemerLeaf
    , B c.ccRedCtxCtrlHash
    , I c.ccExecMemLimit
    , I c.ccExecCpuLimit
    , seqSummaryD c.ccRefItems
    , seqSummaryD c.ccSpendItems
    , seqSummaryD c.ccOutputItems
    , seqSummaryD c.ccSignerItems
    , I c.ccObsCount
    , seqSummaryD c.ccObsItems
    , B c.ccPrevObs
    , summaryD c.ccObsSummary
    , I c.ccMintCursor
    , B c.ccCurMintPolicy
    , seqSummaryD c.ccCurMintAssets
    , seqSummaryD c.ccMintPolicies
    , summaryD c.ccMintSummary
    ]

encodeCekContextCbor :: CekContextSpec -> ByteString
encodeCekContextCbor c =
  "\x98\x18"
    <> cborInt c.ccStage
    <> cborInt c.ccLangTag
    <> defBytes c.ccProgTermRoot
    <> cborInt c.ccPurpKind
    <> cborInt c.ccPurpIdx
    <> defBytes c.ccScriptHash
    <> defBytes c.ccSubject
    <> defBytes c.ccRedeemerLeaf
    <> defBytes c.ccRedCtxCtrlHash
    <> cborInt c.ccExecMemLimit
    <> cborInt c.ccExecCpuLimit
    <> encodeSeqSummaryCbor c.ccRefItems
    <> encodeSeqSummaryCbor c.ccSpendItems
    <> encodeSeqSummaryCbor c.ccOutputItems
    <> encodeSeqSummaryCbor c.ccSignerItems
    <> cborInt c.ccObsCount
    <> encodeSeqSummaryCbor c.ccObsItems
    <> defBytes c.ccPrevObs
    <> encodeSummaryCbor c.ccObsSummary
    <> cborInt c.ccMintCursor
    <> defBytes c.ccCurMintPolicy
    <> encodeSeqSummaryCbor c.ccCurMintAssets
    <> encodeSeqSummaryCbor c.ccMintPolicies
    <> encodeSummaryCbor c.ccMintSummary

data CekRedeemerCtrlSpec = CekRedeemerCtrlSpec
  { rcCursor :: Integer
  , rcMapItems :: SeqSummaryM
  , rcActiveScanHash :: ByteString
  , rcActiveRedLeaf :: ByteString
  , rcActivePurpose :: SummaryM
  , rcCurrentRedeemer :: SummaryM
  , rcPurposeBound :: Integer
  }

initialRedeemerCtrlSpec :: Integer -> CekRedeemerCtrlSpec
initialRedeemerCtrlSpec purpCnt =
  CekRedeemerCtrlSpec
    { rcCursor = 0
    , rcMapItems = emptyDataPairSummaryM
    , rcActiveScanHash = ""
    , rcActiveRedLeaf = ""
    , rcActivePurpose = emptyDataSummaryM
    , rcCurrentRedeemer = emptyDataSummaryM
    , rcPurposeBound = purpCnt
    }

cekRedeemerCtrlD :: CekRedeemerCtrlSpec -> Data
cekRedeemerCtrlD r =
  Constr
    0
    [ I r.rcCursor
    , seqSummaryD r.rcMapItems
    , B r.rcActiveScanHash
    , B r.rcActiveRedLeaf
    , summaryD r.rcActivePurpose
    , summaryD r.rcCurrentRedeemer
    , I r.rcPurposeBound
    ]

hashCekRedeemerCtrlModel :: CekRedeemerCtrlSpec -> ByteString
hashCekRedeemerCtrlModel r =
  blake2b256
    ( "MidgardCekRedeemerContextControlV1\x87"
        <> cborInt r.rcCursor
        <> encodeSeqSummaryCbor r.rcMapItems
        <> defBytes r.rcActiveScanHash
        <> defBytes r.rcActiveRedLeaf
        <> encodeSummaryCbor r.rcActivePurpose
        <> encodeSummaryCbor r.rcCurrentRedeemer
        <> cborInt r.rcPurposeBound
    )

hashCekContextPartsModel :: SeqSummaryM -> SummaryM -> SummaryM -> ByteString
hashCekContextPartsModel redItems red info =
  blake2b256
    ( "MidgardCekContextPartsControlV1\x83"
        <> encodeSeqSummaryCbor redItems
        <> encodeSummaryCbor red
        <> encodeSummaryCbor info
    )

hashCekTxInfoAssemblyModel :: SeqSummaryM -> SummaryM -> SummaryM -> ByteString
hashCekTxInfoAssemblyModel tailFs red info =
  blake2b256
    ( "MidgardCekTxInfoAssemblyControlV1\x83"
        <> encodeSeqSummaryCbor tailFs
        <> encodeSummaryCbor red
        <> encodeSummaryCbor info
    )

hashCekFinalContextModel :: SummaryM -> SummaryM -> SummaryM -> ByteString
hashCekFinalContextModel txInfo red info =
  blake2b256
    ( "MidgardCekFinalContextControlV1\x83"
        <> encodeSummaryCbor txInfo
        <> encodeSummaryCbor red
        <> encodeSummaryCbor info
    )

-- Chain / staging / pending wire constructors ---------------------------------

data NativeFactsSpec = NativeFactsSpec
  { nfCompactCbor :: ByteString
  , nfWsCompactCbor :: ByteString
  , nfLengthsCbor :: ByteString
  , nfResInCount :: Integer
  , nfSpendInCount :: Integer
  , nfResItemPeaks :: [(Integer, ByteString)]
  , nfSignerCount :: Integer
  , nfSignerComm :: ByteString
  , nfRedCount :: Integer
  , nfRedPeaks :: [(Integer, ByteString)]
  , nfPurpCount :: Integer
  , nfPurpPeaks :: [(Integer, ByteString)]
  , nfOutCount :: Integer
  , nfOutDescPeaks :: [(Integer, ByteString)]
  , nfMintCount :: Integer
  , nfMintPeaks :: [(Integer, ByteString)]
  , nfExecCount :: Integer
  , nfExecPeaks :: [(Integer, ByteString)]
  }

defaultNativeFactsSpec :: NativeFactsSpec
defaultNativeFactsSpec =
  let tx = mkTxFixture 0 []
   in NativeFactsSpec
        { nfCompactCbor = tx.fxCompactCbor
        , nfWsCompactCbor = tx.fxWitnessSetCbor
        , nfLengthsCbor = tx.fxLengthsCbor
        , nfResInCount = 0
        , nfSpendInCount = 0
        , nfResItemPeaks = []
        , nfSignerCount = 0
        , nfSignerComm = frontierCommitment 0 []
        , nfRedCount = 1
        , nfRedPeaks = buildPeaks [h32 0x30]
        , nfPurpCount = 1
        , nfPurpPeaks = buildPeaks [h32 0x40]
        , nfOutCount = 0
        , nfOutDescPeaks = []
        , nfMintCount = 0
        , nfMintPeaks = []
        , nfExecCount = 1
        , nfExecPeaks = buildPeaks [h32 0x50]
        }

peaksListD :: [(Integer, ByteString)] -> Data
peaksListD ps = List [peakD (h, r) | (h, r) <- ps]

nativeFactsD :: NativeFactsSpec -> Data
nativeFactsD n =
  Constr
    0
    [ B n.nfCompactCbor
    , B n.nfWsCompactCbor
    , B n.nfLengthsCbor
    , I n.nfResInCount
    , I n.nfSpendInCount
    , peaksListD n.nfResItemPeaks
    , I n.nfSignerCount
    , B n.nfSignerComm
    , I n.nfRedCount
    , peaksListD n.nfRedPeaks
    , I n.nfPurpCount
    , peaksListD n.nfPurpPeaks
    , I n.nfOutCount
    , peaksListD n.nfOutDescPeaks
    , I n.nfMintCount
    , peaksListD n.nfMintPeaks
    ]

nativeScriptsCtrlD :: NativeFactsSpec -> Data
nativeScriptsCtrlD n =
  Constr
    0
    [ B n.nfCompactCbor
    , B n.nfWsCompactCbor
    , B n.nfLengthsCbor
    , B defaultCtxCbor
    , I n.nfResInCount
    , I n.nfSpendInCount
    , peaksListD n.nfResItemPeaks
    , I n.nfSignerCount
    , B n.nfSignerComm
    , I 0
    , List []
    , I n.nfRedCount
    , peaksListD n.nfRedPeaks
    , I n.nfPurpCount
    , peaksListD n.nfPurpPeaks
    , I n.nfOutCount
    , List []
    , peaksListD n.nfOutDescPeaks
    , I n.nfMintCount
    , peaksListD n.nfMintPeaks
    , I n.nfExecCount
    , peaksListD n.nfExecPeaks
    , I 0
    , I 0
    , B (h32 0x99)
    ]

cekWitnessCtrlD :: NativeFactsSpec -> ByteString -> Data
cekWitnessCtrlD n ctxCbor =
  Constr
    0
    [ nativeScriptsCtrlD n
    , B ctxCbor
    , I 0
    , I 0
    , I 0
    , B ""
    , B ""
    , I 0
    , I 0
    , I (-1)
    , I (-1)
    ]

contextBoundD :: Data -> Data -> ByteString -> ByteString -> Integer -> Data
contextBoundD preparedD controlD auxHash txId srcKindTag =
  Constr 0 [preparedD, controlD, B auxHash, B txId, Constr srcKindTag []]

contextStagedD :: Data -> CekContextSpec -> NativeFactsSpec -> Integer -> Data
contextStagedD boundD ctxSpec nfSpec execCur =
  Constr 0 [boundD, cekContextD ctxSpec, nativeFactsD nfSpec, I execCur]

contextVerifiedContinueD :: Data -> CekContextSpec -> Data
contextVerifiedContinueD stagedD nextCtx =
  Constr 0 [stagedD, Constr 0 [cekContextD nextCtx]]

finalizationPendingD :: Data -> SeqSummaryM -> SummaryM -> Data
finalizationPendingD stagedD redItems red =
  Constr 0 [stagedD, seqSummaryD redItems, summaryD red]

redeemerSelectionPendingD ::
  Data ->
  CekRedeemerCtrlSpec ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  Integer ->
  Integer ->
  Integer ->
  ByteString ->
  ByteString ->
  Data
redeemerSelectionPendingD stagedD rc itemIdx itemCnt totLen comm redLeaf purpFront pk piIdx sh subj =
  Constr
    0
    [ stagedD
    , cekRedeemerCtrlD rc
    , I itemIdx
    , I itemCnt
    , I totLen
    , B comm
    , B redLeaf
    , I purpFront
    , I pk
    , I piIdx
    , B sh
    , B subj
    ]

redeemerPurposePendingD :: Data -> Maybe SummaryM -> Data
redeemerPurposePendingD selD purpOpt =
  Constr 0 [selD, optionD (fmap summaryD purpOpt)]

redeemerInitialPendingD :: Data -> Maybe SummaryM -> ByteString -> Data
redeemerInitialPendingD selD purpOpt initHash =
  Constr 0 [selD, optionD (fmap summaryD purpOpt), B initHash]

verifyContextRedeemerD :: Integer -> Integer -> Data -> Data -> [Data] -> Data
verifyContextRedeemerD inIdx outIdx transD auxD extraTrail =
  Constr 1 [Constr 0 ([I inIdx, I outIdx, transD, auxD] <> extraTrail)]

-- Direct CekContext step golden helpers ---------------------------------------

finalizeObserverItemsModel :: SeqSummaryM -> Bool -> SummaryM
finalizeObserverItemsModel items midgard =
  if midgard then listDataSummaryM items else mapDataSummaryM items

prependObserverItemModel :: ByteString -> Bool -> SeqSummaryM -> SeqSummaryM
prependObserverItemModel h midgard tl =
  let obsS = bytesSummaryM h
   in if midgard
        then prependListSummaryM obsS tl
        else prependPairSummaryM (smallConstrSummaryM 1 [obsS]) (intSummaryM 0) tl

prependMintAssetModel :: ByteString -> Integer -> SeqSummaryM -> SeqSummaryM
prependMintAssetModel name qty =
  prependPairSummaryM (bytesSummaryM name) (intSummaryM qty)

txInfoTailFieldsModel :: Bool -> SummaryM -> SeqSummaryM -> SummaryM -> SeqSummaryM -> ByteString -> SeqSummaryM
txInfoTailFieldsModel midgard obsSum sigItems mintSum redItems txId =
  let sigList = listDataSummaryM sigItems
      redMap = mapDataSummaryM redItems
      txIdSum = bytesSummaryM txId
      emptyMapS = mapDataSummaryM emptyDataPairSummaryM
      emptyListS = listDataSummaryM emptyDataListSummaryM
      noneS = smallConstrSummaryM 1 []
      cardanoConst4 = foldr prependListSummaryM emptyDataListSummaryM [emptyMapS, emptyListS, noneS, noneS]
   in if midgard
        then foldr prependListSummaryM emptyDataListSummaryM [obsSum, sigList, mintSum, redMap, txIdSum]
        else foldr prependListSummaryM cardanoConst4 [sigList, redMap, emptyMapS, txIdSum]

validityIntervalModel :: Integer -> Integer -> Integer -> Integer -> Integer -> SummaryM
validityIntervalModel zeroTime zeroSlot slotLen start end =
  let toPosix s = zeroTime + (s - zeroSlot) * slotLen
      negInf = smallConstrSummaryM 0 [smallConstrSummaryM 0 [], smallConstrSummaryM 1 []]
      posInf = smallConstrSummaryM 0 [smallConstrSummaryM 2 [], smallConstrSummaryM 1 []]
      lo =
        if start < 0
          then negInf
          else smallConstrSummaryM 0 [smallConstrSummaryM 1 [intSummaryM (toPosix start)], smallConstrSummaryM 1 []]
      hi =
        if end < 0
          then posInf
          else smallConstrSummaryM 0 [smallConstrSummaryM 1 [intSummaryM (toPosix end)], smallConstrSummaryM 0 []]
   in smallConstrSummaryM 0 [lo, hi]

txInfoFromTailModel ::
  (Integer, Integer, Integer) ->
  Bool ->
  SeqSummaryM ->
  SeqSummaryM ->
  SeqSummaryM ->
  Integer ->
  Integer ->
  Integer ->
  SummaryM ->
  SummaryM ->
  SeqSummaryM ->
  SummaryM
txInfoFromTailModel (zt, zs, sl) midgard spends refs outs fee vStart vEnd obsSum mintSum tailFs =
  let inList = listDataSummaryM spends
      refList = listDataSummaryM refs
      outList = listDataSummaryM outs
      feeS = intSummaryM fee
      valS = validityIntervalModel zt zs sl vStart vEnd
      emptyListS = listDataSummaryM emptyDataListSummaryM
      allFields =
        if midgard
          then foldr prependListSummaryM tailFs [inList, refList, outList, feeS, valS]
          else foldr prependListSummaryM tailFs [inList, refList, outList, feeS, mintSum, emptyListS, obsSum, valS]
      cborLen = 2 + (if allFields.sqLength == 0 then 1 else 2 + allFields.sqPayloadLen)
      mem = 4 + allFields.sqMemory
      root =
        blake2b256
          ( "MidgardCekDataNodeV1\x86\x00\x00"
              <> cborInt allFields.sqLength
              <> defBytes allFields.sqRoot
              <> cborInt cborLen
              <> cborInt mem
          )
   in SummaryM root cborLen mem

scriptContextSummaryModel :: SummaryM -> SummaryM -> SummaryM -> SummaryM
scriptContextSummaryModel txInfo red info = smallConstrSummaryM 0 [txInfo, red, info]

seedHashModel :: ByteString -> Integer -> SummaryM -> SummaryM -> SummaryM -> ByteString
seedHashModel progRoot execCursor txInfo red info =
  let ctxSum = scriptContextSummaryModel txInfo red info
      dataTypeRoot = blake2b256 "MidgardCekBlobChunkV1\x43\x9f\x08\xff"
      ctxVal =
        blake2b256
          ( "MidgardCekValueNodeV1\x86\x00"
              <> defBytes dataTypeRoot
              <> defBytes ctxSum.smRoot
              <> cborInt ctxSum.smCborLen
              <> defBytes ctxSum.smRoot
              <> cborInt ctxSum.smMemory
          )
      ctxTerm = blake2b256 ("MidgardCekTermNodeV1\x82\x0a" <> defBytes ctxVal)
      appTerm = blake2b256 ("MidgardCekTermNodeV1\x83\x03" <> defBytes progRoot <> defBytes ctxTerm)
      emptyEnv = blake2b256 "MidgardCekEnvironmentNodeV1\x81\x00"
      emptyCont = blake2b256 "MidgardCekContinuationNodeV1\x81\x00"
   in blake2b256
        ( "MidgardCekMachineStateV1\x89\x01\x00"
            <> cborInt execCursor
            <> defBytes appTerm
            <> defBytes emptyEnv
            <> defBytes emptyCont
            <> "\x00"
            <> cborInt 100
            <> cborInt 100
        )
