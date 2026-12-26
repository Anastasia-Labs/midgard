{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests for all 11 real blueprint CEK context Batch-1 validators
(22 handlers, P092 + P121) against @onchain/aiken/plutus.json@, plus direct
Plutarch runtime tests of all remaining @WitnessCekContext@ and @CekContext@
library exports:

* P092 (6 validators \/ 12 handlers):
  @cek_context_finalize_{authenticate,midgard,mint,observe,spend,withdraw}.main@
* P121 (5 validators \/ 10 handlers):
  @cek_context_redeemer_{begin,select_authenticate,select_finish,select_hash,select_initialize}.main@
-}
module Validators.FaultProofs.ValidationTraceCekContextBatch1 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as T
import Kernels.VmSsRedeemerModel (buildPeaks, merkleProofSiblings, peakD)
import Kernels.VmWitness1Model (StateSpec (..), frontierCommitment, stateD, transitionD)
import Midgard.FaultProof.ValidationMachine.CekContext (
  pitemHashResult,
  pitemValueResult,
  pnativeFacts,
  pnextAssemble,
  pnextMintInit,
  pnextMintItem,
  pnextObserver,
  pnextOutput,
  pnextResolved,
  pnextSigner,
  pnextTxInfo,
  pseedHash,
  pstartExecutionVerified,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCekContext (
  pcekContextControlFromCbor,
  pcekContextControlIsWellFormed,
  pencodeCekContextControlV1,
  pencodeCekFinalContextControlV1,
  pencodeCekTxInfoAssemblyControlV1,
  pinitialCekRedeemerContextControlV1,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.Lib.Data (pcheck)
import Midgard.Scripts (compiled)
import Plutarch.Prelude
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptContext,
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Testing.Differential (
  Case (..),
  Expect (..),
  Ledger,
  differentialPort,
  evaluated,
 )
import Testing.Tx (
  Tx (..),
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
  value,
 )
import Validators.FaultProofs.ValidationTraceCekContextBatch1Model

-- Common fixtures & transaction builders --------------------------------------

ownScriptH, settleScriptH, initScriptH, hashScriptH, finishScriptH, wrongScriptH :: ByteString
ownScriptH = h28 0xa0
settleScriptH = h28 0xa2
initScriptH = h28 0xa3
hashScriptH = h28 0xa4
finishScriptH = h28 0xa5
wrongScriptH = h28 0xaf

proverVkh, threadPolicy :: ByteString
proverVkh = h28 0xc0
threadPolicy = h28 0xc9

summaryHashes :: [ByteString]
summaryHashes = [h28 0xb0, h28 0xb1, h28 0xb2, h28 0xb3, h28 0xb4]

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

dummyTransD :: Data
dummyTransD =
  transitionD
    ""
    ( stateD
        StateSpec
          { stTxId = h32 0x02
          , stTxComm = h32 0x01
          , stCtxHash = h32 0x04
          , stSourceKind = 0
          , stPriorRoot = h32 0x03
          , stPhase = 9
          , stPc = 0
          , stWorkRoot = h32 0x05
          , stVerdict = 0
          , stRejHash = ""
          }
    )

mustPurpose :: Integer -> ByteString -> ByteString -> Integer -> Bool -> SummaryM
mustPurpose pk sh txH oi mg =
  fromMaybe (error "expected scriptPurposeSummaryM Just") (scriptPurposeSummaryM pk sh txH oi mg)

mkStepTx :: Maybe Data -> ByteString -> Data -> Data -> [TxInInfo] -> ScriptContext
mkStepTx mInDatum outScriptH outStateD redD extraIns =
  let inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      inOut =
        TxOut
          (scriptAddr ownScriptH)
          (value inLov [(threadCs, threadTok, 1)])
          (maybe NoOutputDatum (OutputDatum . Datum . toBuiltin) mInDatum)
          Nothing
      outOut =
        TxOut
          (scriptAddr outScriptH)
          (value outLov [(threadCs, threadTok, 1)])
          (OutputDatum (Datum (toBuiltin (stepDatumD proverVkh (Just outStateD)))))
          Nothing
      tx =
        emptyTx
          { inputs = TxInInfo ownRef inOut : extraIns
          , outputs = [outOut]
          , fee = preprodTesting.maxDisputeMoveFeeLovelace
          , signatories = [PubKeyHash (toBuiltin proverVkh)]
          , redeemers = [(Spending ownRef, redD)]
          }
   in spendingContext tx ownRef

siblingThreadIn :: TxInInfo
siblingThreadIn =
  TxInInfo
    siblingRef
    ( TxOut
        (scriptAddr ownScriptH)
        (value 2_000_000 [(threadCs, threadTok, 1)])
        (OutputDatum (Datum (toBuiltin (stepDatumD proverVkh Nothing))))
        Nothing
    )

shapeOnlyAction :: Expect
shapeOnlyAction = ShapeOnly "D1: unread trailing field on single-constructor ContextAction changes no decision and reaches no output"

d2Defect :: Expect
d2Defect =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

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
  Ledger ->
  String ->
  [Data] ->
  [Case] ->
  TestTree
checkValidator ledger title ps spendCases =
  testGroup
    title
    [ differentialPort ledger (T.pack ("fraud_proofs/validation_trace/" <> title <> ".spend")) spendCases
    , differentialPort ledger (T.pack ("fraud_proofs/validation_trace/" <> title <> ".else")) (elseCases ps)
    ]

-- Shared CEK context fixtures -------------------------------------------------

sampleTxHash :: ByteString
sampleTxHash = h32 0x41

sampleSubjectOutRef :: ByteString
sampleSubjectOutRef = txInputCbor sampleTxHash 0

sampleCardanoOut, sampleMidgardOut, sampleSpendDatum, sampleCurRed :: SummaryM
sampleCardanoOut = bytesSummaryM "cardano-out"
sampleMidgardOut = bytesSummaryM "midgard-out"
sampleSpendDatum = smallConstrSummaryM 0 [intSummaryM 42]
sampleCurRed = intSummaryM 7

sampleDesc0 :: ByteString
sampleDesc0 = sampleDescriptorCbor 0 sampleCardanoOut sampleMidgardOut sampleSpendDatum

sampleRedItems :: SeqSummaryM
sampleRedItems = prependPairSummaryM (smallConstrSummaryM 0 [bytesSummaryM (h28 0x20)]) sampleCurRed emptyDataPairSummaryM

sampleCompletedRedeemers :: CekRedeemerCtrlSpec
sampleCompletedRedeemers =
  CekRedeemerCtrlSpec
    { rcCursor = 1
    , rcMapItems = sampleRedItems
    , rcActiveScanHash = ""
    , rcActiveRedLeaf = ""
    , rcActivePurpose = emptyDataSummaryM
    , rcCurrentRedeemer = sampleCurRed
    , rcPurposeBound = 0
    }

sampleStage10Ctx :: Integer -> Integer -> ByteString -> ByteString -> CekContextSpec
sampleStage10Ctx lang purpKind sh subj =
  defaultCekContextSpec
    { ccStage = 10
    , ccLangTag = lang
    , ccPurpKind = purpKind
    , ccPurpIdx = 0
    , ccScriptHash = sh
    , ccSubject = subj
    , ccRedCtxCtrlHash = hashCekRedeemerCtrlModel sampleCompletedRedeemers
    , ccObsItems = if lang == 128 then emptyDataListSummaryM else emptyDataPairSummaryM
    , ccObsSummary = finalizeObserverItemsModel (if lang == 128 then emptyDataListSummaryM else emptyDataPairSummaryM) (lang == 128)
    , ccMintSummary = mapDataSummaryM emptyDataPairSummaryM
    }

mkStagedWithAux :: CekContextSpec -> NativeFactsSpec -> Data -> Data
mkStagedWithAux ctx nf aux =
  let ctrl = cekWitnessCtrlD nf (encodeCekContextCbor ctx)
      bound = contextBoundD (Constr 0 []) ctrl (blake2b256 (serialiseDataBS aux)) sampleTxHash 0
   in contextStagedD bound ctx nf 0

-- 1. cek_context_finalize_authenticate.main -----------------------------------

finalizeAuthParams :: [Data]
finalizeAuthParams = [List (map B summaryHashes), B threadPolicy]

finalizeAuthCases :: [Case]
finalizeAuthCases =
  let resLeaf0 = resolvedItemLeafModel 0 0 sampleSubjectOutRef sampleDesc0
      nfSpend = defaultNativeFactsSpec {nfResInCount = 1, nfSpendInCount = 1, nfResItemPeaks = buildPeaks [resLeaf0]}
      auxSpend = Constr 20 [cekRedeemerCtrlD sampleCompletedRedeemers, I 0, B sampleSubjectOutRef, B sampleDesc0, List []]
      ctxSpend = sampleStage10Ctx 3 0 (h28 0x20) sampleSubjectOutRef
      stagedSpend = mkStagedWithAux ctxSpend nfSpend auxSpend

      auxPlain = Constr 19 [cekRedeemerCtrlD sampleCompletedRedeemers]
      ctxMint = sampleStage10Ctx 3 1 (h28 0x20) ""
      stagedMint = mkStagedWithAux ctxMint defaultNativeFactsSpec auxPlain

      ctxWithdraw = sampleStage10Ctx 3 2 (h28 0x20) ""
      stagedWithdraw = mkStagedWithAux ctxWithdraw defaultNativeFactsSpec auxPlain

      ctxMidgard = sampleStage10Ctx 128 0 (h28 0x20) sampleSubjectOutRef
      stagedMidgard = mkStagedWithAux ctxMidgard defaultNativeFactsSpec auxPlain

      ctxWrongStage = ctxMint {ccStage = 9}
      stagedWrongStage = mkStagedWithAux ctxWrongStage defaultNativeFactsSpec auxPlain

      ctxBadRedHash = ctxMint {ccRedCtxCtrlHash = h32 0xee}
      stagedBadRedHash = mkStagedWithAux ctxBadRedHash defaultNativeFactsSpec auxPlain

      incRed = sampleCompletedRedeemers {rcCursor = 0}
      auxInc = Constr 19 [cekRedeemerCtrlD incRed]
      ctxInc = ctxMint {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel incRed}
      stagedInc = mkStagedWithAux ctxInc defaultNativeFactsSpec auxInc

      nonEmptyScan = sampleCompletedRedeemers {rcActiveScanHash = h32 0x55, rcActiveRedLeaf = h32 0x56}
      auxScan = Constr 19 [cekRedeemerCtrlD nonEmptyScan]
      ctxScan = ctxMint {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nonEmptyScan}
      stagedScan = mkStagedWithAux ctxScan defaultNativeFactsSpec auxScan

      auxBadSib = Constr 20 [cekRedeemerCtrlD sampleCompletedRedeemers, I 0, B sampleSubjectOutRef, B sampleDesc0, List [B (h32 0xee)]]
      stagedBadSib = mkStagedWithAux ctxSpend nfSpend auxBadSib

      ctxBadRoute = ctxMint {ccPurpKind = 5}
      stagedBadRoute = mkStagedWithAux ctxBadRoute defaultNativeFactsSpec auxPlain

      mkC label expV inSt outH aux trail extraIns =
        Case
          { name = label
          , params = finalizeAuthParams
          , scriptContext =
              mkStepTx
                (Just (stepDatumD proverVkh (Just inSt)))
                outH
                (finalizationPendingD inSt sampleRedItems sampleCurRed)
                (verifyContextRedeemerD 0 0 dummyTransD aux trail)
                extraIns
          , expect = expV
          }
   in [ mkC "PlutusV3 spend (tag 20 + Merkle) -> route 0" Accept stagedSpend (summaryHashes !! 0) auxSpend [] []
      , mkC "PlutusV3 mint (tag 19) -> route 1" Accept stagedMint (summaryHashes !! 1) auxPlain [] []
      , mkC "PlutusV3 withdraw (tag 19) -> route 2" Accept stagedWithdraw (summaryHashes !! 2) auxPlain [] []
      , mkC "MidgardV1 spend (tag 19) -> route 4" Accept stagedMidgard (summaryHashes !! 4) auxPlain [] []
      , mkC "wrong stage (9) refused" Reject stagedWrongStage (summaryHashes !! 1) auxPlain [] []
      , mkC "unbound auxiliary refused" Reject stagedMint (summaryHashes !! 1) (Constr 19 [I 0]) [] []
      , mkC "tag 19 refused on PlutusV3 spend" Reject (mkStagedWithAux ctxSpend nfSpend auxPlain) (summaryHashes !! 0) auxPlain [] []
      , mkC "bad spend Merkle sibling refused" Reject stagedBadSib (summaryHashes !! 0) auxBadSib [] []
      , mkC "redeemer control hash mismatch refused" Reject stagedBadRedHash (summaryHashes !! 1) auxPlain [] []
      , mkC "incomplete redeemer cursor refused" Reject stagedInc (summaryHashes !! 1) auxInc [] []
      , mkC "non-empty active_scan_hash refused" Reject stagedScan (summaryHashes !! 1) auxScan [] []
      , mkC "out-of-bounds route (5) refused" Reject stagedBadRoute (summaryHashes !! 1) auxPlain [] []
      , mkC "D1: trailing field on action" shapeOnlyAction stagedMint (summaryHashes !! 1) auxPlain [I 99] []
      , mkC "D2: sibling same-name thread spent alongside" d2Defect stagedMint (summaryHashes !! 1) auxPlain [] [siblingThreadIn]
      ]

-- 2..6. cek_context_finalize_{midgard,mint,observe,spend,withdraw}.main -------

settle2Params :: [Data]
settle2Params = [B settleScriptH, B threadPolicy]

mkFinalizeSummaryCase ::
  String ->
  Expect ->
  CekContextSpec ->
  Data ->
  Data ->
  ByteString ->
  SummaryM ->
  [Data] ->
  [TxInInfo] ->
  Case
mkFinalizeSummaryCase label expV ctx auxIn auxRed outH infoSum trail extraIns =
  let staged = mkStagedWithAux ctx defaultNativeFactsSpec auxIn
      pend = finalizationPendingD staged sampleRedItems sampleCurRed
      nextCtx = ctx {ccStage = 11, ccRedCtxCtrlHash = hashCekContextPartsModel sampleRedItems sampleCurRed infoSum}
      outSt = contextVerifiedContinueD staged nextCtx
   in Case
        { name = label
        , params = settle2Params
        , scriptContext =
            mkStepTx
              (Just (stepDatumD proverVkh (Just pend)))
              outH
              outSt
              (verifyContextRedeemerD 0 0 dummyTransD auxRed trail)
              extraIns
        , expect = expV
        }

finalizeMidgardCases :: [Case]
finalizeMidgardCases =
  let aux = Constr 19 [cekRedeemerCtrlD sampleCompletedRedeemers]
      sh = h28 0x20
      mkPurp label pk subj =
        let ctx = sampleStage10Ctx 128 pk sh subj
            info = mustPurpose pk sh sampleTxHash 0 True
         in mkFinalizeSummaryCase label Accept ctx aux aux settleScriptH info [] []
      ctx0 = sampleStage10Ctx 128 0 sh sampleSubjectOutRef
      info0 = mustPurpose 0 sh sampleTxHash 0 True
   in [ mkPurp "MidgardV1 spend (purpose 0)" 0 sampleSubjectOutRef
      , mkPurp "MidgardV1 mint (purpose 1)" 1 ""
      , mkPurp "MidgardV1 observe (purpose 2)" 2 ""
      , mkPurp "MidgardV1 receive (purpose 3)" 3 ""
      , mkFinalizeSummaryCase "PlutusV3 (lang 3) refused" Reject (ctx0 {ccLangTag = 3}) aux aux settleScriptH info0 [] []
      , mkFinalizeSummaryCase "wrong stage (9) refused" Reject (ctx0 {ccStage = 9}) aux aux settleScriptH info0 [] []
      , mkFinalizeSummaryCase "unbound auxiliary refused" Reject ctx0 aux (Constr 0 []) settleScriptH info0 [] []
      , mkFinalizeSummaryCase "short script_hash refused" Reject (ctx0 {ccScriptHash = "short"}) aux aux settleScriptH info0 [] []
      , mkFinalizeSummaryCase "wrong settle script hash refused" Reject ctx0 aux aux wrongScriptH info0 [] []
      , mkFinalizeSummaryCase "D1: trailing field on action" shapeOnlyAction ctx0 aux aux settleScriptH info0 [I 99] []
      , mkFinalizeSummaryCase "D2: sibling same-name thread spent alongside" d2Defect ctx0 aux aux settleScriptH info0 [] [siblingThreadIn]
      ]

finalizeMintCases :: [Case]
finalizeMintCases =
  let aux = Constr 19 [cekRedeemerCtrlD sampleCompletedRedeemers]
      sh = h28 0x20
      ctx = sampleStage10Ctx 3 1 sh ""
      info = mustPurpose 1 sh sampleTxHash 0 False
   in [ mkFinalizeSummaryCase "PlutusV3 mint (purpose 1) accepted" Accept ctx aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "MidgardV1 (lang 128) refused" Reject (ctx {ccLangTag = 128}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong purpose_kind (0) refused" Reject (ctx {ccPurpKind = 0}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong stage (9) refused" Reject (ctx {ccStage = 9}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "unbound auxiliary refused" Reject ctx aux (Constr 0 []) settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong settle script hash refused" Reject ctx aux aux wrongScriptH info [] []
      , mkFinalizeSummaryCase "D1: trailing field on action" shapeOnlyAction ctx aux aux settleScriptH info [I 99] []
      , mkFinalizeSummaryCase "D2: sibling same-name thread spent alongside" d2Defect ctx aux aux settleScriptH info [] [siblingThreadIn]
      ]

finalizeObserveCases :: [Case]
finalizeObserveCases =
  let aux = Constr 19 [cekRedeemerCtrlD sampleCompletedRedeemers]
      sh = h28 0x20
      ctx = sampleStage10Ctx 3 3 sh ""
      dummyInfo = bytesSummaryM "unreachable"
   in [ mkFinalizeSummaryCase "PlutusV3 purpose 3 always rejected (no Cardano receive purpose)" Reject ctx aux aux settleScriptH dummyInfo [] []
      , mkFinalizeSummaryCase "MidgardV1 (lang 128) rejected" Reject (ctx {ccLangTag = 128}) aux aux settleScriptH dummyInfo [] []
      , mkFinalizeSummaryCase "wrong stage (9) rejected" Reject (ctx {ccStage = 9}) aux aux settleScriptH dummyInfo [] []
      ]

finalizeSpendCases :: [Case]
finalizeSpendCases =
  let aux = Constr 20 [cekRedeemerCtrlD sampleCompletedRedeemers, I 0, B sampleSubjectOutRef, B sampleDesc0, List []]
      auxWrongIdxDesc = Constr 20 [cekRedeemerCtrlD sampleCompletedRedeemers, I 0, B sampleSubjectOutRef, B (sampleDescriptorCbor 1 sampleCardanoOut sampleMidgardOut sampleSpendDatum), List []]
      auxTag19 = Constr 19 [cekRedeemerCtrlD sampleCompletedRedeemers]
      ctx = sampleStage10Ctx 3 0 (h28 0x20) sampleSubjectOutRef
      info = cardanoSpendScriptInfoM sampleTxHash 0 sampleSpendDatum
   in [ mkFinalizeSummaryCase "PlutusV3 spend (tag 20 descriptor) accepted" Accept ctx aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "MidgardV1 (lang 128) refused" Reject (ctx {ccLangTag = 128}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong purpose_kind (1) refused" Reject (ctx {ccPurpKind = 1}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong aux tag (19) refused" Reject ctx auxTag19 auxTag19 settleScriptH info [] []
      , mkFinalizeSummaryCase "descriptor output_index mismatch refused" Reject ctx auxWrongIdxDesc auxWrongIdxDesc settleScriptH info [] []
      , mkFinalizeSummaryCase "unbound auxiliary refused" Reject ctx aux (Constr 0 []) settleScriptH info [] []
      , mkFinalizeSummaryCase "D1: trailing field on action" shapeOnlyAction ctx aux aux settleScriptH info [I 99] []
      , mkFinalizeSummaryCase "D2: sibling same-name thread spent alongside" d2Defect ctx aux aux settleScriptH info [] [siblingThreadIn]
      ]

finalizeWithdrawCases :: [Case]
finalizeWithdrawCases =
  let aux = Constr 19 [cekRedeemerCtrlD sampleCompletedRedeemers]
      sh = h28 0x20
      ctx = sampleStage10Ctx 3 2 sh ""
      info = mustPurpose 2 sh sampleTxHash 0 False
   in [ mkFinalizeSummaryCase "PlutusV3 withdraw (purpose 2) accepted" Accept ctx aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "MidgardV1 (lang 128) refused" Reject (ctx {ccLangTag = 128}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong purpose_kind (1) refused" Reject (ctx {ccPurpKind = 1}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "wrong stage (9) refused" Reject (ctx {ccStage = 9}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "short script_hash refused" Reject (ctx {ccScriptHash = "short"}) aux aux settleScriptH info [] []
      , mkFinalizeSummaryCase "unbound auxiliary refused" Reject ctx aux (Constr 0 []) settleScriptH info [] []
      , mkFinalizeSummaryCase "D1: trailing field on action" shapeOnlyAction ctx aux aux settleScriptH info [I 99] []
      , mkFinalizeSummaryCase "D2: sibling same-name thread spent alongside" d2Defect ctx aux aux settleScriptH info [] [siblingThreadIn]
      ]

-- 7. cek_context_redeemer_begin.main ------------------------------------------

redeemerBeginCases :: [Case]
redeemerBeginCases =
  let itemIdx = 0
      itemCnt = 1
      itemLen = 12
      itemComm = h32 0x61
      leaf = redeemerItemLeafModel itemIdx itemLen itemComm
      nf = defaultNativeFactsSpec {nfRedCount = itemCnt, nfRedPeaks = buildPeaks [leaf]}
      ctx = defaultCekContextSpec {ccStage = 0, ccPurpKind = 1, ccPurpIdx = 0, ccRedeemerLeaf = leaf, ccRedCtxCtrlHash = ""}
      aux = Constr 10 [I itemIdx, I itemCnt, I itemLen, B itemComm, List []]
      initHash = initialItemControlHashModel 0 itemIdx itemCnt itemLen itemComm 1 0
      mkC label expV c n aIn aRed outH trail extraIns =
        let staged = mkStagedWithAux c n aIn
            outSt = contextVerifiedContinueD staged (c {ccRedCtxCtrlHash = initHash})
         in Case
              { name = label
              , params = settle2Params
              , scriptContext =
                  mkStepTx
                    (Just (stepDatumD proverVkh (Just staged)))
                    outH
                    outSt
                    (verifyContextRedeemerD 0 0 dummyTransD aRed trail)
                    extraIns
              , expect = expV
              }
      auxBadCnt = Constr 10 [I itemIdx, I 2, I itemLen, B itemComm, List []]
      auxBadSib = Constr 10 [I itemIdx, I itemCnt, I itemLen, B itemComm, List [B (h32 0xee)]]
      auxBadTag = Constr 11 [I itemIdx, I itemCnt, I itemLen, B itemComm, List []]
   in [ mkC "stage 0 empty hash with tag-10 Merkle proof accepted" Accept ctx nf aux aux settleScriptH [] []
      , mkC "wrong stage (1) refused" Reject (ctx {ccStage = 1}) nf aux aux settleScriptH [] []
      , mkC "non-empty redeemer_context_control_hash refused" Reject (ctx {ccRedCtxCtrlHash = h32 0xaa}) nf aux aux settleScriptH [] []
      , mkC "unbound auxiliary refused" Reject ctx nf aux (Constr 0 []) settleScriptH [] []
      , mkC "wrong aux tag (11) refused" Reject ctx nf auxBadTag auxBadTag settleScriptH [] []
      , mkC "redeemer count mismatch refused" Reject ctx nf auxBadCnt auxBadCnt settleScriptH [] []
      , mkC "redeemer leaf mismatch refused" Reject (ctx {ccRedeemerLeaf = h32 0xee}) nf aux aux settleScriptH [] []
      , mkC "bad Merkle sibling refused" Reject ctx nf auxBadSib auxBadSib settleScriptH [] []
      , mkC "D1: trailing field on action" shapeOnlyAction ctx nf aux aux settleScriptH [I 99] []
      , mkC "D2: sibling same-name thread spent alongside" d2Defect ctx nf aux aux settleScriptH [] [siblingThreadIn]
      ]

-- 8. cek_context_redeemer_select_authenticate.main ----------------------------

selectAuthParams :: [Data]
selectAuthParams = [B initScriptH, B settleScriptH, B threadPolicy]

redeemerSelectAuthCases :: [Case]
redeemerSelectAuthCases =
  let itemIdx = 0
      itemLen = 15
      itemComm = h32 0x62
      pk = 1
      piIdx = 0
      sh = h28 0x20
      subj = ""
      lang = 3
      srcLeaf = h32 0x63
      redLeaf = redeemerItemLeafModel itemIdx itemLen itemComm
      purpLeaf = purposeLeafUncheckedModel pk piIdx sh subj
      execLeaf0 = executionLeafUncheckedModel lang purpLeaf srcLeaf redLeaf
      natPurpLeaf = h32 0x64
      natSrcLeaf = h32 0x65
      execLeaf1 = executionLeafUncheckedModel 0 natPurpLeaf natSrcLeaf ""
      execLeaves = [execLeaf0, execLeaf1]
      execPeaks = buildPeaks execLeaves
      sib0 = merkleProofSiblings execLeaves 0
      sib1 = merkleProofSiblings execLeaves 1

      nf = defaultNativeFactsSpec {nfRedCount = 1, nfPurpCount = 2, nfExecCount = 2, nfExecPeaks = execPeaks}

      rcSelect = (initialRedeemerCtrlSpec 1) {rcPurposeBound = 1}
      ctxSelect =
        defaultCekContextSpec
          { ccStage = 9
          , ccRedCtxCtrlHash = hashCekRedeemerCtrlModel rcSelect
          }
      auxSelect =
        Constr
          17
          [ cekRedeemerCtrlD rcSelect
          , I itemIdx
          , I itemLen
          , B itemComm
          , I pk
          , I piIdx
          , B sh
          , B subj
          , I lang
          , B srcLeaf
          , List (map B sib0)
          ]
      stagedSelect = mkStagedWithAux ctxSelect nf auxSelect

      rcSkip = (initialRedeemerCtrlSpec 2) {rcPurposeBound = 2}
      ctxSkip =
        defaultCekContextSpec
          { ccStage = 9
          , ccRedCtxCtrlHash = hashCekRedeemerCtrlModel rcSkip
          }
      auxSkip = Constr 36 [cekRedeemerCtrlD rcSkip, B natPurpLeaf, B natSrcLeaf, List (map B sib1)]
      stagedSkip = mkStagedWithAux ctxSkip nf auxSkip

      rcNonEmptyScan = rcSelect {rcActiveScanHash = h32 0x77, rcActiveRedLeaf = h32 0x78}
      ctxNonEmptyScan = ctxSelect {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel rcNonEmptyScan}
      auxNonEmptyScan =
        Constr
          17
          [ cekRedeemerCtrlD rcNonEmptyScan
          , I itemIdx
          , I itemLen
          , B itemComm
          , I pk
          , I piIdx
          , B sh
          , B subj
          , I lang
          , B srcLeaf
          , List (map B sib0)
          ]
      auxBadSib17 =
        Constr
          17
          [ cekRedeemerCtrlD rcSelect
          , I itemIdx
          , I itemLen
          , B itemComm
          , I pk
          , I piIdx
          , B sh
          , B subj
          , I lang
          , B srcLeaf
          , List [B (h32 0xee)]
          ]
      auxBadSib36 = Constr 36 [cekRedeemerCtrlD rcSkip, B natPurpLeaf, B natSrcLeaf, List [B (h32 0xee)]]
      auxBadTag = Constr 99 [cekRedeemerCtrlD rcSkip, B natPurpLeaf, B natSrcLeaf, List (map B sib1)]

      mkSelOut inSt rc = redeemerSelectionPendingD inSt rc itemIdx 1 itemLen itemComm redLeaf 0 pk piIdx sh subj
      mkSkipOut inSt ctx rc = contextVerifiedContinueD inSt (ctx {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel (rc {rcPurposeBound = 1})})

      stagedWrongSt = mkStagedWithAux (ctxSelect {ccStage = 8}) nf auxSelect
      stagedNonEmptyScan = mkStagedWithAux ctxNonEmptyScan nf auxNonEmptyScan
      stagedBadCtrlHash = mkStagedWithAux (ctxSelect {ccRedCtxCtrlHash = h32 0xee}) nf auxSelect
      stagedBadSib17 = mkStagedWithAux ctxSelect nf auxBadSib17
      stagedBadSib36 = mkStagedWithAux ctxSkip nf auxBadSib36
      stagedBadTag = mkStagedWithAux ctxSkip nf auxBadTag

      mkC label expV inSt outH outSt aux trail extraIns =
        Case
          { name = label
          , params = selectAuthParams
          , scriptContext =
              mkStepTx
                (Just (stepDatumD proverVkh (Just inSt)))
                outH
                outSt
                (verifyContextRedeemerD 0 0 dummyTransD aux trail)
                extraIns
          , expect = expV
          }
   in [ mkC "tag 17 select -> initialize_script_hash" Accept stagedSelect initScriptH (mkSelOut stagedSelect rcSelect) auxSelect [] []
      , mkC "tag 36 native skip -> settle_script_hash" Accept stagedSkip settleScriptH (mkSkipOut stagedSkip ctxSkip rcSkip) auxSkip [] []
      , mkC "wrong stage (8) refused" Reject stagedWrongSt initScriptH (mkSelOut stagedWrongSt rcSelect) auxSelect [] []
      , mkC "unbound auxiliary refused" Reject stagedSelect initScriptH (mkSelOut stagedSelect rcSelect) (Constr 0 []) [] []
      , mkC "non-empty active_scan_hash refused" Reject stagedNonEmptyScan initScriptH (mkSelOut stagedNonEmptyScan rcNonEmptyScan) auxNonEmptyScan [] []
      , mkC "control hash mismatch refused" Reject stagedBadCtrlHash initScriptH (mkSelOut stagedBadCtrlHash rcSelect) auxSelect [] []
      , mkC "bad execution Merkle sibling (tag 17) refused" Reject stagedBadSib17 initScriptH (mkSelOut stagedBadSib17 rcSelect) auxBadSib17 [] []
      , mkC "bad execution Merkle sibling (tag 36) refused" Reject stagedBadSib36 settleScriptH (mkSkipOut stagedBadSib36 ctxSkip rcSkip) auxBadSib36 [] []
      , mkC "unknown aux tag (99) refused" Reject stagedBadTag settleScriptH (mkSkipOut stagedBadTag ctxSkip rcSkip) auxBadTag [] []
      , mkC "D1: trailing field on action" shapeOnlyAction stagedSelect initScriptH (mkSelOut stagedSelect rcSelect) auxSelect [I 99] []
      , mkC "D2: sibling same-name thread spent alongside" d2Defect stagedSelect initScriptH (mkSelOut stagedSelect rcSelect) auxSelect [] [siblingThreadIn]
      ]

-- 9. cek_context_redeemer_select_initialize.main ------------------------------

selectInitParams :: [Data]
selectInitParams = [B hashScriptH, B threadPolicy]

redeemerSelectInitCases :: [Case]
redeemerSelectInitCases =
  let rc = initialRedeemerCtrlSpec 1
      aux = Constr 17 [cekRedeemerCtrlD rc]
      sh = h28 0x20
      mkSelCase label expV lang pk subj stage auxRed outH trail extraIns =
        let ctx = defaultCekContextSpec {ccStage = stage, ccLangTag = lang}
            staged = mkStagedWithAux ctx defaultNativeFactsSpec aux
            sel = redeemerSelectionPendingD staged rc 0 1 15 (h32 0x62) (h32 0x30) 0 pk 0 sh subj
            purp = scriptPurposeSummaryM pk sh sampleTxHash 0 (lang == 128)
            outSt = redeemerPurposePendingD sel purp
         in Case
              { name = label
              , params = selectInitParams
              , scriptContext =
                  mkStepTx
                    (Just (stepDatumD proverVkh (Just sel)))
                    outH
                    outSt
                    (verifyContextRedeemerD 0 0 dummyTransD auxRed trail)
                    extraIns
              , expect = expV
              }
   in [ mkSelCase "PlutusV3 mint -> Some(summary)" Accept 3 1 "" 9 aux hashScriptH [] []
      , mkSelCase "PlutusV3 spend -> Some(summary)" Accept 3 0 sampleSubjectOutRef 9 aux hashScriptH [] []
      , mkSelCase "PlutusV3 receive (purpose 3) -> None" Accept 3 3 "" 9 aux hashScriptH [] []
      , mkSelCase "MidgardV1 receive (purpose 3) -> Some(summary)" Accept 128 3 "" 9 aux hashScriptH [] []
      , mkSelCase "wrong stage (8) refused" Reject 3 1 "" 8 aux hashScriptH [] []
      , mkSelCase "unbound auxiliary refused" Reject 3 1 "" 9 (Constr 0 []) hashScriptH [] []
      , mkSelCase "unsupported purpose_kind=4 on lang=3 refused" Reject 3 4 "" 9 aux hashScriptH [] []
      , mkSelCase "wrong hash_script_hash refused" Reject 3 1 "" 9 aux wrongScriptH [] []
      , mkSelCase "D1: trailing field on action" shapeOnlyAction 3 1 "" 9 aux hashScriptH [I 99] []
      , mkSelCase "D2: sibling same-name thread spent alongside" d2Defect 3 1 "" 9 aux hashScriptH [] [siblingThreadIn]
      ]

-- 10. cek_context_redeemer_select_hash.main -----------------------------------

selectHashParams :: [Data]
selectHashParams = [B finishScriptH, B threadPolicy]

redeemerSelectHashCases :: [Case]
redeemerSelectHashCases =
  let rc = initialRedeemerCtrlSpec 1
      ctx = defaultCekContextSpec {ccStage = 9}
      aux = Constr 0 []
      staged = mkStagedWithAux ctx defaultNativeFactsSpec aux
      mkHashCase label expV pk purpOpt outH badOutHash trail extraIns =
        let sel = redeemerSelectionPendingD staged rc 0 1 15 (h32 0x62) (h32 0x30) 0 pk 0 (h28 0x20) ""
            pend = redeemerPurposePendingD sel purpOpt
            mode = maybe 0 (const 1) purpOpt
            initH = if badOutHash then h32 0xee else initialItemControlHashModel mode 0 1 15 (h32 0x62) (if pk <= 3 then pk else 0) 0
            outSt = redeemerInitialPendingD sel purpOpt initH
         in Case
              { name = label
              , params = selectHashParams
              , scriptContext =
                  mkStepTx
                    (Just (stepDatumD proverVkh (Just pend)))
                    outH
                    outSt
                    (verifyContextRedeemerD 0 0 dummyTransD aux trail)
                    extraIns
              , expect = expV
              }
      mintPurp = mustPurpose 1 (h28 0x20) sampleTxHash 0 False
   in [ mkHashCase "Some(purpose) -> mode_data (1) initial hash" Accept 1 (Just mintPurp) finishScriptH False [] []
      , mkHashCase "None -> mode_descriptor (0) initial hash" Accept 3 Nothing finishScriptH False [] []
      , mkHashCase "wrong output initial_hash refused" Reject 1 (Just mintPurp) finishScriptH True [] []
      , mkHashCase "wrong finish_script_hash refused" Reject 1 (Just mintPurp) wrongScriptH False [] []
      , mkHashCase "unsupported purpose_kind=4 refused" Reject 4 Nothing finishScriptH False [] []
      , mkHashCase "D1: trailing field on action" shapeOnlyAction 1 (Just mintPurp) finishScriptH False [I 99] []
      , mkHashCase "D2: sibling same-name thread spent alongside" d2Defect 1 (Just mintPurp) finishScriptH False [] [siblingThreadIn]
      ]

-- 11. cek_context_redeemer_select_finish.main ---------------------------------

redeemerSelectFinishCases :: [Case]
redeemerSelectFinishCases =
  let initHash = h32 0x81
      redLeaf = h32 0x82
      mintPurp = mustPurpose 1 (h28 0x20) sampleTxHash 0 False
      aux = Constr 17 []
      mkFinCase label expV stage rc purpOpt redCnt frontier auxRed outH trail extraIns =
        let nf = defaultNativeFactsSpec {nfRedCount = redCnt}
            ctx = defaultCekContextSpec {ccStage = stage}
            staged = mkStagedWithAux ctx nf aux
            sel = redeemerSelectionPendingD staged rc 0 redCnt 15 (h32 0x62) redLeaf frontier 1 0 (h28 0x20) ""
            pend = redeemerInitialPendingD sel purpOpt initHash
            nextRc =
              rc
                { rcActiveScanHash = initHash
                , rcActiveRedLeaf = redLeaf
                , rcActivePurpose = maybe rc.rcActivePurpose id purpOpt
                , rcPurposeBound = frontier
                }
            nextCtx = ctx {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc}
            outSt = contextVerifiedContinueD staged nextCtx
         in Case
              { name = label
              , params = settle2Params
              , scriptContext =
                  mkStepTx
                    (Just (stepDatumD proverVkh (Just pend)))
                    outH
                    outSt
                    (verifyContextRedeemerD 0 0 dummyTransD auxRed trail)
                    extraIns
              , expect = expV
              }
      rcBase = (initialRedeemerCtrlSpec 1) {rcCursor = 0, rcPurposeBound = 1}
      rcAtEnd = rcBase {rcCursor = 1}
   in [ mkFinCase "Some(purpose) updates active_purpose & stays at stage 9" Accept 9 rcBase (Just mintPurp) 1 0 aux settleScriptH [] []
      , mkFinCase "None preserves empty active_purpose & stays at stage 9" Accept 9 rcBase Nothing 1 0 aux settleScriptH [] []
      , mkFinCase "wrong stage (8) refused" Reject 8 rcBase (Just mintPurp) 1 0 aux settleScriptH [] []
      , mkFinCase "unbound auxiliary refused" Reject 9 rcBase (Just mintPurp) 1 0 (Constr 0 []) settleScriptH [] []
      , mkFinCase "cursor == redeemer_count with non-empty active_scan_hash refused" Reject 9 rcAtEnd (Just mintPurp) 1 0 aux settleScriptH [] []
      , mkFinCase "negative purpose_frontier (-1) refused" Reject 9 rcBase (Just mintPurp) 1 (-1) aux settleScriptH [] []
      , mkFinCase "wrong settle_script_hash refused" Reject 9 rcBase (Just mintPurp) 1 0 aux wrongScriptH [] []
      , mkFinCase "D1: trailing field on action" shapeOnlyAction 9 rcBase (Just mintPurp) 1 0 aux settleScriptH [I 99] []
      , mkFinCase "D2: sibling same-name thread spent alongside" d2Defect 9 rcBase (Just mintPurp) 1 0 aux settleScriptH [] [siblingThreadIn]
      ]

-- Direct runtime tests of WitnessCekContext & CekContext library exports ------

evalExpectData :: String -> (forall s. Term s PData) -> Data -> IO ()
evalExpectData label term expected =
  let ok = isJust (fst (evaluated (compiled (pcheck (term #== pconstant expected))) []))
   in assertBool label ok

evalExpectBool :: String -> (forall s. Term s PBool) -> Bool -> IO ()
evalExpectBool label term expected =
  let ok = isJust (fst (evaluated (compiled (pcheck (term #== pconstant expected))) []))
   in assertBool label ok

evalExpectBS :: String -> (forall s. Term s PByteString) -> ByteString -> IO ()
evalExpectBS label term expected =
  let ok = isJust (fst (evaluated (compiled (pcheck (term #== pconstant expected))) []))
   in assertBool label ok

directLibraryTests :: TestTree
directLibraryTests =
  testGroup
    "WitnessCekContext & CekContext direct library checks"
    [ testCase "encode/decode CekContextControlV1 round-trip + initial_cek_redeemer_context_control_v1" $ do
        let ctx = sampleStage10Ctx 3 1 (h28 0x20) ""
            encoded = encodeCekContextCbor ctx
        evalExpectBS "encode_cek_context_control_v1" (pencodeCekContextControlV1 # pconstant (cekContextD ctx)) encoded
        evalExpectData "cek_context_control_from_cbor" (pcekContextControlFromCbor # pconstant encoded) (cekContextD ctx)
        evalExpectData
          "initial_cek_redeemer_context_control_v1"
          (pinitialCekRedeemerContextControlV1 # 5)
          (cekRedeemerCtrlD (initialRedeemerCtrlSpec 5))
    , testCase "cek_context_control_is_well_formed across stages 0, 7 (False), 9, 10" $ do
        let nf = defaultNativeFactsSpec
            nD = nativeScriptsCtrlD nf
            c0 = defaultCekContextSpec
            c7 = (sampleStage10Ctx 3 1 (h28 0x20) "") {ccStage = 7}
            c9 = (sampleStage10Ctx 3 1 (h28 0x20) "") {ccStage = 9}
            c10 = sampleStage10Ctx 3 1 (h28 0x20) ""
        evalExpectBool "stage 0" (pcekContextControlIsWellFormed # pconstant nD # pconstant (cekContextD c0)) True
        evalExpectBool "stage 7 False" (pcekContextControlIsWellFormed # pconstant nD # pconstant (cekContextD c7)) False
        evalExpectBool "stage 9" (pcekContextControlIsWellFormed # pconstant nD # pconstant (cekContextD c9)) True
        evalExpectBool "stage 10" (pcekContextControlIsWellFormed # pconstant nD # pconstant (cekContextD c10)) True
    , testCase "native_facts, next_resolved/output/signer/mint_init/mint_item, next_observer" $ do
        let nf = defaultNativeFactsSpec
        evalExpectData "native_facts" (pnativeFacts # pconstant (nativeScriptsCtrlD nf)) (nativeFactsD nf)

        let c1 = defaultCekContextSpec {ccStage = 1, ccRedCtxCtrlHash = h32 0x11}
        evalExpectData
          "next_resolved ref empty"
          (pnextResolved # pconstant (cekContextD c1) # pconstant (nativeFactsD nf) # pconstant (Constr 0 []) # 1)
          (cekContextD (c1 {ccStage = 2}))
        let c2 = c1 {ccStage = 2}
        evalExpectData
          "next_resolved spend empty"
          (pnextResolved # pconstant (cekContextD c2) # pconstant (nativeFactsD nf) # pconstant (Constr 0 []) # 0)
          (cekContextD (c2 {ccStage = 3}))
        let c3 = c1 {ccStage = 3}
        evalExpectData
          "next_output empty"
          (pnextOutput # pconstant (cekContextD c3) # pconstant (nativeFactsD nf) # pconstant (Constr 0 []))
          (cekContextD (c3 {ccStage = 4}))
        let c4 = c1 {ccStage = 4}
        evalExpectData
          "next_signer empty"
          (pnextSigner # pconstant (cekContextD c4) # pconstant (nativeFactsD nf) # pconstant (Constr 0 []))
          (cekContextD (c4 {ccStage = 5}))

        let c5 = c1 {ccStage = 5}
            st5 = mkStagedWithAux c5 nf (Constr 0 [])
            obsHash = h28 0x91
        evalExpectData
          "next_observer empty"
          (pnextObserver # pconstant st5 # pconstant (Constr 0 []))
          (Constr 0 [cekContextD (c5 {ccStage = 6, ccObsSummary = mapDataSummaryM emptyDataPairSummaryM})])
        evalExpectData
          "next_observer item"
          (pnextObserver # pconstant st5 # pconstant (Constr 2 [I 1, B obsHash]))
          ( Constr
              0
              [ cekContextD
                  ( c5
                      { ccObsCount = 1
                      , ccObsItems = prependObserverItemModel obsHash False emptyDataPairSummaryM
                      , ccPrevObs = obsHash
                      }
                  )
              ]
          )

        let c6 = c5 {ccStage = 6, ccObsSummary = mapDataSummaryM emptyDataPairSummaryM}
        evalExpectData
          "next_mint_init zero"
          (pnextMintInit # pconstant (cekContextD c6) # pconstant (nativeFactsD nf) # pconstant (Constr 0 []))
          (cekContextD (c6 {ccStage = 9, ccMintSummary = mapDataSummaryM emptyDataPairSummaryM}))
        let pol = h28 0x55
            mintLeaf = mintAssetLeafModel pol "tok" 5
            nfMint = nf {nfMintCount = 1, nfMintPeaks = buildPeaks [mintLeaf]}
        evalExpectData
          "next_mint_init non-zero"
          (pnextMintInit # pconstant (cekContextD c6) # pconstant (nativeFactsD nfMint) # pconstant (Constr 0 []))
          (cekContextD (c6 {ccStage = 8}))

        let c8 = c6 {ccStage = 8}
            c8After =
              c8
                { ccMintCursor = 1
                , ccCurMintPolicy = pol
                , ccCurMintAssets = prependMintAssetModel "tok" 5 emptyDataPairSummaryM
                }
            finPols = prependPairSummaryM (bytesSummaryM pol) (mapDataSummaryM c8After.ccCurMintAssets) emptyDataPairSummaryM
            c9Done =
              c8After
                { ccStage = 9
                , ccCurMintPolicy = ""
                , ccCurMintAssets = emptyDataPairSummaryM
                , ccMintPolicies = finPols
                , ccMintSummary = mapDataSummaryM finPols
                }
        evalExpectData
          "next_mint_item step"
          (pnextMintItem # pconstant (cekContextD c8) # pconstant (nativeFactsD nfMint) # pconstant (Constr 16 [B pol, B "tok", I 5, List []]))
          (cekContextD c8After)
        evalExpectData
          "next_mint_item finish"
          (pnextMintItem # pconstant (cekContextD c8After) # pconstant (nativeFactsD nfMint) # pconstant (Constr 0 []))
          (cekContextD c9Done)

        let sigH = h28 0x44
            sigPeaks = buildPeaks [signerLeafModel sigH]
            nfSig = nf {nfSignerCount = 1, nfSignerComm = frontierCommitment 1 sigPeaks}
            auxSig = Constr 15 [List [peakD (h, r) | (h, r) <- sigPeaks], I 0, B sigH, List []]
        evalExpectData
          "next_signer item"
          (pnextSigner # pconstant (cekContextD c4) # pconstant (nativeFactsD nfSig) # pconstant auxSig)
          (cekContextD (c4 {ccSignerItems = prependListSummaryM (bytesSummaryM sigH) emptyDataListSummaryM}))

        let outLeaf0 = outputDescriptorLeafModel 0 sampleDesc0
            nfOut = nf {nfOutCount = 1, nfOutDescPeaks = buildPeaks [outLeaf0]}
            auxOut = Constr 14 [I 0, B sampleDesc0, List []]
        evalExpectData
          "next_output item"
          (pnextOutput # pconstant (cekContextD c3) # pconstant (nativeFactsD nfOut) # pconstant auxOut)
          (cekContextD (c3 {ccOutputItems = prependListSummaryM sampleCardanoOut emptyDataListSummaryM}))
    , testCase "next_assemble, next_tx_info, seed_hash, encode helpers, item result builders" $ do
        let nf = defaultNativeFactsSpec
            infoSum = mustPurpose 1 (h28 0x20) sampleTxHash 0 False
            partsHash = hashCekContextPartsModel sampleRedItems sampleCurRed infoSum
            c11 = (sampleStage10Ctx 3 1 (h28 0x20) "") {ccStage = 11, ccRedCtxCtrlHash = partsHash}
            partsD = Constr 0 [seqSummaryD sampleRedItems, summaryD sampleCurRed, summaryD infoSum]
            tailFs = txInfoTailFieldsModel False c11.ccObsSummary c11.ccSignerItems c11.ccMintSummary sampleRedItems sampleTxHash
            asmHash = hashCekTxInfoAssemblyModel tailFs sampleCurRed infoSum
            c12 = c11 {ccStage = 12, ccRedCtxCtrlHash = asmHash}
        evalExpectData
          "next_assemble"
          (pnextAssemble # pconstant (cekContextD c11) # pconstant sampleTxHash # pconstant (Constr 21 [partsD]))
          (cekContextD c12)

        let asmD = Constr 0 [seqSummaryD tailFs, summaryD sampleCurRed, summaryD infoSum]
            slotCfgD = Constr 0 [I 1000, I 0, I 1000]
            txInfoSum =
              txInfoFromTailModel
                (1000, 0, 1000)
                False
                c12.ccSpendItems
                c12.ccRefItems
                c12.ccOutputItems
                200_000
                (-1)
                (-1)
                c12.ccObsSummary
                c12.ccMintSummary
                tailFs
            finHash = hashCekFinalContextModel txInfoSum sampleCurRed infoSum
            c13 = c12 {ccStage = 13, ccRedCtxCtrlHash = finHash}
        evalExpectData
          "next_tx_info"
          (pnextTxInfo # pconstant slotCfgD # pconstant (Constr 0 []) # pconstant (cekContextD c12) # pconstant (nativeFactsD nf) # pconstant (Constr 22 [asmD]))
          (cekContextD c13)

        let finD = Constr 0 [summaryD txInfoSum, summaryD sampleCurRed, summaryD infoSum]
            expSeed = seedHashModel c13.ccProgTermRoot 0 txInfoSum sampleCurRed infoSum
        evalExpectBS
          "seed_hash"
          (pseedHash # pconstant (cekContextD c13) # 0 # pconstant (Constr 23 [finD]))
          expSeed
        evalExpectBS
          "encode_tx_info_assembly"
          (pencodeCekTxInfoAssemblyControlV1 # pconstant asmD)
          ("\x83" <> encodeSeqSummaryCbor tailFs <> encodeSummaryCbor sampleCurRed <> encodeSummaryCbor infoSum)
        evalExpectBS
          "encode_final_context"
          (pencodeCekFinalContextControlV1 # pconstant finD)
          ("\x83" <> encodeSummaryCbor txInfoSum <> encodeSummaryCbor sampleCurRed <> encodeSummaryCbor infoSum)
        evalExpectData
          "start_execution_verified"
          (pstartExecutionVerified (pconstant (I 1)) (pconstant expSeed) 10 20 1 0)
          (Constr 0 [I 1, Constr 1 [B expSeed, I 10, I 20, I 1, I 0]])
        evalExpectData
          "item_hash_result"
          (pitemHashResult (pconstant (I 1)) (pconstant expSeed))
          (Constr 0 [I 1, B expSeed])
        evalExpectData
          "item_value_result"
          (pitemValueResult (pconstant (I 1)) (pconstant (summaryD sampleCurRed)))
          (Constr 0 [I 1, summaryD sampleCurRed])
        (BS.length expSeed) @?= 32
    ]

-- Exported test tree ----------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation-trace cek_context batch 1 (P092 + P121: 11 validators / 22 handlers)"
    [ checkValidator ledger "cek_context_finalize_authenticate.main" finalizeAuthParams finalizeAuthCases
    , checkValidator ledger "cek_context_finalize_midgard.main" settle2Params finalizeMidgardCases
    , checkValidator ledger "cek_context_finalize_mint.main" settle2Params finalizeMintCases
    , checkValidator ledger "cek_context_finalize_observe.main" settle2Params finalizeObserveCases
    , checkValidator ledger "cek_context_finalize_spend.main" settle2Params finalizeSpendCases
    , checkValidator ledger "cek_context_finalize_withdraw.main" settle2Params finalizeWithdrawCases
    , checkValidator ledger "cek_context_redeemer_begin.main" settle2Params redeemerBeginCases
    , checkValidator ledger "cek_context_redeemer_select_authenticate.main" selectAuthParams redeemerSelectAuthCases
    , checkValidator ledger "cek_context_redeemer_select_initialize.main" selectInitParams redeemerSelectInitCases
    , checkValidator ledger "cek_context_redeemer_select_hash.main" selectHashParams redeemerSelectHashCases
    , checkValidator ledger "cek_context_redeemer_select_finish.main" settle2Params redeemerSelectFinishCases
    , directLibraryTests
    ]
