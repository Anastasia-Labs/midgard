{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential tests for all 23 remaining real blueprint CEK context
validators (46 handlers, P122 + P156 + P157) against
@onchain/aiken/plutus.json@, completing 34\/34 = 100% of @cek_context_*@:

* P122 (9 validators \/ 18 handlers):
  @cek_context_item_{bind,data_continue,data_finish_descriptor,data_finish_value,finalize,hash,return,selection_continue,selection_finish}.main@
* P156 (8 validators \/ 16 handlers):
  @cek_context_{assemble,mint_init,mint_item,observer_fold,output,reference,signer,spend}.main@
* P157 (6 validators \/ 12 handlers):
  @cek_context_{control,observer_authenticate,seed,settle,step_semantic_v1,tx_info}.main@
-}
module Validators.FaultProofs.ValidationTraceCekContextBatch2 (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text qualified as T
import Kernels.NativeTxSupport (zero32)
import Kernels.VmSsRedeemerModel (
  RedeemerItemSpec (..),
  buildPeaks,
  dataSummaryIntD,
  encodeTravTerminalModel,
  hashItemControlModel,
  itemCtrlD,
  merkleProofSiblings,
  mkInitItemSpec,
  peakD,
  travTerminalD,
 )
import Kernels.VmWitness1Model (
  CekWitnessSpec (..),
  F (..),
  StateSpec (..),
  TxFixture (..),
  defaultCtxCbor,
  encodeCekWitnessModel,
  field,
  frontierCommitment,
  hashValidationContext,
  hashWorkWitness,
  mkCekWitnessSpec,
  mkDefaultNativeControl,
  mkTxFixture,
  nativeControlD,
  stateD,
  transitionD,
 )
import Midgard.Env (Env (..), preprodTesting)
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptContext (..),
  TxInfo (..),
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
import Testing.Differential (
  Case (..),
  Expect (..),
  Ledger,
  differentialPort,
 )
import Validators.FaultProofs.SubjectFixture (protocolPolicy, protocolRefWithSlots)
import Testing.Tx (
  Tx (..),
  emptyTx,
  mintingContext,
  rewardingContext,
  spendingContext,
  value,
 )
import Validators.FaultProofs.ValidationTraceCekContextBatch1Model hiding (verifyContextRedeemerD)

-- Common fixtures & transaction builders --------------------------------------

ownScriptH, nextScriptH, wrongScriptH, certPolicyId :: ByteString
ownScriptH = h28 0xa0
nextScriptH = h28 0xa2
wrongScriptH = h28 0xaf
certPolicyId = h28 0xc8

proverVkh, threadPolicy :: ByteString
proverVkh = h28 0xc0
threadPolicy = h28 0xc9

returnHashes :: [ByteString]
returnHashes = [h28 0xb0, h28 0xb1, h28 0xb2, h28 0xb3, h28 0xb4]

stageHashes :: [ByteString]
stageHashes = [h28 (0xd0 + fromIntegral i) | i <- [0 :: Int .. 13]]

std2Params, returnParams, stageParams, obsAuthParams, txInfoParams :: [Data]
std2Params = [B nextScriptH, B threadPolicy]
returnParams = [List (B <$> returnHashes), B threadPolicy]
stageParams = [List (B <$> stageHashes), B threadPolicy]
obsAuthParams = [B nextScriptH, B threadPolicy, B certPolicyId]
txInfoParams = [B nextScriptH, B threadPolicy, B protocolPolicy]

slotCfgTuple :: (Integer, Integer, Integer)
slotCfgTuple = (1_700_000_000_000, 0, 1_000)

slotCfgD :: Data
slotCfgD =
  let (zt, zs, sl) = slotCfgTuple
   in Constr 0 [I zt, I zs, I sl]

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

stateWithBudgetsD :: StateSpec -> Integer -> Integer -> Data
stateWithBudgetsD s cpu mem =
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
    , I cpu
    , I mem
    , Constr s.stVerdict []
    , B s.stRejHash
    ]

dummyTransD :: Data
dummyTransD =
  transitionD "" $
    stateD
      StateSpec
        { stTxId = h32 0x01
        , stTxComm = h32 0x02
        , stCtxHash = h32 0x03
        , stSourceKind = 0
        , stPriorRoot = h32 0x04
        , stPhase = 11
        , stPc = 0
        , stWorkRoot = h32 0x05
        , stVerdict = 0
        , stRejHash = BS.replicate 32 0
        }

itemVerifiedD :: Data -> Data -> Data
itemVerifiedD stagedD nextItemD = Constr 0 [stagedD, nextItemD]

itemHashResultD :: Data -> ByteString -> Data
itemHashResultD verifiedD nextHash = Constr 0 [verifiedD, B nextHash]

itemValueResultD :: Data -> Data -> Data
itemValueResultD verifiedD sumD = Constr 0 [verifiedD, sumD]

itemStepPendingD :: Data -> Data -> ByteString -> Data -> Data
itemStepPendingD stagedD ctrlD witHash claimedNext =
  Constr 0 [stagedD, ctrlD, B witHash, claimedNext]

verifyContextRedeemerD :: Integer -> Integer -> Data -> Data -> Data
verifyContextRedeemerD inIdx outIdx trans aux =
  Constr 1 [Constr 0 [I inIdx, I outIdx, trans, aux]]

verifyItemRedeemerD :: Integer -> Integer -> Data -> Data -> Data -> Data
verifyItemRedeemerD inIdx outIdx trans aux claimedNext =
  Constr 1 [Constr 0 [I inIdx, I outIdx, trans, aux, claimedNext]]

trailingContextRedeemerD :: Integer -> Integer -> Data -> Data -> Data
trailingContextRedeemerD inIdx outIdx trans aux =
  Constr 1 [Constr 0 [I inIdx, I outIdx, trans, aux, I 99]]

trailingItemRedeemerD :: Integer -> Integer -> Data -> Data -> Data -> Data
trailingItemRedeemerD inIdx outIdx trans aux claimedNext =
  Constr 1 [Constr 0 [I inIdx, I outIdx, trans, aux, claimedNext, I 99]]

mkContextTx ::
  Bool ->
  Bool ->
  ByteString ->
  Data ->
  Data ->
  Data ->
  ScriptContext
mkContextTx signProver withSibling outHash inState outState redeemer =
  let tokVal = value 2_000_000 [(threadCs, threadTok, 1)]
      outVal = value (if withSibling then 2_000_000 else 2_000_000 - preprodTesting.maxDisputeMoveFeeLovelace) [(threadCs, threadTok, 1)]
      ownIn =
        TxInInfo
          ownRef
          (TxOut (scriptAddr ownScriptH) tokVal (OutputDatum (Datum (toBuiltin (stepDatumD proverVkh (Just inState))))) Nothing)
      sibIn =
        TxInInfo
          siblingRef
          (TxOut (scriptAddr ownScriptH) tokVal (OutputDatum (Datum (toBuiltin (stepDatumD proverVkh Nothing)))) Nothing)
      contOut =
        TxOut (scriptAddr outHash) outVal (OutputDatum (Datum (toBuiltin (stepDatumD proverVkh (Just outState))))) Nothing
      tx =
        emptyTx
          { inputs = ownIn : [sibIn | withSibling]
          , outputs = [contOut]
          , fee = preprodTesting.maxDisputeMoveFeeLovelace
          , signatories = [PubKeyHash (toBuiltin proverVkh) | signProver]
          , redeemers = [(Spending ownRef, redeemer)]
          }
   in spendingContext tx ownRef

mkSpendCtx :: ByteString -> Data -> Data -> Data -> ScriptContext
mkSpendCtx = mkContextTx True False

mkSiblingCtx :: ByteString -> Data -> Data -> Data -> ScriptContext
mkSiblingCtx = mkContextTx True True

shapeOnlyAction :: Expect
shapeOnlyAction =
  ShapeOnly "D1: unread trailing field on single-constructor ContextAction/ItemAction changes no decision and reaches no output"

d2Defect :: Expect
d2Defect =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

mkCase :: [Data] -> String -> ScriptContext -> Expect -> Case
mkCase ps lbl sc ex = Case {name = lbl, params = ps, scriptContext = context, expect = ex}
  where
    context
      | ps == txInfoParams = sc {scriptContextTxInfo = sc.scriptContextTxInfo {txInfoReferenceInputs = [protocolRefWithSlots 1 2 slotCfgD]}}
      | otherwise = sc

elseCases :: [Data] -> [Case]
elseCases ps =
  let mintTx = emptyTx {mint = [(threadCs, threadTok, 1)], redeemers = [(Minting threadCs, I 0)]}
      wCred = ScriptCredential (ScriptHash (toBuiltin ownScriptH))
      wdrlTx = emptyTx {withdrawals = [(wCred, 0)], redeemers = [(Rewarding wCred, I 0)]}
   in [ mkCase ps "else: minting rejected" (mintingContext mintTx threadCs) Reject
      , mkCase ps "else: rewarding rejected" (rewardingContext wdrlTx wCred) Reject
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

d1D2Cases :: [Data] -> ByteString -> Data -> Data -> Data -> Data -> [Case]
d1D2Cases ps outHash inState outState auxD transD =
  [ mkCase ps "D1 trailing ContextAction field" (mkSpendCtx outHash inState outState (trailingContextRedeemerD 0 0 transD auxD)) shapeOnlyAction
  , mkCase ps "D2 sibling thread rejected" (mkSiblingCtx outHash inState outState (verifyContextRedeemerD 0 0 transD auxD)) d2Defect
  ]

mkBoundForAux :: Data -> Data -> ByteString -> Integer -> Data
mkBoundForAux auxD ctrlD txId srcKind =
  contextBoundD (Constr 0 []) ctrlD (blake2b256 (serialiseDataBS auxD)) txId srcKind

mkBoundD :: Data -> Data
mkBoundD auxD = mkBoundForAux auxD (cekWitnessCtrlD defaultNativeFactsSpec "") (h32 0x01) 0

hashOneStepEvidenceModel :: Data -> Data -> ByteString
hashOneStepEvidenceModel transD auxD =
  blake2b256 ("MidgardValidationOneStepEvidenceV1" <> serialiseDataBS (List [transD, auxD]))

preparedResD :: Data -> ByteString -> ByteString -> ByteString -> Data
preparedResD preStateD opHash chalHash evHash =
  Constr 0 [I 1, Constr 0 [I 1, preStateD, B opHash, B chalHash], B evHash]

winningResD :: Data
winningResD = Constr 0 [I 1]

-- Sample RedeemerItemProofControlV1 specs -------------------------------------

sampleItemComm :: ByteString
sampleItemComm = h32 0x66

itemDescStage0 :: RedeemerItemSpec
itemDescStage0 = mkInitItemSpec 0 0 1 20 sampleItemComm 0 0

itemDescTerminal :: RedeemerItemSpec
itemDescTerminal =
  itemDescStage0
    { riStage = 3
    , riPurpTag = 0
    , riPtrIdx = 0
    , riDataOff = 4
    , riDataLen = 2
    , riExMem = 500_000
    , riExSteps = 2_000_000
    }

itemDataStage2 :: RedeemerItemSpec
itemDataStage2 =
  itemDescStage0
    { riMode = 1
    , riStage = 2
    , riPurpTag = 0
    , riPtrIdx = 0
    , riDataOff = 4
    , riDataLen = 2
    , riExMem = 500_000
    , riExSteps = 2_000_000
    , riTrav = Just (travTerminalD 4 2 (dataSummaryIntD 7), encodeTravTerminalModel 4 2 (dataSummaryIntD 7))
    }

itemDataTerminal :: RedeemerItemSpec
itemDataTerminal =
  let sumD = dataSummaryIntD 7
   in itemDataStage2
        { riStage = 3
        , riTrav = Just (travTerminalD 4 2 sumD, encodeTravTerminalModel 4 2 sumD)
        }

itemDataSummaryM :: SummaryM
itemDataSummaryM = intSummaryM 7

-- =============================================================================
-- P122: 9 CEK context redeemer-item validators
-- =============================================================================

-- 1. cek_context_item_bind.main -----------------------------------------------

itemBindCases :: [Case]
itemBindCases =
  let ps = std2Params
      c = mkCase ps
      ctrl0 = itemDescStage0
      ctrl0D = itemCtrlD ctrl0
      ctrl0Hash = hashItemControlModel ctrl0
      leaf0 = redeemerItemLeafModel 0 20 sampleItemComm
      wit0D = Constr 0 [I 42]
      wit0Hash = blake2b256 (serialiseDataBS wit0D)
      aux0D = Constr 18 [optionD Nothing, ctrl0D, wit0D]
      claimed0 = itemCtrlD itemDescTerminal
      ctx0 =
        defaultCekContextSpec
          { ccStage = 0
          , ccPurpKind = 0
          , ccPurpIdx = 0
          , ccRedeemerLeaf = leaf0
          , ccRedCtxCtrlHash = ctrl0Hash
          }
      nf = defaultNativeFactsSpec {nfRedCount = 1}
      staged0 = contextStagedD (mkBoundD aux0D) ctx0 nf 0
      out0 = itemStepPendingD staged0 ctrl0D wit0Hash claimed0
      red0 = verifyItemRedeemerD 0 0 dummyTransD aux0D claimed0
      -- Stage 9
      ctrl9 = itemDataStage2
      ctrl9D = itemCtrlD ctrl9
      ctrl9Hash = hashItemControlModel ctrl9
      curRc = (initialRedeemerCtrlSpec 1) {rcActiveScanHash = ctrl9Hash, rcActiveRedLeaf = leaf0, rcActivePurpose = bytesSummaryM (h28 0x51)}
      curRcHash = hashCekRedeemerCtrlModel curRc
      aux9D = Constr 18 [optionD (Just (cekRedeemerCtrlD curRc)), ctrl9D, wit0D]
      ctx9 = defaultCekContextSpec {ccStage = 9, ccRedCtxCtrlHash = curRcHash}
      staged9 = contextStagedD (mkBoundD aux9D) ctx9 nf 0
      out9 = itemStepPendingD staged9 ctrl9D wit0Hash claimed0
      red9 = verifyItemRedeemerD 0 0 dummyTransD aux9D claimed0
      -- Negative variants
      auxBadMode = Constr 18 [optionD Nothing, itemCtrlD (ctrl0 {riMode = 1}), wit0D]
      stagedBadMode = contextStagedD (mkBoundD auxBadMode) (ctx0 {ccRedCtxCtrlHash = hashItemControlModel (ctrl0 {riMode = 1})}) nf 0
      auxBadCnt = Constr 18 [optionD Nothing, itemCtrlD (ctrl0 {riItemCnt = 2}), wit0D]
      stagedBadCnt = contextStagedD (mkBoundD auxBadCnt) (ctx0 {ccRedCtxCtrlHash = hashItemControlModel (ctrl0 {riItemCnt = 2})}) nf 0
      auxBadTag = Constr 18 [optionD Nothing, itemCtrlD (ctrl0 {riExpTag = 1}), wit0D]
      stagedBadTag = contextStagedD (mkBoundD auxBadTag) (ctx0 {ccRedCtxCtrlHash = hashItemControlModel (ctrl0 {riExpTag = 1})}) nf 0
      auxBadPtr = Constr 18 [optionD Nothing, itemCtrlD (ctrl0 {riExpPtr = 1}), wit0D]
      stagedBadPtr = contextStagedD (mkBoundD auxBadPtr) (ctx0 {ccRedCtxCtrlHash = hashItemControlModel (ctrl0 {riExpPtr = 1})}) nf 0
      stagedBadLeaf = contextStagedD (mkBoundD aux0D) (ctx0 {ccRedeemerLeaf = h32 0xee}) nf 0
      stagedBadStage = contextStagedD (mkBoundD aux0D) (ctx0 {ccStage = 5}) nf 0
      staged0Some = contextStagedD (mkBoundD aux9D) (ctx0 {ccRedCtxCtrlHash = ctrl9Hash}) nf 0
      staged9None = contextStagedD (mkBoundD aux0D) (ctx9 {ccRedCtxCtrlHash = ctrl0Hash}) nf 0
      staged9BadCur = contextStagedD (mkBoundD aux9D) (ctx9 {ccRedCtxCtrlHash = h32 0xee}) nf 0
      stagedBadCtrlHash = contextStagedD (mkBoundD aux0D) (ctx0 {ccRedCtxCtrlHash = h32 0xee}) nf 0
   in [ c "accept stage 0 descriptor bind" (mkSpendCtx nextScriptH staged0 out0 red0) Accept
      , c "accept stage 9 redeemer-context bind" (mkSpendCtx nextScriptH staged9 out9 red9) Accept
      , c "reject wrong stage 5" (mkSpendCtx nextScriptH stagedBadStage (itemStepPendingD stagedBadStage ctrl0D wit0Hash claimed0) red0) Reject
      , c "reject stage 0 wrong mode" (mkSpendCtx nextScriptH stagedBadMode (itemStepPendingD stagedBadMode (itemCtrlD (ctrl0 {riMode = 1})) wit0Hash claimed0) (verifyItemRedeemerD 0 0 dummyTransD auxBadMode claimed0)) Reject
      , c "reject stage 0 wrong item_count" (mkSpendCtx nextScriptH stagedBadCnt (itemStepPendingD stagedBadCnt (itemCtrlD (ctrl0 {riItemCnt = 2})) wit0Hash claimed0) (verifyItemRedeemerD 0 0 dummyTransD auxBadCnt claimed0)) Reject
      , c "reject stage 0 wrong expected_purpose_tag" (mkSpendCtx nextScriptH stagedBadTag (itemStepPendingD stagedBadTag (itemCtrlD (ctrl0 {riExpTag = 1})) wit0Hash claimed0) (verifyItemRedeemerD 0 0 dummyTransD auxBadTag claimed0)) Reject
      , c "reject stage 0 wrong expected_pointer_index" (mkSpendCtx nextScriptH stagedBadPtr (itemStepPendingD stagedBadPtr (itemCtrlD (ctrl0 {riExpPtr = 1})) wit0Hash claimed0) (verifyItemRedeemerD 0 0 dummyTransD auxBadPtr claimed0)) Reject
      , c "reject stage 0 wrong redeemer_leaf" (mkSpendCtx nextScriptH stagedBadLeaf (itemStepPendingD stagedBadLeaf ctrl0D wit0Hash claimed0) red0) Reject
      , c "reject stage 0 with Some redeemers" (mkSpendCtx nextScriptH staged0Some (itemStepPendingD staged0Some ctrl9D wit0Hash claimed0) red9) Reject
      , c "reject stage 9 with None redeemers" (mkSpendCtx nextScriptH staged9None (itemStepPendingD staged9None ctrl0D wit0Hash claimed0) red0) Reject
      , c "reject stage 9 bad current hash" (mkSpendCtx nextScriptH staged9BadCur (itemStepPendingD staged9BadCur ctrl9D wit0Hash claimed0) red9) Reject
      , c "reject bad control hash" (mkSpendCtx nextScriptH stagedBadCtrlHash (itemStepPendingD stagedBadCtrlHash ctrl0D wit0Hash claimed0) red0) Reject
      , c "reject bad aux binding" (mkSpendCtx nextScriptH staged0 out0 (verifyItemRedeemerD 0 0 dummyTransD (Constr 18 [optionD Nothing, ctrl0D, Constr 0 [I 99]]) claimed0)) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH staged0 out0 red0) Reject
      , c "reject wrong item_witness_hash" (mkSpendCtx nextScriptH staged0 (itemStepPendingD staged0 ctrl0D (h32 0xee) claimed0) red0) Reject
      , c "D1 trailing ItemAction field" (mkSpendCtx nextScriptH staged0 out0 (trailingItemRedeemerD 0 0 dummyTransD aux0D claimed0)) shapeOnlyAction
      , c "D2 sibling thread rejected" (mkSiblingCtx nextScriptH staged0 out0 red0) d2Defect
      ]

-- 2. cek_context_item_data_continue.main --------------------------------------

itemDataContinueCases :: [Case]
itemDataContinueCases =
  let ps = std2Params
      c = mkCase ps
      curRc =
        (initialRedeemerCtrlSpec 1)
          { rcActiveScanHash = h32 0x71
          , rcActiveRedLeaf = h32 0x72
          , rcActivePurpose = bytesSummaryM (h28 0x51)
          }
      nextH = h32 0x73
      nextRc = curRc {rcActiveScanHash = nextH}
      auxD = Constr 18 [optionD (Just (cekRedeemerCtrlD curRc)), I 0, I 0]
      ctx0 = defaultCekContextSpec {ccStage = 9, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel curRc}
      nf = defaultNativeFactsSpec {nfRedCount = 1}
      stagedD = contextStagedD (mkBoundD auxD) ctx0 nf 0
      verD = itemVerifiedD stagedD (itemCtrlD itemDataStage2)
      inState = itemHashResultD verD nextH
      outState = contextVerifiedContinueD stagedD (ctx0 {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc})
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
      verTerm = itemVerifiedD stagedD (itemCtrlD itemDataTerminal)
      stagedBadStage = contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 0}) nf 0
      verBadStage = itemVerifiedD stagedBadStage (itemCtrlD itemDataStage2)
      auxBadTag = Constr 19 [optionD (Just (cekRedeemerCtrlD curRc)), I 0, I 0]
      stagedBadAux = contextStagedD (mkBoundD auxBadTag) ctx0 nf 0
      verBadAux = itemVerifiedD stagedBadAux (itemCtrlD itemDataStage2)
   in [ c "accept stage 9 non-terminal continue" (mkSpendCtx nextScriptH inState outState red) Accept
      , c "reject terminal item stage 3" (mkSpendCtx nextScriptH (itemHashResultD verTerm nextH) outState red) Reject
      , c "reject wrong context stage 0" (mkSpendCtx nextScriptH (itemHashResultD verBadStage nextH) (contextVerifiedContinueD stagedBadStage (ctx0 {ccStage = 0, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc})) red) Reject
      , c "reject wrong aux tag 19" (mkSpendCtx nextScriptH (itemHashResultD verBadAux nextH) (contextVerifiedContinueD stagedBadAux (ctx0 {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc})) (verifyContextRedeemerD 0 0 dummyTransD auxBadTag)) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH inState outState (verifyContextRedeemerD 0 0 dummyTransD (Constr 18 [optionD Nothing, I 0, I 0]))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inState outState red) Reject
      , c "reject wrong output state" (mkSpendCtx nextScriptH inState (contextVerifiedContinueD stagedD (ctx0 {ccRedCtxCtrlHash = h32 0xee})) red) Reject
      ]
        <> d1D2Cases ps nextScriptH inState outState auxD dummyTransD

-- 3. cek_context_item_data_finish_descriptor.main -----------------------------

itemDataFinishDescCases :: [Case]
itemDataFinishDescCases =
  let ps = std2Params
      c = mkCase ps
      curRc =
        (initialRedeemerCtrlSpec 1)
          { rcCursor = 0
          , rcActiveScanHash = h32 0x71
          , rcActiveRedLeaf = h32 0x72
          , rcActivePurpose = bytesSummaryM (h28 0x51)
          , rcCurrentRedeemer = bytesSummaryM (h28 0x52)
          }
      nextRc =
        curRc
          { rcCursor = 1
          , rcActiveScanHash = ""
          , rcActiveRedLeaf = ""
          , rcActivePurpose = emptyDataSummaryM
          }
      auxD = Constr 18 [optionD (Just (cekRedeemerCtrlD curRc)), I 0, I 0]
      ctx0 = defaultCekContextSpec {ccStage = 9, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel curRc}
      nfMid = defaultNativeFactsSpec {nfRedCount = 2}
      stagedMid = contextStagedD (mkBoundD auxD) ctx0 nfMid 0
      inMid = itemVerifiedD stagedMid (itemCtrlD itemDescTerminal)
      outMid = contextVerifiedContinueD stagedMid (ctx0 {ccStage = 9, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc})
      nfDone = defaultNativeFactsSpec {nfRedCount = 1}
      stagedDone = contextStagedD (mkBoundD auxD) ctx0 nfDone 0
      inDone = itemVerifiedD stagedDone (itemCtrlD itemDescTerminal)
      outDone = contextVerifiedContinueD stagedDone (ctx0 {ccStage = 10, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc})
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
   in [ c "accept mid-scan descriptor finish (stage 9)" (mkSpendCtx nextScriptH inMid outMid red) Accept
      , c "accept final descriptor finish (stage 10)" (mkSpendCtx nextScriptH inDone outDone red) Accept
      , c "reject non-terminal item" (mkSpendCtx nextScriptH (itemVerifiedD stagedDone (itemCtrlD itemDescStage0)) outDone red) Reject
      , c "reject mode_data item" (mkSpendCtx nextScriptH (itemVerifiedD stagedDone (itemCtrlD itemDataTerminal)) outDone red) Reject
      , c "reject wrong context stage" (mkSpendCtx nextScriptH (itemVerifiedD (contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 0}) nfDone 0) (itemCtrlD itemDescTerminal)) outDone red) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inDone outDone red) Reject
      , c "reject wrong output state" (mkSpendCtx nextScriptH inDone (contextVerifiedContinueD stagedDone (ctx0 {ccStage = 9, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextRc})) red) Reject
      ]
        <> d1D2Cases ps nextScriptH inDone outDone auxD dummyTransD

-- 4. cek_context_item_data_finish_value.main ----------------------------------

itemDataFinishValCases :: [Case]
itemDataFinishValCases =
  let ps = std2Params
      c = mkCase ps
      leafMatch = h32 0x30
      leafOther = h32 0x31
      purpS = bytesSummaryM (h28 0x51)
      sumD = dataSummaryIntD 7
      sumM = itemDataSummaryM
      prevRed = bytesSummaryM (h28 0x52)
      curMatch =
        (initialRedeemerCtrlSpec 1)
          { rcCursor = 0
          , rcActiveScanHash = h32 0x71
          , rcActiveRedLeaf = leafMatch
          , rcActivePurpose = purpS
          }
      nextMatch =
        curMatch
          { rcCursor = 1
          , rcMapItems = prependPairSummaryM purpS sumM emptyDataPairSummaryM
          , rcActiveScanHash = ""
          , rcActiveRedLeaf = ""
          , rcActivePurpose = emptyDataSummaryM
          , rcCurrentRedeemer = sumM
          }
      auxMatch = Constr 18 [optionD (Just (cekRedeemerCtrlD curMatch)), I 0, I 0]
      ctx0 = defaultCekContextSpec {ccStage = 9, ccRedeemerLeaf = leafMatch, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel curMatch}
      nf = defaultNativeFactsSpec {nfRedCount = 1}
      stagedMatch = contextStagedD (mkBoundD auxMatch) ctx0 nf 0
      inMatch = itemValueResultD (itemVerifiedD stagedMatch (itemCtrlD itemDataTerminal)) sumD
      outMatch = contextVerifiedContinueD stagedMatch (ctx0 {ccStage = 10, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextMatch})
      redMatch = verifyContextRedeemerD 0 0 dummyTransD auxMatch
      -- Non-matching redeemer leaf
      curOther = curMatch {rcActiveRedLeaf = leafOther, rcCurrentRedeemer = prevRed}
      nextOther =
        curOther
          { rcCursor = 1
          , rcMapItems = prependPairSummaryM purpS sumM emptyDataPairSummaryM
          , rcActiveScanHash = ""
          , rcActiveRedLeaf = ""
          , rcActivePurpose = emptyDataSummaryM
          , rcCurrentRedeemer = prevRed
          }
      auxOther = Constr 18 [optionD (Just (cekRedeemerCtrlD curOther)), I 0, I 0]
      ctxOther = ctx0 {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel curOther}
      stagedOther = contextStagedD (mkBoundD auxOther) ctxOther nf 0
      inOther = itemValueResultD (itemVerifiedD stagedOther (itemCtrlD itemDataTerminal)) sumD
      outOther = contextVerifiedContinueD stagedOther (ctxOther {ccStage = 10, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel nextOther})
      redOther = verifyContextRedeemerD 0 0 dummyTransD auxOther
      wrongNextOther = nextOther {rcCurrentRedeemer = sumM}
      wrongOutOther = contextVerifiedContinueD stagedOther (ctxOther {ccStage = 10, ccRedCtxCtrlHash = hashCekRedeemerCtrlModel wrongNextOther})
   in [ c "accept value finish (matching redeemer leaf)" (mkSpendCtx nextScriptH inMatch outMatch redMatch) Accept
      , c "accept value finish (non-matching redeemer leaf)" (mkSpendCtx nextScriptH inOther outOther redOther) Accept
      , c "reject non-matching leaf overwriting current_redeemer" (mkSpendCtx nextScriptH inOther wrongOutOther redOther) Reject
      , c "reject mode_descriptor item" (mkSpendCtx nextScriptH (itemValueResultD (itemVerifiedD stagedMatch (itemCtrlD itemDescTerminal)) sumD) outMatch redMatch) Reject
      , c "reject non-terminal item" (mkSpendCtx nextScriptH (itemValueResultD (itemVerifiedD stagedMatch (itemCtrlD itemDataStage2)) sumD) outMatch redMatch) Reject
      , c "reject wrong context stage" (mkSpendCtx nextScriptH (itemValueResultD (itemVerifiedD (contextStagedD (mkBoundD auxMatch) (ctx0 {ccStage = 0}) nf 0) (itemCtrlD itemDataTerminal)) sumD) outMatch redMatch) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inMatch outMatch redMatch) Reject
      ]
        <> d1D2Cases ps nextScriptH inMatch outMatch auxMatch dummyTransD

-- 5. cek_context_item_finalize.main -------------------------------------------

itemFinalizeCases :: [Case]
itemFinalizeCases =
  let ps = std2Params
      c = mkCase ps
      auxD = Constr 0 []
      stagedD = contextStagedD (mkBoundD auxD) defaultCekContextSpec defaultNativeFactsSpec 0
      inState = itemVerifiedD stagedD (itemCtrlD itemDataTerminal)
      sumD = dataSummaryIntD 7
      outState = itemValueResultD inState sumD
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
      inNoTrav = itemVerifiedD stagedD (itemCtrlD (itemDataTerminal {riTrav = Nothing}))
   in [ c "accept terminal data item finalize" (mkSpendCtx nextScriptH inState outState red) Accept
      , c "reject non-terminal item" (mkSpendCtx nextScriptH (itemVerifiedD stagedD (itemCtrlD itemDataStage2)) outState red) Reject
      , c "reject mode_descriptor item" (mkSpendCtx nextScriptH (itemVerifiedD stagedD (itemCtrlD itemDescTerminal)) outState red) Reject
      , c "reject ill-formed missing traversal" (mkSpendCtx nextScriptH inNoTrav (itemValueResultD inNoTrav sumD) red) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inState outState red) Reject
      , c "reject wrong summary" (mkSpendCtx nextScriptH inState (itemValueResultD inState (dataSummaryIntD 8)) red) Reject
      ]
        <> d1D2Cases ps nextScriptH inState outState auxD dummyTransD

-- 6. cek_context_item_hash.main -----------------------------------------------

itemHashCases :: [Case]
itemHashCases =
  let ps = std2Params
      c = mkCase ps
      auxD = Constr 0 []
      stagedD = contextStagedD (mkBoundD auxD) defaultCekContextSpec defaultNativeFactsSpec 0
      in0 = itemVerifiedD stagedD (itemCtrlD itemDescStage0)
      out0 = itemHashResultD in0 (hashItemControlModel itemDescStage0)
      in2 = itemVerifiedD stagedD (itemCtrlD itemDataStage2)
      out2 = itemHashResultD in2 (hashItemControlModel itemDataStage2)
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
      inTerm = itemVerifiedD stagedD (itemCtrlD itemDescTerminal)
      inBadCtrl = itemVerifiedD stagedD (itemCtrlD (itemDescStage0 {riVer = 2}))
   in [ c "accept stage 0 descriptor hash" (mkSpendCtx nextScriptH in0 out0 red) Accept
      , c "accept stage 2 data hash" (mkSpendCtx nextScriptH in2 out2 red) Accept
      , c "reject terminal stage 3" (mkSpendCtx nextScriptH inTerm (itemHashResultD inTerm (hashItemControlModel itemDescTerminal)) red) Reject
      , c "reject ill-formed control version 2" (mkSpendCtx nextScriptH inBadCtrl (itemHashResultD inBadCtrl (h32 0xee)) red) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH in0 out0 red) Reject
      , c "reject wrong next_hash" (mkSpendCtx nextScriptH in0 (itemHashResultD in0 (h32 0xee)) red) Reject
      ]
        <> d1D2Cases ps nextScriptH in0 out0 auxD dummyTransD

-- 7. cek_context_item_return.main ---------------------------------------------

itemReturnCases :: [Case]
itemReturnCases =
  let ps = returnParams
      c = mkCase ps
      auxD = Constr 0 []
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
      mkRoute label ctxStage spec routeIdx =
        let stagedD = contextStagedD (mkBoundD auxD) (defaultCekContextSpec {ccStage = ctxStage}) defaultNativeFactsSpec 0
            verD = itemVerifiedD stagedD (itemCtrlD spec)
         in c label (mkSpendCtx (returnHashes !! routeIdx) verD verD red) Accept
      staged0 = contextStagedD (mkBoundD auxD) (defaultCekContextSpec {ccStage = 0}) defaultNativeFactsSpec 0
      ver0 = itemVerifiedD staged0 (itemCtrlD itemDescStage0)
      stagedBad = contextStagedD (mkBoundD auxD) (defaultCekContextSpec {ccStage = 5}) defaultNativeFactsSpec 0
      verBad = itemVerifiedD stagedBad (itemCtrlD itemDescStage0)
   in [ mkRoute "accept route 0 (stage 0 non-terminal)" 0 itemDescStage0 0
      , mkRoute "accept route 1 (stage 0 terminal)" 0 itemDescTerminal 1
      , mkRoute "accept route 2 (stage 9 non-terminal)" 9 itemDataStage2 2
      , mkRoute "accept route 3 (stage 9 terminal descriptor)" 9 itemDescTerminal 3
      , mkRoute "accept route 4 (stage 9 terminal data)" 9 itemDataTerminal 4
      , c "reject wrong context stage 5" (mkSpendCtx (returnHashes !! 0) verBad verBad red) Reject
      , c "reject wrong destination hash" (mkSpendCtx (returnHashes !! 1) ver0 ver0 red) Reject
      , c "reject unbound aux" (mkSpendCtx (returnHashes !! 0) ver0 ver0 (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject modified state" (mkSpendCtx (returnHashes !! 0) ver0 (itemVerifiedD staged0 (itemCtrlD itemDescTerminal)) red) Reject
      ]
        <> d1D2Cases ps (returnHashes !! 0) ver0 ver0 auxD dummyTransD

-- 8. cek_context_item_selection_continue.main ---------------------------------

itemSelectionContinueCases :: [Case]
itemSelectionContinueCases =
  let ps = std2Params
      c = mkCase ps
      auxD = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 0, ccRedCtxCtrlHash = h32 0x70}
      nextH = h32 0x71
      stagedD = contextStagedD (mkBoundD auxD) ctx0 defaultNativeFactsSpec 0
      verD = itemVerifiedD stagedD (itemCtrlD itemDescStage0)
      inState = itemHashResultD verD nextH
      outState = contextVerifiedContinueD stagedD (ctx0 {ccRedCtxCtrlHash = nextH})
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
   in [ c "accept stage 0 non-terminal selection continue" (mkSpendCtx nextScriptH inState outState red) Accept
      , c "reject terminal item stage 3" (mkSpendCtx nextScriptH (itemHashResultD (itemVerifiedD stagedD (itemCtrlD itemDescTerminal)) nextH) outState red) Reject
      , c "reject wrong context stage 9" (mkSpendCtx nextScriptH (itemHashResultD (itemVerifiedD (contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 9}) defaultNativeFactsSpec 0) (itemCtrlD itemDescStage0)) nextH) outState red) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH inState outState (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inState outState red) Reject
      , c "reject wrong updated hash" (mkSpendCtx nextScriptH inState (contextVerifiedContinueD stagedD (ctx0 {ccRedCtxCtrlHash = h32 0xee})) red) Reject
      ]
        <> d1D2Cases ps nextScriptH inState outState auxD dummyTransD

-- 9. cek_context_item_selection_finish.main -----------------------------------

itemSelectionFinishCases :: [Case]
itemSelectionFinishCases =
  let ps = std2Params
      c = mkCase ps
      auxD = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 0, ccRedCtxCtrlHash = h32 0x70}
      nf = defaultNativeFactsSpec {nfPurpCount = 3}
      stagedD = contextStagedD (mkBoundD auxD) ctx0 nf 0
      inState = itemVerifiedD stagedD (itemCtrlD itemDescTerminal)
      initRedHash = hashCekRedeemerCtrlModel (initialRedeemerCtrlSpec 3)
      outCtx =
        ctx0
          { ccStage = 1
          , ccRedCtxCtrlHash = initRedHash
          , ccExecMemLimit = itemDescTerminal.riExMem
          , ccExecCpuLimit = itemDescTerminal.riExSteps
          }
      outState = contextVerifiedContinueD stagedD outCtx
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
   in [ c "accept stage 0 terminal selection finish" (mkSpendCtx nextScriptH inState outState red) Accept
      , c "reject non-terminal item" (mkSpendCtx nextScriptH (itemVerifiedD stagedD (itemCtrlD itemDescStage0)) outState red) Reject
      , c "reject wrong context stage 9" (mkSpendCtx nextScriptH (itemVerifiedD (contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 9}) nf 0) (itemCtrlD itemDescTerminal)) outState red) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH inState outState (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong purpose_count hash" (mkSpendCtx nextScriptH inState (contextVerifiedContinueD stagedD (outCtx {ccRedCtxCtrlHash = hashCekRedeemerCtrlModel (initialRedeemerCtrlSpec 2)})) red) Reject
      , c "reject wrong execution_memory_limit" (mkSpendCtx nextScriptH inState (contextVerifiedContinueD stagedD (outCtx {ccExecMemLimit = 999})) red) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inState outState red) Reject
      ]
        <> d1D2Cases ps nextScriptH inState outState auxD dummyTransD

-- =============================================================================
-- P156: 8 stage & fold validators
-- =============================================================================

-- 10. cek_context_reference.main (stage 1) ------------------------------------

referenceCases :: [Case]
referenceCases =
  let ps = std2Params
      c = mkCase ps
      auxFin = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 1}
      nf0 = defaultNativeFactsSpec {nfResInCount = 0, nfSpendInCount = 0}
      stagedFin = contextStagedD (mkBoundD auxFin) ctx0 nf0 0
      outFin = contextVerifiedContinueD stagedFin (ctx0 {ccStage = 2})
      redFin = verifyContextRedeemerD 0 0 dummyTransD auxFin
      txHash = h32 0x41
      inpCbor = txInputCbor txHash 0
      outSum = bytesSummaryM (h28 0x42)
      descCbor = sampleDescriptorCbor 0 outSum outSum (smallConstrSummaryM 0 [intSummaryM 42])
      leaf = resolvedItemLeafModel 1 0 inpCbor descCbor
      nf1 = defaultNativeFactsSpec {nfResInCount = 1, nfSpendInCount = 0, nfResItemPeaks = buildPeaks [leaf]}
      auxStep = Constr 13 [I 1, I 0, B inpCbor, B descCbor, List []]
      stagedStep = contextStagedD (mkBoundD auxStep) ctx0 nf1 0
      inItemS = smallConstrSummaryM 0 [txOutRefSummaryM txHash 0, outSum]
      outStep = contextVerifiedContinueD stagedStep (ctx0 {ccRefItems = prependListSummaryM inItemS emptyDataListSummaryM})
      redStep = verifyContextRedeemerD 0 0 dummyTransD auxStep
      auxBad = Constr 13 [I 1, I 0, B inpCbor, B descCbor, List [B (h32 0xff)]]
      stagedBad = contextStagedD (mkBoundD auxBad) ctx0 nf1 0
   in [ c "accept reference finish (0 refs -> stage 2)" (mkSpendCtx nextScriptH stagedFin outFin redFin) Accept
      , c "accept reference step (1 ref)" (mkSpendCtx nextScriptH stagedStep outStep redStep) Accept
      , c "reject wrong stage 2" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxFin) (ctx0 {ccStage = 2}) nf0 0) outFin redFin) Reject
      , c "reject bad merkle proof" (mkSpendCtx nextScriptH stagedBad (contextVerifiedContinueD stagedBad (ctx0 {ccRefItems = prependListSummaryM inItemS emptyDataListSummaryM})) (verifyContextRedeemerD 0 0 dummyTransD auxBad)) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH stagedFin outFin (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedFin outFin redFin) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedStep outStep auxStep dummyTransD

-- 11. cek_context_spend.main (stage 2) ----------------------------------------

spendCases :: [Case]
spendCases =
  let ps = std2Params
      c = mkCase ps
      auxFin = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 2}
      nf0 = defaultNativeFactsSpec {nfResInCount = 0, nfSpendInCount = 0}
      stagedFin = contextStagedD (mkBoundD auxFin) ctx0 nf0 0
      outFin = contextVerifiedContinueD stagedFin (ctx0 {ccStage = 3})
      redFin = verifyContextRedeemerD 0 0 dummyTransD auxFin
      txHash = h32 0x43
      inpCbor = txInputCbor txHash 0
      outSum = bytesSummaryM (h28 0x44)
      descCbor = sampleDescriptorCbor 0 outSum outSum (smallConstrSummaryM 0 [intSummaryM 42])
      leaf = resolvedItemLeafModel 0 0 inpCbor descCbor
      nf1 = defaultNativeFactsSpec {nfResInCount = 1, nfSpendInCount = 1, nfResItemPeaks = buildPeaks [leaf]}
      auxStep = Constr 13 [I 0, I 0, B inpCbor, B descCbor, List []]
      stagedStep = contextStagedD (mkBoundD auxStep) ctx0 nf1 0
      inItemS = smallConstrSummaryM 0 [txOutRefSummaryM txHash 0, outSum]
      outStep = contextVerifiedContinueD stagedStep (ctx0 {ccSpendItems = prependListSummaryM inItemS emptyDataListSummaryM})
      redStep = verifyContextRedeemerD 0 0 dummyTransD auxStep
   in [ c "accept spend finish (0 spends -> stage 3)" (mkSpendCtx nextScriptH stagedFin outFin redFin) Accept
      , c "accept spend step (1 spend)" (mkSpendCtx nextScriptH stagedStep outStep redStep) Accept
      , c "reject wrong stage 1" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxFin) (ctx0 {ccStage = 1}) nf0 0) outFin redFin) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH stagedFin outFin (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedStep outStep redStep) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedStep outStep auxStep dummyTransD

-- 12. cek_context_output.main (stage 3) ---------------------------------------

outputCases :: [Case]
outputCases =
  let ps = std2Params
      c = mkCase ps
      auxFin = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 3}
      nf0 = defaultNativeFactsSpec {nfOutCount = 0}
      stagedFin = contextStagedD (mkBoundD auxFin) ctx0 nf0 0
      outFin = contextVerifiedContinueD stagedFin (ctx0 {ccStage = 4})
      redFin = verifyContextRedeemerD 0 0 dummyTransD auxFin
      outSum = bytesSummaryM (h28 0x45)
      descCbor = sampleDescriptorCbor 0 outSum outSum (smallConstrSummaryM 0 [intSummaryM 42])
      leaf = outputDescriptorLeafModel 0 descCbor
      nf1 = defaultNativeFactsSpec {nfOutCount = 1, nfOutDescPeaks = buildPeaks [leaf]}
      auxStep = Constr 14 [I 0, B descCbor, List []]
      stagedStep = contextStagedD (mkBoundD auxStep) ctx0 nf1 0
      outStep = contextVerifiedContinueD stagedStep (ctx0 {ccOutputItems = prependListSummaryM outSum emptyDataListSummaryM})
      redStep = verifyContextRedeemerD 0 0 dummyTransD auxStep
   in [ c "accept output finish (0 outputs -> stage 4)" (mkSpendCtx nextScriptH stagedFin outFin redFin) Accept
      , c "accept output step (1 output)" (mkSpendCtx nextScriptH stagedStep outStep redStep) Accept
      , c "reject wrong stage 4" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxFin) (ctx0 {ccStage = 4}) nf0 0) outFin redFin) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH stagedFin outFin (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedStep outStep redStep) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedStep outStep auxStep dummyTransD

-- 13. cek_context_signer.main (stage 4) ---------------------------------------

signerCases :: [Case]
signerCases =
  let ps = std2Params
      c = mkCase ps
      auxFin = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 4}
      nf0 = defaultNativeFactsSpec {nfSignerCount = 0}
      stagedFin = contextStagedD (mkBoundD auxFin) ctx0 nf0 0
      outFin = contextVerifiedContinueD stagedFin (ctx0 {ccStage = 5})
      redFin = verifyContextRedeemerD 0 0 dummyTransD auxFin
      sigH = h28 0x46
      leaf = signerLeafModel sigH
      peaks = buildPeaks [leaf]
      nf1 = defaultNativeFactsSpec {nfSignerCount = 1, nfSignerComm = frontierCommitment 1 peaks}
      auxStep = Constr 15 [List (peakD <$> peaks), I 0, B sigH, List []]
      stagedStep = contextStagedD (mkBoundD auxStep) ctx0 nf1 0
      outStep = contextVerifiedContinueD stagedStep (ctx0 {ccSignerItems = prependListSummaryM (bytesSummaryM sigH) emptyDataListSummaryM})
      redStep = verifyContextRedeemerD 0 0 dummyTransD auxStep
   in [ c "accept signer finish (0 signers -> stage 5)" (mkSpendCtx nextScriptH stagedFin outFin redFin) Accept
      , c "accept signer step (1 signer)" (mkSpendCtx nextScriptH stagedStep outStep redStep) Accept
      , c "reject wrong stage 5" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxFin) (ctx0 {ccStage = 5}) nf0 0) outFin redFin) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH stagedFin outFin (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedStep outStep redStep) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedStep outStep auxStep dummyTransD

-- 14. cek_context_observer_fold.main (stage 5) --------------------------------

observerFoldCases :: [Case]
observerFoldCases =
  let ps = std2Params
      c = mkCase ps
      auxD = Constr 0 []
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
      ctx0 = defaultCekContextSpec {ccStage = 5}
      staged0 = contextStagedD (mkBoundD auxD) ctx0 defaultNativeFactsSpec 0
      inEmpty = Constr 0 [staged0, Constr 0 []]
      outEmpty = contextVerifiedContinueD staged0 (ctx0 {ccStage = 6, ccObsSummary = finalizeObserverItemsModel emptyDataPairSummaryM False})
      obsH = h28 0x47
      inItem = Constr 0 [staged0, Constr 2 [I 1, B obsH]]
      obsItems1 = prependObserverItemModel obsH False emptyDataPairSummaryM
      outItem = contextVerifiedContinueD staged0 (ctx0 {ccObsCount = 1, ccObsItems = obsItems1, ccPrevObs = obsH})
      ctxDone = ctx0 {ccObsCount = 1, ccObsItems = obsItems1, ccPrevObs = obsH}
      stagedDone = contextStagedD (mkBoundD auxD) ctxDone defaultNativeFactsSpec 0
      inFin = Constr 0 [stagedDone, Constr 1 []]
      outFin = contextVerifiedContinueD stagedDone (ctxDone {ccStage = 6, ccObsSummary = finalizeObserverItemsModel obsItems1 False})
      inNonDesc = Constr 0 [stagedDone, Constr 2 [I 2, B obsH]]
      inNonPrist = Constr 0 [stagedDone, Constr 0 []]
      inPremFin = Constr 0 [staged0, Constr 1 []]
   in [ c "accept EmptyObservers (-> stage 6)" (mkSpendCtx nextScriptH inEmpty outEmpty red) Accept
      , c "accept ObserverItem (prepends observer)" (mkSpendCtx nextScriptH inItem outItem red) Accept
      , c "accept FinishedObservers (-> stage 6)" (mkSpendCtx nextScriptH inFin outFin red) Accept
      , c "reject non-descending observer hash" (mkSpendCtx nextScriptH inNonDesc outItem red) Reject
      , c "reject EmptyObservers on non-pristine context" (mkSpendCtx nextScriptH inNonPrist outFin red) Reject
      , c "reject premature FinishedObservers" (mkSpendCtx nextScriptH inPremFin outEmpty red) Reject
      , c "reject wrong stage 4" (mkSpendCtx nextScriptH (Constr 0 [contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 4}) defaultNativeFactsSpec 0, Constr 0 []]) outEmpty red) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH inEmpty outEmpty (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH inEmpty outEmpty red) Reject
      ]
        <> d1D2Cases ps nextScriptH inItem outItem auxD dummyTransD

-- 15. cek_context_mint_init.main (stage 6) ------------------------------------

mintInitCases :: [Case]
mintInitCases =
  let ps = std2Params
      c = mkCase ps
      auxD = Constr 0 []
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
      ctx0 = defaultCekContextSpec {ccStage = 6}
      staged0 = contextStagedD (mkBoundD auxD) ctx0 (defaultNativeFactsSpec {nfMintCount = 0}) 0
      out0 = contextVerifiedContinueD staged0 (ctx0 {ccStage = 9, ccMintSummary = mapDataSummaryM emptyDataPairSummaryM})
      staged1 = contextStagedD (mkBoundD auxD) ctx0 (defaultNativeFactsSpec {nfMintCount = 2}) 0
      out1 = contextVerifiedContinueD staged1 (ctx0 {ccStage = 8})
      auxBad = Constr 1 []
      stagedBadAux = contextStagedD (mkBoundD auxBad) ctx0 (defaultNativeFactsSpec {nfMintCount = 0}) 0
   in [ c "accept mint_count == 0 (-> stage 9)" (mkSpendCtx nextScriptH staged0 out0 red) Accept
      , c "accept mint_count > 0 (-> stage 8)" (mkSpendCtx nextScriptH staged1 out1 red) Accept
      , c "reject wrong stage 5" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 5}) (defaultNativeFactsSpec {nfMintCount = 0}) 0) out0 red) Reject
      , c "reject non-unit aux" (mkSpendCtx nextScriptH stagedBadAux (contextVerifiedContinueD stagedBadAux (ctx0 {ccStage = 9, ccMintSummary = mapDataSummaryM emptyDataPairSummaryM})) (verifyContextRedeemerD 0 0 dummyTransD auxBad)) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH staged0 out0 red) Reject
      ]
        <> d1D2Cases ps nextScriptH staged1 out1 auxD dummyTransD

-- 16. cek_context_mint_item.main (stage 8) ------------------------------------

mintItemCases :: [Case]
mintItemCases =
  let ps = std2Params
      c = mkCase ps
      pol1 = h28 0x51
      pol2 = h28 0x52
      nm1 = "tokA"
      nm2 = "tokB"
      qty1 = 10
      qty2 = -5
      leaf0 = mintAssetLeafModel pol1 nm1 qty1
      nf1 = defaultNativeFactsSpec {nfMintCount = 1, nfMintPeaks = buildPeaks [leaf0]}
      aux1 = Constr 16 [B pol1, B nm1, I qty1, List []]
      ctx0 = defaultCekContextSpec {ccStage = 8}
      staged1 = contextStagedD (mkBoundD aux1) ctx0 nf1 0
      assets1 = prependMintAssetModel nm1 qty1 emptyDataPairSummaryM
      out1 =
        contextVerifiedContinueD
          staged1
          (ctx0 {ccMintCursor = 1, ccCurMintPolicy = pol1, ccCurMintAssets = assets1})
      red1 = verifyContextRedeemerD 0 0 dummyTransD aux1
      -- Finalize step (mintCur == mintCnt with unit aux -> stage 9)
      auxFin = Constr 0 []
      ctxReady = ctx0 {ccMintCursor = 1, ccCurMintPolicy = pol1, ccCurMintAssets = assets1}
      stagedFin = contextStagedD (mkBoundD auxFin) ctxReady nf1 0
      pols1 = prependPairSummaryM (bytesSummaryM pol1) (mapDataSummaryM assets1) emptyDataPairSummaryM
      outFin =
        contextVerifiedContinueD
          stagedFin
          ( ctxReady
              { ccStage = 9
              , ccMintCursor = 1
              , ccCurMintPolicy = ""
              , ccCurMintAssets = emptyDataPairSummaryM
              , ccMintPolicies = pols1
              , ccMintSummary = mapDataSummaryM pols1
              }
          )
      redFin = verifyContextRedeemerD 0 0 dummyTransD auxFin
      -- Multi-asset (2 items, policy switch on item 0 after item 1)
      leafA = mintAssetLeafModel pol1 nm1 qty1
      leafB = mintAssetLeafModel pol2 nm2 qty2
      leaves2 = [leafA, leafB]
      nf2 = defaultNativeFactsSpec {nfMintCount = 2, nfMintPeaks = buildPeaks leaves2}
      aux2a = Constr 16 [B pol2, B nm2, I qty2, List (B <$> merkleProofSiblings leaves2 1)]
      staged2a = contextStagedD (mkBoundD aux2a) ctx0 nf2 0
      assets2a = prependMintAssetModel nm2 qty2 emptyDataPairSummaryM
      out2a =
        contextVerifiedContinueD
          staged2a
          (ctx0 {ccMintCursor = 1, ccCurMintPolicy = pol2, ccCurMintAssets = assets2a})
      red2a = verifyContextRedeemerD 0 0 dummyTransD aux2a
      aux2b = Constr 16 [B pol1, B nm1, I qty1, List (B <$> merkleProofSiblings leaves2 0)]
      ctxMid = ctx0 {ccMintCursor = 1, ccCurMintPolicy = pol2, ccCurMintAssets = assets2a}
      staged2b = contextStagedD (mkBoundD aux2b) ctxMid nf2 0
      polsFlushed = prependPairSummaryM (bytesSummaryM pol2) (mapDataSummaryM assets2a) emptyDataPairSummaryM
      assets2b = prependMintAssetModel nm1 qty1 emptyDataPairSummaryM
      out2b =
        contextVerifiedContinueD
          staged2b
          ( ctxMid
              { ccMintCursor = 2
              , ccCurMintPolicy = pol1
              , ccCurMintAssets = assets2b
              , ccMintPolicies = polsFlushed
              }
          )
      red2b = verifyContextRedeemerD 0 0 dummyTransD aux2b
   in [ c "accept single mint asset step" (mkSpendCtx nextScriptH staged1 out1 red1) Accept
      , c "accept mint finalize (mintCur == mintCnt -> stage 9)" (mkSpendCtx nextScriptH stagedFin outFin redFin) Accept
      , c "accept multi-asset first step (stays stage 8)" (mkSpendCtx nextScriptH staged2a out2a red2a) Accept
      , c "accept multi-asset policy switch (flushes previous policy)" (mkSpendCtx nextScriptH staged2b out2b red2b) Accept
      , c "reject wrong stage 6" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD aux1) (ctx0 {ccStage = 6}) nf1 0) out1 red1) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH staged1 out1 (verifyContextRedeemerD 0 0 dummyTransD (Constr 16 [B pol1, B nm1, I 999, List []]))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH staged1 out1 red1) Reject
      ]
        <> d1D2Cases ps nextScriptH staged1 out1 aux1 dummyTransD

-- 17. cek_context_assemble.main (stage 11) ------------------------------------

assembleCases :: [Case]
assembleCases =
  let ps = std2Params
      c = mkCase ps
      obsS = mapDataSummaryM emptyDataPairSummaryM
      mintS = mapDataSummaryM emptyDataPairSummaryM
      redItems = emptyDataPairSummaryM
      redS = intSummaryM 7
      infoS = bytesSummaryM (h28 0x60)
      partsH = hashCekContextPartsModel redItems redS infoS
      txId = h32 0x01
      auxD = Constr 21 [Constr 0 [seqSummaryD redItems, summaryD redS, summaryD infoS]]
      ctx0 = defaultCekContextSpec {ccStage = 11, ccObsSummary = obsS, ccMintSummary = mintS, ccRedCtxCtrlHash = partsH}
      stagedD = contextStagedD (mkBoundForAux auxD (cekWitnessCtrlD defaultNativeFactsSpec "") txId 0) ctx0 defaultNativeFactsSpec 0
      tailFs = txInfoTailFieldsModel False obsS emptyDataListSummaryM mintS redItems txId
      asmHash = hashCekTxInfoAssemblyModel tailFs redS infoS
      outState = contextVerifiedContinueD stagedD (ctx0 {ccStage = 12, ccRedCtxCtrlHash = asmHash})
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
   in [ c "accept stage 11 assemble (-> stage 12)" (mkSpendCtx nextScriptH stagedD outState red) Accept
      , c "reject wrong stage 10" (mkSpendCtx nextScriptH (contextStagedD (mkBoundForAux auxD (cekWitnessCtrlD defaultNativeFactsSpec "") txId 0) (ctx0 {ccStage = 10}) defaultNativeFactsSpec 0) outState red) Reject
      , c "reject parts hash mismatch" (mkSpendCtx nextScriptH (contextStagedD (mkBoundForAux auxD (cekWitnessCtrlD defaultNativeFactsSpec "") txId 0) (ctx0 {ccRedCtxCtrlHash = h32 0xee}) defaultNativeFactsSpec 0) outState red) Reject
      , c "reject wrong aux tag 22" (mkSpendCtx nextScriptH (contextStagedD (mkBoundForAux (Constr 22 [Constr 0 [seqSummaryD redItems, summaryD redS, summaryD infoS]]) (cekWitnessCtrlD defaultNativeFactsSpec "") txId 0) ctx0 defaultNativeFactsSpec 0) outState (verifyContextRedeemerD 0 0 dummyTransD (Constr 22 [Constr 0 [seqSummaryD redItems, summaryD redS, summaryD infoS]]))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedD outState red) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedD outState auxD dummyTransD

-- =============================================================================
-- P157: 6 control, observer-auth, seed, settle, entry, and tx-info validators
-- =============================================================================

-- 18. cek_context_tx_info.main (stage 12) -------------------------------------

txInfoCases :: [Case]
txInfoCases =
  let ps = txInfoParams
      c = mkCase ps
      obsS = mapDataSummaryM emptyDataPairSummaryM
      mintS = mapDataSummaryM emptyDataPairSummaryM
      redS = intSummaryM 7
      infoS = bytesSummaryM (h28 0x60)
      fx0 = mkTxFixture 0 []
      nf0 = defaultNativeFactsSpec {nfCompactCbor = fx0.fxCompactCbor, nfWsCompactCbor = fx0.fxWitnessSetCbor, nfLengthsCbor = fx0.fxLengthsCbor}
      tail0 = txInfoTailFieldsModel False obsS emptyDataListSummaryM mintS emptyDataPairSummaryM fx0.fxTxId
      asmH0 = hashCekTxInfoAssemblyModel tail0 redS infoS
      aux0 = Constr 22 [Constr 0 [seqSummaryD tail0, summaryD redS, summaryD infoS]]
      ctx0 = defaultCekContextSpec {ccStage = 12, ccLangTag = 3, ccObsSummary = obsS, ccMintSummary = mintS, ccRedCtxCtrlHash = asmH0}
      staged0 = contextStagedD (mkBoundForAux aux0 (cekWitnessCtrlD nf0 "") fx0.fxTxId 0) ctx0 nf0 0
      txInfo0 = txInfoFromTailModel slotCfgTuple False emptyDataListSummaryM emptyDataListSummaryM emptyDataListSummaryM 200_000 (-1) (-1) obsS mintS tail0
      out0 = contextVerifiedContinueD staged0 (ctx0 {ccStage = 13, ccRedCtxCtrlHash = hashCekFinalContextModel txInfo0 redS infoS})
      red0 = verifyContextRedeemerD 0 0 dummyTransD aux0
      fx1 = mkTxFixture 1 []
      nf1 = defaultNativeFactsSpec {nfCompactCbor = fx1.fxCompactCbor, nfWsCompactCbor = fx1.fxWitnessSetCbor, nfLengthsCbor = fx1.fxLengthsCbor}
      obsM = listDataSummaryM emptyDataListSummaryM
      tail1 = txInfoTailFieldsModel True obsM emptyDataListSummaryM mintS emptyDataPairSummaryM fx1.fxTxId
      asmH1 = hashCekTxInfoAssemblyModel tail1 redS infoS
      aux1 = Constr 22 [Constr 0 [seqSummaryD tail1, summaryD redS, summaryD infoS]]
      ctx1 = defaultCekContextSpec {ccStage = 12, ccLangTag = 128, ccObsSummary = obsM, ccMintSummary = mintS, ccRedCtxCtrlHash = asmH1}
      staged1 = contextStagedD (mkBoundForAux aux1 (cekWitnessCtrlD nf1 "") fx1.fxTxId 1) ctx1 nf1 0
      txInfo1 = txInfoFromTailModel slotCfgTuple True emptyDataListSummaryM emptyDataListSummaryM emptyDataListSummaryM 200_000 (-1) (-1) obsM mintS tail1
      out1 = contextVerifiedContinueD staged1 (ctx1 {ccStage = 13, ccRedCtxCtrlHash = hashCekFinalContextModel txInfo1 redS infoS})
      red1 = verifyContextRedeemerD 0 0 dummyTransD aux1
   in [ c "accept normal source Cardano tx_info (-> stage 13)" (mkSpendCtx nextScriptH staged0 out0 red0) Accept
      , c "accept forced source Midgard tx_info (-> stage 13)" (mkSpendCtx nextScriptH staged1 out1 red1) Accept
      , c "reject wrong stage 11" (mkSpendCtx nextScriptH (contextStagedD (mkBoundForAux aux0 (cekWitnessCtrlD nf0 "") fx0.fxTxId 0) (ctx0 {ccStage = 11}) nf0 0) out0 red0) Reject
      , c "reject assembly hash mismatch" (mkSpendCtx nextScriptH (contextStagedD (mkBoundForAux aux0 (cekWitnessCtrlD nf0 "") fx0.fxTxId 0) (ctx0 {ccRedCtxCtrlHash = h32 0xee}) nf0 0) out0 red0) Reject
      , c "reject unbound aux" (mkSpendCtx nextScriptH staged0 out0 (verifyContextRedeemerD 0 0 dummyTransD (Constr 0 []))) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH staged0 out0 red0) Reject
      ]
        <> d1D2Cases ps nextScriptH staged0 out0 aux0 dummyTransD

-- 19. cek_context_seed.main (stage 13) ----------------------------------------

seedCases :: [Case]
seedCases =
  let ps = std2Params
      c = mkCase ps
      txInfoS = bytesSummaryM (h28 0x61)
      redS = intSummaryM 7
      infoS = bytesSummaryM (h28 0x62)
      finH = hashCekFinalContextModel txInfoS redS infoS
      auxD = Constr 23 [Constr 0 [summaryD txInfoS, summaryD redS, summaryD infoS]]
      ctx0 =
        defaultCekContextSpec
          { ccStage = 13
          , ccPurpKind = 1
          , ccPurpIdx = 2
          , ccExecMemLimit = 500_000
          , ccExecCpuLimit = 2_000_000
          , ccRedCtxCtrlHash = finH
          }
      stagedD = contextStagedD (mkBoundD auxD) ctx0 defaultNativeFactsSpec 0
      initH = seedHashModel ctx0.ccProgTermRoot 0 txInfoS redS infoS
      outState = Constr 0 [stagedD, Constr 1 [B initH, I 2_000_000, I 500_000, I 1, I 2]]
      red = verifyContextRedeemerD 0 0 dummyTransD auxD
   in [ c "accept stage 13 seed (-> StartExecution)" (mkSpendCtx nextScriptH stagedD outState red) Accept
      , c "reject wrong stage 12" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxD) (ctx0 {ccStage = 12}) defaultNativeFactsSpec 0) outState red) Reject
      , c "reject final context hash mismatch" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD auxD) (ctx0 {ccRedCtxCtrlHash = h32 0xee}) defaultNativeFactsSpec 0) outState red) Reject
      , c "reject wrong aux tag 22" (mkSpendCtx nextScriptH (contextStagedD (mkBoundD (Constr 22 [Constr 0 [summaryD txInfoS, summaryD redS, summaryD infoS]])) ctx0 defaultNativeFactsSpec 0) outState (verifyContextRedeemerD 0 0 dummyTransD (Constr 22 [Constr 0 [summaryD txInfoS, summaryD redS, summaryD infoS]]))) Reject
      , c "reject wrong initial_state_hash" (mkSpendCtx nextScriptH stagedD (Constr 0 [stagedD, Constr 1 [B (h32 0xee), I 2_000_000, I 500_000, I 1, I 2]]) red) Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedD outState red) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedD outState auxD dummyTransD

-- 20. cek_context_observer_authenticate.main (stage 5) ------------------------

observerAuthCases :: [Case]
observerAuthCases =
  let ps = obsAuthParams
      c = mkCase ps
      fxEmpty = mkTxFixture 0 []
      nfEmpty = defaultNativeFactsSpec {nfCompactCbor = fxEmpty.fxCompactCbor, nfWsCompactCbor = fxEmpty.fxWitnessSetCbor, nfLengthsCbor = fxEmpty.fxLengthsCbor}
      auxUnit = Constr 0 []
      ctx0 = defaultCekContextSpec {ccStage = 5}
      stagedEmpty = contextStagedD (mkBoundForAux auxUnit (cekWitnessCtrlD nfEmpty "") fxEmpty.fxTxId 0) ctx0 nfEmpty 0
      outEmpty = Constr 0 [stagedEmpty, Constr 0 []]
      redUnit = verifyContextRedeemerD 0 0 dummyTransD auxUnit
      obs0 = h28 0x81
      obs1 = h28 0x82
      obsField = field [obs0, obs1]
      fx2 = mkTxFixture 0 [(3, obsField)]
      nf2 = defaultNativeFactsSpec {nfCompactCbor = fx2.fxCompactCbor, nfWsCompactCbor = fx2.fxWitnessSetCbor, nfLengthsCbor = fx2.fxLengthsCbor}
      carriage = Constr 0 [B obsField.fBytes]
      auxIdx1 = Constr 1 [I 3, I 1, carriage]
      stagedFirst = contextStagedD (mkBoundForAux auxIdx1 (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) ctx0 nf2 0
      outFirst = Constr 0 [stagedFirst, Constr 2 [I 2, B obs1]]
      redIdx1 = verifyContextRedeemerD 0 0 dummyTransD auxIdx1
      obsItems1 = prependObserverItemModel obs1 False emptyDataPairSummaryM
      ctxMid = ctx0 {ccObsCount = 2, ccObsItems = obsItems1, ccPrevObs = obs1}
      auxIdx0 = Constr 1 [I 3, I 0, carriage]
      stagedSecond = contextStagedD (mkBoundForAux auxIdx0 (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) ctxMid nf2 0
      outSecond = Constr 0 [stagedSecond, Constr 2 [I 2, B obs0]]
      redIdx0 = verifyContextRedeemerD 0 0 dummyTransD auxIdx0
      obsItems2 = prependObserverItemModel obs0 False obsItems1
      ctxDone = ctxMid {ccObsItems = obsItems2, ccPrevObs = obs0}
      stagedDone = contextStagedD (mkBoundForAux auxUnit (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) ctxDone nf2 0
      outDone = Constr 0 [stagedDone, Constr 1 []]
      auxBadField = Constr 1 [I 4, I 1, carriage]
      stagedBadField = contextStagedD (mkBoundForAux auxBadField (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) ctx0 nf2 0
      auxBadIdx = Constr 1 [I 3, I 0, carriage]
      stagedBadIdx = contextStagedD (mkBoundForAux auxBadIdx (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) ctx0 nf2 0
      stagedBadCnt = contextStagedD (mkBoundForAux auxIdx1 (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) (ctx0 {ccObsCount = 3}) nf2 0
      auxBadCar = Constr 1 [I 3, I 1, Constr 0 [B "\x80"]]
      stagedBadCar = contextStagedD (mkBoundForAux auxBadCar (cekWitnessCtrlD nf2 "") fx2.fxTxId 0) ctx0 nf2 0
      stagedBadTxId = contextStagedD (mkBoundForAux auxUnit (cekWitnessCtrlD nfEmpty "") (h32 0xee) 0) ctx0 nfEmpty 0
   in [ c "accept EmptyObservers (field 3 empty)" (mkSpendCtx nextScriptH stagedEmpty outEmpty redUnit) Accept
      , c "accept first ObserverItem (obsCount=0 -> idx 1)" (mkSpendCtx nextScriptH stagedFirst outFirst redIdx1) Accept
      , c "accept second ObserverItem (obsCount=2, len=1 -> idx 0)" (mkSpendCtx nextScriptH stagedSecond outSecond redIdx0) Accept
      , c "accept FinishedObservers (len == obsCount)" (mkSpendCtx nextScriptH stagedDone outDone redUnit) Accept
      , c "reject wrong stage 4" (mkSpendCtx nextScriptH (contextStagedD (mkBoundForAux auxUnit (cekWitnessCtrlD nfEmpty "") fxEmpty.fxTxId 0) (ctx0 {ccStage = 4}) nfEmpty 0) outEmpty redUnit) Reject
      , c "reject wrong field index 4" (mkSpendCtx nextScriptH stagedBadField (Constr 0 [stagedBadField, Constr 2 [I 2, B obs1]]) (verifyContextRedeemerD 0 0 dummyTransD auxBadField)) Reject
      , c "reject wrong item index 0 instead of 1" (mkSpendCtx nextScriptH stagedBadIdx (Constr 0 [stagedBadIdx, Constr 2 [I 2, B obs0]]) (verifyContextRedeemerD 0 0 dummyTransD auxBadIdx)) Reject
      , c "reject mismatched obsCount 3 vs 2" (mkSpendCtx nextScriptH stagedBadCnt (Constr 0 [stagedBadCnt, Constr 2 [I 3, B obs1]]) redIdx1) Reject
      , c "reject bad carriage hash" (mkSpendCtx nextScriptH stagedBadCar (Constr 0 [stagedBadCar, Constr 2 [I 2, B obs1]]) (verifyContextRedeemerD 0 0 dummyTransD auxBadCar)) Reject
      , c "ProvenRedundant: tx_id/compact binding enforced upstream by cek_context_start" (mkSpendCtx nextScriptH stagedBadTxId (Constr 0 [stagedBadTxId, Constr 0 []]) redUnit) (ProvenRedundant "tx_id/compact binding is enforced upstream by cek_context_start via ptxProofCommitmentV1")
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH stagedFirst outFirst redIdx1) Reject
      ]
        <> d1D2Cases ps nextScriptH stagedFirst outFirst auxIdx1 dummyTransD

-- 21. cek_context_control.main ------------------------------------------------

controlCases :: [Case]
controlCases =
  let ps = stageParams
      c = mkCase ps
      progHash = h28 0x20
      nf = defaultNativeFactsSpec {nfExecCount = 1, nfRedCount = 1, nfPurpCount = 1, nfMintCount = 1, nfMintPeaks = buildPeaks [h32 0x55]}
      mkCekCtrl cbor execCur cpuLim memLim pHash =
        Constr
          0
          [ nativeScriptsCtrlD nf
          , B cbor
          , I execCur
          , I 0
          , I 0
          , B ""
          , B pHash
          , I cpuLim
          , I memLim
          , I (-1)
          , I (-1)
          ]
      mkRoute label ctxSpec auxD routeIdx =
        let cbor = encodeCekContextCbor ctxSpec
            cekD = mkCekCtrl cbor 0 0 0 progHash
            boundD = mkBoundForAux auxD cekD (h32 0x01) 0
            outD = contextStagedD boundD ctxSpec nf 0
            red = verifyContextRedeemerD 0 0 dummyTransD auxD
         in c label (mkSpendCtx (stageHashes !! routeIdx) boundD outD red) Accept
      ctxS0Empty = defaultCekContextSpec {ccStage = 0, ccScriptHash = progHash, ccRedCtxCtrlHash = ""}
      ctxS0Active = ctxS0Empty {ccRedCtxCtrlHash = h32 0x71}
      ctxS1 = ctxS0Active {ccStage = 1}
      ctxS6 = ctxS1 {ccStage = 6, ccObsSummary = mapDataSummaryM emptyDataPairSummaryM}
      ctxS8 = ctxS6 {ccStage = 8}
      ctxS9 = ctxS8 {ccStage = 9, ccMintCursor = 1, ccMintSummary = mapDataSummaryM emptyDataPairSummaryM}
      ctxS13 = ctxS9 {ccStage = 13}
      cbor0 = encodeCekContextCbor ctxS0Empty
      aux0 = Constr 0 []
      boundOk = mkBoundForAux aux0 (mkCekCtrl cbor0 0 0 0 progHash) (h32 0x01) 0
      outOk = contextStagedD boundOk ctxS0Empty nf 0
      red0 = verifyContextRedeemerD 0 0 dummyTransD aux0
      boundBadCur = mkBoundForAux aux0 (mkCekCtrl cbor0 1 0 0 progHash) (h32 0x01) 0
      boundBadCpu = mkBoundForAux aux0 (mkCekCtrl cbor0 0 1 0 progHash) (h32 0x01) 0
      boundBadMem = mkBoundForAux aux0 (mkCekCtrl cbor0 0 0 1 progHash) (h32 0x01) 0
      boundBadProg = mkBoundForAux aux0 (mkCekCtrl cbor0 0 0 0 (h28 0xee)) (h32 0x01) 0
      ctxS7 = ctxS6 {ccStage = 7}
      boundStage7 = mkBoundForAux aux0 (mkCekCtrl (encodeCekContextCbor ctxS7) 0 0 0 progHash) (h32 0x01) 0
   in [ mkRoute "accept route 0 (stage 0, empty hash)" ctxS0Empty (Constr 0 []) 0
      , mkRoute "accept route 1 (stage 0, non-empty hash)" ctxS0Active (Constr 0 []) 1
      , mkRoute "accept route 2 (stage 1 -> 2)" ctxS1 (Constr 0 []) 2
      , mkRoute "accept route 7 (stage 6 -> 7)" ctxS6 (Constr 0 []) 7
      , mkRoute "accept route 8 (stage 8 -> 8)" ctxS8 (Constr 0 []) 8
      , mkRoute "accept route 1 (stage 9, aux tag 18)" ctxS9 (Constr 18 []) 1
      , mkRoute "accept route 9 (stage 9, aux tag 20)" ctxS9 (Constr 20 []) 9
      , mkRoute "accept route 13 (stage 13 -> 13)" ctxS13 (Constr 0 []) 13
      , c "reject execution_cursor >= execution_count" (mkSpendCtx (stageHashes !! 0) boundBadCur (contextStagedD boundBadCur ctxS0Empty nf 1) red0) Reject
      , c "reject non-zero execution_cpu_limit" (mkSpendCtx (stageHashes !! 0) boundBadCpu (contextStagedD boundBadCpu ctxS0Empty nf 0) red0) Reject
      , c "reject non-zero execution_memory_limit" (mkSpendCtx (stageHashes !! 0) boundBadMem (contextStagedD boundBadMem ctxS0Empty nf 0) red0) Reject
      , c "reject program_script_hash mismatch" (mkSpendCtx (stageHashes !! 0) boundBadProg (contextStagedD boundBadProg ctxS0Empty nf 0) red0) Reject
      , c "reject stage 7 (retired/ill-formed)" (mkSpendCtx (stageHashes !! 7) boundStage7 (contextStagedD boundStage7 ctxS7 nf 0) red0) Reject
      , c "reject wrong destination hash" (mkSpendCtx (stageHashes !! 1) boundOk outOk red0) Reject
      , c "reject unbound aux" (mkSpendCtx (stageHashes !! 0) boundOk outOk (verifyContextRedeemerD 0 0 dummyTransD (Constr 1 []))) Reject
      ]
        <> d1D2Cases ps (stageHashes !! 0) boundOk outOk aux0 dummyTransD

-- 22. cek_context_step_semantic_v1.main ---------------------------------------

stepSemanticCases :: [Case]
stepSemanticCases =
  let ps = std2Params
      c = mkCase ps
      fx = mkTxFixture 0 []
      nc = mkDefaultNativeControl fx
      ctxSpec = defaultCekContextSpec {ccStage = 0, ccScriptHash = h28 0x20}
      ctxCbor = encodeCekContextCbor ctxSpec
      cek =
        (mkCekWitnessSpec nc)
          { ckCtxCtrl = ctxCbor
          , ckExecCur = 0
          , ckCompCpu = 0
          , ckCompMem = 0
          , ckActiveHash = ""
          , ckProgHash = h28 0x20
          , ckCpuLim = 0
          , ckMemLim = 0
          , ckPurpKind = -1
          , ckPurpIdx = -1
          }
      workCbor = encodeCekWitnessModel cek
      preSpec =
        StateSpec
          { stTxId = fx.fxTxId
          , stTxComm = fx.fxTxComm
          , stCtxHash = hashValidationContext defaultCtxCbor
          , stSourceKind = 0
          , stPriorRoot = h32 0x12
          , stPhase = 11
          , stPc = 5
          , stWorkRoot = hashWorkWitness 11 5 workCbor
          , stVerdict = 0
          , stRejHash = zero32
          }
      preD = stateWithBudgetsD preSpec 1_000 500
      postD = stateWithBudgetsD (preSpec {stPc = 6}) 1_000 500
      transD = transitionD workCbor postD
      auxD = Constr 0 []
      evHash = hashOneStepEvidenceModel transD auxD
      prepD = preparedResD preD (h32 0xa1) (h32 0xa2) evHash
      controlData ctxBytes activeHash =
        Constr
          0
          [ nativeControlD nc
          , B ctxBytes
          , I 0
          , I 0
          , I 0
          , B activeHash
          , B (h28 0x20)
          , I 0
          , I 0
          , I (-1)
          , I (-1)
          ]
      cekD = controlData ctxCbor ""
      outputFor prep ctrl = contextBoundD prep ctrl (blake2b256 (serialiseDataBS auxD)) fx.fxTxId 0
      boundOutput prep = outputFor prep cekD
      outD = boundOutput prepD
      red = verifyContextRedeemerD 0 0 transD auxD
      prepWrongPhase = preparedResD (stateWithBudgetsD (preSpec {stPhase = 10}) 1_000 500) (h32 0xa1) (h32 0xa2) evHash
      prepBadEv = preparedResD preD (h32 0xa1) (h32 0xa2) (h32 0xee)
      prepEqWinner = preparedResD preD (h32 0xa1) (h32 0xa1) evHash
      changedControl ctxBytes activeHash =
        let work = encodeCekWitnessModel cek {ckActiveHash = activeHash, ckCtxCtrl = ctxBytes}
            trans = transitionD work postD
            pre = stateWithBudgetsD (preSpec {stWorkRoot = hashWorkWitness 11 5 work}) 1_000 500
            prep = preparedResD pre (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel trans auxD)
         in mkSpendCtx nextScriptH prep (outputFor prep (controlData ctxBytes activeHash)) (verifyContextRedeemerD 0 0 trans auxD)
   in [ c "accept valid CEK context step semantic entry" (mkSpendCtx nextScriptH prepD outD red) Accept
      , c "reject pre_state phase /= Cek" (mkSpendCtx nextScriptH prepWrongPhase (boundOutput prepWrongPhase) red) Reject
      , c "reject bad evidence_hash" (mkSpendCtx nextScriptH prepBadEv (boundOutput prepBadEv) red) Reject
      , c
          "equal high hashes in a synthetic prepared resolution"
          (mkSpendCtx nextScriptH prepEqWinner (boundOutput prepEqWinner) red)
          (ProvenRedundant "S5: cek_v1 checks distinct high hashes before writing the prepared resolution")
      , c "reject nonempty active_state_hash" (changedControl ctxCbor (h32 0x44)) Reject
      , c "reject empty context_control_cbor" (changedControl "" "") Reject
      , c "reject wrong output hash" (mkSpendCtx wrongScriptH prepD outD red) Reject
      , c "reject wrong output state" (mkSpendCtx nextScriptH prepD (contextBoundD prepD cekD (h32 0xee) fx.fxTxId 0) red) Reject
      ]
        <> d1D2Cases ps nextScriptH prepD outD auxD transD

-- 23. cek_context_settle.main (Anyone mover!) ---------------------------------

settleCases :: [Case]
settleCases =
  let ps = std2Params
      c = mkCase ps
      fx = mkTxFixture 0 []
      nc = mkDefaultNativeControl fx
      nf = defaultNativeFactsSpec {nfCompactCbor = fx.fxCompactCbor, nfWsCompactCbor = fx.fxWitnessSetCbor, nfLengthsCbor = fx.fxLengthsCbor}
      progH = h28 0x20
      ctxNext = defaultCekContextSpec {ccStage = 1, ccScriptHash = progH}
      ctxNextCbor = encodeCekContextCbor ctxNext
      cekBase =
        (mkCekWitnessSpec nc)
          { ckCtxCtrl = encodeCekContextCbor defaultCekContextSpec
          , ckExecCur = 0
          , ckCompCpu = 10
          , ckCompMem = 20
          , ckActiveHash = ""
          , ckProgHash = progH
          , ckCpuLim = 0
          , ckMemLim = 0
          , ckPurpKind = -1
          , ckPurpIdx = -1
          }
      cekBaseD =
        Constr
          0
          [ nativeControlD nc
          , B cekBase.ckCtxCtrl
          , I 0
          , I 10
          , I 20
          , B ""
          , B progH
          , I 0
          , I 0
          , I (-1)
          , I (-1)
          ]
      auxD = Constr 0 []
      preSpec =
        StateSpec
          { stTxId = fx.fxTxId
          , stTxComm = fx.fxTxComm
          , stCtxHash = hashValidationContext defaultCtxCbor
          , stSourceKind = 0
          , stPriorRoot = h32 0x12
          , stPhase = 11
          , stPc = 5
          , stWorkRoot = h32 0x55
          , stVerdict = 0
          , stRejHash = zero32
          }
      preD = stateWithBudgetsD preSpec 1_000 500
      nextWorkCont =
        encodeCekWitnessModel
          (cekBase {ckCtxCtrl = ctxNextCbor, ckActiveHash = "", ckCpuLim = 0, ckMemLim = 0, ckProgHash = progH, ckPurpKind = -1, ckPurpIdx = -1})
      postContD = stateWithBudgetsD (preSpec {stPc = 6, stWorkRoot = hashWorkWitness 11 6 nextWorkCont}) 1_000 500
      transContD = transitionD "" postContD
      prepContD = preparedResD preD (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel transContD auxD)
      boundContFull = Constr 0 [prepContD, cekBaseD, B (blake2b256 (serialiseDataBS auxD)), B fx.fxTxId, Constr 0 []]
      stagedContD = contextStagedD boundContFull defaultCekContextSpec nf 0
      inContD = contextVerifiedContinueD stagedContD ctxNext
      redCont = verifyContextRedeemerD 0 0 transContD auxD
      -- StartExecution (+100 cpu, +100 mem)
      initStateH = h32 0x77
      nextWorkStart =
        encodeCekWitnessModel
          (cekBase {ckCtxCtrl = "", ckActiveHash = initStateH, ckCpuLim = 2_000_000, ckMemLim = 500_000, ckProgHash = progH, ckPurpKind = 1, ckPurpIdx = 2})
      postStartD = stateWithBudgetsD (preSpec {stPc = 6, stWorkRoot = hashWorkWitness 11 6 nextWorkStart}) 1_100 600
      transStartD = transitionD "" postStartD
      prepStartD = preparedResD preD (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel transStartD auxD)
      boundStartFull = Constr 0 [prepStartD, cekBaseD, B (blake2b256 (serialiseDataBS auxD)), B fx.fxTxId, Constr 0 []]
      stagedStartD = contextStagedD boundStartFull defaultCekContextSpec nf 0
      inStartD = Constr 0 [stagedStartD, Constr 1 [B initStateH, I 2_000_000, I 500_000, I 1, I 2]]
      redStart = verifyContextRedeemerD 0 0 transStartD auxD
      -- Rejections
      postBadPhase = stateWithBudgetsD (preSpec {stPhase = 12, stPc = 6, stWorkRoot = hashWorkWitness 11 6 nextWorkCont}) 1_000 500
      transBadPhase = transitionD "" postBadPhase
      prepBadPhase = preparedResD preD (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel transBadPhase auxD)
      inBadPhase = contextVerifiedContinueD (contextStagedD (Constr 0 [prepBadPhase, cekBaseD, B (blake2b256 (serialiseDataBS auxD)), B fx.fxTxId, Constr 0 []]) defaultCekContextSpec nf 0) ctxNext
      postBadCpu = stateWithBudgetsD (preSpec {stPc = 6, stWorkRoot = hashWorkWitness 11 6 nextWorkStart}) 1_000 600
      transBadCpu = transitionD "" postBadCpu
      prepBadCpu = preparedResD preD (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel transBadCpu auxD)
      inBadCpu = Constr 0 [contextStagedD (Constr 0 [prepBadCpu, cekBaseD, B (blake2b256 (serialiseDataBS auxD)), B fx.fxTxId, Constr 0 []]) defaultCekContextSpec nf 0, Constr 1 [B initStateH, I 2_000_000, I 500_000, I 1, I 2]]
      postBadMem = stateWithBudgetsD (preSpec {stPc = 6, stWorkRoot = hashWorkWitness 11 6 nextWorkStart}) 1_100 500
      transBadMem = transitionD "" postBadMem
      prepBadMem = preparedResD preD (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel transBadMem auxD)
      inBadMem = Constr 0 [contextStagedD (Constr 0 [prepBadMem, cekBaseD, B (blake2b256 (serialiseDataBS auxD)), B fx.fxTxId, Constr 0 []]) defaultCekContextSpec nf 0, Constr 1 [B initStateH, I 2_000_000, I 500_000, I 1, I 2]]
      postBadWork = stateWithBudgetsD (preSpec {stPc = 6, stWorkRoot = h32 0xee}) 1_000 500
      transBadWork = transitionD "" postBadWork
      prepBadWork = preparedResD preD (h32 0xa1) (h32 0xa2) (hashOneStepEvidenceModel transBadWork auxD)
      inBadWork = contextVerifiedContinueD (contextStagedD (Constr 0 [prepBadWork, cekBaseD, B (blake2b256 (serialiseDataBS auxD)), B fx.fxTxId, Constr 0 []]) defaultCekContextSpec nf 0) ctxNext
   in [ c "accept ContinueContext without prover sig (Anyone)" (mkContextTx False False nextScriptH inContD winningResD redCont) Accept
      , c "accept StartExecution (+100 cpu, +100 mem)" (mkContextTx False False nextScriptH inStartD winningResD redStart) Accept
      , c "reject post.phase /= Cek" (mkContextTx False False nextScriptH inBadPhase winningResD (verifyContextRedeemerD 0 0 transBadPhase auxD)) Reject
      , c "reject StartExecution wrong execution_cpu" (mkContextTx False False nextScriptH inBadCpu winningResD (verifyContextRedeemerD 0 0 transBadCpu auxD)) Reject
      , c "reject StartExecution wrong execution_memory" (mkContextTx False False nextScriptH inBadMem winningResD (verifyContextRedeemerD 0 0 transBadMem auxD)) Reject
      , c "reject wrong work_root" (mkContextTx False False nextScriptH inBadWork winningResD (verifyContextRedeemerD 0 0 transBadWork auxD)) Reject
      , c "reject evidence_hash mismatch" (mkContextTx False False nextScriptH inContD winningResD (verifyContextRedeemerD 0 0 transStartD auxD)) Reject
      , c "reject wrong output hash" (mkContextTx False False wrongScriptH inContD winningResD redCont) Reject
      , c "reject wrong award datum" (mkContextTx False False nextScriptH inContD (Constr 0 [I 2]) redCont) Reject
      ]
        <> d1D2Cases ps nextScriptH inContD winningResD auxD transContD

-- =============================================================================
-- Top-level test tree (23 real blueprint validators / 46 handlers)
-- =============================================================================

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation-trace cek_context batch 2 (P122 + P156 + P157: 23 validators / 46 handlers)"
    [ -- P122: 9 CEK context redeemer-item validators
      checkValidator ledger "cek_context_item_bind.main" std2Params itemBindCases
    , checkValidator ledger "cek_context_item_data_continue.main" std2Params itemDataContinueCases
    , checkValidator ledger "cek_context_item_data_finish_descriptor.main" std2Params itemDataFinishDescCases
    , checkValidator ledger "cek_context_item_data_finish_value.main" std2Params itemDataFinishValCases
    , checkValidator ledger "cek_context_item_finalize.main" std2Params itemFinalizeCases
    , checkValidator ledger "cek_context_item_hash.main" std2Params itemHashCases
    , checkValidator ledger "cek_context_item_return.main" returnParams itemReturnCases
    , checkValidator ledger "cek_context_item_selection_continue.main" std2Params itemSelectionContinueCases
    , checkValidator ledger "cek_context_item_selection_finish.main" std2Params itemSelectionFinishCases
    , -- P156: 8 stage & fold validators
      checkValidator ledger "cek_context_assemble.main" std2Params assembleCases
    , checkValidator ledger "cek_context_mint_init.main" std2Params mintInitCases
    , checkValidator ledger "cek_context_mint_item.main" std2Params mintItemCases
    , checkValidator ledger "cek_context_observer_fold.main" std2Params observerFoldCases
    , checkValidator ledger "cek_context_output.main" std2Params outputCases
    , checkValidator ledger "cek_context_reference.main" std2Params referenceCases
    , checkValidator ledger "cek_context_signer.main" std2Params signerCases
    , checkValidator ledger "cek_context_spend.main" std2Params spendCases
    , -- P157: 6 control, auth, seed, settle, entry, and tx-info validators
      checkValidator ledger "cek_context_control.main" stageParams controlCases
    , checkValidator ledger "cek_context_observer_authenticate.main" obsAuthParams observerAuthCases
    , checkValidator ledger "cek_context_seed.main" std2Params seedCases
    , checkValidator ledger "cek_context_settle.main" std2Params settleCases
    , checkValidator ledger "cek_context_step_semantic_v1.main" std2Params stepSemanticCases
    , checkValidator ledger "cek_context_tx_info.main" txInfoParams txInfoCases
    ]
