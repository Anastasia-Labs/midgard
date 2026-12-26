{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for all 7 ScriptSources early-stage semantic
validators (14 handlers `.spend` + `.else`) directly against
@onchain/aiken/plutus.json@, plus direct runtime checks of the downstream &
monolithic library exports in
"Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages":

1. @script_sources_stage_zero_begin_semantic_v1.main@
2. @script_sources_stage_zero_finish_semantic_v1.main@
3. @script_sources_stage_zero_hash_advance_semantic_v1.main@
4. @script_sources_stage_zero_hash_block_semantic_v1.main@
5. @script_sources_stage_zero_hash_terminal_semantic_v1.main@
6. @script_sources_stage_one_finish_semantic_v1.main@
7. @script_sources_stage_one_redeemer_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceSsEarly (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Kernels.VmSsRedeemerModel (
  RedeemerItemSpec,
  boundedCommitmentModel,
  chunkProofsForItem,
  hashItemControlModel,
  itemCtrlD,
  itemWitnessD,
  mkInitItemSpec,
  mkRedeemerItemCbor,
  redeemerItemLeafHashModel,
 )
import Kernels.VmWitness1Model (
  StateSpec (..),
  buildPeaks,
  emptySchedHashModel,
  h32,
  stateD,
  transitionD,
 )
import Kernels.VmWitness2Model (
  ObserverSpec (..),
  ReceiveSpec (..),
  SsSpec (..),
  emptyObserverSpec,
  emptyReceiveSpec,
  encodeInlineHashM,
  encodeSs28M,
  exactSsControlM,
  ssControlD,
 )
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSourcesEarlyStages (
  pscriptSourcesControlSuccessorIsExact,
  pscriptSourcesStageZero,
  pscriptSourcesStageZeroPrefixBeforeStage,
  pscriptSourcesStageOne,
  pscriptSourcesStageTwo,
 )
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Testing.Differential (Case, Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  certPolicy,
  d2Defect,
  elseCases,
  fieldChunkAuxD,
  inlineCarriageD,
  mkRawRefIn,
  noAuxD,
  rawCarriageD,
  shapeOnlyAction,
  siblingIn,
  spendCase,
 )
import Validators.FaultProofs.ValidationTraceSsEarlyModel (
  EarlyTx (..),
  b224Digest,
  b224Initial,
  b224StepAdvance,
  b224StepBlock,
  certRouteD,
  hashBlockAuxD,
  inlineSourceLeafHashM,
  mkEarlySpendTx,
  mkEarlyTx,
  mkGrammarCertRef,
  mkInlineHashSpec,
  mkSsState,
  mkSsTransition,
  mkStage0RejectPost,
  mkStage0Spec,
  mkStage1RejectPost,
  mkStage1Spec,
  mkStage2Spec,
  mkVersionedScript,
  redeemerBeginAuxD,
  redeemerStepAuxD,
  sem2Params,
  sem4Params,
  walkRouteD,
 )

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ScriptSources early stages (7 validators / 14 handlers + library exports)"
    [ stageZeroBeginTests ledger
    , stageZeroFinishTests ledger
    , stageZeroHashAdvanceTests ledger
    , stageZeroHashBlockTests ledger
    , stageZeroHashTerminalTests ledger
    , stageOneFinishTests ledger
    , stageOneRedeemerTests ledger
    , libraryExportTests
    ]

-- Helper to run both .spend and .else handlers for one validator --------------

validatorGroup ::
  Ledger ->
  Text ->
  [Data] ->
  [Case] ->
  TestTree
validatorGroup ledger baseTitle ps spendCases =
  testGroup
    (show baseTitle)
    [ differentialPort ledger (baseTitle <> ".spend") spendCases
    , differentialPort ledger (baseTitle <> ".else") (elseCases ps)
    ]

-- Shared fixtures -------------------------------------------------------------

nativePayload0, plutusV3Payload1, midgardPayloadEmpty :: ByteString
nativePayload0 = "\x82\x00\x58\x1c" <> BS.replicate 28 0x55
plutusV3Payload1 = BS.replicate 160 0xab
midgardPayloadEmpty = ""

scriptItem0, scriptItem1, scriptItemEmpty, scriptItemMalformed :: ByteString
scriptItem0 = mkVersionedScript 0 nativePayload0
scriptItem1 = mkVersionedScript 3 plutusV3Payload1
scriptItemEmpty = mkVersionedScript 128 midgardPayloadEmpty
scriptItemMalformed = "\x82\x02\x43\xaa\xbb\xcc" -- unsupported language tag 2

-- Cross-chunk script: payload > 4,095 bytes so block at cursor 4096 straddles chunk 0 & chunk 1.
longPayload :: ByteString
longPayload = BS.replicate 4200 0x42

scriptItemLong :: ByteString
scriptItemLong = mkVersionedScript 3 longPayload

redeemerItem0, redeemerItem1 :: ByteString
redeemerItem0 = let (bs, _, _) = mkRedeemerItemCbor 0 0 "\x18\x2a" 100 200 in bs
redeemerItem1 = let (bs, _, _) = mkRedeemerItemCbor 1 0 "\x05" 300 400 in bs

mkInitRedSpec :: Integer -> Integer -> ByteString -> RedeemerItemSpec
mkInitRedSpec idx cnt bs =
  mkInitItemSpec 1 idx cnt (toInteger (BS.length bs)) (boundedCommitmentModel 8 idx bs) (-1) (-1)

encodeSsPending :: SsSpec -> ByteString
encodeSsPending = exactSsControlM

chunkProofs :: Integer -> Integer -> ByteString -> [Data]
chunkProofs fi ii bs = snd (chunkProofsForItem fi ii bs)

-- 1. script_sources_stage_zero_begin_semantic_v1 ------------------------------

stageZeroBeginTests :: Ledger -> TestTree
stageZeroBeginTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_zero_begin_semantic_v1.main"
      scripts2 = [scriptItem0, scriptItem1]
      et = mkEarlyTx 0 scripts2 []
      etForced = mkEarlyTx 1 scripts2 []
      etEmpty = mkEarlyTx 0 [scriptItemEmpty] []
      etBadHdr = mkEarlyTx 0 [scriptItemMalformed] []

      -- Accept 1: walk route, item 0 (inline_source_count 0 -> 2), Native script
      preSpec0 = mkStage0Spec et
      ih0 = mkInlineHashSpec 0 2 0 nativePayload0 (b224Initial (toInteger (BS.length nativePayload0) + 1))
      postSpec0 = preSpec0 {ssInlCnt = 2, ssPending = encodeInlineHashM ih0}
      tr0 = mkSsTransition et 10 (encodeSs28M preSpec0) (encodeSsPending postSpec0)
      car0 = inlineCarriageD et.etScriptField
      aux0 = fieldChunkAuxD 6 0 car0
      red0 = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 6, I 0, car0, walkRouteD]]

      -- Accept 2: certified route, item 1 (inline_source_count already 2), PlutusV3 script
      leaf0 = inlineSourceLeafHashM 0 0 (BS.replicate 28 0x11) (toInteger (BS.length scriptItem0)) (boundedCommitmentModel 6 0 scriptItem0)
      preSpec1 = (mkStage0Spec et) {ssSrcCnt = 1, ssSrcPeaks = buildPeaks [leaf0], ssInlCnt = 2}
      ih1 = mkInlineHashSpec 1 2 3 plutusV3Payload1 (b224Initial (toInteger (BS.length plutusV3Payload1) + 1))
      postSpec1 = preSpec1 {ssPending = encodeInlineHashM ih1}
      tr1 = mkSsTransition et 12 (encodeSs28M preSpec1) (encodeSsPending postSpec1)
      aux1 = fieldChunkAuxD 6 1 car0
      red1 = Constr 1 [Constr 0 [I 0, I 0, trd tr1, I 6, I 1, car0, certRouteD 0]]
      gramRef = [mkGrammarCertRef et 6 scripts2]

      -- Accept 3: MidgardV1 empty payload (payload_length == 0)
      preSpecE = mkStage0Spec etEmpty
      ihE = mkInlineHashSpec 0 1 128 midgardPayloadEmpty (b224Initial 1)
      postSpecE = preSpecE {ssInlCnt = 1, ssPending = encodeInlineHashM ihE}
      trE = mkSsTransition etEmpty 10 (encodeSs28M preSpecE) (encodeSsPending postSpecE)
      carE = inlineCarriageD etEmpty.etScriptField
      auxE = fieldChunkAuxD 6 0 carE
      redE = Constr 1 [Constr 0 [I 0, I 0, trd trE, I 6, I 0, carE, walkRouteD]]

      -- Accept 4: Malformed script header -> Terminal Rejected WitnessScriptHeaderMalformed { script_index: 0 }
      preSpecM = mkStage0Spec etBadHdr
      preWorkM = encodeSs28M preSpecM
      preStM = mkSsState etBadHdr 10 preWorkM
      postStM = mkStage0RejectPost etBadHdr 10 0
      trM = (preStM, postStM, transitionD preWorkM (stateD postStM))
      carM = inlineCarriageD etBadHdr.etScriptField
      auxM = fieldChunkAuxD 6 0 carM
      redM = Constr 1 [Constr 0 [I 0, I 0, trd trM, I 6, I 0, carM, walkRouteD]]

      -- Accept 5: Forced source kind + RawRefCarriage
      preSpecF = mkStage0Spec etForced
      postSpecF = preSpecF {ssInlCnt = 2, ssPending = encodeInlineHashM ih0}
      trF = mkSsTransition etForced 10 (encodeSs28M preSpecF) (encodeSsPending postSpecF)
      carF = rawCarriageD 0
      auxF = fieldChunkAuxD 6 0 carF
      redF = Constr 1 [Constr 0 [I 0, I 0, trd trF, I 6, I 0, carF, walkRouteD]]
      rawRefF = [mkRawRefIn etForced.etScriptField]

      -- Rejects
      -- R1: wrong field_index (5 != 6)
      auxBadFi = fieldChunkAuxD 5 0 car0
      redBadFi = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 5, I 0, car0, walkRouteD]]

      -- R2: wrong item_index (1 != source_count 0)
      auxBadIi = fieldChunkAuxD 6 1 car0
      redBadIi = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 6, I 1, car0, walkRouteD]]

      -- R3: inline_source_count mismatch (3 != item_count 2)
      preBadInl = preSpec0 {ssInlCnt = 3}
      trBadInl = mkSsTransition et 10 (encodeSs28M preBadInl) (encodeSsPending postSpec0)
      redBadInl = Constr 1 [Constr 0 [I 0, I 0, trd trBadInl, I 6, I 0, car0, walkRouteD]]

      -- R4: non-empty receive_scan
      preBadRecv = preSpec0 {ssRecvScan = emptyReceiveSpec {rcvSrcCnt = 1}}
      trBadRecv = mkSsTransition et 10 (encodeSs28M preBadRecv) (encodeSsPending postSpec0)
      redBadRecv = Constr 1 [Constr 0 [I 0, I 0, trd trBadRecv, I 6, I 0, car0, walkRouteD]]

      -- R5: non-zero redeemer_count
      preBadRedCnt = preSpec0 {ssRedCnt = 1}
      trBadRedCnt = mkSsTransition et 10 (encodeSs28M preBadRedCnt) (encodeSsPending postSpec0)
      redBadRedCnt = Constr 1 [Constr 0 [I 0, I 0, trd trBadRedCnt, I 6, I 0, car0, walkRouteD]]

      -- R6: wrong claimed_successor.work_root
      trBadSucc = mkSsTransition et 10 (encodeSs28M preSpec0) (encodeSs28M preSpec0)
      redBadSucc = Constr 1 [Constr 0 [I 0, I 0, trd trBadSucc, I 6, I 0, car0, walkRouteD]]

      -- R7: wrong stage (stage 1)
      preBadSt = preSpec0 {ssStage = 1}
      trBadSt = mkSsTransition et 10 (encodeSs28M preBadSt) (encodeSsPending postSpec0)
      redBadSt = Constr 1 [Constr 0 [I 0, I 0, trd trBadSt, I 6, I 0, car0, walkRouteD]]

      -- R8: certified route with missing grammar cert ref input
      redMissingCert = Constr 1 [Constr 0 [I 0, I 0, trd tr1, I 6, I 1, car0, certRouteD 0]]

      -- R9: evidence_hash mismatch (wrong auxiliary in prepared datum)
      -- D1 trailing field
      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 6, I 0, car0, walkRouteD, I 99]]
   in validatorGroup
        ledger
        baseTitle
        sem4Params
        [ spendCase sem4Params "accepts walk route item 0 (Native, inl 0->2)" Accept (mkEarlySpendTx tr0 aux0 red0 [] [])
        , spendCase sem4Params "accepts certified route item 1 (PlutusV3)" Accept (mkEarlySpendTx tr1 aux1 red1 [] gramRef)
        , spendCase sem4Params "accepts MidgardV1 empty payload" Accept (mkEarlySpendTx trE auxE redE [] [])
        , spendCase sem4Params "accepts malformed header -> Rejected(9)" Accept (mkEarlySpendTx trM auxM redM [] [])
        , spendCase sem4Params "accepts forced source with RawRefCarriage" Accept (mkEarlySpendTx trF auxF redF [] rawRefF)
        , spendCase sem4Params "rejects wrong field_index" Reject (mkEarlySpendTx tr0 auxBadFi redBadFi [] [])
        , spendCase sem4Params "rejects wrong item_index" Reject (mkEarlySpendTx tr0 auxBadIi redBadIi [] [])
        , spendCase sem4Params "rejects inline_source_count mismatch" Reject (mkEarlySpendTx trBadInl aux0 redBadInl [] [])
        , spendCase sem4Params "rejects non-empty receive_scan" Reject (mkEarlySpendTx trBadRecv aux0 redBadRecv [] [])
        , spendCase sem4Params "rejects non-zero redeemer_count" Reject (mkEarlySpendTx trBadRedCnt aux0 redBadRedCnt [] [])
        , spendCase sem4Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc aux0 redBadSucc [] [])
        , spendCase sem4Params "rejects wrong stage (stage 1)" Reject (mkEarlySpendTx trBadSt aux0 redBadSt [] [])
        , spendCase sem4Params "rejects certified route without grammar cert ref" Reject (mkEarlySpendTx tr1 aux1 redMissingCert [] [])
        , spendCase sem4Params "rejects evidence_hash mismatch" Reject (mkEarlySpendTx tr0 noAuxD red0 [] [])
        , spendCase sem4Params "D1: trailing field on VerifyBegin" shapeOnlyAction (mkEarlySpendTx tr0 aux0 redTrail [] [])
        , spendCase sem4Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx tr0 aux0 red0 [siblingIn] [])
        ]

-- 2. script_sources_stage_zero_finish_semantic_v1 -----------------------------

stageZeroFinishTests :: Ledger -> TestTree
stageZeroFinishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_zero_finish_semantic_v1.main"
      etEmpty = mkEarlyTx 0 [] []
      etTwo = mkEarlyTx 0 [scriptItem0, scriptItem1] []
      etForcedEmpty = mkEarlyTx 1 [] []

      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      -- Accept 1: empty script witnesses
      preE = mkStage0Spec etEmpty
      postE = preE {ssStage = 1}
      trE = mkSsTransition etEmpty 10 (encodeSs28M preE) (encodeSs28M postE)

      -- Accept 2: 2 script witnesses complete
      peaks2 = buildPeaks [h32 0x10, h32 0x20]
      pre2 = (mkStage0Spec etTwo) {ssSrcCnt = 2, ssSrcPeaks = peaks2, ssInlCnt = 2}
      post2 = pre2 {ssStage = 1}
      tr2 = mkSsTransition etTwo 20 (encodeSs28M pre2) (encodeSs28M post2)

      -- Accept 3: forced source empty
      preF = mkStage0Spec etForcedEmpty
      postF = preF {ssStage = 1}
      trF = mkSsTransition etForcedEmpty 10 (encodeSs28M preF) (encodeSs28M postF)

      -- Reject 1: non-empty incomplete (srcCnt 1 < inlCnt 2)
      preIncomp = (mkStage0Spec etTwo) {ssSrcCnt = 1, ssSrcPeaks = buildPeaks [h32 0x10], ssInlCnt = 2}
      trIncomp = mkSsTransition etTwo 20 (encodeSs28M preIncomp) (encodeSs28M (preIncomp {ssStage = 1}))

      -- Reject 2: non-empty with inline_source_count == 0
      preZeroInl = mkStage0Spec etTwo
      trZeroInl = mkSsTransition etTwo 20 (encodeSs28M preZeroInl) (encodeSs28M (preZeroInl {ssStage = 1}))

      -- Reject 3: empty script witnesses with non-zero inline_source_count
      preEmptyNonZero = (mkStage0Spec etEmpty) {ssInlCnt = 1}
      trEmptyNonZero = mkSsTransition etEmpty 10 (encodeSs28M preEmptyNonZero) (encodeSs28M (preEmptyNonZero {ssStage = 1}))

      -- Reject 4: 29-item witness (pending present)
      ih0 = mkInlineHashSpec 0 2 0 nativePayload0 (b224Initial (toInteger (BS.length nativePayload0) + 1))
      prePend = pre2 {ssPending = encodeInlineHashM ih0}
      trPend = mkSsTransition etTwo 20 (encodeSsPending prePend) (encodeSs28M post2)

      -- Reject 5: non-empty observer_scan
      preBadObs = preE {ssObsScan = emptyObserverSpec {obsTotal = 1}}
      trBadObs = mkSsTransition etEmpty 10 (encodeSs28M preBadObs) (encodeSs28M (preBadObs {ssStage = 1}))

      -- Reject 6: malformed source_peaks frontier
      preBadPeaks = pre2 {ssSrcPeaks = [(0, h32 0x10)]}
      trBadPeaks = mkSsTransition etTwo 20 (encodeSs28M preBadPeaks) (encodeSs28M (preBadPeaks {ssStage = 1}))

      -- Reject 7: tampered successor work_root
      trBadSucc = mkSsTransition etEmpty 10 (encodeSs28M preE) (encodeSs28M (preE {ssStage = 2}))

      -- Reject 8: wrong stage (stage 1)
      trBadSt = mkSsTransition etEmpty 10 (encodeSs28M postE) (encodeSs28M (postE {ssStage = 2}))

      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd trE, I 77]]
   in validatorGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accepts empty script witnesses (stage 0->1)" Accept (mkEarlySpendTx trE noAuxD (mkRed trE) [] [])
        , spendCase sem2Params "accepts complete 2-script frontier (stage 0->1)" Accept (mkEarlySpendTx tr2 noAuxD (mkRed tr2) [] [])
        , spendCase sem2Params "accepts forced source empty scripts" Accept (mkEarlySpendTx trF noAuxD (mkRed trF) [] [])
        , spendCase sem2Params "rejects incomplete non-empty script scan" Reject (mkEarlySpendTx trIncomp noAuxD (mkRed trIncomp) [] [])
        , spendCase sem2Params "rejects non-empty scripts with inline_source_count=0" Reject (mkEarlySpendTx trZeroInl noAuxD (mkRed trZeroInl) [] [])
        , spendCase sem2Params "rejects empty scripts with inline_source_count>0" Reject (mkEarlySpendTx trEmptyNonZero noAuxD (mkRed trEmptyNonZero) [] [])
        , spendCase sem2Params "rejects 29-item witness with pending_source_cbor" Reject (mkEarlySpendTx trPend noAuxD (mkRed trPend) [] [])
        , spendCase sem2Params "rejects non-empty observer_scan" Reject (mkEarlySpendTx trBadObs noAuxD (mkRed trBadObs) [] [])
        , spendCase sem2Params "rejects malformed source_peaks frontier" Reject (mkEarlySpendTx trBadPeaks noAuxD (mkRed trBadPeaks) [] [])
        , spendCase sem2Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc noAuxD (mkRed trBadSucc) [] [])
        , spendCase sem2Params "rejects wrong stage (stage 1)" Reject (mkEarlySpendTx trBadSt noAuxD (mkRed trBadSt) [] [])
        , spendCase sem2Params "D1: trailing field on VerifyFinish" shapeOnlyAction (mkEarlySpendTx trE noAuxD redTrail [] [])
        , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx trE noAuxD (mkRed trE) [siblingIn] [])
        ]

-- 3. script_sources_stage_zero_hash_block_semantic_v1 -------------------------

stageZeroHashBlockTests :: Ledger -> TestTree
stageZeroHashBlockTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_zero_hash_block_semantic_v1.main"

      mkRed tr cp mNext =
        Constr 1 [Constr 0 [I 0, I 0, trd tr, cp, maybe (Constr 1 []) (\n -> Constr 0 [n]) mNext]]

      -- Accept 1: first block (cursor=0, prepends language_tag=0) single-chunk Native script
      et0 = mkEarlyTx 0 [scriptItem0] []
      hc0Init = b224Initial (toInteger (BS.length nativePayload0) + 1)
      blk0 = "\x00" <> nativePayload0
      hc0Next = b224StepBlock hc0Init blk0
      pre0 = (mkStage0Spec et0) {ssInlCnt = 1, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc0Init)}
      post0 = pre0 {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc0Next)}
      tr0 = mkSsTransition et0 11 (encodeSsPending pre0) (encodeSsPending post0)
      cp0 = head (chunkProofs 6 0 scriptItem0)
      aux0 = hashBlockAuxD cp0 Nothing

      -- Accept 2: second block (cursor=128) of 160-byte PlutusV3 payload (no language_tag prefix)
      et1 = mkEarlyTx 0 [scriptItem1] []
      hc1Init = b224Initial (toInteger (BS.length plutusV3Payload1) + 1)
      blk1_0 = "\x03" <> BS.take 127 plutusV3Payload1
      hc1AfterBlk0 = foldl (\c _ -> b224StepAdvance c) (b224StepBlock hc1Init blk1_0) [1 .. 13 :: Int] -- stage 0, cursor 128
      blk1_1 = BS.drop 127 plutusV3Payload1 -- 33 bytes
      hc1Next = b224StepBlock hc1AfterBlk0 blk1_1
      pre1 = (mkStage0Spec et1) {ssInlCnt = 1, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 3 plutusV3Payload1 hc1AfterBlk0)}
      post1 = pre1 {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 3 plutusV3Payload1 hc1Next)}
      tr1 = mkSsTransition et1 25 (encodeSsPending pre1) (encodeSsPending post1)
      cp1 = head (chunkProofs 6 0 scriptItem1)
      aux1 = hashBlockAuxD cp1 Nothing

      -- Accept 3: cross-chunk block! scriptItemLong (4200-byte payload -> 4205 bytes total -> 2 chunks).
      -- At cursor = 32 * 128 = 4096: item_cursor = payload_offset (5) + 4096 - 1 = 4100 > 4095 (chunk 1),
      -- wait: pick cursor = 31 * 128 = 3968! item_cursor = 5 + 3968 - 1 = 3972.
      -- offset = 3972, chunk0 len = 4095, available = 4095 - 3972 = 123 < 128 -> CROSSES CHUNK 0 -> CHUNK 1!
      etLong = mkEarlyTx 0 [scriptItemLong] []
      hcLong0 = b224Initial (toInteger (BS.length longPayload) + 1)
      fullLongMsg = "\x03" <> longPayload
      stepOneBlock hc off =
        let blk = BS.take 128 (BS.drop off fullLongMsg)
         in foldl (\c _ -> b224StepAdvance c) (b224StepBlock hc blk) [1 .. 13 :: Int]
      hcLongAt3968 = foldl (\c k -> stepOneBlock c (k * 128)) hcLong0 [0 .. 30]
      blkCross = BS.take 128 (BS.drop 3968 fullLongMsg)
      hcLongNext = b224StepBlock hcLongAt3968 blkCross
      preLong = (mkStage0Spec etLong) {ssInlCnt = 1, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 3 longPayload hcLongAt3968)}
      postLong = preLong {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 3 longPayload hcLongNext)}
      trLong = mkSsTransition etLong 50 (encodeSsPending preLong) (encodeSsPending postLong)
      longProofs = chunkProofs 6 0 scriptItemLong
      cpLong0 = longProofs !! 0
      cpLong1 = longProofs !! 1
      auxLong = hashBlockAuxD cpLong0 (Just cpLong1)

      -- Accept 4: empty payload (MidgardV1, payload_length = 0, total_length = 1, content_length = 0, 1-byte block "\x80")
      etEmptyP = mkEarlyTx 0 [scriptItemEmpty] []
      hcEInit = b224Initial 1
      hcENext = b224StepBlock hcEInit "\x80"
      preE = (mkStage0Spec etEmptyP) {ssInlCnt = 1, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 128 midgardPayloadEmpty hcEInit)}
      postE = preE {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 128 midgardPayloadEmpty hcENext)}
      trE = mkSsTransition etEmptyP 11 (encodeSsPending preE) (encodeSsPending postE)
      cpE = head (chunkProofs 6 0 scriptItemEmpty)
      auxE = hashBlockAuxD cpE Nothing

      -- Reject 1: hash_control stage is stageRound (not stageReady)
      preNotReady = pre0 {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc0Next)}
      trNotReady = mkSsTransition et0 12 (encodeSsPending preNotReady) (encodeSsPending post0)

      -- Reject 2: pending.source_index != frame.source_count
      preBadSrcIdx = (mkStage0Spec et0) {ssSrcCnt = 1, ssInlCnt = 2, ssPending = encodeInlineHashM (mkInlineHashSpec 0 2 0 nativePayload0 hc0Init)}
      trBadSrcIdx = mkSsTransition et0 11 (encodeSsPending preBadSrcIdx) (encodeSsPending post0)

      -- Reject 3: pending.inline_source_count != frame.inline_source_count
      preBadInlCnt = (mkStage0Spec et0) {ssInlCnt = 2, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc0Init)}
      trBadInlCnt = mkSsTransition et0 11 (encodeSsPending preBadInlCnt) (encodeSsPending post0)

      -- Reject 4: wrong chunk proof (different item's chunk proof)
      auxBadCp = hashBlockAuxD cp1 Nothing

      -- Reject 5: spurious Some(next_chunk_proof) when block does NOT cross chunk boundary
      auxSpuriousNext = hashBlockAuxD cp0 (Just cp0)

      -- Reject 6: missing next_chunk_proof when block DOES cross chunk boundary
      auxMissingNext = hashBlockAuxD cpLong0 Nothing

      -- Reject 7: tampered successor work_root
      trBadSucc = mkSsTransition et0 11 (encodeSsPending pre0) (encodeSsPending pre0)

      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr0, cp0, Constr 1 [], I 88]]
   in validatorGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accepts block 0 (cursor=0, Native, lang prefix)" Accept (mkEarlySpendTx tr0 aux0 (mkRed tr0 cp0 Nothing) [] [])
        , spendCase sem2Params "accepts block 1 (cursor=128, PlutusV3)" Accept (mkEarlySpendTx tr1 aux1 (mkRed tr1 cp1 Nothing) [] [])
        , spendCase sem2Params "accepts cross-chunk block (chunk 0 + chunk 1)" Accept (mkEarlySpendTx trLong auxLong (mkRed trLong cpLong0 (Just cpLong1)) [] [])
        , spendCase sem2Params "accepts empty payload (1-byte lang block)" Accept (mkEarlySpendTx trE auxE (mkRed trE cpE Nothing) [] [])
        , spendCase sem2Params "rejects hash_control not in stageReady" Reject (mkEarlySpendTx trNotReady aux0 (mkRed trNotReady cp0 Nothing) [] [])
        , spendCase sem2Params "rejects pending.source_index != source_count" Reject (mkEarlySpendTx trBadSrcIdx aux0 (mkRed trBadSrcIdx cp0 Nothing) [] [])
        , spendCase sem2Params "rejects pending.inline_source_count != frame" Reject (mkEarlySpendTx trBadInlCnt aux0 (mkRed trBadInlCnt cp0 Nothing) [] [])
        , spendCase sem2Params "rejects wrong chunk_proof" Reject (mkEarlySpendTx tr0 auxBadCp (mkRed tr0 cp1 Nothing) [] [])
        , spendCase sem2Params "rejects spurious next_chunk_proof on non-crossing block" Reject (mkEarlySpendTx tr0 auxSpuriousNext (mkRed tr0 cp0 (Just cp0)) [] [])
        , spendCase sem2Params "rejects missing next_chunk_proof on crossing block" Reject (mkEarlySpendTx trLong auxMissingNext (mkRed trLong cpLong0 Nothing) [] [])
        , spendCase sem2Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc aux0 (mkRed trBadSucc cp0 Nothing) [] [])
        , spendCase sem2Params "rejects evidence_hash mismatch" Reject (mkEarlySpendTx tr0 noAuxD (mkRed tr0 cp0 Nothing) [] [])
        , spendCase sem2Params "D1: trailing field on VerifyHashBlock" shapeOnlyAction (mkEarlySpendTx tr0 aux0 redTrail [] [])
        , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx tr0 aux0 (mkRed tr0 cp0 Nothing) [siblingIn] [])
        ]

-- 4. script_sources_stage_zero_hash_advance_semantic_v1 -----------------------

stageZeroHashAdvanceTests :: Ledger -> TestTree
stageZeroHashAdvanceTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_zero_hash_advance_semantic_v1.main"
      et0 = mkEarlyTx 0 [scriptItem0] []
      et1 = mkEarlyTx 0 [scriptItem1] []
      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      hc0Init = b224Initial (toInteger (BS.length nativePayload0) + 1)
      hc0Round0 = b224StepBlock hc0Init ("\x00" <> nativePayload0)
      hc0Round1 = b224StepAdvance hc0Round0
      hc0Round11 = foldl (\c _ -> b224StepAdvance c) hc0Round0 [1 .. 11 :: Int]
      hc0Finish = b224StepAdvance hc0Round11
      hc0Terminal = b224StepAdvance hc0Finish

      -- Multi-block: stageFinish -> stageReady (intermediate block)
      hc1Init = b224Initial (toInteger (BS.length plutusV3Payload1) + 1)
      hc1Round0 = b224StepBlock hc1Init ("\x03" <> BS.take 127 plutusV3Payload1)
      hc1Finish = foldl (\c _ -> b224StepAdvance c) hc1Round0 [1 .. 12 :: Int]
      hc1NextReady = b224StepAdvance hc1Finish

      mkTr et lang pay hcPre hcPost =
        let pre = (mkStage0Spec et) {ssInlCnt = 1, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 lang pay hcPre)}
            post = pre {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 lang pay hcPost)}
         in mkSsTransition et 12 (encodeSsPending pre) (encodeSsPending post)

      trR0 = mkTr et0 0 nativePayload0 hc0Round0 hc0Round1
      trR11 = mkTr et0 0 nativePayload0 hc0Round11 hc0Finish
      trFinTerm = mkTr et0 0 nativePayload0 hc0Finish hc0Terminal
      trFinReady = mkTr et1 3 plutusV3Payload1 hc1Finish hc1NextReady

      -- Rejects
      trFromReady = mkTr et0 0 nativePayload0 hc0Init hc0Round0
      trFromTerm = mkTr et0 0 nativePayload0 hc0Terminal hc0Terminal
      pre28 = mkStage0Spec et0
      trNoPend = mkSsTransition et0 12 (encodeSs28M pre28) (encodeSs28M pre28)
      preBadObs = (mkStage0Spec et0) {ssInlCnt = 1, ssObsScan = emptyObserverSpec {obsTotal = 1}, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc0Round0)}
      postBadObs = preBadObs {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc0Round1)}
      trBadObs = mkSsTransition et0 12 (encodeSsPending preBadObs) (encodeSsPending postBadObs)
      trBadSucc = mkTr et0 0 nativePayload0 hc0Round0 hc0Round0

      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd trR0, I 55]]
   in validatorGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accepts round 0 -> round 1" Accept (mkEarlySpendTx trR0 noAuxD (mkRed trR0) [] [])
        , spendCase sem2Params "accepts round 11 -> stageFinish" Accept (mkEarlySpendTx trR11 noAuxD (mkRed trR11) [] [])
        , spendCase sem2Params "accepts stageFinish -> stageTerminal (final block)" Accept (mkEarlySpendTx trFinTerm noAuxD (mkRed trFinTerm) [] [])
        , spendCase sem2Params "accepts stageFinish -> stageReady (intermediate block)" Accept (mkEarlySpendTx trFinReady noAuxD (mkRed trFinReady) [] [])
        , spendCase sem2Params "rejects stageReady (must use hash_block)" Reject (mkEarlySpendTx trFromReady noAuxD (mkRed trFromReady) [] [])
        , spendCase sem2Params "rejects stageTerminal (must use hash_terminal)" Reject (mkEarlySpendTx trFromTerm noAuxD (mkRed trFromTerm) [] [])
        , spendCase sem2Params "rejects 28-item witness (no pending)" Reject (mkEarlySpendTx trNoPend noAuxD (mkRed trNoPend) [] [])
        , spendCase sem2Params "rejects non-empty observer_scan" Reject (mkEarlySpendTx trBadObs noAuxD (mkRed trBadObs) [] [])
        , spendCase sem2Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc noAuxD (mkRed trBadSucc) [] [])
        , spendCase sem2Params "D1: trailing field on VerifyHashAdvance" shapeOnlyAction (mkEarlySpendTx trR0 noAuxD redTrail [] [])
        , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx trR0 noAuxD (mkRed trR0) [siblingIn] [])
        ]

-- 5. script_sources_stage_zero_hash_terminal_semantic_v1 ----------------------

stageZeroHashTerminalTests :: Ledger -> TestTree
stageZeroHashTerminalTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_zero_hash_terminal_semantic_v1.main"
      et2 = mkEarlyTx 0 [scriptItem0, scriptItem1] []
      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      -- Script 0 terminal
      hc0Init = b224Initial (toInteger (BS.length nativePayload0) + 1)
      hc0Term = foldl (\c _ -> b224StepAdvance c) (b224StepBlock hc0Init ("\x00" <> nativePayload0)) [1 .. 13 :: Int]
      hc0Finish = foldl (\c _ -> b224StepAdvance c) (b224StepBlock hc0Init ("\x00" <> nativePayload0)) [1 .. 12 :: Int]
      leaf0 = inlineSourceLeafHashM 0 0 (b224Digest hc0Term) (toInteger (BS.length scriptItem0)) (boundedCommitmentModel 6 0 scriptItem0)

      pre0 = (mkStage0Spec et2) {ssInlCnt = 2, ssPending = encodeInlineHashM (mkInlineHashSpec 0 2 0 nativePayload0 hc0Term)}
      post0 = (mkStage0Spec et2) {ssSrcCnt = 1, ssSrcPeaks = buildPeaks [leaf0], ssInlCnt = 2}
      tr0 = mkSsTransition et2 24 (encodeSsPending pre0) (encodeSs28M post0)

      -- Script 1 terminal (merges peak height 0 + height 0 -> height 1!)
      hc1Init = b224Initial (toInteger (BS.length plutusV3Payload1) + 1)
      hc1After0 = foldl (\c _ -> b224StepAdvance c) (b224StepBlock hc1Init ("\x03" <> BS.take 127 plutusV3Payload1)) [1 .. 13 :: Int]
      hc1Term = foldl (\c _ -> b224StepAdvance c) (b224StepBlock hc1After0 (BS.drop 127 plutusV3Payload1)) [1 .. 13 :: Int]
      leaf1 = inlineSourceLeafHashM 1 3 (b224Digest hc1Term) (toInteger (BS.length scriptItem1)) (boundedCommitmentModel 6 1 scriptItem1)

      pre1 = post0 {ssPending = encodeInlineHashM (mkInlineHashSpec 1 2 3 plutusV3Payload1 hc1Term)}
      post1 = (mkStage0Spec et2) {ssSrcCnt = 2, ssSrcPeaks = buildPeaks [leaf0, leaf1], ssInlCnt = 2}
      tr1 = mkSsTransition et2 52 (encodeSsPending pre1) (encodeSs28M post1)

      -- Rejects
      preNotTerm = (mkStage0Spec et2) {ssInlCnt = 2, ssPending = encodeInlineHashM (mkInlineHashSpec 0 2 0 nativePayload0 hc0Finish)}
      trNotTerm = mkSsTransition et2 24 (encodeSsPending preNotTerm) (encodeSs28M post0)

      trNoPend = mkSsTransition et2 24 (encodeSs28M (mkStage0Spec et2)) (encodeSs28M post0)

      preBadIdx = (mkStage0Spec et2) {ssSrcCnt = 1, ssSrcPeaks = buildPeaks [leaf0], ssInlCnt = 2, ssPending = encodeInlineHashM (mkInlineHashSpec 0 2 0 nativePayload0 hc0Term)}
      trBadIdx = mkSsTransition et2 24 (encodeSsPending preBadIdx) (encodeSs28M post1)

      preBadRecv = pre0 {ssRecvScan = emptyReceiveSpec {rcvSrcCnt = 1}}
      trBadRecv = mkSsTransition et2 24 (encodeSsPending preBadRecv) (encodeSs28M post0)

      trBadSucc = mkSsTransition et2 24 (encodeSsPending pre0) (encodeSs28M (post0 {ssSrcCnt = 2}))

      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 44]]
   in validatorGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accepts script 0 terminal (0->1, 29->28)" Accept (mkEarlySpendTx tr0 noAuxD (mkRed tr0) [] [])
        , spendCase sem2Params "accepts script 1 terminal (1->2, peak merge)" Accept (mkEarlySpendTx tr1 noAuxD (mkRed tr1) [] [])
        , spendCase sem2Params "rejects non-terminal hash_control (stageFinish)" Reject (mkEarlySpendTx trNotTerm noAuxD (mkRed trNotTerm) [] [])
        , spendCase sem2Params "rejects 28-item witness (no pending)" Reject (mkEarlySpendTx trNoPend noAuxD (mkRed trNoPend) [] [])
        , spendCase sem2Params "rejects pending.source_index != source_count" Reject (mkEarlySpendTx trBadIdx noAuxD (mkRed trBadIdx) [] [])
        , spendCase sem2Params "rejects non-empty receive_scan" Reject (mkEarlySpendTx trBadRecv noAuxD (mkRed trBadRecv) [] [])
        , spendCase sem2Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc noAuxD (mkRed trBadSucc) [] [])
        , spendCase sem2Params "D1: trailing field on VerifyHashTerminal" shapeOnlyAction (mkEarlySpendTx tr0 noAuxD redTrail [] [])
        , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx tr0 noAuxD (mkRed tr0) [siblingIn] [])
        ]

-- 6. script_sources_stage_one_finish_semantic_v1 ------------------------------

stageOneFinishTests :: Ledger -> TestTree
stageOneFinishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_one_finish_semantic_v1.main"
      etEmpty = mkEarlyTx 0 [] []
      etTwo = mkEarlyTx 0 [] [redeemerItem0, redeemerItem1]
      etForced = mkEarlyTx 1 [] []
      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      -- Accept 1: empty redeemers (stage 1 -> stage 2)
      preE = mkStage1Spec etEmpty
      postE = preE {ssStage = 2}
      trE = mkSsTransition etEmpty 30 (encodeSs28M preE) (encodeSs28M postE)

      -- Accept 2: 2 redeemers complete (stage 1 -> stage 2)
      rPeaks2 = buildPeaks [h32 0x51, h32 0x52]
      pre2 = (mkStage1Spec etTwo) {ssRedCnt = 2, ssRedPeaks = rPeaks2, ssRedTot = 2}
      post2 = pre2 {ssStage = 2}
      tr2 = mkSsTransition etTwo 40 (encodeSs28M pre2) (encodeSs28M post2)

      -- Accept 3: forced source empty redeemers
      preF = mkStage1Spec etForced
      postF = preF {ssStage = 2}
      trF = mkSsTransition etForced 30 (encodeSs28M preF) (encodeSs28M postF)

      -- Reject 1: non-empty redeemers incomplete (1 < 2)
      preIncomp = (mkStage1Spec etTwo) {ssRedCnt = 1, ssRedPeaks = buildPeaks [h32 0x51], ssRedTot = 2}
      trIncomp = mkSsTransition etTwo 40 (encodeSs28M preIncomp) (encodeSs28M (preIncomp {ssStage = 2}))

      -- Reject 2: empty redeemers with non-zero redeemer_count
      preEmptyNonZero = (mkStage1Spec etEmpty) {ssRedCnt = 1, ssRedTot = 1}
      trEmptyNonZero = mkSsTransition etEmpty 30 (encodeSs28M preEmptyNonZero) (encodeSs28M (preEmptyNonZero {ssStage = 2}))

      -- Reject 3: inline_source_count != source_count
      preBadInl = preE {ssInlCnt = 1}
      trBadInl = mkSsTransition etEmpty 30 (encodeSs28M preBadInl) (encodeSs28M (preBadInl {ssStage = 2}))

      -- Reject 4: non-empty receive_scan
      preBadRecv = preE {ssRecvScan = emptyReceiveSpec {rcvSrcCnt = 1}}
      trBadRecv = mkSsTransition etEmpty 30 (encodeSs28M preBadRecv) (encodeSs28M (preBadRecv {ssStage = 2}))

      -- Reject 5: bad resolution_schedule_hash length (31 bytes)
      preBadSched = preE {ssResSched = BS.replicate 31 0xdd}
      trBadSched = mkSsTransition etEmpty 30 (encodeSs28M preBadSched) (encodeSs28M (preBadSched {ssStage = 2}))

      -- Reject 6: malformed redeemer_peaks frontier
      preBadPeaks = pre2 {ssRedPeaks = [(0, h32 0x51)]}
      trBadPeaks = mkSsTransition etTwo 40 (encodeSs28M preBadPeaks) (encodeSs28M (preBadPeaks {ssStage = 2}))

      -- Reject 7: wrong stage (stage 0)
      preBadSt = preE {ssStage = 0}
      trBadSt = mkSsTransition etEmpty 30 (encodeSs28M preBadSt) (encodeSs28M postE)

      -- Reject 8: tampered successor work_root
      trBadSucc = mkSsTransition etEmpty 30 (encodeSs28M preE) (encodeSs28M (preE {ssStage = 3}))

      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd trE, I 33]]
   in validatorGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accepts empty redeemers (stage 1->2)" Accept (mkEarlySpendTx trE noAuxD (mkRed trE) [] [])
        , spendCase sem2Params "accepts complete 2-redeemer frontier (stage 1->2)" Accept (mkEarlySpendTx tr2 noAuxD (mkRed tr2) [] [])
        , spendCase sem2Params "accepts forced source empty redeemers" Accept (mkEarlySpendTx trF noAuxD (mkRed trF) [] [])
        , spendCase sem2Params "rejects incomplete non-empty redeemer scan" Reject (mkEarlySpendTx trIncomp noAuxD (mkRed trIncomp) [] [])
        , spendCase sem2Params "rejects empty redeemers with non-zero count" Reject (mkEarlySpendTx trEmptyNonZero noAuxD (mkRed trEmptyNonZero) [] [])
        , spendCase sem2Params "rejects inline_source_count != source_count" Reject (mkEarlySpendTx trBadInl noAuxD (mkRed trBadInl) [] [])
        , spendCase sem2Params "rejects non-empty receive_scan" Reject (mkEarlySpendTx trBadRecv noAuxD (mkRed trBadRecv) [] [])
        , spendCase sem2Params "rejects invalid resolution_schedule_hash length" Reject (mkEarlySpendTx trBadSched noAuxD (mkRed trBadSched) [] [])
        , spendCase sem2Params "rejects malformed redeemer_peaks frontier" Reject (mkEarlySpendTx trBadPeaks noAuxD (mkRed trBadPeaks) [] [])
        , spendCase sem2Params "rejects wrong stage (stage 0)" Reject (mkEarlySpendTx trBadSt noAuxD (mkRed trBadSt) [] [])
        , spendCase sem2Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc noAuxD (mkRed trBadSucc) [] [])
        , spendCase sem2Params "D1: trailing field on VerifyFinish" shapeOnlyAction (mkEarlySpendTx trE noAuxD redTrail [] [])
        , spendCase sem2Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx trE noAuxD (mkRed trE) [siblingIn] [])
        ]

-- 7. script_sources_stage_one_redeemer_semantic_v1 ----------------------------

stageOneRedeemerTests :: Ledger -> TestTree
stageOneRedeemerTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_stage_one_redeemer_semantic_v1.main"
      reds2 = [redeemerItem0, redeemerItem1]
      et = mkEarlyTx 0 [] reds2
      etForced = mkEarlyTx 1 [] reds2

      car = inlineCarriageD et.etRedeemerField
      aux = redeemerBeginAuxD car
      gramRef = [mkGrammarCertRef et 8 reds2]
      gramRefForced = [mkGrammarCertRef etForced 8 reds2]
      mkRed tr c idx = Constr 1 [Constr 0 [I 0, I 0, trd tr, c, I idx]]

      -- Accept 1: redeemer 0 (total 0 -> 2)
      pend0 = hashItemControlModel (mkInitRedSpec 0 2 redeemerItem0)
      pre0 = mkStage1Spec et
      post0 = pre0 {ssRedTot = 2, ssPending = pend0}
      tr0 = mkSsTransition et 31 (encodeSs28M pre0) (encodeSsPending post0)

      -- Accept 2: redeemer 1 (total already 2)
      leafR0 = redeemerItemLeafHashModel 0 (toInteger (BS.length redeemerItem0)) (boundedCommitmentModel 8 0 redeemerItem0)
      pend1 = hashItemControlModel (mkInitRedSpec 1 2 redeemerItem1)
      pre1 = (mkStage1Spec et) {ssRedCnt = 1, ssRedPeaks = buildPeaks [leafR0], ssRedTot = 2}
      post1 = pre1 {ssPending = pend1}
      tr1 = mkSsTransition et 45 (encodeSs28M pre1) (encodeSsPending post1)

      -- Accept 3: forced source redeemer 0
      preF = mkStage1Spec etForced
      postF = preF {ssRedTot = 2, ssPending = pend0}
      trF = mkSsTransition etForced 31 (encodeSs28M preF) (encodeSsPending postF)

      -- Reject 1: redeemer_total_count mismatch (3 != certified count 2)
      preBadTot = pre0 {ssRedTot = 3}
      trBadTot = mkSsTransition et 31 (encodeSs28M preBadTot) (encodeSsPending post0)

      -- Reject 2: inline_source_count != source_count
      preBadInl = pre0 {ssInlCnt = 1}
      trBadInl = mkSsTransition et 31 (encodeSs28M preBadInl) (encodeSsPending post0)

      -- Reject 3: non-empty receive_scan
      preBadRecv = pre0 {ssRecvScan = emptyReceiveSpec {rcvSrcCnt = 1}}
      trBadRecv = mkSsTransition et 31 (encodeSs28M preBadRecv) (encodeSsPending post0)

      -- Reject 4: bad resolution_schedule_hash length
      preBadSched = pre0 {ssResSched = BS.replicate 31 0xdd}
      trBadSched = mkSsTransition et 31 (encodeSs28M preBadSched) (encodeSsPending post0)

      -- Reject 5: wrong cert_ref_input_index / missing grammar cert
      -- Reject 6: wrong pre.transaction_id (fails verify_tx_proof_source_v1)
      (preSt0, postSt0, _) = tr0
      preBadTxId = preSt0 {stTxId = h32 0xee}
      trBadTxId = (preBadTxId, postSt0, transitionD (encodeSs28M pre0) (stateD postSt0))

      -- Reject 7: tampered successor work_root
      trBadSucc = mkSsTransition et 31 (encodeSs28M pre0) (encodeSsPending (post0 {ssPending = h32 0xfe}))

      redTrail = Constr 1 [Constr 0 [I 0, I 0, trd tr0, car, I 0, I 66]]
   in validatorGroup
        ledger
        baseTitle
        sem4Params
        [ spendCase sem4Params "accepts redeemer 0 (total 0->2, certified)" Accept (mkEarlySpendTx tr0 aux (mkRed tr0 car 0) [] gramRef)
        , spendCase sem4Params "accepts redeemer 1 (total already 2, certified)" Accept (mkEarlySpendTx tr1 aux (mkRed tr1 car 0) [] gramRef)
        , spendCase sem4Params "accepts forced source redeemer 0" Accept (mkEarlySpendTx trF aux (mkRed trF car 0) [] gramRefForced)
        , spendCase sem4Params "rejects redeemer_total_count mismatch" Reject (mkEarlySpendTx trBadTot aux (mkRed trBadTot car 0) [] gramRef)
        , spendCase sem4Params "rejects inline_source_count != source_count" Reject (mkEarlySpendTx trBadInl aux (mkRed trBadInl car 0) [] gramRef)
        , spendCase sem4Params "rejects non-empty receive_scan" Reject (mkEarlySpendTx trBadRecv aux (mkRed trBadRecv car 0) [] gramRef)
        , spendCase sem4Params "rejects invalid resolution_schedule_hash length" Reject (mkEarlySpendTx trBadSched aux (mkRed trBadSched car 0) [] gramRef)
        , spendCase sem4Params "rejects missing grammar cert reference input" Reject (mkEarlySpendTx tr0 aux (mkRed tr0 car 0) [] [])
        , spendCase sem4Params "rejects out-of-range cert_ref_input_index" Reject (mkEarlySpendTx tr0 aux (mkRed tr0 car 1) [] gramRef)
        , spendCase sem4Params "rejects mismatched pre.transaction_id" Reject (mkEarlySpendTx trBadTxId aux (mkRed trBadTxId car 0) [] gramRef)
        , spendCase sem4Params "rejects tampered successor work_root" Reject (mkEarlySpendTx trBadSucc aux (mkRed trBadSucc car 0) [] gramRef)
        , spendCase sem4Params "rejects evidence_hash mismatch" Reject (mkEarlySpendTx tr0 noAuxD (mkRed tr0 car 0) [] gramRef)
        , spendCase sem4Params "D1: trailing field on VerifyRedeemer" shapeOnlyAction (mkEarlySpendTx tr0 aux redTrail [] gramRef)
        , spendCase sem4Params "D2: same-name sibling thread refused" d2Defect (mkEarlySpendTx tr0 aux (mkRed tr0 car 0) [siblingIn] gramRef)
        ]

-- 8. Direct runtime tests of downstream & monolithic library exports ----------

evalScriptBool :: Script -> [Data] -> Bool
evalScriptBool sc args =
  case evalScript (applyArguments sc args) of
    (Right _, _, _) -> True
    (Left _, _, _) -> False

mkDoorBoolScript ::
  (forall s. MachineFieldDoor s -> Term s PData -> Term s PData -> Term s PData -> Term s PData -> Term s PBool) ->
  Script
mkDoorBoolScript fn =
  compiled $ plam $ \a b c d ->
    let door = MachineFieldDoor (pcon PNil) (pconstant certPolicy)
     in pif (fn door a b c d) (pcon PUnit) perror

mkPureBoolScript ::
  (forall s. Term s (PData :--> PData :--> PData :--> PData :--> PBool)) ->
  Script
mkPureBoolScript fn =
  compiled (plam $ \a b c d -> pif (fn # a # b # c # d) (pcon PUnit) perror)

libraryExportTests :: TestTree
libraryExportTests =
  testGroup
    "Direct library export checks (prefix, control_successor, monolithic stage 0/1/2)"
    [ testCase "pscriptSourcesStageZeroPrefixBeforeStage matches encoded prefix" $ do
        let et = mkEarlyTx 0 [] []
            spec = mkStage0Spec et
            full28 = encodeSs28M spec
            -- Verify prefix matches head of full28 up to stage byte 0x00
            sc2 = compiled $ plam $ \cD nD fullD ->
              plet (pscriptSourcesStageZeroPrefixBeforeStage # cD # (pasInt # nD)) $ \pref ->
                pif (psliceBS # 0 # (plengthBS # pref) # (pasByteStr # fullD) #== pref #&& psliceBS # (plengthBS # pref) # 1 # (pasByteStr # fullD) #== pconstant "\x00") (pcon PUnit) perror
        case evalScript (applyArguments sc2 [ssControlD spec, I 28, B full28]) of
          (Right _, _, _) -> pure ()
          (Left err, _, _) -> assertBool ("prefix mismatch: " <> show err) False
    , testCase "pscriptSourcesControlSuccessorIsExact accepts exact & rejects tampered" $ do
        let et = mkEarlyTx 0 [] []
            pre = mkStage0Spec et
            post = pre {ssStage = 1}
            (preSt, _, tr) = mkSsTransition et 10 (encodeSs28M pre) (encodeSs28M post)
            sc = compiled $ plam $ \a b c -> pif (pscriptSourcesControlSuccessorIsExact # a # b # c) (pcon PUnit) perror
        assertEqual "exact successor" True (evalScriptBool sc [stateD preSt, tr, ssControlD post])
        assertEqual "tampered successor" False (evalScriptBool sc [stateD preSt, tr, ssControlD pre])
    , testCase "pscriptSourcesStageZero covers empty finish, begin valid, malformed header, hash_block, advance, terminal, complete finish" $ do
        let sc0 = mkDoorBoolScript pscriptSourcesStageZero
            etE = mkEarlyTx 0 [] []
            preE = mkStage0Spec etE
            postE = preE {ssStage = 1}
            (preStE, _, trE) = mkSsTransition etE 10 (encodeSs28M preE) (encodeSs28M postE)
        assertEqual "stage0 empty finish" True (evalScriptBool sc0 [stateD preStE, trE, noAuxD, ssControlD preE])

        let et1 = mkEarlyTx 0 [scriptItem0] []
            hc0 = b224Initial (toInteger (BS.length nativePayload0) + 1)
            ih0 = mkInlineHashSpec 0 1 0 nativePayload0 hc0
            preBeg = mkStage0Spec et1
            postBeg = preBeg {ssInlCnt = 1, ssPending = encodeInlineHashM ih0}
            (preStB, _, trB) = mkSsTransition et1 10 (encodeSs28M preBeg) (encodeSsPending postBeg)
            auxBeg = fieldChunkAuxD 6 0 (inlineCarriageD et1.etScriptField)
        assertEqual "stage0 begin valid" True (evalScriptBool sc0 [stateD preStB, trB, auxBeg, ssControlD preBeg])

        let etBad = mkEarlyTx 0 [scriptItemMalformed] []
            preBad = mkStage0Spec etBad
            preStBad = mkSsState etBad 10 (encodeSs28M preBad)
            postStBad = mkStage0RejectPost etBad 10 0
            trBad = transitionD (encodeSs28M preBad) (stateD postStBad)
            auxBad = fieldChunkAuxD 6 0 (inlineCarriageD etBad.etScriptField)
        assertEqual "stage0 begin malformed header" True (evalScriptBool sc0 [stateD preStBad, trBad, auxBad, ssControlD preBad])

        let hc1 = b224StepBlock hc0 ("\x00" <> nativePayload0)
            preBlk = postBeg
            postBlk = preBlk {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc1)}
            (preStBlk, _, trBlk) = mkSsTransition et1 11 (encodeSsPending preBlk) (encodeSsPending postBlk)
            cp = head (chunkProofs 6 0 scriptItem0)
        assertEqual "stage0 hash_block" True (evalScriptBool sc0 [stateD preStBlk, trBlk, hashBlockAuxD cp Nothing, ssControlD preBlk])

        let hc2 = b224StepAdvance hc1
            postAdv = postBlk {ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hc2)}
            (preStAdv, _, trAdv) = mkSsTransition et1 12 (encodeSsPending postBlk) (encodeSsPending postAdv)
        assertEqual "stage0 hash_advance" True (evalScriptBool sc0 [stateD preStAdv, trAdv, noAuxD, ssControlD postBlk])

        let hcTerm = foldl (\c _ -> b224StepAdvance c) hc1 [1 .. 13 :: Int]
            leaf0 = inlineSourceLeafHashM 0 0 (b224Digest hcTerm) (toInteger (BS.length scriptItem0)) (boundedCommitmentModel 6 0 scriptItem0)
            preTerm = preBeg {ssInlCnt = 1, ssPending = encodeInlineHashM (mkInlineHashSpec 0 1 0 nativePayload0 hcTerm)}
            postTerm = preBeg {ssSrcCnt = 1, ssSrcPeaks = buildPeaks [leaf0], ssInlCnt = 1}
            (preStT, _, trT) = mkSsTransition et1 24 (encodeSsPending preTerm) (encodeSs28M postTerm)
        assertEqual "stage0 hash_terminal" True (evalScriptBool sc0 [stateD preStT, trT, noAuxD, ssControlD preTerm])

        let postComp = postTerm {ssStage = 1}
            (preStC, _, trC) = mkSsTransition et1 25 (encodeSs28M postTerm) (encodeSs28M postComp)
        assertEqual "stage0 complete finish" True (evalScriptBool sc0 [stateD preStC, trC, noAuxD, ssControlD postTerm])
    , testCase "pscriptSourcesStageOne covers empty finish, begin, invalid step, complete finish" $ do
        let sc1 = mkDoorBoolScript pscriptSourcesStageOne
            etE = mkEarlyTx 0 [] []
            preE = mkStage1Spec etE
            postE = preE {ssStage = 2}
            (preStE, _, trE) = mkSsTransition etE 30 (encodeSs28M preE) (encodeSs28M postE)
        assertEqual "stage1 empty finish" True (evalScriptBool sc1 [stateD preStE, trE, noAuxD, ssControlD preE])

        let et1 = mkEarlyTx 0 [] [redeemerItem0]
            initSpec = mkInitRedSpec 0 1 redeemerItem0
            pendH = hashItemControlModel initSpec
            preBeg = mkStage1Spec et1
            postBeg = preBeg {ssRedTot = 1, ssPending = pendH}
            (preStB, _, trB) = mkSsTransition et1 31 (encodeSs28M preBeg) (encodeSsPending postBeg)
            auxBeg = redeemerBeginAuxD (inlineCarriageD et1.etRedeemerField)
        assertEqual "stage1 begin" True (evalScriptBool sc1 [stateD preStB, trB, auxBeg, ssControlD preBeg])

        -- Stage 1 step invalid header -> RedeemerMalformed
        let badRedBytes = "\x81\x00" -- not a 4-element redeemer array
            etBad = mkEarlyTx 0 [] [badRedBytes]
            badInitSpec = mkInitRedSpec 0 1 badRedBytes
            preStepBad = (mkStage1Spec etBad) {ssRedTot = 1, ssPending = hashItemControlModel badInitSpec}
            preStBad = mkSsState etBad 32 (encodeSsPending preStepBad)
            postStBad = mkStage1RejectPost etBad 32 0
            trStepBad = transitionD (encodeSsPending preStepBad) (stateD postStBad)
            cpBad = head (chunkProofs 8 0 badRedBytes)
            witOpenHdr = itemWitnessD (Constr 0 []) (Just cpBad) Nothing
            auxStepBad = redeemerStepAuxD (itemCtrlD badInitSpec) witOpenHdr
        assertEqual "stage1 step invalid -> RedeemerMalformed" True (evalScriptBool sc1 [stateD preStBad, trStepBad, auxStepBad, ssControlD preStepBad])

        let leafR0 = redeemerItemLeafHashModel 0 (toInteger (BS.length redeemerItem0)) (boundedCommitmentModel 8 0 redeemerItem0)
            preDone = (mkStage1Spec et1) {ssRedCnt = 1, ssRedPeaks = buildPeaks [leafR0], ssRedTot = 1}
            postDone = preDone {ssStage = 2}
            (preStD, _, trD) = mkSsTransition et1 40 (encodeSs28M preDone) (encodeSs28M postDone)
        assertEqual "stage1 complete finish" True (evalScriptBool sc1 [stateD preStD, trD, noAuxD, ssControlD preDone])
    , testCase "pscriptSourcesStageTwo accepts valid handoff and rejects empty resolution_schedule_hash" $ do
        let sc2 = mkPureBoolScript pscriptSourcesStageTwo
            et = mkEarlyTx 0 [] []
            pre = mkStage2Spec et
            post = pre {ssStage = 3, ssReplayRem = pre.ssResSched}
            (preSt, _, tr) = mkSsTransition et 50 (encodeSs28M pre) (encodeSs28M post)
        assertEqual "stage2 valid" True (evalScriptBool sc2 [stateD preSt, tr, noAuxD, ssControlD pre])
        let preBad = pre {ssResSched = emptySchedHashModel}
            postBad = preBad {ssStage = 3, ssReplayRem = emptySchedHashModel}
            (preStB, _, trB) = mkSsTransition et 50 (encodeSs28M preBad) (encodeSs28M postBad)
        assertEqual "stage2 rejects empty schedule" False (evalScriptBool sc2 [stateD preStB, trB, noAuxD, ssControlD preBad])
    ]

trd :: (a, b, c) -> c
trd (_, _, x) = x
