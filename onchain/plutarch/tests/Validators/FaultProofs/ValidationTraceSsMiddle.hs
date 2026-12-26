{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for all 14 ScriptSources middle, output-proof, and
main validators (28 handlers `.withdraw`/`.spend` + `.else`) directly against
@onchain/aiken/plutus.json@, plus direct runtime checks of the monolithic
library exports in
"Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleStages":

* 8 withdraw yields (@script_sources_middle_yields_v1@):
  1. @stage_two_advance@
  2. @stage_three_replay@
  3. @stage_three_finish@
  4. @stage_four_begin@
  5. @stage_four_finish@
  6. @stage_six_begin_policy@
  7. @stage_six_fold_asset@
  8. @stage_six_finish@
* 6 @P137@ spend validators:
  9. @script_sources_v1.main@
  10. @script_sources_non_output_semantic_v1.main@
  11. @script_sources_output_proof_begin_semantic_v1.main@
  12. @script_sources_output_proof_step_semantic_v1.main@
  13. @script_sources_output_proof_finalize_semantic_v1.main@
  14. @script_sources_output_proof_finish_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceSsMiddle (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Kernels.LoProof1Model (
  baseAddrFixture,
  boundedItemCommitmentM,
  entProtAddr,
  noRefFixture,
  optD,
  smallRefFixture,
  smallRefOutput,
  sumD,
  withAllFacts,
 )
import Kernels.VmSsRedeemerModel (
  boundedCommitmentModel,
  chunkProofsForItem,
  defBytes,
 )
import Kernels.VmWitness1Model (
  StateSpec (..),
  buildPeaks,
  cborInt,
  emptySchedHashModel,
  h28,
  h32,
  schedNodeHashModel,
  stateD,
  transitionD,
 )
import Kernels.VmWitness2Model (
  MintFoldSpec (..),
  ReceiveSpec (..),
  SsSpec (..),
  emptyMintFoldSpec,
  emptyReceiveSpec,
  encodeSs28M,
  encodeSsOutputProofM,
  receiveD,
  ssControlD,
 )
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.ScriptSourcesMiddleStages (
  pmpfHas,
  pprotectedOutputAuthorization,
  preceiveSourceSuccessor,
  pscriptSourcesOutputProofBegin,
  pscriptSourcesStageFour,
  pscriptSourcesStageSix,
  pscriptSourcesStageThree,
 )
import Midgard.FaultProof.ValidationTrace.Core (pconstrTag, phaseTerminal)
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)
import Testing.Differential (Case, Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..))
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  certPolicy,
  d2Defect,
  elseCases,
  emptySignerProofD,
  fieldChunkAuxD,
  inlineCarriageD,
  membershipProofD,
  mkRawRefIn,
  noAuxD,
  noSignerProofD,
  ownH,
  priorRoot,
  proverVkh,
  rawCarriageD,
  res0H,
  res1H,
  shapeOnlyAction,
  siblingIn,
  signerFrontierCommitment,
  spendCase,
 )
import Validators.FaultProofs.ValidationTraceSsEarlyModel (
  certRouteD,
  redeemerBeginAuxD,
  sem2Params,
  walkRouteD,
 )
import Validators.FaultProofs.ValidationTraceSsMiddleModel (
  MiddleTx (..),
  auth3Params,
  ctx0Cbor,
  encodeInitialLopCtrlM,
  frontierMembershipSiblings,
  l17Redundant,
  lopBeginAuxD,
  lopDescRoleName,
  lopFinalizeAuxD,
  lopScalarIntAttestRole,
  lopStageRoleName,
  lopStepAuxD,
  midYield1Params,
  midYield3Params,
  middleRoleName,
  mintAssetAuxD,
  mintAssetLeafHashM,
  mkAuthSpendTx,
  mkCustomAddrTerminalFixture,
  mkMidGrammarCertRef,
  mkMidRejectPost,
  mkMidRejectPostWithCtx,
  mkMidSpendTx,
  mkMidStageSpec,
  mkMidState,
  mkMidStateWithCtx,
  mkMidTransition,
  mkMidTransitionWithCtx,
  mkMidTransitionWithRoot,
  mkMiddleTx,
  mkMiddleYieldTx,
  mkMintPolicyItem,
  mkPrepareSpendTx,
  mkYieldRefIn,
  outputDescriptorLeafHashM,
  outputItemLeafHashM,
  prep2Params,
  purposeLeafHashM,
  referenceSourceLeafHashM,
  replayAuxD,
  resolvedContextItemLeafHashM,
  rewardCase,
  withFactsM,
  yieldElseCases,
  yieldH0,
  yieldH1,
  yieldRef0,
  yieldRef1,
 )

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ScriptSources middle / output-proof / main (14 validators / 28 handlers + library exports)"
    [ stageTwoAdvanceTests ledger
    , stageThreeReplayTests ledger
    , stageThreeFinishTests ledger
    , stageFourBeginTests ledger
    , stageFourFinishTests ledger
    , stageSixBeginPolicyTests ledger
    , stageSixFoldAssetTests ledger
    , stageSixFinishTests ledger
    , scriptSourcesPrepareTests ledger
    , nonOutputSemanticTests ledger
    , outputProofBeginTests ledger
    , outputProofStepTests ledger
    , outputProofFinalizeTests ledger
    , outputProofFinishTests ledger
    , libraryExportTests
    ]

-- Group helpers ---------------------------------------------------------------

yieldGroup ::
  Ledger ->
  Text ->
  [Data] ->
  [Case] ->
  TestTree
yieldGroup ledger baseTitle ps wdrlCases =
  testGroup
    (show baseTitle)
    [ differentialPort ledger (baseTitle <> ".withdraw") wdrlCases
    , differentialPort ledger (baseTitle <> ".else") (yieldElseCases ps)
    ]

spendGroup ::
  Ledger ->
  Text ->
  [Data] ->
  [Case] ->
  TestTree
spendGroup ledger baseTitle ps spendCases =
  testGroup
    (show baseTitle)
    [ differentialPort ledger (baseTitle <> ".spend") spendCases
    , differentialPort ledger (baseTitle <> ".else") (elseCases ps)
    ]

trd :: (a, b, c) -> c
trd (_, _, c) = c

-- Shared fixtures -------------------------------------------------------------

out0Bytes, out1Bytes :: ByteString
out0Bytes = SF.outputItem False False 0 (h28 0x21)
out1Bytes = SF.outputItem True True 0 (h28 0x22)

polId0, polId1 :: ByteString
polId0 = h28 0x31
polId1 = h28 0x32

pol0Item, pol1Item, polLimitItem, polZeroQtyItem :: ByteString
pol0Item = mkMintPolicyItem polId0 [("alpha", 5), ("beta", -3)]
pol1Item = mkMintPolicyItem polId1 [("gamma", 10)]
polLimitItem = mkMintPolicyItem polId0 [("tok", 1)]
polZeroQtyItem = mkMintPolicyItem polId0 [("zero", 0)]

inKey0, inKey1 :: ByteString
inKey0 = SF.inputItem (h32 0x11) 0
inKey1 = SF.inputItem (h32 0x22) 1

chunkProofs :: Integer -> Integer -> ByteString -> [Data]
chunkProofs fi ii bs = snd (chunkProofsForItem fi ii bs)

-- 1. stage_two_advance --------------------------------------------------------

stageTwoAdvanceTests :: Ledger -> TestTree
stageTwoAdvanceTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_two_advance"
      mt = mkMiddleTx 0 [out0Bytes] []
      mtForced = mkMiddleTx 1 [out0Bytes] []
      pre = mkMidStageSpec mt 2
      post = pre {ssStage = 3, ssReplayRem = pre.ssResSched}
      tr = mkMidTransition mt 10 (encodeSs28M pre) (encodeSs28M post)

      preF = mkMidStageSpec mtForced 2
      postF = preF {ssStage = 3, ssReplayRem = preF.ssResSched}
      trF = mkMidTransition mtForced 10 (encodeSs28M preF) (encodeSs28M postF)

      trBadStage = mkMidTransition mt 10 (encodeSs28M pre {ssStage = 3}) (encodeSs28M post)
      trEmptySched = mkMidTransition mt 10 (encodeSs28M pre {ssResSched = emptySchedHashModel}) (encodeSs28M post)
      trNonEmptyRem = mkMidTransition mt 10 (encodeSs28M pre {ssReplayRem = h32 0xee}) (encodeSs28M post)
      trZeroResIn = mkMidTransition mt 10 (encodeSs28M pre {ssResInCnt = 0}) (encodeSs28M post)
      trBadPost = mkMidTransition mt 10 (encodeSs28M pre) (encodeSs28M post {ssStage = 4})
   in yieldGroup
        ledger
        baseTitle
        midYield1Params
        [ rewardCase midYield1Params "accept: normal tx stage 2 -> 3" Accept (mkMiddleYieldTx ownH tr noAuxD 0 (I 0) [])
        , rewardCase midYield1Params "accept: forced tx stage 2 -> 3" Accept (mkMiddleYieldTx ownH trF noAuxD 0 (I 0) [])
        , rewardCase midYield1Params "reject: wrong stage (3 != 2)" Reject (mkMiddleYieldTx ownH trBadStage noAuxD 0 (I 0) [])
        , rewardCase midYield1Params "reject: empty resolution_schedule_hash" Reject (mkMiddleYieldTx ownH trEmptySched noAuxD 0 (I 0) [])
        , rewardCase midYield1Params "reject: non-empty replay_remaining" Reject (mkMiddleYieldTx ownH trNonEmptyRem noAuxD 0 (I 0) [])
        , rewardCase midYield1Params "reject: resolved_input_count == 0" Reject (mkMiddleYieldTx ownH trZeroResIn noAuxD 0 (I 0) [])
        , rewardCase midYield1Params "reject: wrong yield role index (1 != 0)" Reject (mkMiddleYieldTx ownH tr noAuxD 1 (I 0) [])
        , rewardCase midYield1Params "reject: wrong auxiliary tag" Reject (mkMiddleYieldTx ownH tr (Constr 1 []) 0 (I 0) [])
        , rewardCase midYield1Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost noAuxD 0 (I 0) [])
        ]

-- 2. stage_three_replay -------------------------------------------------------

stageThreeReplayTests :: Ledger -> TestTree
stageThreeReplayTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_replay"
      mt = mkMiddleTx 0 [out0Bytes] []

      -- Accept 1: spend input (srcKind = 0) at protected script addr with PlutusV3 ref script
      (_, _, _, _, refDescCbor, _, refDigest, _) = smallRefFixture
      (refComm, _, _) = boundedItemCommitmentM 2 0 (BS.drop 38 smallRefOutput)
      root1 = SF.singleLeafRoot inKey0 refDescCbor
      sched1 = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      pre1 = (mkMidStageSpec mt 3) {ssReplayRem = sched1}
      srcLeaf1 = referenceSourceLeafHashM inKey0 3 refDigest 6 refComm
      purpLeaf1 = purposeLeafHashM 0 0 (BS.drop 1 entProtAddr) inKey0
      resLeaf1 = resolvedContextItemLeafHashM 0 0 inKey0 refDescCbor
      post1 =
        pre1
          { ssResPeaks = buildPeaks [resLeaf1]
          , ssSrcCnt = 1
          , ssSrcPeaks = buildPeaks [srcLeaf1]
          , ssReplayCur = 1
          , ssReplayRem = emptySchedHashModel
          , ssSpendIdx = 1
          , ssPurpCnt = 1
          , ssPurpPeaks = buildPeaks [purpLeaf1]
          }
      tr1 = mkMidTransitionWithRoot mt root1 10 (encodeSs28M pre1) (encodeSs28M post1)
      aux1 = replayAuxD 0 0 inKey0 emptySchedHashModel refDescCbor [] []

      -- Accept 2: reference input (srcKind = 1) at unprotected pubkey addr with no ref script
      (_, _, _, _, baseDescCbor, _) = baseAddrFixture
      root2 = SF.singleLeafRoot inKey1 baseDescCbor
      sched2 = schedNodeHashModel 1 0 inKey1 emptySchedHashModel
      pre2 = (mkMidStageSpec mt 3) {ssReplayRem = sched2}
      resLeaf2 = resolvedContextItemLeafHashM 1 0 inKey1 baseDescCbor
      post2 =
        pre2
          { ssResPeaks = buildPeaks [resLeaf2]
          , ssReplayCur = 1
          , ssReplayRem = emptySchedHashModel
          }
      tr2 = mkMidTransitionWithRoot mt root2 10 (encodeSs28M pre2) (encodeSs28M post2)
      aux2 = replayAuxD 1 0 inKey1 emptySchedHashModel baseDescCbor [] []

      -- Rejects
      trBadSched = mkMidTransitionWithRoot mt root1 10 (encodeSs28M pre1 {ssReplayRem = h32 0xee}) (encodeSs28M post1)
      trBadRoot = mkMidTransitionWithRoot mt (h32 0x99) 10 (encodeSs28M pre1) (encodeSs28M post1)
      trEmptyRem = mkMidTransitionWithRoot mt root1 10 (encodeSs28M pre1 {ssReplayRem = emptySchedHashModel}) (encodeSs28M post1)
      trBadPost = mkMidTransitionWithRoot mt root1 10 (encodeSs28M pre1) (encodeSs28M post1 {ssSpendIdx = 2})
   in yieldGroup
        ledger
        baseTitle
        midYield1Params
        [ rewardCase midYield1Params "accept: spend input script addr + PlutusV3 ref script" Accept (mkMiddleYieldTx ownH tr1 aux1 1 (I 0) [])
        , rewardCase midYield1Params "accept: ref input pubkey addr + no ref script" Accept (mkMiddleYieldTx ownH tr2 aux2 1 (I 0) [])
        , rewardCase midYield1Params "reject: schedule node hash mismatch" Reject (mkMiddleYieldTx ownH trBadSched aux1 1 (I 0) [])
        , rewardCase midYield1Params "reject: MPF proof root mismatch" Reject (mkMiddleYieldTx ownH trBadRoot aux1 1 (I 0) [])
        , rewardCase midYield1Params "reject: empty replay_remaining" Reject (mkMiddleYieldTx ownH trEmptyRem aux1 1 (I 0) [])
        , rewardCase midYield1Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost aux1 1 (I 0) [])
        ]

-- 3. stage_three_finish -------------------------------------------------------

stageThreeFinishTests :: Ledger -> TestTree
stageThreeFinishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_three_finish"
      mt = mkMiddleTx 0 [out0Bytes] []
      pre = mkMidStageSpec mt 3
      post = pre {ssStage = 4}
      tr = mkMidTransition mt 10 (encodeSs28M pre) (encodeSs28M post)
      trNonEmpty = mkMidTransition mt 10 (encodeSs28M pre {ssReplayRem = h32 0xaa}) (encodeSs28M post)
      trBadStage = mkMidTransition mt 10 (encodeSs28M pre {ssStage = 4}) (encodeSs28M post)
      trBadPost = mkMidTransition mt 10 (encodeSs28M pre) (encodeSs28M post {ssStage = 5})
   in yieldGroup
        ledger
        baseTitle
        midYield1Params
        [ rewardCase midYield1Params "accept: empty replay_remaining 3 -> 4" Accept (mkMiddleYieldTx ownH tr noAuxD 2 (I 0) [])
        , rewardCase midYield1Params "reject: non-empty replay_remaining" Reject (mkMiddleYieldTx ownH trNonEmpty noAuxD 2 (I 0) [])
        , rewardCase midYield1Params "reject: wrong stage (4 != 3)" Reject (mkMiddleYieldTx ownH trBadStage noAuxD 2 (I 0) [])
        , rewardCase midYield1Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost noAuxD 2 (I 0) [])
        ]

-- 4. stage_four_begin ---------------------------------------------------------

stageFourBeginTests :: Ledger -> TestTree
stageFourBeginTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_begin"
      outs2 = [out0Bytes, out1Bytes]
      mt = mkMiddleTx 0 outs2 []
      mtForced = mkMiddleTx 1 outs2 []
      mtEmpty = mkMiddleTx 0 [] []

      leaf0 = outputItemLeafHashM 0 (toInteger (BS.length out0Bytes)) (boundedCommitmentModel 2 0 out0Bytes)
      leaf1 = outputItemLeafHashM 1 (toInteger (BS.length out1Bytes)) (boundedCommitmentModel 2 1 out1Bytes)

      -- Accept 1: walk route, item 0 (outTot 0 -> 2, outCnt 0 -> 1)
      pre0 = mkMidStageSpec mt 4
      post0 = pre0 {ssOutCnt = 1, ssOutPeaks = buildPeaks [leaf0], ssOutTot = 2}
      tr0 = mkMidTransition mt 10 (encodeSs28M pre0) (encodeSs28M post0)
      aux0 = redeemerBeginAuxD (inlineCarriageD mt.mtOutputsField)

      -- Accept 2: certified route, item 1 (outTot 2, outCnt 1 -> 2)
      pre1 = post0
      post1 = pre1 {ssOutCnt = 2, ssOutPeaks = buildPeaks [leaf0, leaf1]}
      tr1 = mkMidTransition mt 11 (encodeSs28M pre1) (encodeSs28M post1)
      gramRef = [mkMidGrammarCertRef mt 2 outs2]

      -- Accept 3: forced source kind + RawRefCarriage
      preF = mkMidStageSpec mtForced 4
      postF = preF {ssOutCnt = 1, ssOutPeaks = buildPeaks [leaf0], ssOutTot = 2}
      trF = mkMidTransition mtForced 10 (encodeSs28M preF) (encodeSs28M postF)
      auxF = redeemerBeginAuxD (rawCarriageD 0)
      rawRef = [mkRawRefIn mtForced.mtOutputsField]

      -- Rejects
      preE = mkMidStageSpec mtEmpty 4
      trEmpty = mkMidTransition mtEmpty 10 (encodeSs28M preE) (encodeSs28M preE {ssOutCnt = 1})
      auxE = redeemerBeginAuxD (inlineCarriageD mtEmpty.mtOutputsField)
      trDone = mkMidTransition mt 12 (encodeSs28M post1) (encodeSs28M post1)
      trBadTot = mkMidTransition mt 10 (encodeSs28M pre0 {ssOutTot = 3}) (encodeSs28M post0 {ssOutTot = 3})
      trBadRecv = mkMidTransition mt 10 (encodeSs28M pre0 {ssRecvScan = emptyReceiveSpec {rcvSrcCnt = 1}}) (encodeSs28M post0)
      trBadCur = mkMidTransition mt 10 (encodeSs28M pre0 {ssOutCur = 1}) (encodeSs28M post0 {ssOutCur = 1})
      trBadPost = mkMidTransition mt 10 (encodeSs28M pre0) (encodeSs28M post0 {ssOutTot = 3})
   in yieldGroup
        ledger
        baseTitle
        midYield3Params
        [ rewardCase midYield3Params "accept: walk route item 0 (0 -> 2)" Accept (mkMiddleYieldTx ownH tr0 aux0 3 walkRouteD [])
        , rewardCase midYield3Params "accept: certified route item 1 (2/2)" Accept (mkMiddleYieldTx ownH tr1 aux0 3 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "accept: forced tx + RawRefCarriage" Accept (mkMiddleYieldTx ownH trF auxF 3 walkRouteD rawRef)
        , rewardCase midYield3Params "reject: empty outputs field" Reject (mkMiddleYieldTx ownH trEmpty auxE 3 walkRouteD [])
        , rewardCase midYield3Params "reject: already complete (outCnt == outTot)" Reject (mkMiddleYieldTx ownH trDone aux0 3 walkRouteD [])
        , rewardCase midYield3Params "reject: outTot mismatch (3 != 2)" Reject (mkMiddleYieldTx ownH trBadTot aux0 3 walkRouteD [])
        , rewardCase midYield3Params "reject: non-empty receive_scan" Reject (mkMiddleYieldTx ownH trBadRecv aux0 3 walkRouteD [])
        , rewardCase midYield3Params "reject: non-zero output_cursor" Reject (mkMiddleYieldTx ownH trBadCur aux0 3 walkRouteD [])
        , rewardCase midYield3Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost aux0 3 walkRouteD [])
        ]

-- 5. stage_four_finish --------------------------------------------------------

stageFourFinishTests :: Ledger -> TestTree
stageFourFinishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_four_finish"
      mtEmpty = mkMiddleTx 0 [] []
      mt2 = mkMiddleTx 0 [out0Bytes, out1Bytes] []
      leaf0 = outputItemLeafHashM 0 (toInteger (BS.length out0Bytes)) (boundedCommitmentModel 2 0 out0Bytes)
      leaf1 = outputItemLeafHashM 1 (toInteger (BS.length out1Bytes)) (boundedCommitmentModel 2 1 out1Bytes)

      preE = mkMidStageSpec mtEmpty 4
      trE = mkMidTransition mtEmpty 10 (encodeSs28M preE) (encodeSs28M preE {ssStage = 5})

      pre2 = (mkMidStageSpec mt2 4) {ssOutCnt = 2, ssOutPeaks = buildPeaks [leaf0, leaf1], ssOutTot = 2}
      tr2 = mkMidTransition mt2 10 (encodeSs28M pre2) (encodeSs28M pre2 {ssStage = 5})

      trIncomp = mkMidTransition mt2 10 (encodeSs28M pre2 {ssOutCnt = 1}) (encodeSs28M pre2 {ssOutCnt = 1, ssStage = 5})
      trBadCur = mkMidTransition mt2 10 (encodeSs28M pre2 {ssOutCur = 1}) (encodeSs28M pre2 {ssOutCur = 1, ssStage = 5})
      trBadRecv = mkMidTransition mt2 10 (encodeSs28M pre2 {ssRecvScan = emptyReceiveSpec {rcvCnt = 1}}) (encodeSs28M pre2 {ssStage = 5})
      trEmptyBadTot = mkMidTransition mtEmpty 10 (encodeSs28M preE {ssOutTot = 1}) (encodeSs28M preE {ssOutTot = 1, ssStage = 5})
      trBadPost = mkMidTransition mt2 10 (encodeSs28M pre2) (encodeSs28M pre2 {ssStage = 6})
   in yieldGroup
        ledger
        baseTitle
        midYield1Params
        [ rewardCase midYield1Params "accept: empty outputs 4 -> 5" Accept (mkMiddleYieldTx ownH trE noAuxD 4 (I 0) [])
        , rewardCase midYield1Params "accept: complete 2-output frontier 4 -> 5" Accept (mkMiddleYieldTx ownH tr2 noAuxD 4 (I 0) [])
        , rewardCase midYield1Params "reject: incomplete output frontier" Reject (mkMiddleYieldTx ownH trIncomp noAuxD 4 (I 0) [])
        , rewardCase midYield1Params "reject: non-zero output_cursor" Reject (mkMiddleYieldTx ownH trBadCur noAuxD 4 (I 0) [])
        , rewardCase midYield1Params "reject: non-empty receive_scan" Reject (mkMiddleYieldTx ownH trBadRecv noAuxD 4 (I 0) [])
        , rewardCase midYield1Params "reject: empty outputs with non-zero total" Reject (mkMiddleYieldTx ownH trEmptyBadTot noAuxD 4 (I 0) [])
        , rewardCase midYield1Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost noAuxD 4 (I 0) [])
        ]

-- 6. stage_six_begin_policy ---------------------------------------------------

stageSixBeginPolicyTests :: Ledger -> TestTree
stageSixBeginPolicyTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_begin_policy"
      mints2 = [pol0Item, pol1Item]
      mt = mkMiddleTx 0 [out0Bytes] mints2
      mtLim = mkMiddleTx 0 [out0Bytes] [polLimitItem]
      gramRef = [mkMidGrammarCertRef mt 5 mints2]
      gramRefLim = [mkMidGrammarCertRef mtLim 5 [polLimitItem]]

      -- Accept 1: certified route, policy 0 of 2 (polCnt -1 -> 2)
      pre0 = mkMidStageSpec mt 6
      purpLeaf0 = purposeLeafHashM 1 0 polId0 polId0
      fold0 =
        emptyMintFoldSpec
          { mfPolCnt = 2
          , mfPolCur = 0
          , mfActPol = polId0
          , mfItemLen = toInteger (BS.length pol0Item)
          , mfItemComm = boundedCommitmentModel 5 0 pol0Item
          , mfItemCur = 32 -- "\x82\x58\x1c" (3) + 28B polId + "\xa2" (1)
          , mfAssetsRem = 2
          }
      post0 = pre0 {ssPurpCnt = 1, ssPurpPeaks = buildPeaks [purpLeaf0], ssMintFold = fold0}
      tr0 = mkMidTransition mt 10 (encodeSs28M pre0) (encodeSs28M post0)
      car0 = inlineCarriageD mt.mtMintField
      aux0 = fieldChunkAuxD 5 0 car0

      -- Accept 2: certified route, policy 1 of 2 (strictly ascending polId0 < polId1)
      pre1 =
        pre0
          { ssPurpCnt = 1
          , ssPurpPeaks = buildPeaks [purpLeaf0]
          , ssMintFold = emptyMintFoldSpec {mfPolCnt = 2, mfPolCur = 1, mfPrevPol = polId0}
          }
      purpLeaf1 = purposeLeafHashM 1 1 polId1 polId1
      fold1 =
        pre1.ssMintFold
          { mfActPol = polId1
          , mfItemLen = toInteger (BS.length pol1Item)
          , mfItemComm = boundedCommitmentModel 5 1 pol1Item
          , mfItemCur = 32
          , mfAssetsRem = 1
          }
      post1 = pre1 {ssPurpCnt = 2, ssPurpPeaks = buildPeaks [purpLeaf0, purpLeaf1], ssMintFold = fold1}
      tr1 = mkMidTransition mt 12 (encodeSs28M pre1) (encodeSs28M post1)
      aux1 = fieldChunkAuxD 5 1 car0

      -- Accept 3: MintDeclaredAssetLimit (tag 30) when asset_count + declared > 16384
      preLim = (mkMidStageSpec mtLim 6) {ssMintFold = emptyMintFoldSpec {mfAssetCnt = 16_384}}
      preLimWork = encodeSs28M preLim
      preLimSt = mkMidState mtLim 10 preLimWork
      postLimSt = mkMidRejectPost mtLim priorRoot 10 (Constr 30 [I 0])
      trLim = (preLimSt, postLimSt, transitionD preLimWork (stateD postLimSt))
      auxLim = fieldChunkAuxD 5 0 (inlineCarriageD mtLim.mtMintField)

      -- Rejects
      auxBadFi = fieldChunkAuxD 2 0 car0
      auxBadIi = fieldChunkAuxD 5 1 car0
      preBadOrd = pre1 {ssMintFold = pre1.ssMintFold {mfPrevPol = polId1}}
      postBadOrd = post1 {ssMintFold = fold1 {mfPrevPol = polId1}}
      trBadOrd = mkMidTransition mt 12 (encodeSs28M preBadOrd) (encodeSs28M postBadOrd)
      preActive = pre0 {ssMintFold = fold0}
      trActive = mkMidTransition mt 10 (encodeSs28M preActive) (encodeSs28M post0)
      trBadPost = mkMidTransition mt 10 (encodeSs28M pre0) (encodeSs28M post0 {ssPurpCnt = 2})
   in yieldGroup
        ledger
        baseTitle
        midYield3Params
        [ rewardCase midYield3Params "accept: certified policy 0 of 2 (-1 -> 2)" Accept (mkMiddleYieldTx ownH tr0 aux0 5 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "accept: certified policy 1 of 2 (ascending)" Accept (mkMiddleYieldTx ownH tr1 aux1 5 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "accept: MintDeclaredAssetLimit (tag 30) rejection" Accept (mkMiddleYieldTx ownH trLim auxLim 5 (certRouteD 0) gramRefLim)
        , rewardCase midYield3Params "reject: walk route refused (requires cert)" Reject (mkMiddleYieldTx ownH tr0 aux0 5 walkRouteD [])
        , rewardCase midYield3Params "reject: wrong field_index (2 != 5)" Reject (mkMiddleYieldTx ownH tr0 auxBadFi 5 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "reject: wrong item_index (1 != polCur 0)" Reject (mkMiddleYieldTx ownH tr0 auxBadIi 5 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "reject: out-of-order policy id" Reject (mkMiddleYieldTx ownH trBadOrd aux1 5 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "reject: active policy already open" Reject (mkMiddleYieldTx ownH trActive aux0 5 (certRouteD 0) gramRef)
        , rewardCase midYield3Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost aux0 5 (certRouteD 0) gramRef)
        ]

-- 7. stage_six_fold_asset -----------------------------------------------------

stageSixFoldAssetTests :: Ledger -> TestTree
stageSixFoldAssetTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_fold_asset"
      mt = mkMiddleTx 0 [out0Bytes] [pol0Item]
      pol0Comm = boundedCommitmentModel 5 0 pol0Item
      pol0Len = toInteger (BS.length pol0Item)
      pol0Cp = head (chunkProofs 5 0 pol0Item)

      offAfterAlpha = 32 + toInteger (BS.length (defBytes "alpha" <> cborInt 5))
      leafAlpha = mintAssetLeafHashM polId0 "alpha" 5
      leafBeta = mintAssetLeafHashM polId0 "beta" (-3)

      -- Accept 1: intermediate asset "alpha": +5 (assetsRem 2 -> 1)
      foldA0 =
        emptyMintFoldSpec
          { mfPolCnt = 1
          , mfPolCur = 0
          , mfActPol = polId0
          , mfItemLen = pol0Len
          , mfItemComm = pol0Comm
          , mfItemCur = 32
          , mfAssetsRem = 2
          }
      foldA1 =
        foldA0
          { mfItemCur = offAfterAlpha
          , mfAssetsRem = 1
          , mfPolAssetCur = 1
          , mfPrevAsset = "alpha"
          , mfAssetCnt = 1
          , mfAssetPeaks = buildPeaks [leafAlpha]
          }
      preA = (mkMidStageSpec mt 6) {ssMintFold = foldA0}
      postA = preA {ssMintFold = foldA1}
      trA = mkMidTransition mt 10 (encodeSs28M preA) (encodeSs28M postA)
      auxA = mintAssetAuxD pol0Cp Nothing

      -- Accept 2: final asset "beta": -3 (assetsRem 1 -> 0, resets active policy, polCur 0 -> 1)
      foldA2 =
        emptyMintFoldSpec
          { mfPolCnt = 1
          , mfPolCur = 1
          , mfPrevPol = polId0
          , mfAssetCnt = 2
          , mfAssetPeaks = buildPeaks [leafAlpha, leafBeta]
          }
      preB = postA
      postB = preB {ssMintFold = foldA2}
      trB = mkMidTransition mt 11 (encodeSs28M preB) (encodeSs28M postB)

      -- Rejects
      auxBadCp = mintAssetAuxD (head (chunkProofs 5 1 pol1Item)) Nothing
      preBadOrd = preB {ssMintFold = foldA1 {mfPrevAsset = "beta"}}
      trBadOrd = mkMidTransition mt 11 (encodeSs28M preBadOrd) (encodeSs28M postB)
      -- Zero quantity asset
      mtZero = mkMiddleTx 0 [out0Bytes] [polZeroQtyItem]
      foldZero =
        emptyMintFoldSpec
          { mfPolCnt = 1
          , mfPolCur = 0
          , mfActPol = polId0
          , mfItemLen = toInteger (BS.length polZeroQtyItem)
          , mfItemComm = boundedCommitmentModel 5 0 polZeroQtyItem
          , mfItemCur = 32
          , mfAssetsRem = 1
          }
      trZero = mkMidTransition mtZero 10 (encodeSs28M (mkMidStageSpec mtZero 6) {ssMintFold = foldZero}) (encodeSs28M postB)
      auxZero = mintAssetAuxD (head (chunkProofs 5 0 polZeroQtyItem)) Nothing
      -- Final asset with remaining bytes (assetsRem = 1 at first asset offset)
      foldBadEndPost =
        emptyMintFoldSpec
          { mfPolCnt = 1
          , mfPolCur = 1
          , mfPrevPol = polId0
          , mfAssetCnt = 1
          , mfAssetPeaks = buildPeaks [leafAlpha]
          }
      trBadEnd = mkMidTransition mt 10 (encodeSs28M preA {ssMintFold = foldA0 {mfAssetsRem = 1}}) (encodeSs28M preA {ssMintFold = foldBadEndPost})
      trBadPost = mkMidTransition mt 10 (encodeSs28M preA) (encodeSs28M postA {ssMintFold = foldA1 {mfAssetCnt = 2}})
   in yieldGroup
        ledger
        baseTitle
        midYield1Params
        [ rewardCase midYield1Params "accept: intermediate asset (+5, rem 2 -> 1)" Accept (mkMiddleYieldTx ownH trA auxA 6 (I 0) [])
        , rewardCase midYield1Params "accept: final asset burn (-3, rem 1 -> 0, polCur 0 -> 1)" Accept (mkMiddleYieldTx ownH trB auxA 6 (I 0) [])
        , rewardCase midYield1Params "reject: wrong chunk proof" Reject (mkMiddleYieldTx ownH trA auxBadCp 6 (I 0) [])
        , rewardCase midYield1Params "reject: out-of-order asset name" Reject (mkMiddleYieldTx ownH trBadOrd auxA 6 (I 0) [])
        , rewardCase midYield1Params "reject: zero quantity" Reject (mkMiddleYieldTx ownH trZero auxZero 6 (I 0) [])
        , rewardCase midYield1Params "reject: final asset cursor != item_length" Reject (mkMiddleYieldTx ownH trBadEnd auxA 6 (I 0) [])
        , rewardCase midYield1Params "reject: tampered successor" Reject (mkMiddleYieldTx ownH trBadPost auxA 6 (I 0) [])
        ]

-- 8. stage_six_finish ---------------------------------------------------------

stageSixFinishTests :: Ledger -> TestTree
stageSixFinishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_middle_yields_v1.stage_six_finish"
      mtEmpty = mkMiddleTx 0 [out0Bytes] []
      mtMint = mkMiddleTx 0 [out0Bytes] [pol0Item, pol1Item]

      -- Accept 1: empty mint (polCnt -1 -> 0, outCur -> 0, stage 6 -> 7)
      preE = (mkMidStageSpec mtEmpty 6) {ssOutCur = 1}
      postE = preE {ssStage = 7, ssOutCur = 0, ssMintFold = emptyMintFoldSpec {mfPolCnt = 0}}
      trE = mkMidTransition mtEmpty 10 (encodeSs28M preE) (encodeSs28M postE)

      -- Accept 2: complete non-empty mint (polCur == polCnt == 2)
      foldDone = emptyMintFoldSpec {mfPolCnt = 2, mfPolCur = 2, mfPrevPol = polId1}
      preM = (mkMidStageSpec mtMint 6) {ssOutCur = 2, ssMintFold = foldDone}
      postM = preM {ssStage = 7, ssOutCur = 0}
      trM = mkMidTransition mtMint 10 (encodeSs28M preM) (encodeSs28M postM)

      -- Rejects
      trNonEmptyUninit = mkMidTransition mtMint 10 (encodeSs28M (mkMidStageSpec mtMint 6)) (encodeSs28M postE)
      trActive = mkMidTransition mtMint 10 (encodeSs28M preM {ssMintFold = foldDone {mfActPol = polId1}}) (encodeSs28M postM)
      trIncomp = mkMidTransition mtMint 10 (encodeSs28M preM {ssMintFold = foldDone {mfPolCur = 1}}) (encodeSs28M postM)
      trBadPost = mkMidTransition mtMint 10 (encodeSs28M preM) (encodeSs28M postM {ssOutCur = 2})
   in yieldGroup
        ledger
        baseTitle
        midYield1Params
        [ rewardCase midYield1Params "accept: empty mint (-1 -> 0, outCur -> 0, 6 -> 7)" Accept (mkMiddleYieldTx ownH trE noAuxD 7 (I 0) [])
        , rewardCase midYield1Params "accept: complete non-empty mint (2/2, 6 -> 7)" Accept (mkMiddleYieldTx ownH trM noAuxD 7 (I 0) [])
        , rewardCase midYield1Params "reject: non-empty mint with policy_count == -1" Reject (mkMiddleYieldTx ownH trNonEmptyUninit noAuxD 7 (I 0) [])
        , rewardCase midYield1Params "reject: active policy still open" Reject (mkMiddleYieldTx ownH trActive noAuxD 7 (I 0) [])
        , rewardCase midYield1Params "reject: incomplete policy cursor" Reject (mkMiddleYieldTx ownH trIncomp noAuxD 7 (I 0) [])
        , rewardCase midYield1Params "reject: tampered successor (outCur not reset)" Reject (mkMiddleYieldTx ownH trBadPost noAuxD 7 (I 0) [])
        ]

-- 9. script_sources_v1.main ---------------------------------------------------

scriptSourcesPrepareTests :: Ledger -> TestTree
scriptSourcesPrepareTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_v1.main"
      mt = mkMiddleTx 0 [out0Bytes] []
      preSpec = mkMidStageSpec mt 2
      postSpec = preSpec {ssStage = 3, ssReplayRem = preSpec.ssResSched}
      (preSt, postSt, trans) = mkMidTransition mt 10 (encodeSs28M preSpec) (encodeSs28M postSpec)
      tx0 = mkPrepareSpendTx preSt postSt trans noAuxD 0 res0H [proverVkh] []
      tx1 = mkPrepareSpendTx preSt postSt trans noAuxD 1 res1H [proverVkh] []
      txOob = mkPrepareSpendTx preSt postSt trans noAuxD 2 res0H [proverVkh] []
      txNoSig = mkPrepareSpendTx preSt postSt trans noAuxD 0 res0H [] []
      txBadPhase = mkPrepareSpendTx (preSt {stPhase = phaseTerminal}) postSt trans noAuxD 0 res0H [proverVkh] []
      txSib = mkPrepareSpendTx preSt postSt trans noAuxD 0 res0H [proverVkh] [siblingIn]
      txShape =
        let base = mkPrepareSpendTx preSt postSt trans noAuxD 0 res0H [proverVkh] []
            badRed = Constr 1 [Constr 0 [I 0, I 0, I 0, trans, noAuxD, I 99]]
         in base {redeemers = [(fst (head base.redeemers), badRed)]}
   in spendGroup
        ledger
        baseTitle
        prep2Params
        [ spendCase prep2Params "accept: selects resolver 0 with ProverOnly sig" Accept tx0
        , spendCase prep2Params "accept: selects resolver 1 with ProverOnly sig" Accept tx1
        , spendCase prep2Params "reject: resolver index out of bounds" Reject txOob
        , spendCase prep2Params "reject: missing prover signature" Reject txNoSig
        , spendCase prep2Params "reject: wrong pre_state phase" Reject txBadPhase
        , spendCase prep2Params "D1: trailing field on PrepareSelected action" shapeOnlyAction txShape
        , spendCase prep2Params "D2: sibling same-name thread spent alongside" d2Defect txSib
        ]

-- 10. script_sources_non_output_semantic_v1.main ------------------------------

nonOutputSemanticTests :: Ledger -> TestTree
nonOutputSemanticTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_non_output_semantic_v1.main"
      mt = mkMiddleTx 0 [out0Bytes] []

      -- Accept 1: role 0 (stage 2)
      pre2 = mkMidStageSpec mt 2
      post2 = pre2 {ssStage = 3, ssReplayRem = pre2.ssResSched}
      tr2 = mkMidTransition mt 10 (encodeSs28M pre2) (encodeSs28M post2)
      red0 = Constr 1 [Constr 0 [I 0, I 0, trd tr2, noAuxD, I 0, I 0]]
      ref0 = [mkYieldRefIn yieldRef0 (middleRoleName 0) yieldH0]

      -- Accept 2: role 7 (stage 6)
      pre6 = mkMidStageSpec mt 6
      post6 = pre6 {ssStage = 7, ssMintFold = emptyMintFoldSpec {mfPolCnt = 0}}
      tr6 = mkMidTransition mt 20 (encodeSs28M pre6) (encodeSs28M post6)
      red7 = Constr 1 [Constr 0 [I 0, I 0, trd tr6, noAuxD, I 7, I 0]]
      ref7 = [mkYieldRefIn yieldRef0 (middleRoleName 7) yieldH0]

      -- Rejects
      refWrongRole = [mkYieldRefIn yieldRef0 (middleRoleName 1) yieldH0]
      trWrongStage = mkMidTransition mt 10 (encodeSs28M pre2 {ssStage = 3}) (encodeSs28M post2)
      redWrongStage = Constr 1 [Constr 0 [I 0, I 0, trd trWrongStage, noAuxD, I 0, I 0]]
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd tr2, noAuxD, I 0, I 0, I 99]]
   in spendGroup
        ledger
        baseTitle
        auth3Params
        [ spendCase auth3Params "accept: role 0 (stage 2) with yield ref + withdrawal" Accept (mkAuthSpendTx tr2 noAuxD red0 [] ref0 [(yieldH0, True)])
        , spendCase auth3Params "accept: role 7 (stage 6) with yield ref + withdrawal" Accept (mkAuthSpendTx tr6 noAuxD red7 [] ref7 [(yieldH0, True)])
        , spendCase auth3Params "reject: missing yield withdrawal" Reject (mkAuthSpendTx tr2 noAuxD red0 [] ref0 [])
        , spendCase auth3Params "reject: wrong role token on yield ref" Reject (mkAuthSpendTx tr2 noAuxD red0 [] refWrongRole [(yieldH0, True)])
        , spendCase auth3Params "reject: frame stage mismatch with role" Reject (mkAuthSpendTx trWrongStage noAuxD redWrongStage [] ref0 [(yieldH0, True)])
        , spendCase auth3Params "L17: withdrawal without withdraw redeemer" l17Redundant (mkAuthSpendTx tr2 noAuxD red0 [] ref0 [(yieldH0, False)])
        , spendCase auth3Params "D1: trailing field on VerifyNonOutput action" shapeOnlyAction (mkAuthSpendTx tr2 noAuxD redShape [] ref0 [(yieldH0, True)])
        , spendCase auth3Params "D2: sibling same-name thread spent alongside" d2Defect (mkAuthSpendTx tr2 noAuxD red0 [siblingIn] ref0 [(yieldH0, True)])
        ]

-- 11. script_sources_output_proof_begin_semantic_v1.main ----------------------

outputProofBeginTests :: Ledger -> TestTree
outputProofBeginTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_output_proof_begin_semantic_v1.main"
      mt = mkMiddleTx 0 [out0Bytes, out1Bytes] []
      len0 = toInteger (BS.length out0Bytes)
      len1 = toInteger (BS.length out1Bytes)
      comm0 = boundedCommitmentModel 2 0 out0Bytes
      comm1 = boundedCommitmentModel 2 1 out1Bytes
      leaf0 = outputItemLeafHashM 0 len0 comm0
      leaf1 = outputItemLeafHashM 1 len1 comm1
      peaks2 = buildPeaks [leaf0, leaf1]
      sibs0 = frontierMembershipSiblings [leaf0, leaf1] 0
      sibs1 = frontierMembershipSiblings [leaf0, leaf1] 1

      -- Accept 1: output 0 of 2
      pre0 = (mkMidStageSpec mt 5) {ssOutCur = 0, ssOutCnt = 2, ssOutPeaks = peaks2, ssOutTot = 2}
      initCtrl0 = encodeInitialLopCtrlM 0 len0 comm0
      postWork0 = encodeSsOutputProofM pre0 initCtrl0
      tr0 = mkMidTransition mt 10 (encodeSs28M pre0) postWork0
      aux0 = lopBeginAuxD 0 len0 comm0 sibs0
      red0 = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 0, I len0, B comm0, List (B <$> sibs0)]]

      -- Accept 2: output 1 of 2
      pre1 = pre0 {ssOutCur = 1}
      initCtrl1 = encodeInitialLopCtrlM 1 len1 comm1
      postWork1 = encodeSsOutputProofM pre1 initCtrl1
      tr1 = mkMidTransition mt 12 (encodeSs28M pre1) postWork1
      aux1 = lopBeginAuxD 1 len1 comm1 sibs1
      red1 = Constr 1 [Constr 0 [I 0, I 0, trd tr1, I 1, I len1, B comm1, List (B <$> sibs1)]]

      -- Rejects
      auxWrongIdx = lopBeginAuxD 1 len0 comm0 sibs0
      redWrongIdx = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 1, I len0, B comm0, List (B <$> sibs0)]]
      preOob = pre0 {ssOutCur = 2}
      trOob = mkMidTransition mt 10 (encodeSs28M preOob) postWork0
      auxOob = lopBeginAuxD 2 len0 comm0 sibs0
      redOob = Constr 1 [Constr 0 [I 0, I 0, trd trOob, I 2, I len0, B comm0, List (B <$> sibs0)]]
      auxBadSib = lopBeginAuxD 0 len0 comm0 [h32 0xff]
      redBadSib = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 0, I len0, B comm0, List [B (h32 0xff)]]]
      trBadPost = mkMidTransition mt 10 (encodeSs28M pre0) (encodeSsOutputProofM pre0 initCtrl1)
      redBadPost = Constr 1 [Constr 0 [I 0, I 0, trd trBadPost, I 0, I len0, B comm0, List (B <$> sibs0)]]
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 0, I len0, B comm0, List (B <$> sibs0), I 99]]
   in spendGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accept: output 0 of 2 -> appends initial LOP control" Accept (mkMidSpendTx tr0 aux0 red0 [] [])
        , spendCase sem2Params "accept: output 1 of 2 -> appends initial LOP control" Accept (mkMidSpendTx tr1 aux1 red1 [] [])
        , spendCase sem2Params "reject: ledger_output_index != output_cursor" Reject (mkMidSpendTx tr0 auxWrongIdx redWrongIdx [] [])
        , spendCase sem2Params "reject: output_cursor >= output_count" Reject (mkMidSpendTx trOob auxOob redOob [] [])
        , spendCase sem2Params "reject: wrong Merkle sibling" Reject (mkMidSpendTx tr0 auxBadSib redBadSib [] [])
        , spendCase sem2Params "reject: tampered successor extension" Reject (mkMidSpendTx trBadPost aux0 redBadPost [] [])
        , spendCase sem2Params "D1: trailing field on VerifyOutputProofBegin action" shapeOnlyAction (mkMidSpendTx tr0 aux0 redShape [] [])
        , spendCase sem2Params "D2: sibling same-name thread spent alongside" d2Defect (mkMidSpendTx tr0 aux0 red0 [siblingIn] [])
        ]

-- 12. script_sources_output_proof_step_semantic_v1.main -----------------------

outputProofStepTests :: Ledger -> TestTree
outputProofStepTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_output_proof_step_semantic_v1.main"
      mt = mkMiddleTx 0 [out0Bytes] []
      len0 = toInteger (BS.length out0Bytes)
      comm0 = boundedCommitmentModel 2 0 out0Bytes
      preCtrl = encodeInitialLopCtrlM 0 len0 comm0
      (_, _, nextCtrl, _, _, _) = noRefFixture
      preSpec = (mkMidStageSpec mt 5) {ssOutCur = 0, ssOutCnt = 1, ssOutTot = 1}
      preWork = encodeSsOutputProofM preSpec preCtrl
      postWork = encodeSsOutputProofM preSpec nextCtrl
      trAdv = mkMidTransition mt 10 preWork postWork
      proofWit = Constr 0 []
      aux = lopStepAuxD proofWit

      -- Role 0 (1 yield ref)
      redRole0 = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      refsRole0 = [mkYieldRefIn yieldRef0 (lopStageRoleName 0) yieldH0]

      -- Role 5 (2 yield refs: stage role + scalar integer attestation role)
      redRole5 = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 5, List [I 0, I 1]]]
      refsRole5 =
        [ mkYieldRefIn yieldRef0 (lopStageRoleName 5) yieldH0
        , mkYieldRefIn yieldRef1 lopScalarIntAttestRole yieldH1
        ]

      -- All 4 rejection classes ("\x00" -> 25 .. "\x03" -> 28)
      mkRejCase lbl rejSentinel reasonTag =
        let preSt = mkMidState mt 10 preWork
            postSt = mkMidRejectPost mt priorRoot 10 (Constr reasonTag [I 0])
            trR = (preSt, postSt, transitionD preWork (stateD postSt))
            redR = Constr 1 [Constr 0 [I 0, I 0, trd trR, proofWit, B preCtrl, B rejSentinel, Constr 1 [], I 0, List [I 0]]]
         in spendCase auth3Params lbl Accept (mkAuthSpendTx trR aux redR [] refsRole0 [(yieldH0, True)])

      -- Rejects
      redBadCtrl = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B nextCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      redRole5MissingAtt = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 5, List [I 0]]]
      redRole0ExtraRef = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0, I 1]]]
      trBadPost = mkMidTransition mt 10 preWork preWork
      redBadPost = Constr 1 [Constr 0 [I 0, I 0, trd trBadPost, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0], I 99]]
   in spendGroup
        ledger
        baseTitle
        auth3Params
        [ spendCase auth3Params "accept: advance role 0 (1 yield ref)" Accept (mkAuthSpendTx trAdv aux redRole0 [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "accept: advance role 5 (stage + scalar-int attestation)" Accept (mkAuthSpendTx trAdv aux redRole5 [] refsRole5 [(yieldH0, True), (yieldH1, True)])
        , mkRejCase "accept: rejection class 0 -> OutputNonCanonical (25)" "\x00" 25
        , mkRejCase "accept: rejection class 1 -> OutputReferenceScriptMalformed (26)" "\x01" 26
        , mkRejCase "accept: rejection class 2 -> OutputReferenceScriptNodeLimit (27)" "\x02" 27
        , mkRejCase "accept: rejection class 3 -> OutputReferenceScriptDepthLimit (28)" "\x03" 28
        , spendCase auth3Params "reject: control_cbor mismatch with frame item 28" Reject (mkAuthSpendTx trAdv aux redBadCtrl [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "reject: missing attestation yield for role 5" Reject (mkAuthSpendTx trAdv aux redRole5MissingAtt [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "reject: extra yield ref index for role 0" Reject (mkAuthSpendTx trAdv aux redRole0ExtraRef [] refsRole5 [(yieldH0, True), (yieldH1, True)])
        , spendCase auth3Params "reject: tampered successor" Reject (mkAuthSpendTx trBadPost aux redBadPost [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "L17: withdrawal without withdraw redeemer" l17Redundant (mkAuthSpendTx trAdv aux redRole0 [] refsRole0 [(yieldH0, False)])
        , spendCase auth3Params "D1: trailing field on VerifyOutputProofStep action" shapeOnlyAction (mkAuthSpendTx trAdv aux redShape [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "D2: sibling same-name thread spent alongside" d2Defect (mkAuthSpendTx trAdv aux redRole0 [siblingIn] refsRole0 [(yieldH0, True)])
        ]

-- 13. script_sources_output_proof_finalize_semantic_v1.main -------------------

outputProofFinalizeTests :: Ledger -> TestTree
outputProofFinalizeTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_output_proof_finalize_semantic_v1.main"
      mt = mkMiddleTx 0 [out0Bytes] []
      -- Use expected_network_id = 0 context matching LoProof1Model addresses.
      preBase = (mkMidStageSpec mt 5) {ssCtx = ctx0Cbor, ssOutCur = 0, ssOutCnt = 1, ssOutTot = 1}
      mkFinTr = mkMidTransitionWithCtx mt ctx0Cbor

      -- Fixtures from noRefFixture (protected script enterprise addr, network 0)
      (noRefCD, noRefWF, noRefCtrl0, noRefDescD, noRefDescCbor, noRefValSum) = noRefFixture
      (_, _, noRefCtrlAll, _, f1, f2, f3) = withAllFacts noRefWF noRefDescCbor noRefDescD noRefCD noRefValSum Nothing
      noRefCtrlG1 = withFactsM noRefWF Nothing Nothing (Just f2) (Just f3)
      noRefCtrlG2 = withFactsM noRefWF Nothing (Just f1) (Just f2) (Just f3)
      valSumD = sumD noRefValSum
      datNoneD = optD Nothing

      mkFinRed tr descB sigP ctrlB vD dD roles idxs =
        Constr 1 [Constr 0 [I 0, I 0, trd tr, B descB, sigP, B ctrlB, vD, dD, List (I <$> roles), List (I <$> idxs)]]

      -- Accept 1: fact-attach group [2, 3]
      trG1 = mkFinTr 10 (encodeSsOutputProofM preBase noRefCtrl0) (encodeSsOutputProofM preBase noRefCtrlG1)
      redG1 = mkFinRed trG1 noRefDescCbor noSignerProofD noRefCtrl0 valSumD datNoneD [2, 3] [0, 1]
      refsG1 = [mkYieldRefIn yieldRef0 (lopDescRoleName 2) yieldH0, mkYieldRefIn yieldRef1 (lopDescRoleName 3) yieldH1]

      -- Accept 2: fact-attach group [1]
      trG2 = mkFinTr 11 (encodeSsOutputProofM preBase noRefCtrlG1) (encodeSsOutputProofM preBase noRefCtrlG2)
      redG2 = mkFinRed trG2 noRefDescCbor noSignerProofD noRefCtrlG1 valSumD datNoneD [1] [0]
      refsG2 = [mkYieldRefIn yieldRef0 (lopDescRoleName 1) yieldH0]

      -- Accept 3: fact-attach group [0]
      trG3 = mkFinTr 12 (encodeSsOutputProofM preBase noRefCtrlG2) (encodeSsOutputProofM preBase noRefCtrlAll)
      redG3 = mkFinRed trG3 noRefDescCbor noSignerProofD noRefCtrlG2 valSumD datNoneD [0] [0]
      refsG3 = [mkYieldRefIn yieldRef0 (lopDescRoleName 0) yieldH0]

      -- Accept 4: thin terminal protected script enterprise addr (updates receive_scan.source_count + source_peaks + output_descriptor_peaks!)
      protScriptHash = BS.drop 1 entProtAddr
      postProtScript =
        preBase
          { ssOutCur = 1
          , ssRecvScan =
              emptyReceiveSpec
                { rcvSrcCnt = 1
                , rcvSrcPeaks = buildPeaks [purposeLeafHashM 3 0 protScriptHash protScriptHash]
                , rcvDescPeaks = buildPeaks [outputDescriptorLeafHashM 0 noRefDescCbor]
                }
          }
      trTermScript = mkFinTr 13 (encodeSsOutputProofM preBase noRefCtrlAll) (encodeSs28M postProtScript)
      redTermScript = mkFinRed trTermScript noRefDescCbor noSignerProofD noRefCtrlAll valSumD datNoneD [] []

      -- Accept 5: thin terminal unprotected base pubkey addr (receive_scan.source_count unchanged!)
      (baseCD, baseWF, _, baseDescD, baseDescCbor, baseValSum) = baseAddrFixture
      (_, _, baseCtrlAll, _, _, _, _) = withAllFacts baseWF baseDescCbor baseDescD baseCD baseValSum Nothing
      postBase =
        preBase
          { ssOutCur = 1
          , ssRecvScan = emptyReceiveSpec {rcvDescPeaks = buildPeaks [outputDescriptorLeafHashM 0 baseDescCbor]}
          }
      trTermBase = mkFinTr 13 (encodeSsOutputProofM preBase baseCtrlAll) (encodeSs28M postBase)
      redTermBase = mkFinRed trTermBase baseDescCbor noSignerProofD baseCtrlAll (sumD baseValSum) datNoneD [] []

      -- Accept 6: thin terminal protected pubkey addr with valid signer membership proof
      signerH = h28 0x44
      protPkAddr = "\x68" <> signerH
      (pkCtrlAll, pkDescCbor, pkValD, pkDatD) = mkCustomAddrTerminalFixture 0 protPkAddr
      prePk = preBase {ssSigCnt = 1, ssSigComm = signerFrontierCommitment [signerH]}
      postPk =
        prePk
          { ssOutCur = 1
          , ssRecvScan = emptyReceiveSpec {rcvDescPeaks = buildPeaks [outputDescriptorLeafHashM 0 pkDescCbor]}
          }
      sigMemProof = membershipProofD [signerH] 0
      trTermPk = mkFinTr 13 (encodeSsOutputProofM prePk pkCtrlAll) (encodeSs28M postPk)
      redTermPk = mkFinRed trTermPk pkDescCbor sigMemProof pkCtrlAll pkValD pkDatD [] []

      -- Accept 7: thin terminal NetworkIdMismatch (tag 5) on networkId = 1 != expected 0
      wrongNetAddr = "\x61" <> signerH
      (netCtrlAll, netDescCbor, netValD, netDatD) = mkCustomAddrTerminalFixture 0 wrongNetAddr
      preNetWork = encodeSsOutputProofM preBase netCtrlAll
      postNetSt = mkMidRejectPostWithCtx mt ctx0Cbor priorRoot 13 (Constr 5 [])
      trNetRej = (mkMidStateWithCtx mt ctx0Cbor priorRoot 13 preNetWork, postNetSt, transitionD preNetWork (stateD postNetSt))
      redNetRej = mkFinRed trNetRej netDescCbor noSignerProofD netCtrlAll netValD netDatD [] []

      -- Accept 8: thin terminal ProtectedOutputSignerMissing (tag 29) with empty signer frontier
      preEmptySig = preBase {ssSigCnt = 0, ssSigComm = signerFrontierCommitment []}
      preMissWork = encodeSsOutputProofM preEmptySig pkCtrlAll
      postMissSt = mkMidRejectPostWithCtx mt ctx0Cbor priorRoot 13 (Constr 29 [I 0])
      trMissRej = (mkMidStateWithCtx mt ctx0Cbor priorRoot 13 preMissWork, postMissSt, transitionD preMissWork (stateD postMissSt))
      redMissRej = mkFinRed trMissRej pkDescCbor emptySignerProofD pkCtrlAll pkValD pkDatD [] []

      -- Rejects
      redMalformedSig = mkFinRed trTermPk pkDescCbor noSignerProofD pkCtrlAll pkValD pkDatD [] []
      redExtraRefAtTerm = mkFinRed trTermScript noRefDescCbor noSignerProofD noRefCtrlAll valSumD datNoneD [] [0]
      trMissingFact = mkFinTr 13 (encodeSsOutputProofM preBase noRefCtrlG2) (encodeSs28M postProtScript)
      redMissingFact = mkFinRed trMissingFact noRefDescCbor noSignerProofD noRefCtrlG2 valSumD datNoneD [] []
      (out1CtrlAll, out1DescCbor, out1ValD, out1DatD) = mkCustomAddrTerminalFixture 1 ("\x60" <> signerH)
      trIdxMismatch = mkFinTr 13 (encodeSsOutputProofM preBase out1CtrlAll) (encodeSs28M postBase)
      redIdxMismatch = mkFinRed trIdxMismatch out1DescCbor noSignerProofD out1CtrlAll out1ValD out1DatD [] []
      redWrongGroup = mkFinRed trG1 noRefDescCbor noSignerProofD noRefCtrl0 valSumD datNoneD [1] [0]
      redShape =
        Constr 1 [Constr 0 [I 0, I 0, trd trTermScript, B noRefDescCbor, noSignerProofD, B noRefCtrlAll, valSumD, datNoneD, List [], List [], I 99]]
      auxNoSig = lopFinalizeAuxD noSignerProofD
   in spendGroup
        ledger
        baseTitle
        auth3Params
        [ spendCase auth3Params "accept: fact-attach group [2, 3]" Accept (mkAuthSpendTx trG1 auxNoSig redG1 [] refsG1 [(yieldH0, True), (yieldH1, True)])
        , spendCase auth3Params "accept: fact-attach group [1]" Accept (mkAuthSpendTx trG2 auxNoSig redG2 [] refsG2 [(yieldH0, True)])
        , spendCase auth3Params "accept: fact-attach group [0]" Accept (mkAuthSpendTx trG3 auxNoSig redG3 [] refsG3 [(yieldH0, True)])
        , spendCase auth3Params "accept: thin terminal protected script (updates receive_scan)" Accept (mkAuthSpendTx trTermScript auxNoSig redTermScript [] [] [])
        , spendCase auth3Params "accept: thin terminal unprotected base pubkey" Accept (mkAuthSpendTx trTermBase auxNoSig redTermBase [] [] [])
        , spendCase auth3Params "accept: thin terminal protected pubkey with signer proof" Accept (mkAuthSpendTx trTermPk (lopFinalizeAuxD sigMemProof) redTermPk [] [] [])
        , spendCase auth3Params "accept: thin terminal NetworkIdMismatch (tag 5)" Accept (mkAuthSpendTx trNetRej auxNoSig redNetRej [] [] [])
        , spendCase auth3Params "accept: thin terminal ProtectedOutputSignerMissing (tag 29)" Accept (mkAuthSpendTx trMissRej (lopFinalizeAuxD emptySignerProofD) redMissRej [] [] [])
        , spendCase auth3Params "reject: thin terminal malformed signer proof" Reject (mkAuthSpendTx trTermPk auxNoSig redMalformedSig [] [] [])
        , spendCase auth3Params "reject: thin terminal non-empty yield_ref_input_indices" Reject (mkAuthSpendTx trTermScript auxNoSig redExtraRefAtTerm [] refsG3 [(yieldH0, True)])
        , spendCase auth3Params "reject: thin terminal missing role-0 fact" Reject (mkAuthSpendTx trMissingFact auxNoSig redMissingFact [] [] [])
        , spendCase auth3Params "reject: thin terminal descriptor output_index != output_cursor" Reject (mkAuthSpendTx trIdxMismatch auxNoSig redIdxMismatch [] [] [])
        , spendCase auth3Params "reject: fact-attach out-of-order group [1] before [2, 3]" Reject (mkAuthSpendTx trG1 auxNoSig redWrongGroup [] refsG2 [(yieldH0, True)])
        , spendCase auth3Params "L17: fact-attach group [0] without withdraw redeemer" l17Redundant (mkAuthSpendTx trG3 auxNoSig redG3 [] refsG3 [(yieldH0, False)])
        , spendCase auth3Params "D1: trailing field on VerifyOutputProofFinalize action" shapeOnlyAction (mkAuthSpendTx trTermScript auxNoSig redShape [] [] [])
        , spendCase auth3Params "D2: sibling same-name thread spent alongside" d2Defect (mkAuthSpendTx trTermScript auxNoSig redTermScript [siblingIn] [] [])
        ]

-- 14. script_sources_output_proof_finish_semantic_v1.main ---------------------

outputProofFinishTests :: Ledger -> TestTree
outputProofFinishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/script_sources_output_proof_finish_semantic_v1.main"
      mt = mkMiddleTx 0 [out0Bytes, out1Bytes] []
      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      pre2 = (mkMidStageSpec mt 5) {ssOutCur = 2, ssOutCnt = 2, ssOutTot = 2}
      tr2 = mkMidTransition mt 10 (encodeSs28M pre2) (encodeSs28M pre2 {ssStage = 6})

      pre0 = mkMidStageSpec mt 5
      tr0 = mkMidTransition mt 10 (encodeSs28M pre0) (encodeSs28M pre0 {ssStage = 6})

      preIncomp = pre2 {ssOutCur = 1}
      trIncomp = mkMidTransition mt 10 (encodeSs28M preIncomp) (encodeSs28M preIncomp {ssStage = 6})
      trBadStage = mkMidTransition mt 10 (encodeSs28M pre2 {ssStage = 4}) (encodeSs28M pre2 {ssStage = 6})
      trBadPost = mkMidTransition mt 10 (encodeSs28M pre2) (encodeSs28M pre2 {ssStage = 7})
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd tr2, I 99]]
   in spendGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accept: output_cursor == output_count (2 == 2) 5 -> 6" Accept (mkMidSpendTx tr2 noAuxD (mkRed tr2) [] [])
        , spendCase sem2Params "accept: empty outputs (0 == 0) 5 -> 6" Accept (mkMidSpendTx tr0 noAuxD (mkRed tr0) [] [])
        , spendCase sem2Params "reject: incomplete output_cursor (1 < 2)" Reject (mkMidSpendTx trIncomp noAuxD (mkRed trIncomp) [] [])
        , spendCase sem2Params "reject: wrong stage (4 != 5)" Reject (mkMidSpendTx trBadStage noAuxD (mkRed trBadStage) [] [])
        , spendCase sem2Params "reject: tampered successor" Reject (mkMidSpendTx trBadPost noAuxD (mkRed trBadPost) [] [])
        , spendCase sem2Params "D1: trailing field on VerifyOutputProofFinish action" shapeOnlyAction (mkMidSpendTx tr2 noAuxD redShape [] [])
        , spendCase sem2Params "D2: sibling same-name thread spent alongside" d2Defect (mkMidSpendTx tr2 noAuxD (mkRed tr2) [siblingIn] [])
        ]

-- Direct runtime checks for monolithic ScriptSourcesMiddleStages exports ------

evalOk :: Script -> [Data] -> Bool
evalOk sc args = case evalScript (applyArguments sc args) of
  (Right _, _, _) -> True
  (Left _, _, _) -> False

evalBool :: (forall s. Term s (PData :--> PData :--> PData :--> PData :--> PBool)) -> Script
evalBool fn = compiled (plam $ \a b c d -> pif (fn # a # b # c # d) (pcon PUnit) perror)

libraryExportTests :: TestTree
libraryExportTests =
  let scMpf = compiled (plam $ \rD kD vD pD -> pif (pmpfHas # (pasByteStr # rD) # (pasByteStr # kD) # (pasByteStr # vD) # (pasList # pD)) (pcon PUnit) perror)
      scAuth = compiled (plam $ \aD scD sfD spD -> pif (pconstrTag (pprotectedOutputAuthorization # aD # (pasInt # scD) # (pasByteStr # sfD) # spD) #== 0) (pcon PUnit) perror)
      scAuthTag = compiled (plam $ \aD scD sfD spD expTag -> pif (pconstrTag (pprotectedOutputAuthorization # aD # (pasInt # scD) # (pasByteStr # sfD) # spD) #== pasInt # expTag) (pcon PUnit) perror)
      scRecv = compiled (plam $ \sD aD expD -> pif (preceiveSourceSuccessor # sD # aD #== expD) (pcon PUnit) perror)
      scStage3 = evalBool pscriptSourcesStageThree
      scStage4 =
        compiled $
          plam $ \preD witD auxD ctrlD ->
            let door = MachineFieldDoor (pcon PNil) (pconstant certPolicy)
             in pif (pscriptSourcesStageFour door preD witD auxD ctrlD) (pcon PUnit) perror
      scOutBegin =
        compiled $
          plam $ \preD witD ctrlD idxD lenD commD sibsD ->
            pif (pscriptSourcesOutputProofBegin # preD # witD # ctrlD # (pasInt # idxD) # (pasInt # lenD) # (pasByteStr # commD) # (pasList # sibsD)) (pcon PUnit) perror
      scStage6 =
        compiled $
          plam $ \preD witD auxD ctrlD ->
            let door = MachineFieldDoor (pcon PNil) (pconstant certPolicy)
             in pif (pscriptSourcesStageSix door preD witD auxD ctrlD) (pcon PUnit) perror

      mt = mkMiddleTx 0 [out0Bytes] [pol0Item]
      signerH = h28 0x44
      unprotAddrD = Constr 0 [Constr 0 [], I 0, Constr 0 [B signerH], Constr 1 []]
      protPkAddrD = Constr 0 [Constr 1 [], I 0, Constr 0 [B signerH], Constr 1 []]
      protScriptAddrD = Constr 0 [Constr 1 [], I 0, Constr 1 [B signerH], Constr 1 []]

      -- Stage 3 finish via monolithic pscriptSourcesStageThree
      pre3 = mkMidStageSpec mt 3
      (pre3St, _, tr3) = mkMidTransition mt 10 (encodeSs28M pre3) (encodeSs28M pre3 {ssStage = 4})
      pre3Bad = pre3 {ssReplayRem = h32 0xaa}
      (pre3BadSt, _, tr3Bad) = mkMidTransition mt 10 (encodeSs28M pre3Bad) (encodeSs28M pre3 {ssStage = 4})

      -- Stage 4 item 0 via monolithic pscriptSourcesStageFour
      leaf0 = outputItemLeafHashM 0 (toInteger (BS.length out0Bytes)) (boundedCommitmentModel 2 0 out0Bytes)
      pre4 = mkMidStageSpec mt 4
      post4 = pre4 {ssOutCnt = 1, ssOutPeaks = buildPeaks [leaf0], ssOutTot = 1}
      (pre4St, _, tr4) = mkMidTransition mt 10 (encodeSs28M pre4) (encodeSs28M post4)
      aux4 = redeemerBeginAuxD (inlineCarriageD mt.mtOutputsField)

      -- Stage 5 begin via monolithic pscriptSourcesOutputProofBegin
      len0 = toInteger (BS.length out0Bytes)
      comm0 = boundedCommitmentModel 2 0 out0Bytes
      pre5 = (mkMidStageSpec mt 5) {ssOutCur = 0, ssOutCnt = 1, ssOutPeaks = buildPeaks [leaf0], ssOutTot = 1}
      post5Work = encodeSsOutputProofM pre5 (encodeInitialLopCtrlM 0 len0 comm0)
      (pre5St, _, tr5) = mkMidTransition mt 10 (encodeSs28M pre5) post5Work

      -- Stage 6 begin + finish via monolithic pscriptSourcesStageSix
      pre6 = mkMidStageSpec mt 6
      purpLeaf0 = purposeLeafHashM 1 0 polId0 polId0
      fold6 =
        emptyMintFoldSpec
          { mfPolCnt = 1
          , mfPolCur = 0
          , mfActPol = polId0
          , mfItemLen = toInteger (BS.length pol0Item)
          , mfItemComm = boundedCommitmentModel 5 0 pol0Item
          , mfItemCur = 32
          , mfAssetsRem = 2
          }
      post6 = pre6 {ssPurpCnt = 1, ssPurpPeaks = buildPeaks [purpLeaf0], ssMintFold = fold6}
      (pre6St, _, tr6) = mkMidTransition mt 10 (encodeSs28M pre6) (encodeSs28M post6)
      aux6 = fieldChunkAuxD 5 0 (inlineCarriageD mt.mtMintField)

      expectedRecv =
        receiveD
          emptyReceiveSpec
            { rcvSrcCnt = 1
            , rcvSrcPeaks = buildPeaks [purposeLeafHashM 3 0 signerH signerH]
            }
   in testGroup
        "Direct ScriptSourcesMiddleStages monolithic library exports"
        [ testCase "pmpfHas: single-leaf accept & mismatch reject" $ do
            let r = SF.singleLeafRoot "k" "v"
            assertBool "valid MPF leaf" (evalOk scMpf [B r, B "k", B "v", List []])
            assertBool "wrong value rejected" (not (evalOk scMpf [B r, B "k", B "bad", List []]))
        , testCase "pprotectedOutputAuthorization: all 3 authorization outcomes" $ do
            assertBool "unprotected authorized" (evalOk scAuth [unprotAddrD, I 0, B (signerFrontierCommitment []), noSignerProofD])
            assertBool "protected pubkey authorized" (evalOk scAuthTag [protPkAddrD, I 1, B (signerFrontierCommitment [signerH]), membershipProofD [signerH] 0, I 0])
            assertBool "protected pubkey missing -> tag 1" (evalOk scAuthTag [protPkAddrD, I 0, B (signerFrontierCommitment []), emptySignerProofD, I 1])
            assertBool "protected pubkey malformed -> tag 2" (evalOk scAuthTag [protPkAddrD, I 1, B (signerFrontierCommitment [signerH]), noSignerProofD, I 2])
        , testCase "preceiveSourceSuccessor: protected script vs unprotected" $ do
            assertEqual "protected script updates receive scan" True (evalOk scRecv [receiveD emptyReceiveSpec, protScriptAddrD, expectedRecv])
            assertEqual "unprotected leaves receive scan unchanged" True (evalOk scRecv [receiveD emptyReceiveSpec, unprotAddrD, receiveD emptyReceiveSpec])
        , testCase "pscriptSourcesStageThree: finish accept & non-empty reject" $ do
            assertBool "stage 3 finish accepted" (evalOk scStage3 [stateD pre3St, tr3, noAuxD, ssControlD pre3])
            assertBool "stage 3 finish with remaining rejected" (not (evalOk scStage3 [stateD pre3BadSt, tr3Bad, noAuxD, ssControlD pre3Bad]))
        , testCase "pscriptSourcesStageFour: item 0 accept & already-complete reject" $ do
            assertBool "stage 4 item 0 accepted" (evalOk scStage4 [stateD pre4St, tr4, aux4, ssControlD pre4])
            assertBool "stage 4 already complete rejected" (not (evalOk scStage4 [stateD pre4St, tr4, aux4, ssControlD post4]))
        , testCase "pscriptSourcesOutputProofBegin: valid accept & bad sibling reject" $ do
            assertBool "output proof begin accepted" (evalOk scOutBegin [stateD pre5St, tr5, ssControlD pre5, I 0, I len0, B comm0, List []])
            assertBool "output proof begin bad sibling rejected" (not (evalOk scOutBegin [stateD pre5St, tr5, ssControlD pre5, I 0, I len0, B comm0, List [B (h32 0xee)]]))
        , testCase "pscriptSourcesStageSix: begin policy accept & bad field_index reject" $ do
            assertBool "stage 6 begin policy accepted" (evalOk scStage6 [stateD pre6St, tr6, aux6, ssControlD pre6])
            assertBool "stage 6 wrong field_index rejected" (not (evalOk scStage6 [stateD pre6St, tr6, fieldChunkAuxD 2 0 (inlineCarriageD mt.mtMintField), ssControlD pre6]))
        ]
