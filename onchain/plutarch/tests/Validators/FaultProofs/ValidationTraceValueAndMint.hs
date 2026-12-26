{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for @ValueAndMint@ validation-trace validators
(P100 + P101: all 13 blueprint validators, 26 handlers):

* P100 (8 spend semantic validators):
  * @fraud_proofs/validation_trace/value_and_mint_begin_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_finalize_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_mint_finish_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_output_finish_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_replay_begin_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_replay_finish_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_output_descriptor_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_replay_input_semantic_v1.main@
* P101 (5 validators: 1 prepare + 1 withdraw yield + 3 yield-dispatched asset spend):
  * @fraud_proofs/validation_trace/value_and_mint_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_asset_fold_yield.main@
  * @fraud_proofs/validation_trace/value_and_mint_replay_asset_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_output_asset_semantic_v1.main@
  * @fraud_proofs/validation_trace/value_and_mint_mint_asset_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceValueAndMint (tests) where

import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.VmWitness1Model (
  NativeControlSpec (..),
  StateSpec (..),
  ValueAccSpec (..),
  ValueAndMintSpec (..),
  blake2b256,
  buildPeaks,
  emptySchedHashModel,
  encodeMidgardTxInputModel,
  encodeValueAndMintControlModel,
  h28,
  h32,
  initValueAccSpec,
  peaksD,
  schedNodeHashModel,
  stateD,
  transitionD,
  valueAccD,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationMachine.SharedExt (unsetReasonCoordinate)
import Midgard.FaultProof.ValidationMachine.ValueAndMint (
  papplyValueAssetMutation,
  pverifyValueAndMint,
  pverifyValueAndMintMintAssetSemanticsV1,
  pverifyValueAndMintOneStepV1,
  pverifyValueAndMintOutputAssetSemanticsV1,
  pverifyValueAndMintReplayAssetSemanticsV1,
  reasonInputAssetAccumulationLimit,
  reasonMintAssetAccumulationLimit,
  reasonOutputAssetAccumulationLimit,
  reasonOutputBelowMinAda,
  reasonValueNotPreserved,
 )
import Midgard.FaultProof.ValidationMachine.WitnessCore (maxDistinctAssetCount)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseInputSets,
 )
import Midgard.FaultProof.ValidationTrace.Yields (assetFoldRole)
import Midgard.Lib.Data (pcheck)
import Midgard.Scripts (compiled)
import Plutarch.Prelude (pasByteStr, pasInt, pasList, plam, (#), (#==))
import Plutarch.Script (Script)
import PlutusLedgerApi.V3 (
  Credential (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated)
import Testing.Tx (Tx)
import Validators.FaultProofs.ValidationTraceValueAndMintModel (
  authPolicy,
  awardH,
  d2Defect,
  descClaimD,
  elseCases,
  encodeDescriptorModel,
  foldClaimD,
  hashOneStepEvidence,
  hashState,
  l17Redundant,
  limitExceededD,
  merkleSiblings,
  mintAssetAuxD,
  mintDispH,
  mintLeafHashModel,
  mkAcceptPost,
  mkAssetFoldSpendTx,
  mkAssetFoldYieldTx,
  mkRejectPost,
  mkSpendTx,
  mkVamControl,
  mkVamState,
  mkVamTransition,
  mkYieldRefIn,
  mpfEmptyRoot,
  mpfSingleRoot,
  mpfTwoLeafInsertProof,
  mutationD,
  mutationInvalidD,
  noAuxD,
  opHighOther,
  otherRef,
  outputAssetAuxD,
  outputDescAuxD,
  outputDescLeafHashModel,
  outputDispH,
  ownRef,
  polA,
  polB,
  preparedStateD,
  proverVkh,
  replayAssetAuxD,
  replayDispH,
  replayInputAuxD,
  res0H,
  res1H,
  resolutionStateD,
  resolvedItemLeafHashModel,
  rewardCase,
  shapeOnlyAction,
  siblingIn,
  spendCase,
  stepDatumD,
  threadPolicy,
  updatedD,
  winningStateD,
  yieldElseCases,
  yieldH,
 )

-- Shared builder helpers ------------------------------------------------------

sem2Params, sem3Params, yieldParams :: [Data]
sem2Params = [B awardH, B threadPolicy]
sem3Params = [B awardH, B threadPolicy, B authPolicy]
yieldParams = [B replayDispH, B outputDispH, B mintDispH]

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldH))

validYieldRefIn :: TxInInfo
validYieldRefIn = mkYieldRefIn authPolicy assetFoldRole (Just yieldH)

mkNoAuxSemCase :: String -> Expect -> (StateSpec, StateSpec, Data) -> [TxInInfo] -> Case
mkNoAuxSemCase label expect (pre, post, trans) extra =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
      red = Constr 1 [Constr 0 [I 0, I 0, trans]]
      inLov = 2_000_000
      outLov = if null extra then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace [] extra []
   in spendCase sem2Params label expect tx

mkNoAuxShapeCase :: (StateSpec, StateSpec, Data) -> Case
mkNoAuxShapeCase (pre, post, trans) =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
      red = Constr 1 [Constr 0 [I 0, I 0, trans, I 99]]
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 preprodTesting.maxDisputeMoveFeeLovelace [] [] []
   in spendCase sem2Params "D1: trailing field on action" shapeOnlyAction tx

mkAuxSem2Case :: String -> Expect -> (StateSpec, StateSpec, Data) -> Data -> [Data] -> [TxInInfo] -> Case
mkAuxSem2Case label expect (pre, post, trans) aux extraFields extraIns =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      red = Constr 1 [Constr 0 ([I 0, I 0, trans] <> extraFields)]
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace [] extraIns []
   in spendCase sem2Params label expect tx

mkAssetDispCase ::
  String ->
  Expect ->
  (StateSpec, StateSpec, Data) ->
  Data ->
  [Data] ->
  [TxInInfo] ->
  [TxInInfo] ->
  [(Credential, Integer)] ->
  [(ScriptPurpose, Data)] ->
  Case
mkAssetDispCase label expect (pre, post, trans) aux actionFields extraIns refs wdrls extraReds =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      red = Constr 1 [Constr 0 actionFields]
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      tx = mkAssetFoldSpendTx (Just (stepDatumD proverVkh (Just prep))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace extraIns refs wdrls extraReds
   in spendCase sem3Params label expect tx

-- Shared domain fixtures ------------------------------------------------------

inKey0, inKey1 :: ByteString
inKey0 = encodeMidgardTxInputModel (h32 0x10) 0
inKey1 = encodeMidgardTxInputModel (h32 0x11) 0

schedTail, schedHead :: ByteString
schedTail = schedNodeHashModel 1 0 inKey1 emptySchedHashModel
schedHead = schedNodeHashModel 0 0 inKey0 schedTail

unitA, unitB :: ByteString
unitA = polA <> "tokA"
unitB = polB <> "tokB"

-- | Zero-asset output descriptor (totalLength = 100 -> minAda = 4310 * 260 = 1_120_600).
minAdaFloor100 :: Integer
minAdaFloor100 = preprodTesting.coinsPerUtxoByte * (160 + 100)

desc0NoAssets, desc0ExactMinAda, desc0UnderMinAda :: ByteString
(desc0NoAssets, _, _) = encodeDescriptorModel 0 100 2_000_000 []
(desc0ExactMinAda, _, _) = encodeDescriptorModel 0 100 minAdaFloor100 []
(desc0UnderMinAda, _, _) = encodeDescriptorModel 0 100 (minAdaFloor100 - 1) []

-- | Two-asset descriptor for input/output asset folding tests.
descMulti :: ByteString
descMultiPeaks :: [(Integer, ByteString)]
descMultiLeaves :: [ByteString]
(descMulti, descMultiPeaks, descMultiLeaves) =
  encodeDescriptorModel 0 180 2_000_000 [(polA, "tokA", 50), (polB, "tokB", 75)]

descMultiSib0, descMultiSib1 :: [ByteString]
descMultiSib0 = merkleSiblings descMultiLeaves 0
descMultiSib1 = merkleSiblings descMultiLeaves 1

-- 1. value_and_mint_begin_semantic_v1 -----------------------------------------

beginCases :: [Case]
beginCases =
  let preCtrl = mkVamControl (\n -> n {ncResolutionScheduleHash = schedHead}) id
      postCtrl =
        preCtrl
          { vmStage = 1
          , vmReplaySched = schedHead
          , vmReplayRemSched = schedHead
          }
      validTr = mkVamTransition 10 preCtrl postCtrl
      wrongStageTr = mkVamTransition 10 preCtrl {vmStage = 1} postCtrl
      nonInitAccTr =
        mkVamTransition
          10
          preCtrl {vmAcc = initValueAccSpec {vaLove = 1}}
          postCtrl {vmAcc = initValueAccSpec {vaLove = 1}}
      emptyResSchedCtrl = mkVamControl (\n -> n {ncResolutionScheduleHash = emptySchedHashModel}) id
      emptyResSchedTr =
        mkVamTransition
          10
          emptyResSchedCtrl
          emptyResSchedCtrl {vmStage = 1, vmReplaySched = emptySchedHashModel, vmReplayRemSched = emptySchedHashModel}
   in [ mkNoAuxSemCase "stage 0 initializes replay schedule -> stage 1" Accept validTr []
      , mkNoAuxSemCase "wrong stage (1) refused" Reject wrongStageTr []
      , mkNoAuxSemCase "non-initial value accumulator refused" Reject nonInitAccTr []
      , mkNoAuxSemCase "empty resolution schedule refused" Reject emptyResSchedTr []
      , mkNoAuxShapeCase validTr
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect validTr [siblingIn]
      ]

-- 2. value_and_mint_replay_begin_semantic_v1 ----------------------------------

replayBeginCases :: [Case]
replayBeginCases =
  let preCtrl =
        mkVamControl
          (\n -> n {ncResolutionScheduleHash = schedHead})
          (\v -> v {vmStage = 1, vmReplaySched = schedHead, vmReplayRemSched = schedHead})
      postCtrl = preCtrl {vmStage = 2}
      validTr = mkVamTransition 11 preCtrl postCtrl
      wrongStageTr = mkVamTransition 11 preCtrl {vmStage = 0} postCtrl
      badPostStageTr = mkVamTransition 11 preCtrl preCtrl {vmStage = 3}
   in [ mkNoAuxSemCase "stage 1 -> stage 2" Accept validTr []
      , mkNoAuxSemCase "wrong stage (0) refused" Reject wrongStageTr []
      , mkNoAuxSemCase "wrong successor stage (3) refused" Reject badPostStageTr []
      , mkNoAuxShapeCase validTr
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect validTr [siblingIn]
      ]

-- 3. value_and_mint_replay_input_semantic_v1 ----------------------------------

replayInputCases :: [Case]
replayInputCases =
  let -- Case A: spend input (0 assets) at cursor 0, ref input at cursor 1
      leafSpend0 = resolvedItemLeafHashModel 0 0 inKey0 desc0NoAssets
      leafRef1 = resolvedItemLeafHashModel 1 1 inKey1 desc0NoAssets
      leaves0 = [leafSpend0, leafRef1]
      peaks0 = buildPeaks leaves0
      sib0 = merkleSiblings leaves0 0
      sib1 = merkleSiblings leaves0 1
      preSpend0 =
        mkVamControl
          (\n -> n {ncResolvedInputCount = 2, ncResolvedItemPeaks = peaks0, ncResolutionScheduleHash = schedHead})
          (\v -> v {vmStage = 2, vmReplaySched = schedHead, vmReplayCur = 0, vmReplayRemSched = schedHead})
      postSpend0 =
        preSpend0
          { vmReplayCur = 1
          , vmReplayRemSched = schedTail
          , vmAcc = initValueAccSpec {vaLove = 2_000_000}
          }
      trSpend0 = mkVamTransition 12 preSpend0 postSpend0
      auxSpend0 = replayInputAuxD 0 0 inKey0 schedTail desc0NoAssets sib0
      extraSpend0 = [I 0, I 0, B inKey0, B schedTail, B desc0NoAssets, List (B <$> sib0)]

      -- Case B: reference input (source_kind = 1) at cursor 1 — lovelace unchanged
      preRef1 = postSpend0
      postRef1 = preRef1 {vmReplayCur = 2, vmReplayRemSched = emptySchedHashModel}
      trRef1 = mkVamTransition 13 preRef1 postRef1
      auxRef1 = replayInputAuxD 1 0 inKey1 emptySchedHashModel desc0NoAssets sib1
      extraRef1 = [I 1, I 0, B inKey1, B emptySchedHashModel, B desc0NoAssets, List (B <$> sib1)]

      -- Case C: spend input with >0 assets opens replay_asset_cursor = 1 and replay_value_hash
      leafMulti = resolvedItemLeafHashModel 0 0 inKey0 descMulti
      peaksMulti = buildPeaks [leafMulti]
      preMulti =
        mkVamControl
          (\n -> n {ncResolvedInputCount = 1, ncResolvedItemPeaks = peaksMulti, ncResolutionScheduleHash = schedHead})
          (\v -> v {vmStage = 2, vmReplaySched = schedHead, vmReplayCur = 0, vmReplayRemSched = schedHead})
      postMulti =
        preMulti
          { vmReplayAssetCur = 1
          , vmReplayValHash = blake2b256 descMulti
          , vmAcc = initValueAccSpec {vaLove = 2_000_000}
          }
      trMulti = mkVamTransition 12 preMulti postMulti
      auxMulti = replayInputAuxD 0 0 inKey0 schedTail descMulti []
      extraMulti = [I 0, I 0, B inKey0, B schedTail, B descMulti, List []]

      -- Rejects
      badSchedAux = replayInputAuxD 0 0 inKey0 (h32 0xff) desc0NoAssets sib0
      badSchedExtra = [I 0, I 0, B inKey0, B (h32 0xff), B desc0NoAssets, List (B <$> sib0)]
      badSibAux = replayInputAuxD 0 0 inKey0 schedTail desc0NoAssets [h32 0xee]
      badSibExtra = [I 0, I 0, B inKey0, B schedTail, B desc0NoAssets, List [B (h32 0xee)]]
      emptyRemTr = mkVamTransition 12 preSpend0 {vmReplayRemSched = emptySchedHashModel} postSpend0
      nonzeroAssetCurTr =
        mkVamTransition
          12
          preMulti {vmReplayAssetCur = 1, vmReplayValHash = blake2b256 descMulti}
          postMulti
   in [ mkAuxSem2Case "spend input (0 assets) adds lovelace and advances" Accept trSpend0 auxSpend0 extraSpend0 []
      , mkAuxSem2Case "reference input (source_kind=1) skips lovelace and advances" Accept trRef1 auxRef1 extraRef1 []
      , mkAuxSem2Case "multi-asset spend input opens replay_asset_cursor=1" Accept trMulti auxMulti extraMulti []
      , mkAuxSem2Case "wrong schedule next hash refused" Reject trSpend0 badSchedAux badSchedExtra []
      , mkAuxSem2Case "bad Merkle sibling refused" Reject trSpend0 badSibAux badSibExtra []
      , mkAuxSem2Case "empty remaining schedule refused" Reject emptyRemTr auxSpend0 extraSpend0 []
      , mkAuxSem2Case "nonzero replay_asset_cursor refused" Reject nonzeroAssetCurTr auxMulti extraMulti []
      , mkAuxSem2Case "D1: trailing field on action" shapeOnlyAction trSpend0 auxSpend0 (extraSpend0 <> [I 99]) []
      , mkAuxSem2Case "D2: sibling same-name thread spent alongside" d2Defect trSpend0 auxSpend0 extraSpend0 [siblingIn]
      ]

-- 4. value_and_mint_replay_finish_semantic_v1 ---------------------------------

replayFinishCases :: [Case]
replayFinishCases =
  let preCtrl =
        mkVamControl
          (\n -> n {ncResolutionScheduleHash = schedHead})
          (\v -> v {vmStage = 2, vmReplaySched = schedHead, vmReplayCur = 2, vmReplayRemSched = emptySchedHashModel})
      postCtrl = preCtrl {vmStage = 3}
      validTr = mkVamTransition 15 preCtrl postCtrl
      nonEmptyRemTr = mkVamTransition 15 preCtrl {vmReplayRemSched = schedTail} postCtrl
      wrongStageTr = mkVamTransition 15 preCtrl {vmStage = 1} postCtrl
   in [ mkNoAuxSemCase "stage 2 empty remaining schedule -> stage 3" Accept validTr []
      , mkNoAuxSemCase "non-empty remaining schedule refused" Reject nonEmptyRemTr []
      , mkNoAuxSemCase "wrong stage (1) refused" Reject wrongStageTr []
      , mkNoAuxShapeCase validTr
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect validTr [siblingIn]
      ]

-- 5. value_and_mint_output_descriptor_semantic_v1 (takes Env!) ----------------

outputDescriptorCases :: [Case]
outputDescriptorCases =
  let mkDescFixture descCbor =
        let leaf0 = outputDescLeafHashModel 0 descCbor
            peaks = buildPeaks [leaf0]
            preCtrl =
              mkVamControl
                (\n -> n {ncOutputCount = 1, ncOutputDescriptorPeaks = peaks, ncResolutionScheduleHash = schedHead})
                ( \v ->
                    v
                      { vmStage = 3
                      , vmReplaySched = schedHead
                      , vmReplayCur = 2
                      , vmReplayRemSched = emptySchedHashModel
                      , vmOutCur = 0
                      , vmAcc = initValueAccSpec {vaLove = 5_000_000}
                      }
                )
         in preCtrl
      -- Case A: 0-asset output meeting min-Ada -> subtracts lovelace & advances output_cursor
      preNoAssets = mkDescFixture desc0NoAssets
      postNoAssets =
        preNoAssets
          { vmOutCur = 1
          , vmAcc = initValueAccSpec {vaLove = 3_000_000}
          }
      trNoAssets = mkVamTransition 20 preNoAssets postNoAssets
      auxNoAssets = outputDescAuxD 0 desc0NoAssets []
      extraNoAssets = [I 0, B desc0NoAssets, List []]

      -- Case B: exact min-Ada boundary (lovelace == coinsPerUtxoByte * (160 + totalLength)) -> accepts!
      preExact = mkDescFixture desc0ExactMinAda
      postExact =
        preExact
          { vmOutCur = 1
          , vmAcc = initValueAccSpec {vaLove = 5_000_000 - minAdaFloor100}
          }
      trExact = mkVamTransition 20 preExact postExact
      auxExact = outputDescAuxD 0 desc0ExactMinAda []
      extraExact = [I 0, B desc0ExactMinAda, List []]

      -- Case C: multi-asset output meeting min-Ada -> opens output_asset_cursor = 1 & replay_value_hash
      preMulti = mkDescFixture descMulti
      postMulti =
        preMulti
          { vmOutAssetCur = 1
          , vmReplayValHash = blake2b256 descMulti
          , vmAcc = initValueAccSpec {vaLove = 3_000_000}
          }
      trMulti = mkVamTransition 20 preMulti postMulti
      auxMulti = outputDescAuxD 0 descMulti []
      extraMulti = [I 0, B descMulti, List []]

      -- Case D: under min-Ada (floor - 1) -> Terminal(Rejected, OutputBelowMinAda(0))
      preUnder = mkDescFixture desc0UnderMinAda
      preUnderW = encodeValueAndMintControlModel preUnder
      preUnderSt = mkVamState 20 preUnderW
      postUnderSt = mkRejectPost preUnderSt (Constr reasonOutputBelowMinAda [I 0])
      trUnder = (preUnderSt, postUnderSt, transitionD preUnderW (stateD postUnderSt))
      auxUnder = outputDescAuxD 0 desc0UnderMinAda []
      extraUnder = [I 0, B desc0UnderMinAda, List []]

      -- Rejects
      wrongIdxAux = outputDescAuxD 1 desc0NoAssets []
      wrongIdxExtra = [I 1, B desc0NoAssets, List []]
      badSibAux = outputDescAuxD 0 desc0NoAssets [h32 0xdd]
      badSibExtra = [I 0, B desc0NoAssets, List [B (h32 0xdd)]]
      nonzeroAssetCurTr =
        mkVamTransition
          20
          preMulti {vmOutAssetCur = 1, vmReplayValHash = blake2b256 descMulti}
          postMulti
      -- Under-min-Ada claiming normal continuation instead of rejection must be refused!
      underClaimsContinueTr =
        mkVamTransition
          20
          preUnder
          preUnder {vmOutCur = 1, vmAcc = initValueAccSpec {vaLove = 5_000_000 - (minAdaFloor100 - 1)}}
   in [ mkAuxSem2Case "0-asset output meeting min-Ada subtracts lovelace" Accept trNoAssets auxNoAssets extraNoAssets []
      , mkAuxSem2Case "exact min-Ada boundary (4310 * 260) accepts" Accept trExact auxExact extraExact []
      , mkAuxSem2Case "multi-asset output opens output_asset_cursor=1" Accept trMulti auxMulti extraMulti []
      , mkAuxSem2Case "under min-Ada (floor - 1) rejects with OutputBelowMinAda(0)" Accept trUnder auxUnder extraUnder []
      , mkAuxSem2Case "under min-Ada claiming continue refused" Reject underClaimsContinueTr auxUnder extraUnder []
      , mkAuxSem2Case "wrong output_index refused" Reject trNoAssets wrongIdxAux wrongIdxExtra []
      , mkAuxSem2Case "bad Merkle sibling refused" Reject trNoAssets badSibAux badSibExtra []
      , mkAuxSem2Case "nonzero output_asset_cursor refused" Reject nonzeroAssetCurTr auxMulti extraMulti []
      , mkAuxSem2Case "D1: trailing field on action" shapeOnlyAction trNoAssets auxNoAssets (extraNoAssets <> [I 99]) []
      , mkAuxSem2Case "D2: sibling same-name thread spent alongside" d2Defect trNoAssets auxNoAssets extraNoAssets [siblingIn]
      ]

-- 6. value_and_mint_output_finish_semantic_v1 ---------------------------------

outputFinishCases :: [Case]
outputFinishCases =
  let preCtrl =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncResolutionScheduleHash = schedHead})
          (\v -> v {vmStage = 3, vmReplaySched = schedHead, vmReplayCur = 2, vmReplayRemSched = emptySchedHashModel, vmOutCur = 1})
      postCtrl = preCtrl {vmStage = 4}
      validTr = mkVamTransition 25 preCtrl postCtrl
      incompleteTr = mkVamTransition 25 preCtrl {vmOutCur = 0} postCtrl
      wrongStageTr = mkVamTransition 25 preCtrl {vmStage = 2} postCtrl
   in [ mkNoAuxSemCase "stage 3 output_cursor == output_count -> stage 4" Accept validTr []
      , mkNoAuxSemCase "incomplete output_cursor refused" Reject incompleteTr []
      , mkNoAuxSemCase "wrong stage (2) refused" Reject wrongStageTr []
      , mkNoAuxShapeCase validTr
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect validTr [siblingIn]
      ]

-- 7. value_and_mint_mint_finish_semantic_v1 -----------------------------------

mintFinishCases :: [Case]
mintFinishCases =
  let preCtrl =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncMintCount = 1, ncResolutionScheduleHash = schedHead})
          (\v -> v {vmStage = 4, vmReplaySched = schedHead, vmReplayCur = 2, vmReplayRemSched = emptySchedHashModel, vmOutCur = 1, vmMintCur = 1})
      postCtrl = preCtrl {vmStage = 5}
      validTr = mkVamTransition 30 preCtrl postCtrl
      incompleteTr = mkVamTransition 30 preCtrl {vmMintCur = 0} postCtrl
      wrongStageTr = mkVamTransition 30 preCtrl {vmStage = 3} postCtrl
   in [ mkNoAuxSemCase "stage 4 mint_cursor == mint_count -> stage 5" Accept validTr []
      , mkNoAuxSemCase "incomplete mint_cursor refused" Reject incompleteTr []
      , mkNoAuxSemCase "wrong stage (3) refused" Reject wrongStageTr []
      , mkNoAuxShapeCase validTr
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect validTr [siblingIn]
      ]

-- 8. value_and_mint_finalize_semantic_v1 --------------------------------------

finalizeCases :: [Case]
finalizeCases =
  let mkFinCtrl acc =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncMintCount = 1, ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 5
                , vmReplaySched = schedHead
                , vmReplayCur = 2
                , vmReplayRemSched = emptySchedHashModel
                , vmOutCur = 1
                , vmMintCur = 1
                , vmAcc = acc
                }
          )
      -- Preserved: lovelace_delta == fee (200_000) and nonzero_asset_count == 0
      accOk = ValueAccSpec 200_000 mpfEmptyRoot 0 0
      preOkW = encodeValueAndMintControlModel (mkFinCtrl accOk)
      preOkSt = mkVamState 35 preOkW
      postOkSt = mkAcceptPost preOkSt
      trOk = (preOkSt, postOkSt, transitionD preOkW (stateD postOkSt))

      -- Lovelace mismatch -> Rejected(ValueNotPreserved)
      accBadLove = ValueAccSpec 199_999 mpfEmptyRoot 0 0
      preBadLoveW = encodeValueAndMintControlModel (mkFinCtrl accBadLove)
      preBadLoveSt = mkVamState 35 preBadLoveW
      postBadLoveSt = mkRejectPost preBadLoveSt (Constr reasonValueNotPreserved [])
      trBadLove = (preBadLoveSt, postBadLoveSt, transitionD preBadLoveW (stateD postBadLoveSt))

      -- Nonzero remaining asset -> Rejected(ValueNotPreserved)
      accNonzero = ValueAccSpec 200_000 (mpfSingleRoot unitA 10) 1 1
      preNonzeroW = encodeValueAndMintControlModel (mkFinCtrl accNonzero)
      preNonzeroSt = mkVamState 35 preNonzeroW
      postNonzeroSt = mkRejectPost preNonzeroSt (Constr reasonValueNotPreserved [])
      trNonzero = (preNonzeroSt, postNonzeroSt, transitionD preNonzeroW (stateD postNonzeroSt))

      -- Rejects: wrong verdict claimed, wrong stage, incomplete mint_cursor
      trNonzeroClaimsAccept = (preNonzeroSt, mkAcceptPost preNonzeroSt, transitionD preNonzeroW (stateD (mkAcceptPost preNonzeroSt)))
      preWrongStageW = encodeValueAndMintControlModel ((mkFinCtrl accOk) {vmStage = 4})
      preWrongStageSt = mkVamState 35 preWrongStageW
      trWrongStage = (preWrongStageSt, mkAcceptPost preWrongStageSt, transitionD preWrongStageW (stateD (mkAcceptPost preWrongStageSt)))
      preIncompleteMintW = encodeValueAndMintControlModel ((mkFinCtrl accOk) {vmMintCur = 0})
      preIncompleteMintSt = mkVamState 35 preIncompleteMintW
      trIncompleteMint = (preIncompleteMintSt, mkAcceptPost preIncompleteMintSt, transitionD preIncompleteMintW (stateD (mkAcceptPost preIncompleteMintSt)))
   in [ mkNoAuxSemCase "preserved (delta==fee, nonzero==0) -> Terminal(Accepted)" Accept trOk []
      , mkNoAuxSemCase "lovelace mismatch -> Terminal(Rejected, ValueNotPreserved)" Accept trBadLove []
      , mkNoAuxSemCase "nonzero asset count -> Terminal(Rejected, ValueNotPreserved)" Accept trNonzero []
      , mkNoAuxSemCase "nonzero asset claiming Accepted refused" Reject trNonzeroClaimsAccept []
      , mkNoAuxSemCase "wrong stage (4) refused" Reject trWrongStage []
      , mkNoAuxSemCase "incomplete mint_cursor refused" Reject trIncompleteMint []
      , mkNoAuxShapeCase trOk
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect trOk [siblingIn]
      ]

-- 9. value_and_mint_v1 (prepareSelectedValidator) -----------------------------

prepareCases :: [Case]
prepareCases =
  let resolvers = [res0H, res1H]
      ps = [List (B <$> resolvers), B threadPolicy]
      preCtrl = mkVamControl (\n -> n {ncResolutionScheduleHash = schedHead}) id
      postCtrl = preCtrl {vmStage = 1, vmReplaySched = schedHead, vmReplayRemSched = schedHead}
      (pre, post, trans) = mkVamTransition 10 preCtrl postCtrl
      res = resolutionStateD (stateD pre) opHighOther (hashState post)
      ev = hashOneStepEvidence trans noAuxD
      out = preparedStateD res ev
      red :: Integer -> Data
      red idx = Constr 1 [Constr 0 [I 0, I 0, I idx, trans, noAuxD]]
      txAt :: Integer -> ByteString -> [ByteString] -> [TxInInfo] -> Tx
      txAt idx sh sigs extra =
        let outLov = if null extra then 1_800_000 else 2_000_000
         in mkSpendTx (Just (stepDatumD proverVkh (Just res))) sh (Just (stepDatumD proverVkh (Just out))) (red idx) 2_000_000 outLov 200_000 sigs extra []
      txWrongPhase =
        let resBad = resolutionStateD (stateD pre {stPhase = phaseInputSets}) opHighOther (hashState post)
            outBad = preparedStateD resBad ev
         in mkSpendTx (Just (stepDatumD proverVkh (Just resBad))) res0H (Just (stepDatumD proverVkh (Just outBad))) (red 0) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape =
        let redS = Constr 1 [Constr 0 [I 0, I 0, I 0, trans, noAuxD, I 99]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just res))) res0H (Just (stepDatumD proverVkh (Just out))) redS 2_000_000 1_800_000 200_000 [proverVkh] [] []
   in [ spendCase ps "selects first resolver with ProverOnly sig" Accept (txAt 0 res0H [proverVkh] [])
      , spendCase ps "selects second resolver with ProverOnly sig" Accept (txAt 1 res1H [proverVkh] [])
      , spendCase ps "resolver index out of bounds refused" Reject (txAt 2 res0H [proverVkh] [])
      , spendCase ps "missing prover signature refused" Reject (txAt 0 res0H [] [])
      , spendCase ps "wrong pre_state phase refused" Reject txWrongPhase
      , spendCase ps "D1: trailing field on PrepareSelected action" shapeOnlyAction txShape
      , spendCase ps "D2: sibling same-name thread spent alongside" d2Defect (txAt 0 res0H [proverVkh] [siblingIn])
      ]

-- 10. value_and_mint_replay_asset_semantic_v1 ---------------------------------

replayAssetCases :: [Case]
replayAssetCases =
  let descHash = blake2b256 descMulti
      acc0 = ValueAccSpec 2_000_000 mpfEmptyRoot 0 0
      acc1 = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 50) 1 1
      (_, root2, twoProof) = mpfTwoLeafInsertProof unitA 50 unitB 75
      acc2 = ValueAccSpec 2_000_000 root2 2 2
      mut0 = mutationD False 0 []
      mut1 = mutationD False 0 twoProof

      -- Step 1 (non-final asset 0 of 2): replay_asset_cursor 1 -> 2
      pre1 =
        mkVamControl
          (\n -> n {ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 2
                , vmReplaySched = schedHead
                , vmReplayCur = 0
                , vmReplayAssetCur = 1
                , vmReplayValHash = descHash
                , vmReplayRemSched = schedHead
                , vmAcc = acc0
                }
          )
      post1 = pre1 {vmReplayAssetCur = 2, vmAcc = acc1}
      tr1 = mkVamTransition 14 pre1 post1
      dClaim0 = descClaimD descMulti 0 descMultiPeaks descMultiSib0 2
      claim1 = foldClaimD polA "tokA" 50 mut0 acc0 (updatedD acc1) (Just dClaim0)
      aux1 = replayAssetAuxD 0 0 inKey0 schedTail descMulti 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mut0
      act1 = [claim1, I 0, I 0, trd tr1, I 0, I 0, B inKey0, B schedTail, I 0]

      -- Step 2 (final asset 1 of 2): completes input replay -> cur+1, assetCur=0, valHash=0^32, remSched=schedTail
      pre2 = post1
      post2 =
        pre2
          { vmReplayCur = 1
          , vmReplayAssetCur = 0
          , vmReplayValHash = noRejectionCodeHash
          , vmReplayRemSched = schedTail
          , vmAcc = acc2
          }
      tr2 = mkVamTransition 15 pre2 post2
      dClaim1 = descClaimD descMulti 1 descMultiPeaks descMultiSib1 2
      claim2 = foldClaimD polB "tokB" 75 mut1 acc1 (updatedD acc2) (Just dClaim1)
      aux2 = replayAssetAuxD 0 0 inKey0 schedTail descMulti 1 polB "tokB" 75 descMultiPeaks descMultiSib1 mut1
      act2 = [claim2, I 0, I 0, trd tr2, I 0, I 0, B inKey0, B schedTail, I 0]

      -- Limit exceeded -> Terminal(Rejected, InputAssetAccumulationLimit(-1, 0))
      accFull = ValueAccSpec 2_000_000 mpfEmptyRoot maxDistinctAssetCount 0
      preLim = pre1 {vmAcc = accFull}
      preLimW = encodeValueAndMintControlModel preLim
      preLimSt = mkVamState 14 preLimW
      postLimSt = mkRejectPost preLimSt (Constr reasonInputAssetAccumulationLimit [I unsetReasonCoordinate, I 0])
      trLim = (preLimSt, postLimSt, transitionD preLimW (stateD postLimSt))
      claimLim = foldClaimD polA "tokA" 50 mut0 accFull limitExceededD (Just dClaim0)
      actLim = [claimLim, I 0, I 0, trd trLim, I 0, I 0, B inKey0, B schedTail, I 0]

      -- Rejects
      claimInv = foldClaimD polA "tokA" 50 mut0 acc0 mutationInvalidD (Just dClaim0)
      actInv = [claimInv, I 0, I 0, trd tr1, I 0, I 0, B inKey0, B schedTail, I 0]
      claimWrongPre = foldClaimD polA "tokA" 50 mut0 acc1 (updatedD acc1) (Just dClaim0)
      actWrongPre = [claimWrongPre, I 0, I 0, trd tr1, I 0, I 0, B inKey0, B schedTail, I 0]
      actSrcKind1 = [claim1, I 0, I 0, trd tr1, I 1, I 0, B inKey0, B schedTail, I 0]
      auxSrcKind1 = replayAssetAuxD 1 0 inKey0 schedTail descMulti 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mut0
      badDescClaim = descClaimD desc0NoAssets 0 descMultiPeaks descMultiSib0 2
      claimBadDesc = foldClaimD polA "tokA" 50 mut0 acc0 (updatedD acc1) (Just badDescClaim)
      actBadDesc = [claimBadDesc, I 0, I 0, trd tr1, I 0, I 0, B inKey0, B schedTail, I 0]
      auxBadDesc = replayAssetAuxD 0 0 inKey0 schedTail desc0NoAssets 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mut0

      wdrlOk = [(yieldCred, 0)]
      redOk = [(Rewarding yieldCred, I 0)]
      wrongRoleRef = mkYieldRefIn authPolicy "WrongRole" (Just yieldH)
   in [ mkAssetDispCase "non-final replay asset advances cursor 1 -> 2" Accept tr1 aux1 act1 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "final replay asset completes input and advances schedule" Accept tr2 aux2 act2 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "AssetLimitExceeded -> Rejected(InputAssetAccumulationLimit)" Accept trLim aux1 actLim [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "MutationInvalid outcome refused" Reject tr1 aux1 actInv [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "pre_value_accumulator mismatch refused" Reject tr1 aux1 actWrongPre [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "source_kind=1 refused" Reject tr1 auxSrcKind1 actSrcKind1 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "descriptor_cbor hash mismatch refused" Reject tr1 auxBadDesc actBadDesc [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "missing yield withdrawal refused" Reject tr1 aux1 act1 [] [validYieldRefIn] [] []
      , mkAssetDispCase "wrong yield role NFT refused" Reject tr1 aux1 act1 [] [wrongRoleRef] wdrlOk redOk
      , mkAssetDispCase "L17: zero withdrawal without explicit withdraw redeemer" l17Redundant tr1 aux1 act1 [] [validYieldRefIn] wdrlOk []
      , mkAssetDispCase "D1: trailing field on action" shapeOnlyAction tr1 aux1 (act1 <> [I 99]) [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "D2: sibling same-name thread spent alongside" d2Defect tr1 aux1 act1 [siblingIn] [validYieldRefIn] wdrlOk redOk
      ]
  where
    trd (_, _, t) = t

-- 11. value_and_mint_output_asset_semantic_v1 ---------------------------------

outputAssetCases :: [Case]
outputAssetCases =
  let descHash = blake2b256 descMulti
      (_, root2, _) = mpfTwoLeafInsertProof unitA 50 unitB 75
      accStart = ValueAccSpec 200_000 root2 2 2
      accMid = ValueAccSpec 200_000 (h32 0x91) 3 1
      accEnd = ValueAccSpec 200_000 (h32 0x92) 4 0
      mut0 = mutationD True 50 []
      mut1 = mutationD True 75 []

      -- Step 1 (non-final output asset 0 of 2): output_asset_cursor 1 -> 2
      pre1 =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 3
                , vmReplaySched = schedHead
                , vmReplayCur = 2
                , vmReplayRemSched = emptySchedHashModel
                , vmOutCur = 0
                , vmOutAssetCur = 1
                , vmReplayValHash = descHash
                , vmAcc = accStart
                }
          )
      post1 = pre1 {vmOutAssetCur = 2, vmAcc = accMid}
      tr1 = mkVamTransition 21 pre1 post1
      dClaim0 = descClaimD descMulti 0 descMultiPeaks descMultiSib0 2
      claim1 = foldClaimD polA "tokA" 50 mut0 accStart (updatedD accMid) (Just dClaim0)
      aux1 = outputAssetAuxD 0 descMulti 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mut0
      act1 = [claim1, I 0, I 0, trd tr1, I 0, I 0]

      -- Step 2 (final output asset 1 of 2): outCur+1, outAssetCur=0, valHash=0^32
      pre2 = post1
      post2 = pre2 {vmOutCur = 1, vmOutAssetCur = 0, vmReplayValHash = noRejectionCodeHash, vmAcc = accEnd}
      tr2 = mkVamTransition 22 pre2 post2
      dClaim1 = descClaimD descMulti 1 descMultiPeaks descMultiSib1 2
      claim2 = foldClaimD polB "tokB" 75 mut1 accMid (updatedD accEnd) (Just dClaim1)
      aux2 = outputAssetAuxD 0 descMulti 1 polB "tokB" 75 descMultiPeaks descMultiSib1 mut1
      act2 = [claim2, I 0, I 0, trd tr2, I 0, I 0]

      -- Limit exceeded -> Rejected(OutputAssetAccumulationLimit(0, 0))
      accFull = ValueAccSpec 200_000 mpfEmptyRoot maxDistinctAssetCount 0
      preLim = pre1 {vmAcc = accFull}
      preLimW = encodeValueAndMintControlModel preLim
      preLimSt = mkVamState 21 preLimW
      postLimSt = mkRejectPost preLimSt (Constr reasonOutputAssetAccumulationLimit [I 0, I 0])
      trLim = (preLimSt, postLimSt, transitionD preLimW (stateD postLimSt))
      claimLim = foldClaimD polA "tokA" 50 mut0 accFull limitExceededD (Just dClaim0)
      actLim = [claimLim, I 0, I 0, trd trLim, I 0, I 0]

      -- Rejects
      claimInv = foldClaimD polA "tokA" 50 mut0 accStart mutationInvalidD (Just dClaim0)
      actInv = [claimInv, I 0, I 0, trd tr1, I 0, I 0]
      actWrongOutIdx = [claim1, I 0, I 0, trd tr1, I 1, I 0]
      auxWrongOutIdx = outputAssetAuxD 1 descMulti 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mut0
      badDescClaim = descClaimD desc0NoAssets 0 descMultiPeaks descMultiSib0 2
      claimBadDesc = foldClaimD polA "tokA" 50 mut0 accStart (updatedD accMid) (Just badDescClaim)
      actBadDesc = [claimBadDesc, I 0, I 0, trd tr1, I 0, I 0]
      auxBadDesc = outputAssetAuxD 0 desc0NoAssets 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mut0

      wdrlOk = [(yieldCred, 0)]
      redOk = [(Rewarding yieldCred, I 0)]
   in [ mkAssetDispCase "non-final output asset advances cursor 1 -> 2" Accept tr1 aux1 act1 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "final output asset completes output and clears hash" Accept tr2 aux2 act2 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "AssetLimitExceeded -> Rejected(OutputAssetAccumulationLimit)" Accept trLim aux1 actLim [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "MutationInvalid outcome refused" Reject tr1 aux1 actInv [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "wrong ledger_output_index refused" Reject tr1 auxWrongOutIdx actWrongOutIdx [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "descriptor_cbor hash mismatch refused" Reject tr1 auxBadDesc actBadDesc [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "missing yield withdrawal refused" Reject tr1 aux1 act1 [] [validYieldRefIn] [] []
      , mkAssetDispCase "D1: trailing field on action" shapeOnlyAction tr1 aux1 (act1 <> [I 99]) [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "D2: sibling same-name thread spent alongside" d2Defect tr1 aux1 act1 [siblingIn] [validYieldRefIn] wdrlOk redOk
      ]
  where
    trd (_, _, t) = t

-- 12. value_and_mint_mint_asset_semantic_v1 -----------------------------------

mintAssetCases :: [Case]
mintAssetCases =
  let leaf0 = mintLeafHashModel polA "tokA" 100
      leaf1 = mintLeafHashModel polB "tokB" (-25)
      mintLeaves = [leaf0, leaf1]
      mintPeaks = buildPeaks mintLeaves
      sib0 = merkleSiblings mintLeaves 0
      sib1 = merkleSiblings mintLeaves 1
      acc0 = ValueAccSpec 200_000 mpfEmptyRoot 0 0
      acc1 = ValueAccSpec 200_000 (mpfSingleRoot unitA 100) 1 1
      acc2 = ValueAccSpec 200_000 (h32 0x93) 2 2
      mut0 = mutationD False 0 []
      mut1 = mutationD False 0 []

      -- Mint positive quantity at mint_cursor = 0
      pre0 =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncMintCount = 2, ncMintPeaks = mintPeaks, ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 4
                , vmReplaySched = schedHead
                , vmReplayCur = 2
                , vmReplayRemSched = emptySchedHashModel
                , vmOutCur = 1
                , vmMintCur = 0
                , vmAcc = acc0
                }
          )
      post0 = pre0 {vmMintCur = 1, vmAcc = acc1}
      tr0 = mkVamTransition 28 pre0 post0
      claim0 = foldClaimD polA "tokA" 100 mut0 acc0 (updatedD acc1) Nothing
      aux0 = mintAssetAuxD 0 polA "tokA" 100 sib0 mut0
      act0 = [claim0, I 0, I 0, trd tr0, I 0, List (B <$> sib0), I 0]

      -- Burn negative quantity at mint_cursor = 1
      pre1 = post0
      post1 = pre1 {vmMintCur = 2, vmAcc = acc2}
      tr1 = mkVamTransition 29 pre1 post1
      claim1 = foldClaimD polB "tokB" (-25) mut1 acc1 (updatedD acc2) Nothing
      aux1 = mintAssetAuxD 1 polB "tokB" (-25) sib1 mut1
      act1 = [claim1, I 0, I 0, trd tr1, I 1, List (B <$> sib1), I 0]

      -- Limit exceeded -> Rejected(MintAssetAccumulationLimit(0))
      accFull = ValueAccSpec 200_000 mpfEmptyRoot maxDistinctAssetCount 0
      preLim = pre0 {vmAcc = accFull}
      preLimW = encodeValueAndMintControlModel preLim
      preLimSt = mkVamState 28 preLimW
      postLimSt = mkRejectPost preLimSt (Constr reasonMintAssetAccumulationLimit [I 0])
      trLim = (preLimSt, postLimSt, transitionD preLimW (stateD postLimSt))
      claimLim = foldClaimD polA "tokA" 100 mut0 accFull limitExceededD Nothing
      actLim = [claimLim, I 0, I 0, trd trLim, I 0, List (B <$> sib0), I 0]

      -- Rejects
      claimInv = foldClaimD polA "tokA" 100 mut0 acc0 mutationInvalidD Nothing
      actInv = [claimInv, I 0, I 0, trd tr0, I 0, List (B <$> sib0), I 0]
      dClaim = descClaimD descMulti 0 descMultiPeaks descMultiSib0 2
      claimWithDesc = foldClaimD polA "tokA" 100 mut0 acc0 (updatedD acc1) (Just dClaim)
      actWithDesc = [claimWithDesc, I 0, I 0, trd tr0, I 0, List (B <$> sib0), I 0]
      claimZeroQty = foldClaimD polA "tokA" 0 mut0 acc0 (updatedD acc1) Nothing
      auxZeroQty = mintAssetAuxD 0 polA "tokA" 0 sib0 mut0
      actZeroQty = [claimZeroQty, I 0, I 0, trd tr0, I 0, List (B <$> sib0), I 0]
      auxBadSib = mintAssetAuxD 0 polA "tokA" 100 [h32 0xee] mut0
      actBadSib = [claim0, I 0, I 0, trd tr0, I 0, List [B (h32 0xee)], I 0]

      wdrlOk = [(yieldCred, 0)]
      redOk = [(Rewarding yieldCred, I 0)]
   in [ mkAssetDispCase "mint positive quantity advances mint_cursor 0 -> 1" Accept tr0 aux0 act0 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "burn negative quantity advances mint_cursor 1 -> 2" Accept tr1 aux1 act1 [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "AssetLimitExceeded -> Rejected(MintAssetAccumulationLimit)" Accept trLim aux0 actLim [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "MutationInvalid outcome refused" Reject tr0 aux0 actInv [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "Some(descriptor) on mint claim refused" Reject tr0 aux0 actWithDesc [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "zero mint quantity refused" Reject tr0 auxZeroQty actZeroQty [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "bad mint Merkle sibling refused" Reject tr0 auxBadSib actBadSib [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "missing yield withdrawal refused" Reject tr0 aux0 act0 [] [validYieldRefIn] [] []
      , mkAssetDispCase "D1: trailing field on action" shapeOnlyAction tr0 aux0 (act0 <> [I 99]) [] [validYieldRefIn] wdrlOk redOk
      , mkAssetDispCase "D2: sibling same-name thread spent alongside" d2Defect tr0 aux0 act0 [siblingIn] [validYieldRefIn] wdrlOk redOk
      ]
  where
    trd (_, _, t) = t

-- 13. value_and_mint_asset_fold_yield (withdraw-only!) ------------------------

assetFoldYieldCases :: [Case]
assetFoldYieldCases =
  let wrapClaim claim = Constr 1 [Constr 0 [claim]]
      mkYieldCase label expect dispSh claim =
        rewardCase yieldParams label expect (mkAssetFoldYieldTx [(ownRef, dispSh, wrapClaim claim)])

      acc0 = ValueAccSpec 2_000_000 mpfEmptyRoot 0 0
      acc1 = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 50) 1 1
      acc1Upd = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 100) 2 1
      acc1Cancel = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 0) 2 0
      (_, root2, twoProof) = mpfTwoLeafInsertProof unitA 50 unitB 75
      acc2 = ValueAccSpec 2_000_000 root2 2 2
      accFull = ValueAccSpec 2_000_000 mpfEmptyRoot maxDistinctAssetCount 0

      dClaim0 = descClaimD descMulti 0 descMultiPeaks descMultiSib0 2
      dClaim1 = descClaimD descMulti 1 descMultiPeaks descMultiSib1 2

      -- Replay dispatcher cases (negate_quantity = False, descriptor = Some)
      replayInsertClaim = foldClaimD polA "tokA" 50 (mutationD False 0 []) acc0 (updatedD acc1) (Just dClaim0)
      replayUpdateClaim = foldClaimD polA "tokA" 50 (mutationD True 50 []) acc1 (updatedD acc1Upd) (Just dClaim0)
      replay2ndLeafClaim = foldClaimD polB "tokB" 75 (mutationD False 0 twoProof) acc1 (updatedD acc2) (Just dClaim1)
      replayLimitClaim = foldClaimD polA "tokA" 50 (mutationD False 0 []) accFull limitExceededD (Just dClaim0)

      -- Output dispatcher cases (negate_quantity = True, descriptor = Some)
      outputCancelClaim = foldClaimD polA "tokA" 50 (mutationD True 50 []) acc1 (updatedD acc1Cancel) (Just dClaim0)
      outputNoNegClaim = foldClaimD polA "tokA" 50 (mutationD True 50 []) acc1 (updatedD acc1Upd) (Just dClaim0)

      -- Mint dispatcher cases (negate_quantity = False, descriptor = None)
      mintInsertClaim = foldClaimD polA "tokA" 50 (mutationD False 0 []) acc0 (updatedD acc1) Nothing
      mintBurnCancelClaim = foldClaimD polA "tokA" (-50) (mutationD True 50 []) acc1 (updatedD acc1Cancel) Nothing
      mintWithDescClaim = foldClaimD polA "tokA" 50 (mutationD False 0 []) acc0 (updatedD acc1) (Just dClaim0)

      -- Rejects: descriptor/dispatcher mismatch, invalid outcomes, proof/count guards, dispatch uniqueness
      replayNoneDescClaim = foldClaimD polA "tokA" 50 (mutationD False 0 []) acc0 (updatedD acc1) Nothing
      mutInvClaim = foldClaimD polA "tokA" 50 (mutationD False 0 []) acc0 mutationInvalidD (Just dClaim0)
      wrongAssetCntClaim =
        foldClaimD
          polA
          "tokA"
          50
          (mutationD False 0 [])
          acc0
          (updatedD acc1)
          (Just (descClaimD descMulti 0 descMultiPeaks descMultiSib0 3))
      badDescSibClaim =
        foldClaimD
          polA
          "tokA"
          50
          (mutationD False 0 [])
          acc0
          (updatedD acc1)
          (Just (descClaimD descMulti 0 descMultiPeaks [h32 0xee] 2))
      badOldDeltaOnInsertClaim =
        foldClaimD polA "tokA" 50 (mutationD False 5 []) acc0 (updatedD acc1) Nothing
      overlongProof = replicate 17 (Constr 2 [I 0, B (h32 0xaa), B (h32 0xbb)])
      tooManyStepsClaim =
        foldClaimD polA "tokA" 50 (mutationD False 0 overlongProof) acc0 (updatedD acc1) Nothing
      accZeroNonzero = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 50) 1 0
      negNonzeroClaim =
        foldClaimD polA "tokA" (-50) (mutationD True 50 []) accZeroNonzero (updatedD (ValueAccSpec 2_000_000 (mpfSingleRoot unitA 0) 2 (-1))) Nothing
      noDispTx = mkAssetFoldYieldTx [(ownRef, h28 0x99, wrapClaim mintInsertClaim)]
      twoDispTx = mkAssetFoldYieldTx [(ownRef, replayDispH, wrapClaim replayInsertClaim), (otherRef, mintDispH, wrapClaim mintInsertClaim)]
   in [ mkYieldCase "replay dispatcher: insert new asset into empty root" Accept replayDispH replayInsertClaim
      , mkYieldCase "replay dispatcher: update existing asset (paired fold)" Accept replayDispH replayUpdateClaim
      , mkYieldCase "replay dispatcher: insert 2nd asset with Leaf MPF step" Accept replayDispH replay2ndLeafClaim
      , mkYieldCase "replay dispatcher: AssetLimitExceeded at 16384" Accept replayDispH replayLimitClaim
      , mkYieldCase "output dispatcher: negates quantity and cancels to 0 nonzero" Accept outputDispH outputCancelClaim
      , mkYieldCase "output dispatcher: non-negated outcome refused" Reject outputDispH outputNoNegClaim
      , mkYieldCase "mint dispatcher: None descriptor + positive mint insert" Accept mintDispH mintInsertClaim
      , mkYieldCase "mint dispatcher: negative burn cancels to 0 nonzero" Accept mintDispH mintBurnCancelClaim
      , mkYieldCase "mint dispatcher: Some(descriptor) refused" Reject mintDispH mintWithDescClaim
      , mkYieldCase "replay dispatcher: None descriptor refused" Reject replayDispH replayNoneDescClaim
      , mkYieldCase "MutationInvalid outcome refused" Reject replayDispH mutInvClaim
      , mkYieldCase "wrong descriptor asset_count refused" Reject replayDispH wrongAssetCntClaim
      , mkYieldCase "corrupted descriptor asset Merkle proof refused" Reject replayDispH badDescSibClaim
      , mkYieldCase "insert with delta_was_present=False and old_delta/=0 refused" Reject mintDispH badOldDeltaOnInsertClaim
      , mkYieldCase "MPF proof exceeding 16 steps refused" Reject mintDispH tooManyStepsClaim
      , mkYieldCase "next_nonzero_count < 0 refused" Reject mintDispH negNonzeroClaim
      , rewardCase yieldParams "zero matching dispatcher inputs refused" Reject noDispTx
      , rewardCase yieldParams "two matching dispatcher inputs refused" Reject twoDispTx
      ]

-- Direct runtime coverage of K099 library entry points (pure engine, monolithic
-- per-kind asset verifiers, aggregate verify_value_and_mint & one_step) -------

k099DirectTests :: TestTree
k099DirectTests =
  let evalOk :: Script -> [Data] -> Bool
      evalOk s args = isJust (fst (evaluated s args))

      applyMutScript :: Script
      applyMutScript =
        compiled $
          plam $ \accD unitD qtyD mutD expectedD ->
            pcheck (papplyValueAssetMutation # accD # (pasByteStr # unitD) # (pasInt # qtyD) # mutD #== expectedD)

      verifyVamScript :: Script
      verifyVamScript =
        compiled $
          plam $ \preD witD auxD ->
            pcheck (pverifyValueAndMint preprodTesting # preD # witD # auxD)

      oneStepScript :: Script
      oneStepScript =
        compiled $
          plam $ \preD evD ->
            pcheck (pverifyValueAndMintOneStepV1 preprodTesting # preD # evD)

      replayAssetSemScript :: Script
      replayAssetSemScript =
        compiled $
          plam $ \preD witD skD iiD keyD nsD descD aiD polD nmD qtyD pksD sibsD mutD ->
            pcheck $
              pverifyValueAndMintReplayAssetSemanticsV1
                preD
                witD
                (pasInt # skD)
                (pasInt # iiD)
                (pasByteStr # keyD)
                (pasByteStr # nsD)
                (pasByteStr # descD)
                (pasInt # aiD)
                (pasByteStr # polD)
                (pasByteStr # nmD)
                (pasInt # qtyD)
                (pasList # pksD)
                (pasList # sibsD)
                mutD

      outputAssetSemScript :: Script
      outputAssetSemScript =
        compiled $
          plam $ \preD witD oiD descD aiD polD nmD qtyD pksD sibsD mutD ->
            pcheck $
              pverifyValueAndMintOutputAssetSemanticsV1
                preD
                witD
                (pasInt # oiD)
                (pasByteStr # descD)
                (pasInt # aiD)
                (pasByteStr # polD)
                (pasByteStr # nmD)
                (pasInt # qtyD)
                (pasList # pksD)
                (pasList # sibsD)
                mutD

      mintAssetSemScript :: Script
      mintAssetSemScript =
        compiled $
          plam $ \preD witD miD polD nmD qtyD sibsD mutD ->
            pcheck $
              pverifyValueAndMintMintAssetSemanticsV1
                preD
                witD
                (pasInt # miD)
                (pasByteStr # polD)
                (pasByteStr # nmD)
                (pasInt # qtyD)
                (pasList # sibsD)
                mutD

      acc0 = ValueAccSpec 2_000_000 mpfEmptyRoot 0 0
      acc1 = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 50) 1 1
      accCancel = ValueAccSpec 2_000_000 (mpfSingleRoot unitA 0) 2 0
      accFull = ValueAccSpec 2_000_000 mpfEmptyRoot maxDistinctAssetCount 0

      -- Stage 0 transition for verify_value_and_mint & one_step
      s0PreCtrl = mkVamControl (\n -> n {ncResolutionScheduleHash = schedHead}) id
      s0PostCtrl = s0PreCtrl {vmStage = 1, vmReplaySched = schedHead, vmReplayRemSched = schedHead}
      (s0Pre, _, s0Trans) = mkVamTransition 10 s0PreCtrl s0PostCtrl

      -- Replay asset monolithic step
      descHash = blake2b256 descMulti
      raPreCtrl =
        mkVamControl
          (\n -> n {ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 2
                , vmReplaySched = schedHead
                , vmReplayCur = 0
                , vmReplayAssetCur = 1
                , vmReplayValHash = descHash
                , vmReplayRemSched = schedHead
                , vmAcc = acc0
                }
          )
      raPostCtrl = raPreCtrl {vmReplayAssetCur = 2, vmAcc = acc1}
      (raPre, _, raTrans) = mkVamTransition 14 raPreCtrl raPostCtrl
      mutIns = mutationD False 0 []
      raAux = replayAssetAuxD 0 0 inKey0 schedTail descMulti 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mutIns

      -- Output asset monolithic step
      oaPreCtrl =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 3
                , vmReplaySched = schedHead
                , vmReplayCur = 2
                , vmReplayRemSched = emptySchedHashModel
                , vmOutCur = 0
                , vmOutAssetCur = 1
                , vmReplayValHash = descHash
                , vmAcc = acc1
                }
          )
      oaPostCtrl = oaPreCtrl {vmOutAssetCur = 2, vmAcc = accCancel}
      (oaPre, _, oaTrans) = mkVamTransition 21 oaPreCtrl oaPostCtrl
      mutUpd = mutationD True 50 []
      oaAux = outputAssetAuxD 0 descMulti 0 polA "tokA" 50 descMultiPeaks descMultiSib0 mutUpd

      -- Mint asset monolithic step
      mintLeaf0 = mintLeafHashModel polA "tokA" 50
      mintPeaks0 = buildPeaks [mintLeaf0]
      maPreCtrl =
        mkVamControl
          (\n -> n {ncOutputCount = 1, ncMintCount = 1, ncMintPeaks = mintPeaks0, ncResolutionScheduleHash = schedHead})
          ( \v ->
              v
                { vmStage = 4
                , vmReplaySched = schedHead
                , vmReplayCur = 2
                , vmReplayRemSched = emptySchedHashModel
                , vmOutCur = 1
                , vmMintCur = 0
                , vmAcc = acc0
                }
          )
      maPostCtrl = maPreCtrl {vmMintCur = 1, vmAcc = acc1}
      (maPre, _, maTrans) = mkVamTransition 28 maPreCtrl maPostCtrl
      maAux = mintAssetAuxD 0 polA "tokA" 50 [] mutIns
   in testGroup
        "K099 direct library verifiers"
        [ testCase "apply_value_asset_mutation: insert into empty -> Updated" $
            assertBool "expected Updated" $
              evalOk applyMutScript [valueAccD acc0, B unitA, I 50, mutIns, updatedD acc1]
        , testCase "apply_value_asset_mutation: entry_count == 16384 -> AssetLimitExceeded" $
            assertBool "expected AssetLimitExceeded" $
              evalOk applyMutScript [valueAccD accFull, B unitA, I 50, mutIns, limitExceededD]
        , testCase "apply_value_asset_mutation: zero quantity_delta -> MutationInvalid" $
            assertBool "expected MutationInvalid" $
              evalOk applyMutScript [valueAccD acc0, B unitA, I 0, mutIns, mutationInvalidD]
        , testCase "verify_value_and_mint_replay_asset_semantics_v1: valid asset 0" $
            assertBool "expected True" $
              evalOk
                replayAssetSemScript
                [stateD raPre, raTrans, I 0, I 0, B inKey0, B schedTail, B descMulti, I 0, B polA, B "tokA", I 50, peaksD descMultiPeaks, List (B <$> descMultiSib0), mutIns]
        , testCase "verify_value_and_mint_output_asset_semantics_v1: valid cancel" $
            assertBool "expected True" $
              evalOk
                outputAssetSemScript
                [stateD oaPre, oaTrans, I 0, B descMulti, I 0, B polA, B "tokA", I 50, peaksD descMultiPeaks, List (B <$> descMultiSib0), mutUpd]
        , testCase "verify_value_and_mint_mint_asset_semantics_v1: valid mint 0" $
            assertBool "expected True" $
              evalOk
                mintAssetSemScript
                [stateD maPre, maTrans, I 0, B polA, B "tokA", I 50, List [], mutIns]
        , testCase "verify_value_and_mint: stage 0, stage 2 asset, stage 3 asset, stage 4 mint" $ do
            assertBool "stage 0" $ evalOk verifyVamScript [stateD s0Pre, s0Trans, noAuxD]
            assertBool "stage 2 replay asset" $ evalOk verifyVamScript [stateD raPre, raTrans, raAux]
            assertBool "stage 3 output asset" $ evalOk verifyVamScript [stateD oaPre, oaTrans, oaAux]
            assertBool "stage 4 mint asset" $ evalOk verifyVamScript [stateD maPre, maTrans, maAux]
            assertBool "stage 0 wrong aux rejected" $ not (evalOk verifyVamScript [stateD s0Pre, s0Trans, maAux])
        , testCase "verify_value_and_mint_one_step_v1: valid and wrong-phase rejected" $ do
            assertBool "valid stage 0 one-step" $ evalOk oneStepScript [stateD s0Pre, Constr 0 [s0Trans, noAuxD]]
            assertBool "wrong phase rejected" $ not (evalOk oneStepScript [stateD s0Pre {stPhase = phaseInputSets}, Constr 0 [s0Trans, noAuxD]])
        ]

-- Suite assembly (all 13 validators / 26 handlers) ----------------------------

vt :: Text -> Text
vt name = "fraud_proofs/validation_trace/" <> name

spendAndElse :: Ledger -> Text -> [Data] -> [Case] -> TestTree
spendAndElse ledger base ps cs =
  testGroup
    (Text.unpack base)
    [ differentialPort ledger (vt (base <> ".spend")) cs
    , differentialPort ledger (vt (base <> ".else")) (elseCases ps)
    ]

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation-trace value-and-mint (P100 + P101: 13 validators / 26 handlers)"
    [ spendAndElse ledger "value_and_mint_begin_semantic_v1.main" sem2Params beginCases
    , spendAndElse ledger "value_and_mint_replay_begin_semantic_v1.main" sem2Params replayBeginCases
    , spendAndElse ledger "value_and_mint_replay_input_semantic_v1.main" sem2Params replayInputCases
    , spendAndElse ledger "value_and_mint_replay_finish_semantic_v1.main" sem2Params replayFinishCases
    , spendAndElse ledger "value_and_mint_output_descriptor_semantic_v1.main" sem2Params outputDescriptorCases
    , spendAndElse ledger "value_and_mint_output_finish_semantic_v1.main" sem2Params outputFinishCases
    , spendAndElse ledger "value_and_mint_mint_finish_semantic_v1.main" sem2Params mintFinishCases
    , spendAndElse ledger "value_and_mint_finalize_semantic_v1.main" sem2Params finalizeCases
    , spendAndElse ledger "value_and_mint_v1.main" [List [B res0H, B res1H], B threadPolicy] prepareCases
    , spendAndElse ledger "value_and_mint_replay_asset_semantic_v1.main" sem3Params replayAssetCases
    , spendAndElse ledger "value_and_mint_output_asset_semantic_v1.main" sem3Params outputAssetCases
    , spendAndElse ledger "value_and_mint_mint_asset_semantic_v1.main" sem3Params mintAssetCases
    , testGroup
        "value_and_mint_asset_fold_yield.main"
        [ differentialPort ledger (vt "value_and_mint_asset_fold_yield.main.withdraw") assetFoldYieldCases
        , differentialPort ledger (vt "value_and_mint_asset_fold_yield.main.else") (yieldElseCases yieldParams)
        ]
    , k099DirectTests
    ]
