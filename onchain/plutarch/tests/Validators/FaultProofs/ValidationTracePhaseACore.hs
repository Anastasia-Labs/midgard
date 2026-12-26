{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for Phase-A core validation-trace validators
(11 blueprint validators, 22 handlers `.spend` + `.else`):

* P096 (@input_sets@, 3):
  * @fraud_proofs/validation_trace/input_sets_v1.main@
  * @fraud_proofs/validation_trace/input_sets_empty_semantic_v1.main@
  * @fraud_proofs/validation_trace/input_sets_item_semantic_v1.main@
* P094 (@signatures@, 5):
  * @fraud_proofs/validation_trace/signatures_v1.main@
  * @fraud_proofs/validation_trace/signatures_address_item_semantic_v1.main@
  * @fraud_proofs/validation_trace/signatures_advance_semantic_v1.main@
  * @fraud_proofs/validation_trace/signatures_handoff_semantic_v1.main@
  * @fraud_proofs/validation_trace/signatures_required_item_semantic_v1.main@
* P091 (@phase_a_script_preconditions@, 3):
  * @fraud_proofs/validation_trace/phase_a_script_preconditions_v1.main@
  * @fraud_proofs/validation_trace/phase_a_script_preconditions_item_semantic_v1.main@
  * @fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTracePhaseACore (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.VmWitness1Model (
  InputSetsSpec (..),
  PhaseANativeSpec (..),
  PreconditionsSpec (..),
  SignaturesSpec (..),
  StateSpec (..),
  defaultCtxCbor,
  emptySchedHashModel,
  encodeInputSetsModel,
  encodePhaseANativeModel,
  encodePreconditionsModel,
  encodeResolveInitialModel,
  encodeSignaturesModel,
  h28,
  h32,
  peaksD,
  schedNodeHashModel,
  stateD,
  transitionD,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationMachine.InputSets (
  reasonDuplicateInput,
  reasonEmptyInputs,
  reasonValidityIntervalMalformed,
 )
import Midgard.FaultProof.ValidationMachine.PhaseAScriptPreconditions (
  reasonObserverOrderInvalid,
  reasonObserversForbiddenOnUntaggedNetwork,
  reasonScriptIntegrityHashMissing,
 )
import Midgard.FaultProof.ValidationMachine.Signatures (
  reasonAddressWitnessSignatureInvalid,
  reasonRequiredSignerUnsigned,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  phaseInputSets,
  phasePhaseANativeScripts,
  phasePhaseAScriptPreconditions,
  phaseResolveInputs,
  phaseSignatures,
 )
import PlutusLedgerApi.V3 (Data (..), TxInInfo)
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  PhaseATx (..),
  aboveLastProofD,
  awardH,
  belowFirstProofD,
  betweenProofD,
  certPolicy,
  d2Defect,
  elseCases,
  emptySignerProofD,
  fieldChunkAuxD,
  fieldItemAuxD,
  hashOneStepEvidence,
  hashState,
  inlineCarriageD,
  membershipProofD,
  mkPhaseATx,
  mkRawRefIn,
  mkRejectPost,
  mkSpendTx,
  mkState,
  noAuxD,
  noSignerProofD,
  opHighOther,
  preparedStateD,
  proverVkh,
  rawCarriageD,
  reqSignerAuxD,
  res0H,
  res1H,
  res2H,
  res3H,
  resolutionStateD,
  shapeOnlyAction,
  siblingIn,
  signerFrontierCommitment,
  signerFrontierPeaks,
  signerMembershipSiblings,
  spendCase,
  stepDatumD,
  threadPolicy,
  winningStateD,
 )

-- Shared builder helpers ------------------------------------------------------

sem2Params, sem3Params :: [Data]
sem2Params = [B awardH, B threadPolicy]
sem3Params = [B awardH, B threadPolicy, B certPolicy]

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

mkDoorSemCase ::
  String ->
  Expect ->
  (StateSpec, StateSpec, Data) ->
  Data ->
  [Data] ->
  [TxInInfo] ->
  [TxInInfo] ->
  Case
mkDoorSemCase label expect (pre, post, trans) aux extraActionFields extraIns refs =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      red = Constr 1 [Constr 0 ([I 0, I 0, trans] <> extraActionFields)]
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace [] extraIns refs
   in spendCase sem3Params label expect tx

mkPrepareCases ::
  [ByteString] ->
  Integer ->
  (StateSpec, StateSpec, Data) ->
  Data ->
  Int ->
  Int ->
  [Case]
mkPrepareCases resolvers wrongPhase (pre, post, trans) aux idxA idxB =
  let ps = [List (B <$> resolvers), B threadPolicy]
      res = resolutionStateD (stateD pre) opHighOther (hashState post)
      ev = hashOneStepEvidence trans aux
      out = preparedStateD res ev
      red idx = Constr 1 [Constr 0 [I 0, I 0, I (toInteger idx), trans, aux]]
      txAt idx sh sigs extra =
        let outLov = if null extra then 1_800_000 else 2_000_000
         in mkSpendTx (Just (stepDatumD proverVkh (Just res))) sh (Just (stepDatumD proverVkh (Just out))) (red idx) 2_000_000 outLov 200_000 sigs extra []
      txWrongPhase =
        let preBad = pre {stPhase = wrongPhase}
            resBad = resolutionStateD (stateD preBad) opHighOther (hashState post)
            outBad = preparedStateD resBad ev
         in mkSpendTx (Just (stepDatumD proverVkh (Just resBad))) (resolvers !! idxA) (Just (stepDatumD proverVkh (Just outBad))) (red idxA) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape =
        let redS = Constr 1 [Constr 0 [I 0, I 0, I (toInteger idxA), trans, aux, I 99]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just res))) (resolvers !! idxA) (Just (stepDatumD proverVkh (Just out))) redS 2_000_000 1_800_000 200_000 [proverVkh] [] []
   in [ spendCase ps "selects first resolver with ProverOnly sig" Accept (txAt idxA (resolvers !! idxA) [proverVkh] [])
      , spendCase ps "selects second resolver with ProverOnly sig" Accept (txAt idxB (resolvers !! idxB) [proverVkh] [])
      , spendCase ps "resolver index out of bounds refused" Reject (txAt (length resolvers) (resolvers !! idxA) [proverVkh] [])
      , spendCase ps "missing prover signature refused" Reject (txAt idxA (resolvers !! idxA) [] [])
      , spendCase ps "wrong pre_state phase refused" Reject txWrongPhase
      , spendCase ps "D1: trailing field on PrepareSelected action" shapeOnlyAction txShape
      , spendCase ps "D2: sibling same-name thread spent alongside" d2Defect (txAt idxA (resolvers !! idxA) [proverVkh] [siblingIn])
      ]

-- =============================================================================
-- P096: InputSets (3 validators)
-- =============================================================================

inKeyA, inKeyB, inKeyC, inKeyD, inKeyBad :: ByteString
inKeyA = SF.inputItem (h32 0x10) 0
inKeyB = SF.inputItem (h32 0x20) 1
inKeyC = SF.inputItem (h32 0x30) 2
inKeyD = SF.inputItem (h32 0x40) 3
-- 38-byte malformed input (byte 35 is 0x18 instead of 0x19)
inKeyBad = "\x82\x58\x20" <> h32 0x55 <> "\x18\x00\x01"

isCtrl :: PhaseATx -> Integer -> Integer -> Integer -> Integer -> ByteString -> Integer -> Integer -> ByteString -> ByteString -> InputSetsSpec
isCtrl pt sc rc ss rs lk lf li coh sched =
  InputSetsSpec
    { isCompact = pt.ptCompact
    , isWs = pt.ptWs
    , isLengths = pt.ptLengths
    , isCtx = defaultCtxCbor
    , isSpendCnt = sc
    , isRefCnt = rc
    , isSpendSeen = ss
    , isRefSeen = rs
    , isLastKey = lk
    , isLastField = lf
    , isLastItem = li
    , isCachedHead = coh
    , isResSched = sched
    }

sigCtrl :: PhaseATx -> ByteString -> Integer -> Integer -> Integer -> Integer -> Integer -> ByteString -> Integer -> [(Integer, ByteString)] -> Integer -> SignaturesSpec
sigCtrl pt sched stg ac rc as rs prev sc peaks fi =
  SignaturesSpec
    { sgCompact = pt.ptCompact
    , sgWs = pt.ptWs
    , sgLengths = pt.ptLengths
    , sgCtx = defaultCtxCbor
    , sgResSched = sched
    , sgStage = stg
    , sgAddrCnt = ac
    , sgReqCnt = rc
    , sgAddrSeen = as
    , sgReqSeen = rs
    , sgPrevSigner = prev
    , sgSignerCnt = sc
    , sgSignerPeaks = peaks
    , sgFirstInv = fi
    }

txIsEmptyNorm, txIsEmptyForced, txIsOneSpend, txIsOneSpendEmptyWits, txIsBadRangeGt, txIsBadRangeEq :: PhaseATx
txIsEmptyNorm = mkPhaseATx 0 SF.baseBody {SF.bInputs = []}
txIsEmptyForced = mkPhaseATx 1 SF.baseBody {SF.bInputs = []}
txIsOneSpend = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyA], SF.bSigners = [h28 0x51]}
txIsOneSpendEmptyWits = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyA], SF.bAddrWits = [], SF.bSigners = []}
txIsBadRangeGt = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyA], SF.bStart = 100, SF.bEnd = 50}
txIsBadRangeEq = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyA], SF.bStart = 100, SF.bEnd = 100}

txIsMerge, txIsDupCross, txIsDupIntra, txIsMalformedKey :: PhaseATx
txIsMerge = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyA, inKeyC], SF.bRefInputs = [inKeyB, inKeyD]}
txIsDupCross = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyB], SF.bRefInputs = [inKeyB]}
txIsDupIntra = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyB, inKeyB], SF.bRefInputs = []}
txIsMalformedKey = mkPhaseATx 0 SF.baseBody {SF.bInputs = [inKeyBad], SF.bRefInputs = []}

isEmptyPair :: PhaseATx -> (StateSpec, StateSpec, Data)
isEmptyPair pt =
  let w = encodeInputSetsModel (isCtrl pt 0 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
      pre = mkState pt phaseInputSets 10 w
      post = mkRejectPost pre (Constr reasonEmptyInputs [])
   in (pre, post, transitionD w (stateD post))

isOneSpendCompletePair :: PhaseATx -> Integer -> Integer -> (StateSpec, StateSpec, Data)
isOneSpendCompletePair pt addrCnt reqCnt =
  let w = encodeInputSetsModel (isCtrl pt (-1) 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
      sched1 = schedNodeHashModel 0 0 inKeyA emptySchedHashModel
      wPost = encodeSignaturesModel (sigCtrl pt sched1 0 addrCnt reqCnt 0 0 "" 0 [] (-1))
      pre = mkState pt phaseInputSets 10 w
      post = mkState pt phaseSignatures 11 wPost
   in (pre, post, transitionD w (stateD post))

isBadRangePair :: PhaseATx -> (StateSpec, StateSpec, Data)
isBadRangePair pt =
  let w = encodeInputSetsModel (isCtrl pt (-1) 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
      pre = mkState pt phaseInputSets 10 w
      post = mkRejectPost pre (Constr reasonValidityIntervalMalformed [])
   in (pre, post, transitionD w (stateD post))

dupReasonD :: Data
dupReasonD = Constr reasonDuplicateInput [I (-1), I (-1), I (-1), I (-1)]

-- Multi-step merge trace on txIsMerge:
-- spend = [inKeyA, inKeyC], ref = [inKeyB, inKeyD].
-- Step 0 (seed): opens field 0 tail = inKeyC, caches inKeyC, spend_count=2, ref_count=-1.
-- Step 1: opens field 1 tail = inKeyD > cached inKeyC -> consumes ref item 1 (inKeyD), keeps cached inKeyC.
-- Step 2: last_field=1, ref_seen=1 < 2 -> opens field 1 item 0 = inKeyB < cached inKeyC -> consumes spend item 1 (inKeyC), caches inKeyB.
-- Step 3: last_field=0, spend_seen=1 < 2 -> opens field 0 item 0 = inKeyA < cached inKeyB -> consumes ref item 0 (inKeyB), ref exhausted => cached="".
-- Step 4: last_field=1, ref_seen=2 == 2 -> opens field 0 item 0 = inKeyA > "" -> consumes spend item 0 (inKeyA) -> complete -> Signatures!
isMergeSteps ::
  ( (StateSpec, StateSpec, Data)
  , (StateSpec, StateSpec, Data)
  , (StateSpec, StateSpec, Data)
  , (StateSpec, StateSpec, Data)
  , (StateSpec, StateSpec, Data)
  )
isMergeSteps =
  let s0 = emptySchedHashModel
      s1 = schedNodeHashModel 1 1 inKeyD s0
      s2 = schedNodeHashModel 0 1 inKeyC s1
      s3 = schedNodeHashModel 1 0 inKeyB s2
      s4 = schedNodeHashModel 0 0 inKeyA s3
      w0 = encodeInputSetsModel (isCtrl txIsMerge (-1) (-1) 0 0 "" (-1) (-1) "" s0)
      w1 = encodeInputSetsModel (isCtrl txIsMerge 2 (-1) 0 0 "" (-1) (-1) inKeyC s0)
      w2 = encodeInputSetsModel (isCtrl txIsMerge 2 2 0 1 inKeyD 1 1 inKeyC s1)
      w3 = encodeInputSetsModel (isCtrl txIsMerge 2 2 1 1 inKeyC 0 1 inKeyB s2)
      w4 = encodeInputSetsModel (isCtrl txIsMerge 2 2 1 2 inKeyB 1 0 "" s3)
      w5 = encodeSignaturesModel (sigCtrl txIsMerge s4 0 (-1) 0 0 0 "" 0 [] (-1))
      p0 = mkState txIsMerge phaseInputSets 10 w0
      p1 = mkState txIsMerge phaseInputSets 11 w1
      p2 = mkState txIsMerge phaseInputSets 12 w2
      p3 = mkState txIsMerge phaseInputSets 13 w3
      p4 = mkState txIsMerge phaseInputSets 14 w4
      p5 = mkState txIsMerge phaseSignatures 15 w5
   in ( (p0, p1, transitionD w0 (stateD p1))
      , (p1, p2, transitionD w1 (stateD p2))
      , (p2, p3, transitionD w2 (stateD p3))
      , (p3, p4, transitionD w3 (stateD p4))
      , (p4, p5, transitionD w4 (stateD p5))
      )

inputSetsPrepareCases :: [Case]
inputSetsPrepareCases =
  let pair0 = isEmptyPair txIsEmptyNorm
   in mkPrepareCases [res0H, res1H] phaseSignatures pair0 noAuxD 0 1

inputSetsEmptySemCases :: [Case]
inputSetsEmptySemCases =
  let normPair@(preN, postN, transN) = isEmptyPair txIsEmptyNorm
      forcedPair = isEmptyPair txIsEmptyForced
      nonEmptyPair = isOneSpendCompletePair txIsOneSpend (-1) (-1)
      wrongReasonPair =
        let (pre, _, _) = normPair
            postBad = mkRejectPost pre (Constr reasonValidityIntervalMalformed [])
            w = encodeInputSetsModel (isCtrl txIsEmptyNorm 0 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
         in (pre, postBad, transitionD w (stateD postBad))
      txWrongTarget =
        let res = resolutionStateD (stateD preN) opHighOther (hashState postN)
            prep = preparedStateD res (hashOneStepEvidence transN noAuxD)
            red = Constr 1 [Constr 0 [I 0, I 0, transN]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep))) res0H (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 200_000 [] [] []
      txBadEv =
        let res = resolutionStateD (stateD preN) opHighOther (hashState postN)
            prep = preparedStateD res (h32 0xee)
            red = Constr 1 [Constr 0 [I 0, I 0, transN]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 200_000 [] [] []
      txCancel =
        let res = resolutionStateD (stateD preN) opHighOther (hashState postN)
            prep = preparedStateD res (hashOneStepEvidence transN noAuxD)
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) (Constr 0 []) 2_000_000 1_800_000 200_000 [] [] []
   in [ mkNoAuxSemCase "empty spend_inputs (Normal) -> Rejected(EmptyInputs)" Accept normPair []
      , mkNoAuxSemCase "empty spend_inputs (Forced) -> Rejected(EmptyInputs)" Accept forcedPair []
      , mkNoAuxSemCase "non-empty spend_inputs refused" Reject nonEmptyPair []
      , mkNoAuxSemCase "wrong rejection reason refused" Reject wrongReasonPair []
      , spendCase sem2Params "wrong output script hash refused" Reject txWrongTarget
      , spendCase sem2Params "evidence hash mismatch refused" Reject txBadEv
      , spendCase sem2Params "Cancel redeemer refused" Reject txCancel
      , mkNoAuxShapeCase normPair
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect normPair [siblingIn]
      ]

inputSetsItemSemCases :: [Case]
inputSetsItemSemCases =
  let onePair = isOneSpendCompletePair txIsOneSpend (-1) (-1)
      oneEmptyWitsPair = isOneSpendCompletePair txIsOneSpendEmptyWits 0 0
      badRangeGt = isBadRangePair txIsBadRangeGt
      badRangeEq = isBadRangePair txIsBadRangeEq
      (step0, step1, step2, step3, step4) = isMergeSteps
      dupCrossPair =
        let w = encodeInputSetsModel (isCtrl txIsDupCross 1 (-1) 0 0 "" (-1) (-1) inKeyB emptySchedHashModel)
            pre = mkState txIsDupCross phaseInputSets 11 w
            post = mkRejectPost pre dupReasonD
         in (pre, post, transitionD w (stateD post))
      dupIntraPair =
        let s1 = schedNodeHashModel 0 1 inKeyB emptySchedHashModel
            w = encodeInputSetsModel (isCtrl txIsDupIntra 2 0 1 0 inKeyB 0 1 "" s1)
            pre = mkState txIsDupIntra phaseInputSets 11 w
            post = mkRejectPost pre dupReasonD
         in (pre, post, transitionD w (stateD post))
      malformedPair =
        let w = encodeInputSetsModel (isCtrl txIsMalformedKey (-1) 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
            s1 = schedNodeHashModel 0 0 inKeyBad emptySchedHashModel
            wPost = encodeSignaturesModel (sigCtrl txIsMalformedKey s1 0 (-1) 0 0 0 "" 0 [] (-1))
            pre = mkState txIsMalformedKey phaseInputSets 10 w
            post = mkState txIsMalformedKey phaseSignatures 11 wPost
         in (pre, post, transitionD w (stateD post))
      badPriorCountPair =
        let w = encodeInputSetsModel (isCtrl txIsOneSpend 2 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
            s1 = schedNodeHashModel 0 0 inKeyA emptySchedHashModel
            wPost = encodeSignaturesModel (sigCtrl txIsOneSpend s1 0 (-1) (-1) 0 0 "" 0 [] (-1))
            pre = mkState txIsOneSpend phaseInputSets 10 w
            post = mkState txIsOneSpend phaseSignatures 11 wPost
         in (pre, post, transitionD w (stateD post))
      badSchedPair =
        let w = encodeInputSetsModel (isCtrl txIsOneSpend (-1) 0 0 0 "" (-1) (-1) "" emptySchedHashModel)
            wPost = encodeSignaturesModel (sigCtrl txIsOneSpend (h32 0xde) 0 (-1) (-1) 0 0 "" 0 [] (-1))
            pre = mkState txIsOneSpend phaseInputSets 10 w
            post = mkState txIsOneSpend phaseSignatures 11 wPost
         in (pre, post, transitionD w (stateD post))
      inCar pt fi = inlineCarriageD (pt.ptFields !! fi)
      run lbl expct pair car = mkDoorSemCase lbl expct pair (fieldItemAuxD car) [car] [] []
      carOne = inCar txIsOneSpend 0
      shapeCase = mkDoorSemCase "D1: trailing field on VerifyItem action" shapeOnlyAction onePair (fieldItemAuxD carOne) [carOne, I 99] [] []
      d2Case = mkDoorSemCase "D2: sibling same-name thread spent alongside" d2Defect onePair (fieldItemAuxD carOne) [carOne] [siblingIn] []
      tier2Case =
        let carRaw = rawCarriageD 0
         in mkDoorSemCase "tier-2 RawUtxo ref-input carriage opens field-0" Accept onePair (fieldItemAuxD carRaw) [carRaw] [] [mkRawRefIn (txIsOneSpend.ptFields !! 0)]
   in [ run "1 spend, no refs -> complete -> Signatures (addr=-1, req=-1)" Accept onePair carOne
      , run "1 spend, no refs, empty wits -> Signatures (addr=0, req=0)" Accept oneEmptyWitsPair (inCar txIsOneSpendEmptyWits 0)
      , run "validity_interval start > end -> Rejected(ValidityIntervalMalformed)" Accept badRangeGt (inCar txIsBadRangeGt 0)
      , run "validity_interval start == end -> Rejected(ValidityIntervalMalformed)" Accept badRangeEq (inCar txIsBadRangeEq 0)
      , run "merge step 0 (seed): caches field-0 tail, stays InputSets" Accept step0 (inCar txIsMerge 0)
      , run "merge step 1: ref tail > cached spend tail -> consumes ref" Accept step1 (inCar txIsMerge 1)
      , run "merge step 2: cached spend tail > ref tail -> consumes spend" Accept step2 (inCar txIsMerge 1)
      , run "merge step 3: consumes last ref, clears cached head" Accept step3 (inCar txIsMerge 0)
      , run "merge step 4: consumes final spend -> complete -> Signatures" Accept step4 (inCar txIsMerge 0)
      , run "cross-field duplicate (spend == ref) -> Rejected(DuplicateInput)" Accept dupCrossPair (inCar txIsDupCross 1)
      , run "intra-field duplicate (consumed == last_key) -> Rejected(DuplicateInput)" Accept dupIntraPair (inCar txIsDupIntra 0)
      , tier2Case
      , run "malformed 38-byte input item refused" Reject malformedPair (inCar txIsMalformedKey 0)
      , run "empty spend_count == 0 refused by item semantic" Reject (isEmptyPair txIsEmptyNorm) (inCar txIsEmptyNorm 0)
      , run "prior_count mismatch (2 vs 1) refused" Reject badPriorCountPair carOne
      , run "wrong claimed resolution_schedule_hash refused" Reject badSchedPair carOne
      , shapeCase
      , d2Case
      ]

-- =============================================================================
-- P094: Signatures (5 validators)
-- =============================================================================

-- Real Ed25519 keypair over SF.baseBody's txId:
-- SF.validVkey / SF.validSig (hash = 93c191b1...)
-- SF.otherVkey / SF.badSig (hash = blake224 (bytes 32 0x77))
-- Note: txId depends only on bodyCbor, NOT on bAddrWits/bScriptWits/bRedeemers!
witValid, witBad, witValidBadSig :: ByteString
witValid = SF.witnessItem SF.validVkey SF.validSig
witBad = SF.witnessItem SF.otherVkey SF.badSig
witValidBadSig = SF.witnessItem SF.validVkey SF.badSig

txSigOneValid, txSigOneBad, txSigTwoMixed, txSigDupKey, txSigTwoBad, txSigEmptyBoth, txSigWithScripts :: PhaseATx
txSigOneValid = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [witValid]}
txSigOneBad = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [witBad]}
txSigTwoMixed = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [witValid, witBad]}
txSigDupKey = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [witValid, witValidBadSig]}
txSigTwoBad = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [witBad, witValidBadSig]}
txSigEmptyBoth = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [], SF.bSigners = []}
txSigWithScripts = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [], SF.bScriptWits = ["\x82\x00\x41\x80"]}

-- Three strictly ascending 28-byte signer hashes for required-signer proofs:
sigH1, sigH2, sigH3, sigBelow, sigBetween, sigAbove :: ByteString
sigBelow = h28 0x10
sigH1 = h28 0x20
sigBetween = h28 0x30
sigH2 = h28 0x40
sigH3 = h28 0x60
sigAbove = h28 0x80

threeSigners :: [ByteString]
threeSigners = [sigH1, sigH2, sigH3]

txReqTwo :: PhaseATx
txReqTwo = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [], SF.bSigners = [sigH1, sigH3]}

-- Note: for txReq* where signer_count=3, signatures_control_is_bound requires signer_count <= address_seen == address_count,
-- so we use a 3-witness field-7 tx for the non-empty signer frontier tests!
txReqWith3Wits :: [ByteString] -> PhaseATx
txReqWith3Wits reqs =
  mkPhaseATx
    0
    SF.baseBody
      { SF.bAddrWits = [witValid, witBad, SF.witnessItem (BS.replicate 32 0x33) SF.badSig]
      , SF.bSigners = reqs
      }

txReqTwo3W, txReqBelow3W, txReqAbove3W, txReqBetween3W :: PhaseATx
txReqTwo3W = txReqWith3Wits [sigH1, sigH3]
txReqBelow3W = txReqWith3Wits [sigBelow]
txReqAbove3W = txReqWith3Wits [sigAbove]
txReqBetween3W = txReqWith3Wits [sigBetween]

schedDummy :: ByteString
schedDummy = schedNodeHashModel 0 0 inKeyA emptySchedHashModel

sigAdvStage0Pair :: (StateSpec, StateSpec, Data)
sigAdvStage0Pair =
  let w0 = encodeSignaturesModel (sigCtrl txSigEmptyBoth schedDummy 0 0 0 0 0 "" 0 [] (-1))
      w1 = encodeSignaturesModel (sigCtrl txSigEmptyBoth schedDummy 1 0 0 0 0 "" 0 [] (-1))
      pre = mkState txSigEmptyBoth phaseSignatures 20 w0
      post = mkState txSigEmptyBoth phaseSignatures 21 w1
   in (pre, post, transitionD w0 (stateD post))

sigAdvStage1OkPair :: (StateSpec, StateSpec, Data)
sigAdvStage1OkPair =
  let w1 = encodeSignaturesModel (sigCtrl txSigEmptyBoth schedDummy 1 0 0 0 0 "" 0 [] (-1))
      w2 = encodeSignaturesModel (sigCtrl txSigEmptyBoth schedDummy 2 0 0 0 0 "" 0 [] (-1))
      pre = mkState txSigEmptyBoth phaseSignatures 21 w1
      post = mkState txSigEmptyBoth phaseSignatures 22 w2
   in (pre, post, transitionD w1 (stateD post))

sigAdvStage1InvalidPair :: (StateSpec, StateSpec, Data)
sigAdvStage1InvalidPair =
  let peaks = signerFrontierPeaks [SF.otherVkeyHash]
      w1 = encodeSignaturesModel (sigCtrl txSigOneBad schedDummy 1 1 0 1 0 "" 1 peaks 0)
      pre = mkState txSigOneBad phaseSignatures 21 w1
      post = mkRejectPost pre (Constr reasonAddressWitnessSignatureInvalid [I 0])
   in (pre, post, transitionD w1 (stateD post))

signaturesPrepareCases :: [Case]
signaturesPrepareCases =
  mkPrepareCases [res0H, res1H, res2H, res3H] phaseInputSets sigAdvStage0Pair noAuxD 0 3

signaturesAdvanceSemCases :: [Case]
signaturesAdvanceSemCases =
  let badStage0NonZero =
        let w0 = encodeSignaturesModel (sigCtrl txSigOneValid schedDummy 0 (-1) 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txSigOneValid schedDummy 1 (-1) 0 0 0 "" 0 [] (-1))
            pre = mkState txSigOneValid phaseSignatures 20 w0
            post = mkState txSigOneValid phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      badStage1NonZero =
        let w1 = encodeSignaturesModel (sigCtrl txReqTwo schedDummy 1 0 (-1) 0 0 "" 0 [] (-1))
            w2 = encodeSignaturesModel (sigCtrl txReqTwo schedDummy 2 0 (-1) 0 0 "" 0 [] (-1))
            pre = mkState txReqTwo phaseSignatures 21 w1
            post = mkState txReqTwo phaseSignatures 22 w2
         in (pre, post, transitionD w1 (stateD post))
      badStage2 =
        let w2 = encodeSignaturesModel (sigCtrl txSigEmptyBoth schedDummy 2 0 0 0 0 "" 0 [] (-1))
            pre = mkState txSigEmptyBoth phaseSignatures 22 w2
            post = mkState txSigEmptyBoth phaseSignatures 23 w2
         in (pre, post, transitionD w2 (stateD post))
      badRejIdx =
        let peaks = signerFrontierPeaks [SF.otherVkeyHash]
            w1 = encodeSignaturesModel (sigCtrl txSigOneBad schedDummy 1 1 0 1 0 "" 1 peaks 0)
            pre = mkState txSigOneBad phaseSignatures 21 w1
            post = mkRejectPost pre (Constr reasonAddressWitnessSignatureInvalid [I 1])
         in (pre, post, transitionD w1 (stateD post))
   in [ mkNoAuxSemCase "stage 0, address_count=0 -> stage 1" Accept sigAdvStage0Pair []
      , mkNoAuxSemCase "stage 1, required_count=0, first_invalid=-1 -> stage 2" Accept sigAdvStage1OkPair []
      , mkNoAuxSemCase "stage 1, required_count=0, first_invalid=0 -> Rejected(AddressWitnessSignatureInvalid)" Accept sigAdvStage1InvalidPair []
      , mkNoAuxSemCase "stage 0 with non-zero address_count refused" Reject badStage0NonZero []
      , mkNoAuxSemCase "stage 1 with non-zero required_count refused" Reject badStage1NonZero []
      , mkNoAuxSemCase "stage 2 refused by advance semantic" Reject badStage2 []
      , mkNoAuxSemCase "wrong rejection witness_index refused" Reject badRejIdx []
      , mkNoAuxShapeCase sigAdvStage0Pair
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect sigAdvStage0Pair [siblingIn]
      ]

signaturesHandoffSemCases :: [Case]
signaturesHandoffSemCases =
  let mkHandoff pt sc peaks sigCnt =
        let wPre = encodeSignaturesModel (sigCtrl pt schedDummy 2 sigCnt 0 sigCnt 0 "" sigCnt peaks (-1))
            wPost =
              encodePhaseANativeModel
                PhaseANativeSpec
                  { pnCompact = pt.ptCompact
                  , pnWs = pt.ptWs
                  , pnLengths = pt.ptLengths
                  , pnCtx = defaultCtxCbor
                  , pnResSched = schedDummy
                  , pnStage = 0
                  , pnScriptCnt = sc
                  , pnScriptSeen = 0
                  , pnContainsNonNat = 0
                  , pnItemLen = 0
                  , pnItemComm = ""
                  , pnCursor = 0
                  , pnStackRoot = ""
                  , pnStackDepth = 0
                  , pnNodeCnt = 0
                  , pnResult = -1
                  , pnSignerCnt = sigCnt
                  , pnSignerPeaks = peaks
                  , pnContCbor = ""
                  , pnPurpKind = -1
                  , pnPurpIdx = -1
                  }
            pre = mkState pt phaseSignatures 25 wPre
            post = mkState pt phasePhaseANativeScripts 26 wPost
         in (pre, post, transitionD wPre (stateD post))
      emptyScriptsPair = mkHandoff txSigEmptyBoth 0 [] 0
      nonEmptyScriptsPair = mkHandoff txSigWithScripts (-1) [] 0
      twoSignersPair =
        let peaks2 = signerFrontierPeaks [SF.validVkeyHash, SF.otherVkeyHash]
         in mkHandoff txSigTwoMixed 0 peaks2 2
      wrongScriptCntPair = mkHandoff txSigWithScripts 0 [] 0
      wrongPhasePair =
        let (pre, post, _) = emptyScriptsPair
            wPre = encodeSignaturesModel (sigCtrl txSigEmptyBoth schedDummy 2 0 0 0 0 "" 0 [] (-1))
            postBad = post {stPhase = phasePhaseAScriptPreconditions}
         in (pre, postBad, transitionD wPre (stateD postBad))
   in [ mkNoAuxSemCase "stage 2, empty scripts -> PhaseANativeScripts (script_count=0)" Accept emptyScriptsPair []
      , mkNoAuxSemCase "stage 2, non-empty scripts -> PhaseANativeScripts (script_count=-1)" Accept nonEmptyScriptsPair []
      , mkNoAuxSemCase "stage 2, 2-signer frontier preserved into PhaseANativeScripts" Accept twoSignersPair []
      , mkNoAuxSemCase "stage 1 refused by handoff semantic" Reject sigAdvStage1OkPair []
      , mkNoAuxSemCase "wrong script_count (0 when non-empty) refused" Reject wrongScriptCntPair []
      , mkNoAuxSemCase "wrong successor phase refused" Reject wrongPhasePair []
      , mkNoAuxShapeCase emptyScriptsPair
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect emptyScriptsPair [siblingIn]
      ]

signaturesAddressItemSemCases :: [Case]
signaturesAddressItemSemCases =
  let oneValidPair =
        let w0 = encodeSignaturesModel (sigCtrl txSigOneValid schedDummy 0 (-1) 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txSigOneValid schedDummy 1 1 0 1 0 "" 1 (signerFrontierPeaks [SF.validVkeyHash]) (-1))
            pre = mkState txSigOneValid phaseSignatures 20 w0
            post = mkState txSigOneValid phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      oneBadPair =
        let w0 = encodeSignaturesModel (sigCtrl txSigOneBad schedDummy 0 (-1) 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txSigOneBad schedDummy 1 1 0 1 0 "" 1 (signerFrontierPeaks [SF.otherVkeyHash]) 0)
            pre = mkState txSigOneBad phaseSignatures 20 w0
            post = mkState txSigOneBad phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      twoItem0Pair =
        let w0 = encodeSignaturesModel (sigCtrl txSigTwoMixed schedDummy 0 (-1) 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txSigTwoMixed schedDummy 0 2 0 1 0 SF.validVkeyHash 1 (signerFrontierPeaks [SF.validVkeyHash]) (-1))
            pre = mkState txSigTwoMixed phaseSignatures 20 w0
            post = mkState txSigTwoMixed phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      twoItem1Pair =
        let p1 = signerFrontierPeaks [SF.validVkeyHash]
            p2 = signerFrontierPeaks [SF.validVkeyHash, SF.otherVkeyHash]
            w1 = encodeSignaturesModel (sigCtrl txSigTwoMixed schedDummy 0 2 0 1 0 SF.validVkeyHash 1 p1 (-1))
            w2 = encodeSignaturesModel (sigCtrl txSigTwoMixed schedDummy 1 2 0 2 0 "" 2 p2 1)
            pre = mkState txSigTwoMixed phaseSignatures 21 w1
            post = mkState txSigTwoMixed phaseSignatures 22 w2
         in (pre, post, transitionD w1 (stateD post))
      dupKeyPair =
        let p1 = signerFrontierPeaks [SF.validVkeyHash]
            w1 = encodeSignaturesModel (sigCtrl txSigDupKey schedDummy 0 2 0 1 0 SF.validVkeyHash 1 p1 (-1))
            w2 = encodeSignaturesModel (sigCtrl txSigDupKey schedDummy 1 2 0 2 0 "" 1 p1 1)
            pre = mkState txSigDupKey phaseSignatures 21 w1
            post = mkState txSigDupKey phaseSignatures 22 w2
         in (pre, post, transitionD w1 (stateD post))
      keepFirstInvalidPair =
        let p1 = signerFrontierPeaks [SF.otherVkeyHash]
            p2 = signerFrontierPeaks [SF.otherVkeyHash, SF.validVkeyHash]
            w1 = encodeSignaturesModel (sigCtrl txSigTwoBad schedDummy 0 2 0 1 0 SF.otherVkeyHash 1 p1 0)
            w2 = encodeSignaturesModel (sigCtrl txSigTwoBad schedDummy 1 2 0 2 0 "" 2 p2 0)
            pre = mkState txSigTwoBad phaseSignatures 21 w1
            post = mkState txSigTwoBad phaseSignatures 22 w2
         in (pre, post, transitionD w1 (stateD post))
      -- Reject: claiming first_invalid=-1 on a bad signature!
      claimValidOnBadPair =
        let w0 = encodeSignaturesModel (sigCtrl txSigOneBad schedDummy 0 (-1) 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txSigOneBad schedDummy 1 1 0 1 0 "" 1 (signerFrontierPeaks [SF.otherVkeyHash]) (-1))
            pre = mkState txSigOneBad phaseSignatures 20 w0
            post = mkState txSigOneBad phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      -- Reject: malformed 101-byte address witness
      badWitItem = "\x83\x58\x20" <> SF.validVkey <> "\x58\x40" <> SF.validSig
      txBadWit = mkPhaseATx 0 SF.baseBody {SF.bAddrWits = [badWitItem]}
      badWitPair =
        let w0 = encodeSignaturesModel (sigCtrl txBadWit schedDummy 0 (-1) 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txBadWit schedDummy 1 1 0 1 0 "" 1 (signerFrontierPeaks [SF.validVkeyHash]) 0)
            pre = mkState txBadWit phaseSignatures 20 w0
            post = mkState txBadWit phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      wrongCountPair =
        let w0 = encodeSignaturesModel (sigCtrl txSigOneValid schedDummy 0 2 0 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txSigOneValid schedDummy 0 2 0 1 0 SF.validVkeyHash 1 (signerFrontierPeaks [SF.validVkeyHash]) (-1))
            pre = mkState txSigOneValid phaseSignatures 20 w0
            post = mkState txSigOneValid phaseSignatures 21 w1
         in (pre, post, transitionD w0 (stateD post))
      car pt = inlineCarriageD (pt.ptFields !! 7)
      run lbl expct pair c = mkDoorSemCase lbl expct pair (fieldItemAuxD c) [c] [] []
      cOne = car txSigOneValid
   in [ run "1 valid Ed25519 witness -> stage 1, first_invalid=-1" Accept oneValidPair cOne
      , run "1 invalid Ed25519 witness -> stage 1, first_invalid=0" Accept oneBadPair (car txSigOneBad)
      , run "2 witnesses, item 0 (valid) -> stays stage 0" Accept twoItem0Pair (car txSigTwoMixed)
      , run "2 witnesses, item 1 (invalid) -> stage 1, first_invalid=1" Accept twoItem1Pair (car txSigTwoMixed)
      , run "duplicate signer hash does not bump signer_count" Accept dupKeyPair (car txSigDupKey)
      , run "second invalid witness preserves first_invalid=0" Accept keepFirstInvalidPair (car txSigTwoBad)
      , mkDoorSemCase "tier-2 RawUtxo ref-input carriage opens field-7" Accept oneValidPair (fieldItemAuxD (rawCarriageD 0)) [rawCarriageD 0] [] [mkRawRefIn (txSigOneValid.ptFields !! 7)]
      , run "stage 1 refused by address_item semantic" Reject sigAdvStage1OkPair (car txSigEmptyBoth)
      , run "active_count mismatch (2 vs 1) refused" Reject wrongCountPair cOne
      , run "malformed 101-byte witness header refused" Reject badWitPair (car txBadWit)
      , run "claiming first_invalid=-1 on bad Ed25519 sig refused" Reject claimValidOnBadPair (car txSigOneBad)
      , mkDoorSemCase "D1: trailing field on VerifyAddressItem action" shapeOnlyAction oneValidPair (fieldItemAuxD cOne) [cOne, I 99] [] []
      , mkDoorSemCase "D2: sibling same-name thread spent alongside" d2Defect oneValidPair (fieldItemAuxD cOne) [cOne] [siblingIn] []
      ]

signaturesRequiredItemSemCases :: [Case]
signaturesRequiredItemSemCases =
  let peaks3 = signerFrontierPeaks threeSigners
      -- Present item 0 of 2 -> stays stage 1
      reqPresent0Pair =
        let w0 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 (-1) 3 0 "" 3 peaks3 (-1))
            w1 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 2 3 1 "" 3 peaks3 (-1))
            pre = mkState txReqTwo3W phaseSignatures 30 w0
            post = mkState txReqTwo3W phaseSignatures 31 w1
         in (pre, post, transitionD w0 (stateD post))
      -- Present final item (1 of 2), first_invalid=-1 -> stage 2
      reqPresentFinalOkPair =
        let w1 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 2 3 1 "" 3 peaks3 (-1))
            w2 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 2 3 2 3 2 "" 3 peaks3 (-1))
            pre = mkState txReqTwo3W phaseSignatures 31 w1
            post = mkState txReqTwo3W phaseSignatures 32 w2
         in (pre, post, transitionD w1 (stateD post))
      -- Present final item (1 of 2), first_invalid=1 -> Rejected(AddressWitnessSignatureInvalid(1))
      reqPresentFinalBadSigPair =
        let w1 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 2 3 1 "" 3 peaks3 1)
            pre = mkState txReqTwo3W phaseSignatures 31 w1
            post = mkRejectPost pre (Constr reasonAddressWitnessSignatureInvalid [I 1])
         in (pre, post, transitionD w1 (stateD post))
      -- Absent: EmptySignerSetProof
      reqAbsentEmptyPair =
        let w0 = encodeSignaturesModel (sigCtrl txReqTwo schedDummy 1 0 (-1) 0 0 "" 0 [] (-1))
            pre = mkState txReqTwo phaseSignatures 30 w0
            post = mkRejectPost pre (Constr reasonRequiredSignerUnsigned [I 0])
         in (pre, post, transitionD w0 (stateD post))
      -- Absent: BelowFirst / AboveLast / Between on 3-signer frontier
      mkAbsent3 pt =
        let w0 = encodeSignaturesModel (sigCtrl pt schedDummy 1 3 (-1) 3 0 "" 3 peaks3 (-1))
            pre = mkState pt phaseSignatures 30 w0
            post = mkRejectPost pre (Constr reasonRequiredSignerUnsigned [I 0])
         in (pre, post, transitionD w0 (stateD post))
      reqAbsentBelowPair = mkAbsent3 txReqBelow3W
      reqAbsentAbovePair = mkAbsent3 txReqAbove3W
      reqAbsentBetweenPair = mkAbsent3 txReqBetween3W
      -- Reject: wrong required_count
      wrongReqCountPair =
        let w0 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 3 3 0 "" 3 peaks3 (-1))
            w1 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 3 3 1 "" 3 peaks3 (-1))
            pre = mkState txReqTwo3W phaseSignatures 30 w0
            post = mkState txReqTwo3W phaseSignatures 31 w1
         in (pre, post, transitionD w0 (stateD post))
      -- Reject: stage 0
      wrongStagePair =
        let w0 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 0 3 (-1) 0 0 "" 0 [] (-1))
            w1 = encodeSignaturesModel (sigCtrl txReqTwo3W schedDummy 1 3 2 0 1 "" 0 [] (-1))
            pre = mkState txReqTwo3W phaseSignatures 30 w0
            post = mkState txReqTwo3W phaseSignatures 31 w1
         in (pre, post, transitionD w0 (stateD post))
      car pt = inlineCarriageD (pt.ptFields !! 4)
      run lbl expct pair c prf = mkDoorSemCase lbl expct pair (reqSignerAuxD c prf) [c, prf] [] []
      cTwo3W = car txReqTwo3W
      prf0 = membershipProofD threeSigners 0
      prf2 = membershipProofD threeSigners 2
      badPeaksPrf = Constr 1 [List [], I 0, List (B <$> signerMembershipSiblings threeSigners 0)]
      badSibPrf = Constr 1 [peaksD peaks3, I 0, List [B (h32 0xee)]]
   in [ run "present (SignerMembershipProof), item 0 of 2 -> stays stage 1" Accept reqPresent0Pair cTwo3W prf0
      , run "present (SignerMembershipProof), final item, first_invalid=-1 -> stage 2" Accept reqPresentFinalOkPair cTwo3W prf2
      , run "present (SignerMembershipProof), final item, first_invalid=1 -> Rejected(AddressWitnessSignatureInvalid)" Accept reqPresentFinalBadSigPair cTwo3W prf2
      , run "absent (EmptySignerSetProof) -> Rejected(RequiredSignerUnsigned)" Accept reqAbsentEmptyPair (car txReqTwo) emptySignerProofD
      , run "absent (SignerBelowFirstProof) -> Rejected(RequiredSignerUnsigned)" Accept reqAbsentBelowPair (car txReqBelow3W) (belowFirstProofD threeSigners)
      , run "absent (SignerAboveLastProof) -> Rejected(RequiredSignerUnsigned)" Accept reqAbsentAbovePair (car txReqAbove3W) (aboveLastProofD threeSigners)
      , run "absent (SignerBetweenProof) -> Rejected(RequiredSignerUnsigned)" Accept reqAbsentBetweenPair (car txReqBetween3W) (betweenProofD threeSigners 0)
      , mkDoorSemCase "tier-2 RawUtxo ref-input carriage opens field-4" Accept reqPresent0Pair (reqSignerAuxD (rawCarriageD 0) prf0) [rawCarriageD 0, prf0] [] [mkRawRefIn (txReqTwo3W.ptFields !! 4)]
      , run "NoSignerSetProof refused" Reject reqPresent0Pair cTwo3W noSignerProofD
      , run "wrong stage (stage 0) refused" Reject wrongStagePair cTwo3W prf0
      , run "mismatched peaks on SignerMembershipProof refused" Reject reqPresent0Pair cTwo3W badPeaksPrf
      , run "corrupted sibling on SignerMembershipProof refused" Reject reqPresent0Pair cTwo3W badSibPrf
      , run "required_count mismatch (3 vs 2) refused" Reject wrongReqCountPair cTwo3W prf0
      , mkDoorSemCase "D1: trailing field on VerifyRequiredItem action" shapeOnlyAction reqPresent0Pair (reqSignerAuxD cTwo3W prf0) [cTwo3W, prf0, I 99] [] []
      , mkDoorSemCase "D2: sibling same-name thread spent alongside" d2Defect reqPresent0Pair (reqSignerAuxD cTwo3W prf0) [cTwo3W, prf0] [siblingIn] []
      ]

-- =============================================================================
-- P091: PhaseAScriptPreconditions (3 validators)
-- =============================================================================

obsA, obsB :: ByteString
obsA = h28 0x22
obsB = h28 0x44

sigComm0 :: ByteString
sigComm0 = signerFrontierCommitment []

precondCtrl :: PhaseATx -> Integer -> Integer -> Integer -> ByteString -> PreconditionsSpec
precondCtrl pt nonNat obsCnt obsSeen prevObs =
  PreconditionsSpec
    { prCompact = pt.ptCompact
    , prWs = pt.ptWs
    , prLengths = pt.ptLengths
    , prCtx = defaultCtxCbor
    , prResSched = schedDummy
    , prSignerCnt = 0
    , prSignerComm = sigComm0
    , prContainsNonNat = nonNat
    , prObsCnt = obsCnt
    , prObsSeen = obsSeen
    , prPrevObs = prevObs
    }

resolveInitW :: PhaseATx -> ByteString
resolveInitW pt =
  encodeResolveInitialModel pt.ptCompact pt.ptWs pt.ptLengths defaultCtxCbor 0 schedDummy 0 sigComm0 schedDummy

txPcNoPlutus, txPcPlutusOk, txPcUntaggedNoObs, txPcWithRedeemersEmptySih, txPcUntaggedWithObs, txPcNoPlutusUntaggedWithObs :: PhaseATx
txPcNoPlutus = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.emptySih, SF.bObservers = [], SF.bNetworkId = 0}
txPcPlutusOk = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.nonEmptySih, SF.bObservers = [obsA, obsB], SF.bNetworkId = 0}
txPcUntaggedNoObs = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.nonEmptySih, SF.bObservers = [], SF.bNetworkId = 255}
txPcWithRedeemersEmptySih = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.emptySih, SF.bRedeemers = ["\x84\x00\x00\x00\x82\x01\x01"], SF.bNetworkId = 0}
txPcUntaggedWithObs = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.nonEmptySih, SF.bObservers = [obsA], SF.bNetworkId = 255}
txPcNoPlutusUntaggedWithObs = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.emptySih, SF.bObservers = [obsA], SF.bNetworkId = 255}

txPcObsAsc, txPcObsEq, txPcObsDesc :: PhaseATx
txPcObsAsc = txPcPlutusOk
txPcObsEq = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.nonEmptySih, SF.bObservers = [obsA, obsA], SF.bNetworkId = 0}
txPcObsDesc = mkPhaseATx 0 SF.baseBody {SF.bScriptIntegrityHash = SF.nonEmptySih, SF.bObservers = [obsB, obsA], SF.bNetworkId = 0}

pcFinOkPair :: PhaseATx -> Integer -> Integer -> Integer -> ByteString -> (StateSpec, StateSpec, Data)
pcFinOkPair pt nonNat obsCnt obsSeen prevObs =
  let w0 = encodePreconditionsModel (precondCtrl pt nonNat obsCnt obsSeen prevObs)
      w1 = resolveInitW pt
      pre = mkState pt phasePhaseAScriptPreconditions 40 w0
      post = mkState pt phaseResolveInputs 41 w1
   in (pre, post, transitionD w0 (stateD post))

pcFinRejPair :: PhaseATx -> Integer -> Integer -> Integer -> ByteString -> Data -> (StateSpec, StateSpec, Data)
pcFinRejPair pt nonNat obsCnt obsSeen prevObs reason =
  let w0 = encodePreconditionsModel (precondCtrl pt nonNat obsCnt obsSeen prevObs)
      pre = mkState pt phasePhaseAScriptPreconditions 40 w0
      post = mkRejectPost pre reason
   in (pre, post, transitionD w0 (stateD post))

precondPrepareCases :: [Case]
precondPrepareCases =
  let pair0 = pcFinOkPair txPcNoPlutus 0 0 0 ""
   in mkPrepareCases [res0H, res1H] phaseSignatures pair0 noAuxD 0 1

precondFinalizeSemCases :: [Case]
precondFinalizeSemCases =
  let noPlutusPair = pcFinOkPair txPcNoPlutus 0 0 0 ""
      plutusOkPair = pcFinOkPair txPcPlutusOk 1 2 2 obsB
      untaggedNoObsPair = pcFinOkPair txPcUntaggedNoObs 0 0 0 ""
      missingSihNonNatPair = pcFinRejPair txPcNoPlutus 1 0 0 "" (Constr reasonScriptIntegrityHashMissing [])
      missingSihRedPair = pcFinRejPair txPcWithRedeemersEmptySih 0 0 0 "" (Constr reasonScriptIntegrityHashMissing [])
      forbiddenUntaggedPair = pcFinRejPair txPcUntaggedWithObs 0 1 1 obsA (Constr reasonObserversForbiddenOnUntaggedNetwork [])
      noPlutusUntaggedObsPair = pcFinOkPair txPcNoPlutusUntaggedWithObs 0 1 1 obsA
      -- Reject: incomplete observer scan
      incompletePair = pcFinOkPair txPcPlutusOk 1 2 1 obsA
      -- Reject: unstarted observer scan on non-empty field 3
      unstartedPair = pcFinOkPair txPcPlutusOk 1 0 0 ""
      -- Reject: wrong rejection reason
      wrongReasonPair = pcFinRejPair txPcNoPlutus 1 0 0 "" (Constr reasonObserversForbiddenOnUntaggedNetwork [])
   in [ mkNoAuxSemCase "no plutus required -> ResolveInputs" Accept noPlutusPair []
      , mkNoAuxSemCase "plutus required (non-empty sih, observers=2, net=0) -> ResolveInputs" Accept plutusOkPair []
      , mkNoAuxSemCase "plutus required (non-empty sih, observers=0, net=255) -> ResolveInputs" Accept untaggedNoObsPair []
      , mkNoAuxSemCase "contains_non_native=1 + empty sih -> Rejected(ScriptIntegrityHashMissing)" Accept missingSihNonNatPair []
      , mkNoAuxSemCase "has_redeemers + empty sih -> Rejected(ScriptIntegrityHashMissing)" Accept missingSihRedPair []
      , mkNoAuxSemCase "plutus required + observers=1 + net=255 -> Rejected(ObserversForbiddenOnUntaggedNetwork)" Accept forbiddenUntaggedPair []
      , mkNoAuxSemCase "no plutus required + observers=1 + net=255 -> ResolveInputs (short-circuit)" Accept noPlutusUntaggedObsPair []
      , mkNoAuxSemCase "incomplete observer scan (seen=1 < count=2) refused" Reject incompletePair []
      , mkNoAuxSemCase "unstarted observer scan on non-empty field-3 refused" Reject unstartedPair []
      , mkNoAuxSemCase "wrong rejection reason refused" Reject wrongReasonPair []
      , mkNoAuxShapeCase noPlutusPair
      , mkNoAuxSemCase "D2: sibling same-name thread spent alongside" d2Defect noPlutusPair [siblingIn]
      ]

precondItemSemCases :: [Case]
precondItemSemCases =
  let obsItem0Pair =
        let w0 = encodePreconditionsModel (precondCtrl txPcObsAsc 1 0 0 "")
            w1 = encodePreconditionsModel (precondCtrl txPcObsAsc 1 2 1 obsA)
            pre = mkState txPcObsAsc phasePhaseAScriptPreconditions 40 w0
            post = mkState txPcObsAsc phasePhaseAScriptPreconditions 41 w1
         in (pre, post, transitionD w0 (stateD post))
      obsItem1AscPair =
        let w1 = encodePreconditionsModel (precondCtrl txPcObsAsc 1 2 1 obsA)
            w2 = encodePreconditionsModel (precondCtrl txPcObsAsc 1 2 2 obsB)
            pre = mkState txPcObsAsc phasePhaseAScriptPreconditions 41 w1
            post = mkState txPcObsAsc phasePhaseAScriptPreconditions 42 w2
         in (pre, post, transitionD w1 (stateD post))
      obsItem1EqPair =
        let w1 = encodePreconditionsModel (precondCtrl txPcObsEq 1 2 1 obsA)
            pre = mkState txPcObsEq phasePhaseAScriptPreconditions 41 w1
            post = mkRejectPost pre (Constr reasonObserverOrderInvalid [I 1])
         in (pre, post, transitionD w1 (stateD post))
      obsItem1DescPair =
        let w1 = encodePreconditionsModel (precondCtrl txPcObsDesc 1 2 1 obsB)
            pre = mkState txPcObsDesc phasePhaseAScriptPreconditions 41 w1
            post = mkRejectPost pre (Constr reasonObserverOrderInvalid [I 1])
         in (pre, post, transitionD w1 (stateD post))
      wrongCountPair =
        let w1 = encodePreconditionsModel (precondCtrl txPcObsAsc 1 3 1 obsA)
            w2 = encodePreconditionsModel (precondCtrl txPcObsAsc 1 3 2 obsB)
            pre = mkState txPcObsAsc phasePhaseAScriptPreconditions 41 w1
            post = mkState txPcObsAsc phasePhaseAScriptPreconditions 42 w2
         in (pre, post, transitionD w1 (stateD post))
      car pt = inlineCarriageD (pt.ptFields !! 3)
      run lbl expct pair fi ii c =
        mkDoorSemCase lbl expct pair (fieldChunkAuxD fi ii c) [I fi, I ii, c] [] []
      cAsc = car txPcObsAsc
   in [ run "first observer (seen=0, count=0->2) -> stays PhaseAScriptPreconditions" Accept obsItem0Pair 3 0 cAsc
      , run "second observer strictly ascending (obsA < obsB) -> seen=2" Accept obsItem1AscPair 3 1 cAsc
      , run "duplicate observer (obsA == obsA) -> Rejected(ObserverOrderInvalid(1))" Accept obsItem1EqPair 3 1 (car txPcObsEq)
      , run "descending observer (obsB > obsA) -> Rejected(ObserverOrderInvalid(1))" Accept obsItem1DescPair 3 1 (car txPcObsDesc)
      , mkDoorSemCase "tier-2 RawUtxo ref-input carriage opens field-3" Accept obsItem0Pair (fieldChunkAuxD 3 0 (rawCarriageD 0)) [I 3, I 0, rawCarriageD 0] [] [mkRawRefIn (txPcObsAsc.ptFields !! 3)]
      , run "empty required_observers refused by item semantic" Reject (pcFinOkPair txPcNoPlutus 0 0 0 "") 3 0 (car txPcNoPlutus)
      , run "finished observer scan (seen==count) refused by item semantic" Reject (pcFinOkPair txPcObsAsc 1 2 2 obsB) 3 2 cAsc
      , run "wrong field_index (4 instead of 3) refused" Reject obsItem0Pair 4 0 cAsc
      , run "wrong item_index (1 instead of 0) refused" Reject obsItem0Pair 3 1 cAsc
      , run "observer_count mismatch (3 vs 2) refused" Reject wrongCountPair 3 1 cAsc
      , mkDoorSemCase "D1: trailing field on VerifyItem action" shapeOnlyAction obsItem0Pair (fieldChunkAuxD 3 0 cAsc) [I 3, I 0, cAsc, I 99] [] []
      , mkDoorSemCase "D2: sibling same-name thread spent alongside" d2Defect obsItem0Pair (fieldChunkAuxD 3 0 cAsc) [I 3, I 0, cAsc] [siblingIn] []
      ]

-- =============================================================================
-- Compiled scripts & test tree
-- =============================================================================

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation_trace phase_a_core (P096 + P094 + P091)"
    [ -- P096: InputSets
      diff "fraud_proofs/validation_trace/input_sets_v1.main" inputSetsPrepareCases (elseCases [List [B res0H, B res1H], B threadPolicy])
    , diff "fraud_proofs/validation_trace/input_sets_empty_semantic_v1.main" inputSetsEmptySemCases (elseCases sem2Params)
    , diff "fraud_proofs/validation_trace/input_sets_item_semantic_v1.main" inputSetsItemSemCases (elseCases sem3Params)
    , -- P094: Signatures
      diff "fraud_proofs/validation_trace/signatures_v1.main" signaturesPrepareCases (elseCases [List [B res0H, B res1H, B res2H, B res3H], B threadPolicy])
    , diff "fraud_proofs/validation_trace/signatures_address_item_semantic_v1.main" signaturesAddressItemSemCases (elseCases sem3Params)
    , diff "fraud_proofs/validation_trace/signatures_advance_semantic_v1.main" signaturesAdvanceSemCases (elseCases sem2Params)
    , diff "fraud_proofs/validation_trace/signatures_handoff_semantic_v1.main" signaturesHandoffSemCases (elseCases sem2Params)
    , diff "fraud_proofs/validation_trace/signatures_required_item_semantic_v1.main" signaturesRequiredItemSemCases (elseCases sem3Params)
    , -- P091: PhaseAScriptPreconditions
      diff "fraud_proofs/validation_trace/phase_a_script_preconditions_v1.main" precondPrepareCases (elseCases [List [B res0H, B res1H], B threadPolicy])
    , diff "fraud_proofs/validation_trace/phase_a_script_preconditions_item_semantic_v1.main" precondItemSemCases (elseCases sem3Params)
    , diff "fraud_proofs/validation_trace/phase_a_script_preconditions_semantic_v1.main" precondFinalizeSemCases (elseCases sem2Params)
    ]
  where
    diff :: Text -> [Case] -> [Case] -> TestTree
    diff title spCases elCases =
      testGroup
        (Text.unpack title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
