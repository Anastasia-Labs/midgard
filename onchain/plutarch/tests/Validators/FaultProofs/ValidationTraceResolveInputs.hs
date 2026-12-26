{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for all 7 @ResolveInputs@ real blueprint validators
(P133: 14 handlers `.spend` + `.else`) directly against
@onchain/aiken/plutus.json@, plus direct runtime checks of
"Midgard.FaultProof.ValidationMachine.ResolveInputsControl":

1. @fraud_proofs/validation_trace/resolve_inputs_v1.main@
2. @fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1.main@
3. @fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1.main@
4. @fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1.main@
5. @fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1.main@
6. @fraud_proofs/validation_trace/resolve_inputs_non_membership_semantic_v1.main@
7. @fraud_proofs/validation_trace/resolve_inputs_finish_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceResolveInputs (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Word (Word8)
import Kernels.LoProof1Model (
  baseAddrFixture,
  baseAddrOutput,
  boundedItemCommitmentM,
  noRefFixture,
  noRefOutput,
  optD,
  sumD,
  withAllFacts,
 )
import Kernels.VmWitness1Model (
  StateSpec (..),
  blake2b256,
  defaultCtxCbor,
  emptySchedHashModel,
  h28,
  h32,
  schedNodeHashModel,
  stateD,
  transitionD,
 )
import Kernels.VmWitness2Model (
  SsSpec (..),
  emptyDiscoverySpec,
  emptyMintFoldSpec,
  emptyObserverSpec,
  emptyReceiveSpec,
  encodeSs28M,
 )
import Midgard.FaultProof.ValidationMachine.ResolveInputsControl (
  ResolveInputsControlRaw (..),
  pcontrolRawFromWitness,
  pcontrolRawIsBound,
  pcontrolRawLopIsPinned,
  pencodeControlRaw,
  ppendingRawFromCbor,
  psplicePendingSuccessorV1,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  phaseResolveInputs,
  phaseScriptSources,
  phaseTerminal,
 )
import Midgard.Lib.Data (pat, pconstrFields)
import Midgard.Lib.LedgerOutput.Proof.Raw qualified as LopRaw
import Midgard.Scripts (compiled)
import Plutarch.Evaluate (applyArguments, evalScript)
import Plutarch.Prelude
import Plutarch.Script (Script)
import PlutusLedgerApi.V3 (Data (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case, Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..))
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTracePhaseACoreModel (
  d2Defect,
  elseCases,
  emptySignerProofD,
  membershipProofD,
  noAuxD,
  noSignerProofD,
  priorRoot,
  proverVkh,
  res0H,
  res1H,
  shapeOnlyAction,
  siblingIn,
  signerFrontierCommitment,
  spendCase,
 )
import Validators.FaultProofs.ValidationTraceResolveInputsModel (
  RiTx (..),
  auth3Params,
  ctxWithSlot,
  encodeInitialLopCtrlM,
  l17Redundant,
  lopDescRoleName,
  lopFinalizeAuxD,
  lopScalarIntAttestRole,
  lopStageRoleName,
  lopStepAuxD,
  memBeginAuxD,
  mkAuthSpendTx,
  mkControlRawCbor,
  mkPendingRawCbor,
  mkPrepareSpendTx,
  mkRiRejectPost,
  mkRiSpendTx,
  mkRiState,
  mkRiStateWithRoot,
  mkRiTransition,
  mkRiTransitionWithRoot,
  mkRiTx,
  mkRiTxBounds,
  mkYieldRefIn,
  nonMemAuxD,
  prep2Params,
  sem2Params,
  withFactsM,
  yieldH0,
  yieldH1,
  yieldRef0,
  yieldRef1,
 )

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "ResolveInputs (7 validators / 14 handlers + ResolveInputsControl checks)"
    [ prepareTests ledger
    , initialTests ledger
    , membershipBeginTests ledger
    , membershipStepTests ledger
    , membershipFinalizeTests ledger
    , nonMembershipTests ledger
    , finishTests ledger
    , controlHelperTests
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

inKey0, inKey1, inKeyIdx1 :: ByteString
inKey0 = SF.inputItem (h32 0x11) 0
inKey1 = SF.inputItem (h32 0x22) 0
inKeyIdx1 = SF.inputItem (h32 0x11) 1

-- Find a 38-byte key whose blake2b-256 high nibble differs from inKey0's hash.
otherNibbleKey :: ByteString
otherNibbleKey =
  let targetNib = BS.index (blake2b256 inKey0) 0 `div` 16
      cand (b :: Word8) = SF.inputItem (h32 b) 0
   in head [cand b | b <- [0x30 .. 0xff], BS.index (blake2b256 (cand b)) 0 `div` 16 /= targetNib]

sigComm0 :: ByteString
sigComm0 = signerFrontierCommitment []

-- 1. resolve_inputs_v1.main ---------------------------------------------------

prepareTests :: Ledger -> TestTree
prepareTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_v1.main"
      rt = mkRiTx 0
      sched = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      preW = mkControlRawCbor rt defaultCtxCbor 0 sched 0 sigComm0 "\x00" sched
      postW = mkControlRawCbor rt defaultCtxCbor 1 sched 0 sigComm0 "\x00" sched
      (preSt, postSt, trans) = mkRiTransition rt defaultCtxCbor 10 preW postW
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

-- 2. resolve_inputs_initial_semantic_v1.main ----------------------------------

initialTests :: Ledger -> TestTree
initialTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_initial_semantic_v1.main"
      sched = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      -- Accept 1: normal tx unbounded validity interval (-1, -1)
      rt0 = mkRiTx 0
      pre0 = mkControlRawCbor rt0 defaultCtxCbor 0 sched 0 sigComm0 "\x00" sched
      post0 = mkControlRawCbor rt0 defaultCtxCbor 1 sched 0 sigComm0 "\x00" sched
      tr0 = mkRiTransition rt0 defaultCtxCbor 10 pre0 post0

      -- Accept 2: bounded interval [100, 200) at inclusive start slot 100 and end-1 slot 199
      rtB = mkRiTxBounds 0 100 200
      ctx100 = ctxWithSlot 100
      preB = mkControlRawCbor rtB ctx100 0 sched 0 sigComm0 "\x00" sched
      postB = mkControlRawCbor rtB ctx100 1 sched 0 sigComm0 "\x00" sched
      trB = mkRiTransition rtB ctx100 10 preB postB

      ctx199 = ctxWithSlot 199
      preB199 = mkControlRawCbor rtB ctx199 0 sched 0 sigComm0 "\x00" sched
      postB199 = mkControlRawCbor rtB ctx199 1 sched 0 sigComm0 "\x00" sched
      trB199 = mkRiTransition rtB ctx199 10 preB199 postB199

      -- Accept 3: forced tx unbounded validity interval
      rtF = mkRiTx 1
      preF = mkControlRawCbor rtF defaultCtxCbor 0 sched 0 sigComm0 "\x00" sched
      postF = mkControlRawCbor rtF defaultCtxCbor 1 sched 0 sigComm0 "\x00" sched
      trF = mkRiTransition rtF defaultCtxCbor 10 preF postF

      -- Accept 4: ValidityIntervalExcludesBlockSlot (tag 17) slot 50 < start 100
      ctx50 = ctxWithSlot 50
      preLo = mkControlRawCbor rtB ctx50 0 sched 0 sigComm0 "\x00" sched
      postLoSt = mkRiRejectPost rtB ctx50 priorRoot 10 (Constr 17 [])
      trRejLo = (mkRiState rtB ctx50 10 preLo, postLoSt, transitionD preLo (stateD postLoSt))

      -- Accept 5: ValidityIntervalExcludesBlockSlot (tag 17) slot 200 == end 200 (half-open)
      ctx200 = ctxWithSlot 200
      preHi = mkControlRawCbor rtB ctx200 0 sched 0 sigComm0 "\x00" sched
      postHiSt = mkRiRejectPost rtB ctx200 priorRoot 10 (Constr 17 [])
      trRejHi = (mkRiState rtB ctx200 10 preHi, postHiSt, transitionD preHi (stateD postHiSt))

      -- Rejects
      trBadCur = mkRiTransition rt0 defaultCtxCbor 10 post0 post0
      preBadRem = mkControlRawCbor rt0 defaultCtxCbor 0 emptySchedHashModel 0 sigComm0 "\x00" sched
      postBadRem = mkControlRawCbor rt0 defaultCtxCbor 1 emptySchedHashModel 0 sigComm0 "\x00" sched
      trBadRem = mkRiTransition rt0 defaultCtxCbor 10 preBadRem postBadRem
      preWithPend = mkControlRawCbor rt0 defaultCtxCbor 0 sched 0 sigComm0 "\x86\x00" sched
      trWithPend = mkRiTransition rt0 defaultCtxCbor 10 preWithPend post0
      trBadPost = mkRiTransition rt0 defaultCtxCbor 10 pre0 (mkControlRawCbor rt0 defaultCtxCbor 2 sched 0 sigComm0 "\x00" sched)
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 99]]
   in spendGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accept: normal unbounded interval -> cursor 0 -> 1" Accept (mkRiSpendTx tr0 noAuxD (mkRed tr0) [])
        , spendCase sem2Params "accept: bounded [100, 200) at inclusive start slot 100" Accept (mkRiSpendTx trB noAuxD (mkRed trB) [])
        , spendCase sem2Params "accept: bounded [100, 200) at end-1 slot 199" Accept (mkRiSpendTx trB199 noAuxD (mkRed trB199) [])
        , spendCase sem2Params "accept: forced tx unbounded interval -> cursor 0 -> 1" Accept (mkRiSpendTx trF noAuxD (mkRed trF) [])
        , spendCase sem2Params "accept: slot 50 < start 100 -> ValidityIntervalExcludesBlockSlot (17)" Accept (mkRiSpendTx trRejLo noAuxD (mkRed trRejLo) [])
        , spendCase sem2Params "accept: slot 200 == end 200 -> ValidityIntervalExcludesBlockSlot (17)" Accept (mkRiSpendTx trRejHi noAuxD (mkRed trRejHi) [])
        , spendCase sem2Params "reject: cursor != 0" Reject (mkRiSpendTx trBadCur noAuxD (mkRed trBadCur) [])
        , spendCase sem2Params "reject: remaining_schedule != resolution_schedule at cursor 0" Reject (mkRiSpendTx trBadRem noAuxD (mkRed trBadRem) [])
        , spendCase sem2Params "reject: pending_cbor != 0x00" Reject (mkRiSpendTx trWithPend noAuxD (mkRed trWithPend) [])
        , spendCase sem2Params "reject: tampered successor" Reject (mkRiSpendTx trBadPost noAuxD (mkRed trBadPost) [])
        , spendCase sem2Params "D1: trailing field on VerifyInitial action" shapeOnlyAction (mkRiSpendTx tr0 noAuxD redShape [])
        , spendCase sem2Params "D2: sibling same-name thread spent alongside" d2Defect (mkRiSpendTx tr0 noAuxD (mkRed tr0) [siblingIn])
        ]

-- 3. resolve_inputs_membership_begin_semantic_v1.main -------------------------

membershipBeginTests :: Ledger -> TestTree
membershipBeginTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_membership_begin_semantic_v1.main"
      rt = mkRiTx 0
      (_, _, _, _, noRefDescCbor, _) = noRefFixture
      outLen = toInteger (BS.length noRefOutput)
      (outComm, _, _) = boundedItemCommitmentM 2 0 noRefOutput
      initLop = encodeInitialLopCtrlM 0 outLen outComm

      mkRed tr sk ii key nextS descB proof sigP =
        Constr 1 [Constr 0 [I 0, I 0, trd tr, I sk, I ii, B key, B nextS, B descB, List proof, sigP]]

      -- Accept 1: spend input (srcKind = 0)
      root0 = SF.singleLeafRoot inKey0 noRefDescCbor
      sched0 = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      pre0 = mkControlRawCbor rt defaultCtxCbor 1 sched0 0 sigComm0 "\x00" sched0
      pend0 = mkPendingRawCbor 0 0 inKey0 emptySchedHashModel noRefDescCbor initLop
      post0 = mkControlRawCbor rt defaultCtxCbor 1 sched0 0 sigComm0 pend0 sched0
      tr0 = mkRiTransitionWithRoot rt defaultCtxCbor root0 10 pre0 phaseResolveInputs post0
      aux0 = memBeginAuxD 0 0 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD
      red0 = mkRed tr0 0 0 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD

      -- Accept 2: reference input (srcKind = 1)
      root1 = SF.singleLeafRoot inKey1 noRefDescCbor
      sched1 = schedNodeHashModel 1 0 inKey1 emptySchedHashModel
      pre1 = mkControlRawCbor rt defaultCtxCbor 1 sched1 0 sigComm0 "\x00" sched1
      pend1 = mkPendingRawCbor 1 0 inKey1 emptySchedHashModel noRefDescCbor initLop
      post1 = mkControlRawCbor rt defaultCtxCbor 1 sched1 0 sigComm0 pend1 sched1
      tr1 = mkRiTransitionWithRoot rt defaultCtxCbor root1 10 pre1 phaseResolveInputs post1
      aux1 = memBeginAuxD 1 0 inKey1 emptySchedHashModel noRefDescCbor [] noSignerProofD
      red1 = mkRed tr1 1 0 inKey1 emptySchedHashModel noRefDescCbor [] noSignerProofD

      -- Rejects (all successors consistent with pre so ONLY target guard rejects)
      preCur0 = mkControlRawCbor rt defaultCtxCbor 0 sched0 0 sigComm0 "\x00" sched0
      postCur0 = mkControlRawCbor rt defaultCtxCbor 0 sched0 0 sigComm0 pend0 sched0
      trCur0 = mkRiTransitionWithRoot rt defaultCtxCbor root0 10 preCur0 phaseResolveInputs postCur0
      redCur0 = mkRed trCur0 0 0 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD

      preEmptyRem = mkControlRawCbor rt defaultCtxCbor 2 emptySchedHashModel 0 sigComm0 "\x00" sched0
      postEmptyRem = mkControlRawCbor rt defaultCtxCbor 2 emptySchedHashModel 0 sigComm0 pend0 sched0
      trEmptyRem = mkRiTransitionWithRoot rt defaultCtxCbor root0 10 preEmptyRem phaseResolveInputs postEmptyRem
      redEmptyRem = mkRed trEmptyRem 0 0 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD

      auxBadSigP = memBeginAuxD 0 0 inKey0 emptySchedHashModel noRefDescCbor [] emptySignerProofD
      redBadSigP = mkRed tr0 0 0 inKey0 emptySchedHashModel noRefDescCbor [] emptySignerProofD

      auxBadSched = memBeginAuxD 0 1 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD
      redBadSched = mkRed tr0 0 1 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD

      -- Key output_index = 1 != descriptor.output_index = 0
      rootIdx1 = SF.singleLeafRoot inKeyIdx1 noRefDescCbor
      schedIdx1 = schedNodeHashModel 0 0 inKeyIdx1 emptySchedHashModel
      preIdx1 = mkControlRawCbor rt defaultCtxCbor 1 schedIdx1 0 sigComm0 "\x00" schedIdx1
      pendIdx1 = mkPendingRawCbor 0 0 inKeyIdx1 emptySchedHashModel noRefDescCbor initLop
      postIdx1 = mkControlRawCbor rt defaultCtxCbor 1 schedIdx1 0 sigComm0 pendIdx1 schedIdx1
      trIdx1 = mkRiTransitionWithRoot rt defaultCtxCbor rootIdx1 10 preIdx1 phaseResolveInputs postIdx1
      auxIdx1 = memBeginAuxD 0 0 inKeyIdx1 emptySchedHashModel noRefDescCbor [] noSignerProofD
      redIdx1 = mkRed trIdx1 0 0 inKeyIdx1 emptySchedHashModel noRefDescCbor [] noSignerProofD

      trBadRoot = mkRiTransitionWithRoot rt defaultCtxCbor (h32 0x99) 10 pre0 phaseResolveInputs post0
      redBadRoot = mkRed trBadRoot 0 0 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD

      trBadPost = mkRiTransitionWithRoot rt defaultCtxCbor root0 10 pre0 phaseResolveInputs pre0
      redBadPost = mkRed trBadPost 0 0 inKey0 emptySchedHashModel noRefDescCbor [] noSignerProofD

      redShape =
        Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 0, I 0, B inKey0, B emptySchedHashModel, B noRefDescCbor, List [], noSignerProofD, I 99]]
   in spendGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accept: spend input membership begin -> attaches initial LOP" Accept (mkRiSpendTx tr0 aux0 red0 [])
        , spendCase sem2Params "accept: reference input membership begin -> attaches initial LOP" Accept (mkRiSpendTx tr1 aux1 red1 [])
        , spendCase sem2Params "reject: cursor == 0" Reject (mkRiSpendTx trCur0 aux0 redCur0 [])
        , spendCase sem2Params "reject: empty remaining_schedule_hash" Reject (mkRiSpendTx trEmptyRem aux0 redEmptyRem [])
        , spendCase sem2Params "reject: signer_proof != NoSignerSetProof" Reject (mkRiSpendTx tr0 auxBadSigP redBadSigP [])
        , spendCase sem2Params "reject: schedule node hash mismatch" Reject (mkRiSpendTx tr0 auxBadSched redBadSched [])
        , spendCase sem2Params "reject: input.output_index != descriptor.output_index" Reject (mkRiSpendTx trIdx1 auxIdx1 redIdx1 [])
        , spendCase sem2Params "reject: MPF root mismatch" Reject (mkRiSpendTx trBadRoot aux0 redBadRoot [])
        , spendCase sem2Params "reject: tampered successor" Reject (mkRiSpendTx trBadPost aux0 redBadPost [])
        , spendCase sem2Params "D1: trailing field on VerifyMembershipBegin action" shapeOnlyAction (mkRiSpendTx tr0 aux0 redShape [])
        , spendCase sem2Params "D2: sibling same-name thread spent alongside" d2Defect (mkRiSpendTx tr0 aux0 red0 [siblingIn])
        ]

-- 4. resolve_inputs_membership_step_semantic_v1.main --------------------------

membershipStepTests :: Ledger -> TestTree
membershipStepTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_membership_step_semantic_v1.main"
      rt = mkRiTx 0
      (_, _, nextCtrl, _, noRefDescCbor, _) = noRefFixture
      outLen = toInteger (BS.length noRefOutput)
      (outComm, _, _) = boundedItemCommitmentM 2 0 noRefOutput
      preCtrl = encodeInitialLopCtrlM 0 outLen outComm
      badLenCtrl = encodeInitialLopCtrlM 0 (outLen + 1) outComm

      mkStepPre sk =
        let sched = schedNodeHashModel sk 0 inKey0 emptySchedHashModel
            pend = mkPendingRawCbor sk 0 inKey0 emptySchedHashModel noRefDescCbor preCtrl
         in (sched, mkControlRawCbor rt defaultCtxCbor 1 sched 0 sigComm0 pend sched)

      (sched0, preW0) = mkStepPre 0
      postPend0 = mkPendingRawCbor 0 0 inKey0 emptySchedHashModel noRefDescCbor nextCtrl
      postW0 = mkControlRawCbor rt defaultCtxCbor 1 sched0 0 sigComm0 postPend0 sched0
      trAdv = mkRiTransition rt defaultCtxCbor 10 preW0 postW0
      proofWit = Constr 0 []
      aux = lopStepAuxD proofWit

      redRole0 = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      refsRole0 = [mkYieldRefIn yieldRef0 (lopStageRoleName 0) yieldH0]

      redRole5 = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 5, List [I 0, I 1]]]
      refsRole5 =
        [ mkYieldRefIn yieldRef0 (lopStageRoleName 5) yieldH0
        , mkYieldRefIn yieldRef1 lopScalarIntAttestRole yieldH1
        ]

      mkRejCase lbl sk sentinel reasonTag =
        let (_, preW) = mkStepPre sk
            postSt = mkRiRejectPost rt defaultCtxCbor priorRoot 10 (Constr reasonTag [I sk, I (-1)])
            trR = (mkRiState rt defaultCtxCbor 10 preW, postSt, transitionD preW (stateD postSt))
            redR = Constr 1 [Constr 0 [I 0, I 0, trd trR, proofWit, B preCtrl, B sentinel, Constr 1 [], I 0, List [I 0]]]
         in spendCase auth3Params lbl Accept (mkAuthSpendTx trR aux redR [] refsRole0 [(yieldH0, True)])

      -- Rejects
      redBadCtrl = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B nextCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      pendBadPin = mkPendingRawCbor 0 0 inKey0 emptySchedHashModel noRefDescCbor badLenCtrl
      preBadPin = mkControlRawCbor rt defaultCtxCbor 1 sched0 0 sigComm0 pendBadPin sched0
      trBadPin = mkRiTransition rt defaultCtxCbor 10 preBadPin postW0
      redBadPin = Constr 1 [Constr 0 [I 0, I 0, trd trBadPin, proofWit, B badLenCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      redRole5MissingAtt = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 5, List [I 0]]]
      trBadPost = mkRiTransition rt defaultCtxCbor 10 preW0 preW0
      redBadPost = Constr 1 [Constr 0 [I 0, I 0, trd trBadPost, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0]]]
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd trAdv, proofWit, B preCtrl, B nextCtrl, Constr 1 [], I 0, List [I 0], I 99]]
   in spendGroup
        ledger
        baseTitle
        auth3Params
        [ spendCase auth3Params "accept: advance role 0 (1 yield ref)" Accept (mkAuthSpendTx trAdv aux redRole0 [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "accept: advance role 5 (stage + scalar-int attestation)" Accept (mkAuthSpendTx trAdv aux redRole5 [] refsRole5 [(yieldH0, True), (yieldH1, True)])
        , mkRejCase "accept: class 0 spend -> InputSpentOutputNonCanonical (19)" 0 "\x00" 19
        , mkRejCase "accept: class 1 ref -> ResolvedReferenceScriptMalformed (20)" 1 "\x01" 20
        , mkRejCase "accept: class 2 spend -> ResolvedReferenceScriptNodeLimit (21)" 0 "\x02" 21
        , mkRejCase "accept: class 3 ref -> ResolvedReferenceScriptDepthLimit (22)" 1 "\x03" 22
        , spendCase auth3Params "reject: control_cbor != pending.output_proof_cbor" Reject (mkAuthSpendTx trAdv aux redBadCtrl [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "reject: LOP total_length != descriptor.total_length" Reject (mkAuthSpendTx trBadPin aux redBadPin [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "reject: missing attestation yield for role 5" Reject (mkAuthSpendTx trAdv aux redRole5MissingAtt [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "reject: tampered successor" Reject (mkAuthSpendTx trBadPost aux redBadPost [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "L17: withdrawal without withdraw redeemer" l17Redundant (mkAuthSpendTx trAdv aux redRole0 [] refsRole0 [(yieldH0, False)])
        , spendCase auth3Params "D1: trailing field on VerifyMembershipStep action" shapeOnlyAction (mkAuthSpendTx trAdv aux redShape [] refsRole0 [(yieldH0, True)])
        , spendCase auth3Params "D2: sibling same-name thread spent alongside" d2Defect (mkAuthSpendTx trAdv aux redRole0 [siblingIn] refsRole0 [(yieldH0, True)])
        ]

-- 5. resolve_inputs_membership_finalize_semantic_v1.main ----------------------

membershipFinalizeTests :: Ledger -> TestTree
membershipFinalizeTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_membership_finalize_semantic_v1.main"
      rt = mkRiTx 0

      -- Script-address fixture (noRefFixture)
      (noRefCD, noRefWF, noRefCtrl0, noRefDescD, noRefDescCbor, noRefValSum) = noRefFixture
      (_, _, noRefCtrlAll, _, f1, f2, f3) = withAllFacts noRefWF noRefDescCbor noRefDescD noRefCD noRefValSum Nothing
      noRefCtrlG1 = withFactsM noRefWF Nothing Nothing (Just f2) (Just f3)
      noRefCtrlG2 = withFactsM noRefWF Nothing (Just f1) (Just f2) (Just f3)
      valSumD = sumD noRefValSum
      datNoneD = optD Nothing

      mkW sk sigCnt sigComm descB ctrlB =
        let sched = schedNodeHashModel sk 0 inKey0 emptySchedHashModel
            pend = mkPendingRawCbor sk 0 inKey0 emptySchedHashModel descB ctrlB
         in mkControlRawCbor rt defaultCtxCbor 1 sched sigCnt sigComm pend sched
      mkAdvPost sk sigCnt sigComm =
        let sched = schedNodeHashModel sk 0 inKey0 emptySchedHashModel
         in mkControlRawCbor rt defaultCtxCbor 2 emptySchedHashModel sigCnt sigComm "\x00" sched

      mkFinRed tr descB sigP ctrlB vD dD roles idxs =
        Constr 1 [Constr 0 [I 0, I 0, trd tr, B descB, sigP, B ctrlB, vD, dD, List (I <$> roles), List (I <$> idxs)]]

      -- Accept 1..3: fact-attach groups [2, 3], [1], [0]
      trG1 = mkRiTransition rt defaultCtxCbor 10 (mkW 0 0 sigComm0 noRefDescCbor noRefCtrl0) (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlG1)
      redG1 = mkFinRed trG1 noRefDescCbor noSignerProofD noRefCtrl0 valSumD datNoneD [2, 3] [0, 1]
      refsG1 = [mkYieldRefIn yieldRef0 (lopDescRoleName 2) yieldH0, mkYieldRefIn yieldRef1 (lopDescRoleName 3) yieldH1]

      trG2 = mkRiTransition rt defaultCtxCbor 11 (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlG1) (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlG2)
      redG2 = mkFinRed trG2 noRefDescCbor noSignerProofD noRefCtrlG1 valSumD datNoneD [1] [0]
      refsG2 = [mkYieldRefIn yieldRef0 (lopDescRoleName 1) yieldH0]

      trG3 = mkRiTransition rt defaultCtxCbor 12 (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlG2) (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlAll)
      redG3 = mkFinRed trG3 noRefDescCbor noSignerProofD noRefCtrlG2 valSumD datNoneD [0] [0]
      refsG3 = [mkYieldRefIn yieldRef0 (lopDescRoleName 0) yieldH0]

      -- Accept 4: thin terminal spend input script addr (no signer proof needed)
      trTermScript = mkRiTransition rt defaultCtxCbor 13 (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlAll) (mkAdvPost 0 0 sigComm0)
      redTermScript = mkFinRed trTermScript noRefDescCbor noSignerProofD noRefCtrlAll valSumD datNoneD [] []

      -- Pubkey-address fixture (baseAddrFixture: payment key = h28 0x11)
      (baseCD, baseWF, _, baseDescD, baseDescCbor, baseValSum) = baseAddrFixture
      (_, _, baseCtrlAll, _, _, _, _) = withAllFacts baseWF baseDescCbor baseDescD baseCD baseValSum Nothing
      baseKeyH = h28 0x11
      sigComm1 = signerFrontierCommitment [baseKeyH]
      sigMemProof = membershipProofD [baseKeyH] 0

      -- Accept 5: thin terminal spend input pubkey addr with valid signer membership proof
      trTermPk = mkRiTransition rt defaultCtxCbor 13 (mkW 0 1 sigComm1 baseDescCbor baseCtrlAll) (mkAdvPost 0 1 sigComm1)
      redTermPk = mkFinRed trTermPk baseDescCbor sigMemProof baseCtrlAll (sumD baseValSum) datNoneD [] []

      -- Accept 6: thin terminal reference input (srcKind = 1) pubkey addr with NoSignerSetProof
      trTermRef = mkRiTransition rt defaultCtxCbor 13 (mkW 1 0 sigComm0 baseDescCbor baseCtrlAll) (mkAdvPost 1 0 sigComm0)
      redTermRef = mkFinRed trTermRef baseDescCbor noSignerProofD baseCtrlAll (sumD baseValSum) datNoneD [] []

      -- Accept 7: thin terminal SpendInputSignerMissing (tag 23 [-1]) on empty signer frontier
      preMissW = mkW 0 0 sigComm0 baseDescCbor baseCtrlAll
      postMissSt = mkRiRejectPost rt defaultCtxCbor priorRoot 13 (Constr 23 [I (-1)])
      trMissRej = (mkRiState rt defaultCtxCbor 13 preMissW, postMissSt, transitionD preMissW (stateD postMissSt))
      redMissRej = mkFinRed trMissRej baseDescCbor emptySignerProofD baseCtrlAll (sumD baseValSum) datNoneD [] []

      -- Rejects
      redMalformedSpend = mkFinRed trTermPk baseDescCbor noSignerProofD baseCtrlAll (sumD baseValSum) datNoneD [] []
      redMalformedRef = mkFinRed trTermRef baseDescCbor sigMemProof baseCtrlAll (sumD baseValSum) datNoneD [] []
      redExtraRefTerm = mkFinRed trTermScript noRefDescCbor noSignerProofD noRefCtrlAll valSumD datNoneD [] [0]
      trMissingFact = mkRiTransition rt defaultCtxCbor 13 (mkW 0 0 sigComm0 noRefDescCbor noRefCtrlG2) (mkAdvPost 0 0 sigComm0)
      redMissingFact = mkFinRed trMissingFact noRefDescCbor noSignerProofD noRefCtrlG2 valSumD datNoneD [] []
      redBadDesc = mkFinRed trTermScript baseDescCbor noSignerProofD noRefCtrlAll valSumD datNoneD [] []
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
        , spendCase auth3Params "accept: thin terminal spend script addr -> advances cursor & clears pending" Accept (mkAuthSpendTx trTermScript auxNoSig redTermScript [] [] [])
        , spendCase auth3Params "accept: thin terminal spend pubkey addr with signer proof" Accept (mkAuthSpendTx trTermPk (lopFinalizeAuxD sigMemProof) redTermPk [] [] [])
        , spendCase auth3Params "accept: thin terminal ref input pubkey addr with NoSignerSetProof" Accept (mkAuthSpendTx trTermRef auxNoSig redTermRef [] [] [])
        , spendCase auth3Params "accept: thin terminal SpendInputSignerMissing (tag 23)" Accept (mkAuthSpendTx trMissRej (lopFinalizeAuxD emptySignerProofD) redMissRej [] [] [])
        , spendCase auth3Params "reject: thin terminal malformed signer proof on spend pubkey" Reject (mkAuthSpendTx trTermPk auxNoSig redMalformedSpend [] [] [])
        , spendCase auth3Params "reject: thin terminal non-NoSignerSetProof on ref input" Reject (mkAuthSpendTx trTermRef (lopFinalizeAuxD sigMemProof) redMalformedRef [] [] [])
        , spendCase auth3Params "reject: thin terminal non-empty yield_ref_input_indices" Reject (mkAuthSpendTx trTermScript auxNoSig redExtraRefTerm [] refsG3 [(yieldH0, True)])
        , spendCase auth3Params "reject: thin terminal missing role-0 fact" Reject (mkAuthSpendTx trMissingFact auxNoSig redMissingFact [] [] [])
        , spendCase auth3Params "reject: descriptor_cbor != pending.descriptor_cbor" Reject (mkAuthSpendTx trTermScript auxNoSig redBadDesc [] [] [])
        , spendCase auth3Params "reject: fact-attach out-of-order group [1] before [2, 3]" Reject (mkAuthSpendTx trG1 auxNoSig redWrongGroup [] refsG2 [(yieldH0, True)])
        , spendCase auth3Params "L17: fact-attach group [0] without withdraw redeemer" l17Redundant (mkAuthSpendTx trG3 auxNoSig redG3 [] refsG3 [(yieldH0, False)])
        , spendCase auth3Params "D1: trailing field on VerifyMembershipFinalize action" shapeOnlyAction (mkAuthSpendTx trTermScript auxNoSig redShape [] [] [])
        , spendCase auth3Params "D2: sibling same-name thread spent alongside" d2Defect (mkAuthSpendTx trTermScript auxNoSig redTermScript [siblingIn] [] [])
        ]

-- 6. resolve_inputs_non_membership_semantic_v1.main ---------------------------

nonMembershipTests :: Ledger -> TestTree
nonMembershipTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_non_membership_semantic_v1.main"
      rt = mkRiTx 0
      mkRed tr sk ii key nextS proof =
        Constr 1 [Constr 0 [I 0, I 0, trd tr, I sk, I ii, B key, B nextS, List proof]]

      -- Accept 1: empty trie (emptyRoot = blake2b256 "", proof = []) spend input -> InputNotFound(0, -1)
      sched0 = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      pre0 = mkControlRawCbor rt defaultCtxCbor 1 sched0 0 sigComm0 "\x00" sched0
      post0St = mkRiRejectPost rt defaultCtxCbor SF.emptyRoot 10 (Constr 18 [I 0, I (-1)])
      tr0 = (mkRiStateWithRoot rt defaultCtxCbor SF.emptyRoot phaseResolveInputs 10 pre0, post0St, transitionD pre0 (stateD post0St))
      aux0 = nonMemAuxD 0 0 inKey0 emptySchedHashModel []
      red0 = mkRed tr0 0 0 inKey0 emptySchedHashModel []

      -- Accept 2: single-leaf trie with neighbor key whose first nibble differs -> InputNotFound(1, -1)
      otherVal = "other-val"
      rootOther = SF.singleLeafRoot otherNibbleKey otherVal
      leafProof = [Constr 2 [I 0, B (blake2b256 otherNibbleKey), B (blake2b256 otherVal)]]
      sched1 = schedNodeHashModel 1 0 inKey0 emptySchedHashModel
      pre1 = mkControlRawCbor rt defaultCtxCbor 1 sched1 0 sigComm0 "\x00" sched1
      post1St = mkRiRejectPost rt defaultCtxCbor rootOther 10 (Constr 18 [I 1, I (-1)])
      tr1 = (mkRiStateWithRoot rt defaultCtxCbor rootOther phaseResolveInputs 10 pre1, post1St, transitionD pre1 (stateD post1St))
      aux1 = nonMemAuxD 1 0 inKey0 emptySchedHashModel leafProof
      red1 = mkRed tr1 1 0 inKey0 emptySchedHashModel leafProof

      -- Rejects
      preCur0 = mkControlRawCbor rt defaultCtxCbor 0 sched0 0 sigComm0 "\x00" sched0
      trCur0 = (mkRiStateWithRoot rt defaultCtxCbor SF.emptyRoot phaseResolveInputs 10 preCur0, post0St, transitionD preCur0 (stateD post0St))
      redCur0 = mkRed trCur0 0 0 inKey0 emptySchedHashModel []

      preEmptyRem = mkControlRawCbor rt defaultCtxCbor 2 emptySchedHashModel 0 sigComm0 "\x00" sched0
      trEmptyRem = (mkRiStateWithRoot rt defaultCtxCbor SF.emptyRoot phaseResolveInputs 10 preEmptyRem, post0St, transitionD preEmptyRem (stateD post0St))
      redEmptyRem = mkRed trEmptyRem 0 0 inKey0 emptySchedHashModel []

      auxBadSched = nonMemAuxD 0 1 inKey0 emptySchedHashModel []
      redBadSched = mkRed tr0 0 1 inKey0 emptySchedHashModel []

      -- Root actually holds inKey0 -> empty non-membership proof rejected
      rootHasKey = SF.singleLeafRoot inKey0 "exists"
      postBadRootSt = mkRiRejectPost rt defaultCtxCbor rootHasKey 10 (Constr 18 [I 0, I (-1)])
      trBadRoot = (mkRiStateWithRoot rt defaultCtxCbor rootHasKey phaseResolveInputs 10 pre0, postBadRootSt, transitionD pre0 (stateD postBadRootSt))
      redBadRoot = mkRed trBadRoot 0 0 inKey0 emptySchedHashModel []

      postWrongKind = mkRiRejectPost rt defaultCtxCbor SF.emptyRoot 10 (Constr 18 [I 1, I (-1)])
      trWrongKind = (mkRiStateWithRoot rt defaultCtxCbor SF.emptyRoot phaseResolveInputs 10 pre0, postWrongKind, transitionD pre0 (stateD postWrongKind))
      redWrongKind = mkRed trWrongKind 0 0 inKey0 emptySchedHashModel []

      redShape = Constr 1 [Constr 0 [I 0, I 0, trd tr0, I 0, I 0, B inKey0, B emptySchedHashModel, List [], I 99]]
   in spendGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accept: empty trie spend -> InputNotFound (18, 0, -1)" Accept (mkRiSpendTx tr0 aux0 red0 [])
        , spendCase sem2Params "accept: single-leaf neighbor ref -> InputNotFound (18, 1, -1)" Accept (mkRiSpendTx tr1 aux1 red1 [])
        , spendCase sem2Params "reject: cursor == 0" Reject (mkRiSpendTx trCur0 aux0 redCur0 [])
        , spendCase sem2Params "reject: empty remaining_schedule_hash" Reject (mkRiSpendTx trEmptyRem aux0 redEmptyRem [])
        , spendCase sem2Params "reject: schedule node hash mismatch" Reject (mkRiSpendTx tr0 auxBadSched redBadSched [])
        , spendCase sem2Params "reject: non-membership proof fails on non-empty root" Reject (mkRiSpendTx trBadRoot aux0 redBadRoot [])
        , spendCase sem2Params "reject: wrong source_kind in rejection reason" Reject (mkRiSpendTx trWrongKind aux0 redWrongKind [])
        , spendCase sem2Params "D1: trailing field on VerifyNonMembership action" shapeOnlyAction (mkRiSpendTx tr0 aux0 redShape [])
        , spendCase sem2Params "D2: sibling same-name thread spent alongside" d2Defect (mkRiSpendTx tr0 aux0 red0 [siblingIn])
        ]

-- 7. resolve_inputs_finish_semantic_v1.main -----------------------------------

finishTests :: Ledger -> TestTree
finishTests ledger =
  let baseTitle = "fraud_proofs/validation_trace/resolve_inputs_finish_semantic_v1.main"
      rt = mkRiTx 0
      sched = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      mkRed tr = Constr 1 [Constr 0 [I 0, I 0, trd tr]]

      mkInitSs resInCnt sigCnt sigComm =
        encodeSs28M
          SsSpec
            { ssCompact = rt.rtCompact
            , ssWs = rt.rtWs
            , ssLengths = rt.rtLengths
            , ssCtx = defaultCtxCbor
            , ssResInCnt = resInCnt
            , ssSigCnt = sigCnt
            , ssSigComm = sigComm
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
            , ssResSched = sched
            }

      -- Accept 1: cursor = 2 -> ScriptSources with resolved_input_count = 1
      pre1 = mkControlRawCbor rt defaultCtxCbor 2 emptySchedHashModel 0 sigComm0 "\x00" sched
      tr1 = mkRiTransitionWithRoot rt defaultCtxCbor priorRoot 10 pre1 phaseScriptSources (mkInitSs 1 0 sigComm0)

      -- Accept 2: cursor = 3, signer_count = 2 -> ScriptSources with resolved_input_count = 2
      sigComm2 = signerFrontierCommitment [h28 0x11, h28 0x22]
      pre2 = mkControlRawCbor rt defaultCtxCbor 3 emptySchedHashModel 2 sigComm2 "\x00" sched
      tr2 = mkRiTransitionWithRoot rt defaultCtxCbor priorRoot 10 pre2 phaseScriptSources (mkInitSs 2 2 sigComm2)

      -- Rejects
      preCur0 = mkControlRawCbor rt defaultCtxCbor 0 emptySchedHashModel 0 sigComm0 "\x00" emptySchedHashModel
      trCur0 = mkRiTransitionWithRoot rt defaultCtxCbor priorRoot 10 preCur0 phaseScriptSources (mkInitSs 0 0 sigComm0)

      preNonEmptyRem = mkControlRawCbor rt defaultCtxCbor 2 sched 0 sigComm0 "\x00" sched
      trNonEmptyRem = mkRiTransitionWithRoot rt defaultCtxCbor priorRoot 10 preNonEmptyRem phaseScriptSources (mkInitSs 1 0 sigComm0)

      preWithPend = mkControlRawCbor rt defaultCtxCbor 2 emptySchedHashModel 0 sigComm0 "\x86\x00" sched
      trWithPend = mkRiTransitionWithRoot rt defaultCtxCbor priorRoot 10 preWithPend phaseScriptSources (mkInitSs 1 0 sigComm0)

      trBadPost = mkRiTransitionWithRoot rt defaultCtxCbor priorRoot 10 pre1 phaseScriptSources (mkInitSs 2 0 sigComm0)
      redShape = Constr 1 [Constr 0 [I 0, I 0, trd tr1, I 99]]
   in spendGroup
        ledger
        baseTitle
        sem2Params
        [ spendCase sem2Params "accept: cursor 2 -> ScriptSources (resInCnt = 1)" Accept (mkRiSpendTx tr1 noAuxD (mkRed tr1) [])
        , spendCase sem2Params "accept: cursor 3, 2 signers -> ScriptSources (resInCnt = 2)" Accept (mkRiSpendTx tr2 noAuxD (mkRed tr2) [])
        , spendCase sem2Params "reject: cursor == 0" Reject (mkRiSpendTx trCur0 noAuxD (mkRed trCur0) [])
        , spendCase sem2Params "reject: non-empty remaining_schedule_hash" Reject (mkRiSpendTx trNonEmptyRem noAuxD (mkRed trNonEmptyRem) [])
        , spendCase sem2Params "reject: pending_cbor != 0x00" Reject (mkRiSpendTx trWithPend noAuxD (mkRed trWithPend) [])
        , spendCase sem2Params "reject: tampered successor (resInCnt mismatch)" Reject (mkRiSpendTx trBadPost noAuxD (mkRed trBadPost) [])
        , spendCase sem2Params "D1: trailing field on VerifyFinish action" shapeOnlyAction (mkRiSpendTx tr1 noAuxD redShape [])
        , spendCase sem2Params "D2: sibling same-name thread spent alongside" d2Defect (mkRiSpendTx tr1 noAuxD (mkRed tr1) [siblingIn])
        ]

-- Direct runtime checks for ResolveInputsControl exports ----------------------

evalOk :: Script -> [Data] -> Bool
evalOk sc args = case evalScript (applyArguments sc args) of
  (Right _, _, _) -> True
  (Left _, _, _) -> False

controlHelperTests :: TestTree
controlHelperTests =
  let scRoundTrip =
        compiled $
          plam $ \wD ->
            pcontrolRawFromWitness (pasByteStr # wD) $ \c ->
              pif (pencodeControlRaw c #== pasByteStr # wD) (pcon PUnit) perror
      scBound =
        compiled $
          plam $ \preD witD ->
            pcontrolRawFromWitness (pasByteStr # pat 0 (pconstrFields witD)) $ \c ->
              ppendingRawFromCbor c.rcrPendingCbor $ \p ->
                pif (pcontrolRawIsBound preD witD c p) (pcon PUnit) perror
      scPinned =
        compiled $
          plam $ \ctrlD descD ->
            pif (pcontrolRawLopIsPinned (LopRaw.popen # (pasByteStr # ctrlD)) (pasByteStr # descD)) (pcon PUnit) perror
      scSplice =
        compiled $
          plam $ \wD pD oD nD expD ->
            pif (psplicePendingSuccessorV1 # (pasByteStr # wD) # (pasByteStr # pD) # (pasByteStr # oD) # (pasByteStr # nD) #== pasByteStr # expD) (pcon PUnit) perror

      rt = mkRiTx 0
      (_, _, nextCtrl, _, baseDescCbor, _) = baseAddrFixture
      outLen = toInteger (BS.length baseAddrOutput)
      (outComm, _, _) = boundedItemCommitmentM 2 0 baseAddrOutput
      initLop = encodeInitialLopCtrlM 0 outLen outComm
      sched = schedNodeHashModel 0 0 inKey0 emptySchedHashModel
      pend1 = mkPendingRawCbor 0 0 inKey0 emptySchedHashModel baseDescCbor initLop
      pend2 = mkPendingRawCbor 0 0 inKey0 emptySchedHashModel baseDescCbor nextCtrl
      w1 = mkControlRawCbor rt defaultCtxCbor 1 sched 0 sigComm0 pend1 sched
      w2 = mkControlRawCbor rt defaultCtxCbor 1 sched 0 sigComm0 pend2 sched
      (preSt, _, trans) = mkRiTransition rt defaultCtxCbor 10 w1 w2
   in testGroup
        "Direct ResolveInputsControl exports"
        [ testCase "pcontrolRawFromWitness / pencodeControlRaw roundtrip" $
            assertBool "exact CBOR roundtrip" (evalOk scRoundTrip [B w1])
        , testCase "pcontrolRawIsBound accepts valid pending control" $
            assertBool "bound pending control" (evalOk scBound [stateD preSt, trans])
        , testCase "pcontrolRawLopIsPinned accepts exact and rejects mismatched length" $ do
            assertBool "exact pinned LOP" (evalOk scPinned [B initLop, B baseDescCbor])
            assertBool "mismatched length rejected" (not (evalOk scPinned [B (encodeInitialLopCtrlM 0 (outLen + 1) outComm), B baseDescCbor]))
        , testCase "psplicePendingSuccessorV1 matches full re-encoding" $
            assertBool "tail splice exact" (evalOk scSplice [B w1, B pend1, B initLop, B nextCtrl, B w2])
        ]
