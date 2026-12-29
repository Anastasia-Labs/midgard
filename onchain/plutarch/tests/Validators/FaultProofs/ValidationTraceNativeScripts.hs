{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for @NativeScripts@ and @PhaseANativeScripts@
validation-trace validators (P104 + P105 + P106: all 21 blueprint validators,
42 handlers):

* P104 (@native_scripts@, 4 spend):
  * @fraud_proofs/validation_trace/native_scripts_v1.main@
  * @fraud_proofs/validation_trace/native_scripts_terminal_semantic_v1.main@
  * @fraud_proofs/validation_trace/native_scripts_native_semantic_v1.main@
  * @fraud_proofs/validation_trace/native_scripts_effectful_semantic_v1.main@
* P105 + P106 (@phase_a_native_scripts@, 15 spend + 2 withdraw yields):
  * @fraud_proofs/validation_trace/phase_a_native_scripts_v1.main@
  * @fraud_proofs/validation_trace/phase_a_native_scripts_{advance,frame,item,token_head}_semantic_v1.main@
  * @fraud_proofs/validation_trace/phase_a_native_scripts_{all_or_any_container_frame,all_or_any_empty_container,at_least_container_frame,at_least_empty_container,timelock,signature_empty,signature_above_last,signature_below_first,signature_between,signature_membership}_payload_semantic_v1.main@
  * @fraud_proofs/validation_trace/phase_a_native_scripts_item_yields_v1.{native,foreign}@
-}
module Validators.FaultProofs.ValidationTraceNativeScripts (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.VmWitness1Model (
  NativeControlSpec (..),
  PhaseANativeSpec (..),
  PreconditionsSpec (..),
  StateSpec (..),
  blake2b256,
  buildPeaks,
  cborInt,
  defaultCtxCbor,
  encodeNativeControlModel,
  encodePhaseANativeModel,
  encodePreconditionsModel,
  h28,
  h32,
  optionD,
  peaksD,
  stateD,
  transitionD,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationMachine.FieldDoor (MachineFieldDoor (..))
import Midgard.FaultProof.ValidationMachine.NativeScripts (
  pverifyNativeScripts,
  pverifyNativeScriptsEffectfulDescriptor,
  pverifyNativeScriptsNativeDescriptor,
 )
import Midgard.FaultProof.ValidationMachine.PhaseANativeScripts (
  pverifyPhaseANativeItemSemanticsV1,
  pverifyPhaseANativeScriptsScan,
  reasonExecutionNativeScriptFalse,
  reasonExecutionNativeScriptMalformed,
  reasonExecutionNativeScriptNodeLimit,
  reasonWitnessNativeScriptDepthLimit,
  reasonWitnessNativeScriptFalse,
  reasonWitnessNativeScriptMalformed,
  reasonWitnessNativeScriptNodeLimit,
  reasonWitnessScriptHeaderMalformed,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  phaseInputSets,
  phaseNativeScripts,
  phasePhaseANativeScripts,
  phasePhaseAScriptPreconditions,
  phaseScriptIntegrity,
 )
import Midgard.FaultProof.ValidationTrace.Yields (
  phaseAForeignRole,
  phaseANativeRole,
 )
import Midgard.Lib.Data (pcheck)
import Midgard.Lib.NativeScript.Scan (
  maxNativeScriptDepth,
  maxNativeScriptNodes,
 )
import Midgard.Scripts (compiled)
import Plutarch.Prelude (pasByteStr, pasInt, pasList, plam, (#))
import Plutarch.Script (Script)
import PlutusLedgerApi.V3 (
  Credential (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TxInInfo (..),
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort, evaluated)
import Testing.Tx (Tx)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTraceNativeScriptsModel (
  NtTx (..),
  aboveLastProofD,
  authPolicy,
  awardH,
  belowFirstProofD,
  betweenProofD,
  certRef,
  certRouteD,
  chunkProofD,
  d2Defect,
  dispH,
  elseCases,
  emptySignerProofD,
  encodeScriptIntegrityW,
  executionLeafHashModel,
  fieldChunkAuxD,
  frameAuxD,
  frameD,
  hashFrameModel,
  hashOneStepEvidence,
  hashState,
  inlineCarriageD,
  inlineSourceLeafHashModel,
  itemCommitmentModel,
  l17Redundant,
  membershipProofD,
  mkBaseNativeCtrl,
  mkBasePhaseACtrl,
  mkItemSpendTx,
  mkItemYieldTx,
  mkNtTx,
  mkOut,
  mkRejectPost,
  mkSpendTx,
  mkState,
  mkYieldRefIn,
  nativeExecDescAuxD,
  noAuxD,
  noSignerProofD,
  opHighOther,
  otherRef,
  ownRef,
  preimageCertPolicy,
  preparedStateD,
  proverVkh,
  purposeLeafHashModel,
  res0H,
  res1H,
  resolutionStateD,
  rewardCase,
  shapeOnlyAction,
  shapeOnlyFrame,
  siblingIn,
  signerFrontierCommitment,
  signerFrontierPeaks,
  spendCase,
  stepDatumD,
  threadPolicy,
  tokenAuxD,
  versionedScriptCbor,
  walkRouteD,
  winningStateD,
  yieldElseCases,
  yieldH,
 )

-- Shared builder helpers ------------------------------------------------------

sem2Params, sem3Params, itemYieldParams :: [Data]
sem2Params = [B awardH, B threadPolicy]
sem3Params = [B awardH, B threadPolicy, B authPolicy]
itemYieldParams = [B dispH, B awardH, B preimageCertPolicy, B SF.grammarPolicy]

yieldCred :: Credential
yieldCred = ScriptCredential (ScriptHash (toBuiltin yieldH))

mkSem2Case :: String -> Expect -> (StateSpec, StateSpec, Data) -> Data -> [Data] -> [TxInInfo] -> Case
mkSem2Case label expect (pre, post, trans) aux extraFields extraIns =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans aux)
      red = Constr 1 [Constr 0 ([I 0, I 0, trans] <> extraFields)]
      inLov = 2_000_000
      outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace [] extraIns []
   in spendCase sem2Params label expect tx

mkPrepareCases :: Integer -> Integer -> (StateSpec, StateSpec, Data) -> Data -> [Case]
mkPrepareCases _ wrongPhase (pre, post, trans) aux =
  let resolvers = [res0H, res1H]
      ps = [List (B <$> resolvers), B threadPolicy]
      res = resolutionStateD (stateD pre) opHighOther (hashState post)
      ev = hashOneStepEvidence trans aux
      out = preparedStateD res ev
      red :: Integer -> Data
      red idx = Constr 1 [Constr 0 [I 0, I 0, I idx, trans, aux]]
      txAt :: Integer -> ByteString -> [ByteString] -> [TxInInfo] -> Tx
      txAt idx sh sigs extra =
        let outLov = if null extra then 1_800_000 else 2_000_000
         in mkSpendTx (Just (stepDatumD proverVkh (Just res))) sh (Just (stepDatumD proverVkh (Just out))) (red idx) 2_000_000 outLov 200_000 sigs extra []
      txWrongPhase =
        let resBad = resolutionStateD (stateD pre {stPhase = wrongPhase}) opHighOther (hashState post)
            outBad = preparedStateD resBad ev
         in mkSpendTx (Just (stepDatumD proverVkh (Just resBad))) res0H (Just (stepDatumD proverVkh (Just outBad))) (red 0) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape =
        let redS = Constr 1 [Constr 0 [I 0, I 0, I 0, trans, aux, I 99]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just res))) res0H (Just (stepDatumD proverVkh (Just out))) redS 2_000_000 1_800_000 200_000 [proverVkh] [] []
   in [ spendCase ps "selects first resolver with ProverOnly sig" Accept (txAt 0 res0H [proverVkh] [])
      , spendCase ps "selects second resolver with ProverOnly sig" Accept (txAt 1 res1H [proverVkh] [])
      , spendCase ps "resolver index out of bounds refused" Reject (txAt 2 res0H [proverVkh] [])
      , spendCase ps "missing prover signature refused" Reject (txAt 0 res0H [] [])
      , spendCase ps "wrong pre_state phase refused" Reject txWrongPhase
      , spendCase ps "D1: trailing field on PrepareSelected action" shapeOnlyAction txShape
      , spendCase ps "D2: sibling same-name thread spent alongside" d2Defect (txAt 0 res0H [proverVkh] [siblingIn])
      ]

-- Shared signers, native scripts, and tx fixtures -----------------------------

-- Sorted ascending 28-byte signer hashes for membership / non-membership tests
sigKLow, sigK0, sigKMid, sigK1, sigKHigh :: ByteString
sigKLow = h28 0x10
sigK0 = h28 0x20
sigKMid = h28 0x30
sigK1 = h28 0x40
sigKHigh = h28 0x50

sortedSigners :: [ByteString]
sortedSigners = [sigK0, sigK1]

-- Canonical native script payloads (and versioned script items)
sigPayload :: ByteString -> ByteString
sigPayload kh = "\x82\x00\x58\x1c" <> kh

nativeScriptSig :: ByteString -> ByteString
nativeScriptSig kh = versionedScriptCbor 0 (sigPayload kh)

-- Versioned scripts for field 6: [0: tag-0 native sig, 1: tag-3 PlutusV3, 2: tag-128 MidgardV1, 3: malformed header]
scriptNative0, scriptPlutus3, scriptMidgard128, scriptBadHdr :: ByteString
scriptNative0 = nativeScriptSig sigK0
scriptPlutus3 = versionedScriptCbor 3 "\x01\x02\x03\x04"
scriptMidgard128 = versionedScriptCbor 128 "\xaa\xbb\xcc"
scriptBadHdr = "\x82\x07\x42\x01\x02"

baseTx :: NtTx
baseTx = mkNtTx 0 SF.baseBody {SF.bStart = 100, SF.bEnd = 200, SF.bScriptWits = [scriptNative0, scriptPlutus3]}

emptyScriptsTx :: NtTx
emptyScriptsTx = mkNtTx 0 SF.baseBody {SF.bStart = 100, SF.bEnd = 200, SF.bScriptWits = []}

yieldScriptsTx :: NtTx
yieldScriptsTx =
  mkNtTx 0 SF.baseBody {SF.bStart = 100, SF.bEnd = 200, SF.bScriptWits = [scriptNative0, scriptPlutus3, scriptMidgard128, scriptBadHdr]}

timelockNoBoundsTx :: NtTx
timelockNoBoundsTx = mkNtTx 0 SF.baseBody {SF.bStart = -1, SF.bEnd = -1, SF.bScriptWits = [scriptNative0]}

-- =============================================================================
-- P104: NativeScripts (4 validators / 8 handlers)
-- =============================================================================

nsScriptH :: ByteString
nsScriptH = h28 0x7a

nsTermTransition :: (StateSpec, StateSpec, Data)
nsTermTransition =
  let preNc = (mkBaseNativeCtrl baseTx sortedSigners) {ncExecutionCount = 1, ncExecutionCursor = 1}
      preW = encodeNativeControlModel preNc
      postW = encodeScriptIntegrityW preNc
      pre = mkState baseTx phaseNativeScripts 40 preW
      post = mkState baseTx phaseScriptIntegrity 41 postW
   in (pre, post, transitionD preW (stateD post))

nsTerminalCases :: [Case]
nsTerminalCases =
  let preNc = (mkBaseNativeCtrl baseTx sortedSigners) {ncExecutionCount = 1, ncExecutionCursor = 1}
      incompleteNc = preNc {ncExecutionCursor = 0}
      preIncW = encodeNativeControlModel incompleteNc
      postW = encodeScriptIntegrityW preNc
      preInc = mkState baseTx phaseNativeScripts 40 preIncW
      postInc = mkState baseTx phaseScriptIntegrity 41 postW
      trInc = (preInc, postInc, transitionD preIncW (stateD postInc))
      (pre0, post0, _) = nsTermTransition
      badPhasePost = post0 {stPhase = phaseNativeScripts}
      trBadPhase = (pre0, badPhasePost, transitionD (encodeNativeControlModel preNc) (stateD badPhasePost))
   in [ mkSem2Case "execution_cursor == execution_count -> ScriptIntegrity" Accept nsTermTransition noAuxD [] []
      , mkSem2Case "incomplete execution_cursor refused" Reject trInc noAuxD [] []
      , mkSem2Case "wrong successor phase refused" Reject trBadPhase noAuxD [] []
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction nsTermTransition noAuxD [I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect nsTermTransition noAuxD [] [siblingIn]
      ]

-- Shared helper to construct a consistent NativeScripts execution fixture
mkNsExecFixture :: Integer -> ByteString -> ByteString -> Integer -> (NativeControlSpec, ByteString, ByteString, ByteString, ByteString)
mkNsExecFixture langTag scriptBytes redLeaf initBmp =
  let scriptLen = toInteger (BS.length scriptBytes)
      (scriptComm, _, _, _) = itemCommitmentModel 6 0 scriptBytes
      purpLeaf = purposeLeafHashModel 1 0 nsScriptH ""
      srcLeaf = inlineSourceLeafHashModel 0 langTag nsScriptH scriptLen scriptComm
      execLeaf = executionLeafHashModel langTag purpLeaf srcLeaf redLeaf
      nc =
        (mkBaseNativeCtrl baseTx sortedSigners)
          { ncPurposeCount = 1
          , ncPurposePeaks = buildPeaks [purpLeaf]
          , ncSourceCount = 1
          , ncSourcePeaks = buildPeaks [srcLeaf]
          , ncExecutionCount = 1
          , ncExecutionPeaks = buildPeaks [execLeaf]
          , ncExecutionCursor = 0
          , ncLanguageBitmap = initBmp
          }
   in (nc, scriptComm, purpLeaf, srcLeaf, execLeaf)

nsNativeCases :: [Case]
nsNativeCases =
  let (preNc, scriptComm, _, _, _) = mkNsExecFixture 0 scriptNative0 "" 0
      scriptLen = toInteger (BS.length scriptNative0)
      preW = encodeNativeControlModel preNc
      cp0 = chunkProofD 6 0 scriptNative0 0
      sigPeaks = signerFrontierPeaks sortedSigners
      -- versionedScriptCbor 0 (sigPayload sigK0): "\x82\x00\x58\x20" -> payload_offset = 4
      postPaCtrl =
        (mkBasePhaseACtrl baseTx sortedSigners)
          { pnResSched = blake2b256 preW
          , pnStage = 1
          , pnScriptCnt = 1
          , pnScriptSeen = 0
          , pnContainsNonNat = 0
          , pnItemLen = scriptLen
          , pnItemComm = scriptComm
          , pnCursor = 4
          , pnContCbor = preW
          , pnPurpKind = 1
          , pnPurpIdx = 0
          }
      postW = encodePhaseANativeModel postPaCtrl
      pre = mkState baseTx phaseNativeScripts 40 preW
      post = mkState baseTx phasePhaseANativeScripts 41 postW
      tr = (pre, post, transitionD preW (stateD post))
      srcKey = cborInt 0
      auxOk = nativeExecDescAuxD 0 0 1 0 nsScriptH "" [] 0 0 srcKey scriptLen scriptComm [] "" [] (Just cp0) sigPeaks
      extraOk = [I 0, I 1, I 0, B nsScriptH, B "", List [], I 0, I 0, B srcKey, I scriptLen, B scriptComm, List [], B "", List [], cp0, peaksD sigPeaks]

      -- Rejects
      auxBadRed = nativeExecDescAuxD 0 0 1 0 nsScriptH "" [] 0 0 srcKey scriptLen scriptComm [] (h32 0xee) [] (Just cp0) sigPeaks
      extraBadRed = [I 0, I 1, I 0, B nsScriptH, B "", List [], I 0, I 0, B srcKey, I scriptLen, B scriptComm, List [], B (h32 0xee), List [], cp0, peaksD sigPeaks]
      wrongPeaks = signerFrontierPeaks [sigK0]
      auxBadPeaks = nativeExecDescAuxD 0 0 1 0 nsScriptH "" [] 0 0 srcKey scriptLen scriptComm [] "" [] (Just cp0) wrongPeaks
      extraBadPeaks = [I 0, I 1, I 0, B nsScriptH, B "", List [], I 0, I 0, B srcKey, I scriptLen, B scriptComm, List [], B "", List [], cp0, peaksD wrongPeaks]
      auxBadExecSib = nativeExecDescAuxD 0 0 1 0 nsScriptH "" [] 0 0 srcKey scriptLen scriptComm [] "" [h32 0xaa] (Just cp0) sigPeaks
      extraBadExecSib = [I 0, I 1, I 0, B nsScriptH, B "", List [], I 0, I 0, B srcKey, I scriptLen, B scriptComm, List [], B "", List [B (h32 0xaa)], cp0, peaksD sigPeaks]
      preDoneW = encodeNativeControlModel preNc {ncExecutionCursor = 1}
      preDone = mkState baseTx phaseNativeScripts 40 preDoneW
      trDone = (preDone, post, transitionD preDoneW (stateD post))
   in [ mkSem2Case "native tag-0 execution hands off to PhaseANativeScripts" Accept tr auxOk extraOk []
      , mkSem2Case "non-empty redeemer_leaf refused" Reject tr auxBadRed extraBadRed []
      , mkSem2Case "wrong signer_peaks commitment refused" Reject tr auxBadPeaks extraBadPeaks []
      , mkSem2Case "bad execution Merkle sibling refused" Reject tr auxBadExecSib extraBadExecSib []
      , mkSem2Case "execution_cursor == execution_count refused" Reject trDone auxOk extraOk []
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction tr auxOk (extraOk <> [I 99]) []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect tr auxOk extraOk [siblingIn]
      ]

nsEffectfulCases :: [Case]
nsEffectfulCases =
  let redLeaf = h32 0x61
      mkEffCase langTag scriptBytes initBmp nextBmp =
        let (preNc, scriptComm, _, _, _) = mkNsExecFixture langTag scriptBytes redLeaf initBmp
            scriptLen = toInteger (BS.length scriptBytes)
            postNc = preNc {ncExecutionCursor = 1, ncLanguageBitmap = nextBmp}
            preW = encodeNativeControlModel preNc
            postW = encodeNativeControlModel postNc
            pre = mkState baseTx phaseNativeScripts 40 preW
            post = mkState baseTx phaseNativeScripts 41 postW
            tr = (pre, post, transitionD preW (stateD post))
            srcKey = cborInt 0
            aux = nativeExecDescAuxD 0 langTag 1 0 nsScriptH "" [] 0 0 srcKey scriptLen scriptComm [] redLeaf [] Nothing []
            extra = [I 0, I langTag, I 1, I 0, B nsScriptH, B "", List [], I 0, I 0, B srcKey, I scriptLen, B scriptComm, List [], B redLeaf, List []]
         in (tr, aux, extra)
      (trV3, auxV3, extraV3) = mkEffCase 3 scriptPlutus3 0 1
      (trV3Idem, auxV3Idem, extraV3Idem) = mkEffCase 3 scriptPlutus3 3 3
      (trMid, auxMid, extraMid) = mkEffCase 128 scriptMidgard128 1 3
      -- Reject: language_tag=0, empty redeemer_leaf, wrong bitmap
      (trLang0, auxLang0, extraLang0) = mkEffCase 0 scriptNative0 0 0
      (trWrongBmp, _, _) = mkEffCase 3 scriptPlutus3 0 2
      srcKey = cborInt 0
      (_, scriptCommV3, _, _, _) = mkNsExecFixture 3 scriptPlutus3 redLeaf 0
      scriptLenV3 = toInteger (BS.length scriptPlutus3)
      auxBadSrcSib = nativeExecDescAuxD 0 3 1 0 nsScriptH "" [] 0 0 srcKey scriptLenV3 scriptCommV3 [h32 0xee] redLeaf [] Nothing []
      extraBadSrcSib = [I 0, I 3, I 1, I 0, B nsScriptH, B "", List [], I 0, I 0, B srcKey, I scriptLenV3, B scriptCommV3, List [B (h32 0xee)], B redLeaf, List []]
   in [ mkSem2Case "PlutusV3 (tag 3) sets bit 0 in language_bitmap" Accept trV3 auxV3 extraV3 []
      , mkSem2Case "PlutusV3 idempotent when bit 0 already set" Accept trV3Idem auxV3Idem extraV3Idem []
      , mkSem2Case "MidgardV1 (tag 128) sets bit 1 in language_bitmap" Accept trMid auxMid extraMid []
      , mkSem2Case "language_tag=0 refused on effectful resolver" Reject trLang0 auxLang0 extraLang0 []
      , mkSem2Case "wrong next language_bitmap refused" Reject trWrongBmp auxV3 extraV3 []
      , mkSem2Case "bad source Merkle sibling refused" Reject trV3 auxBadSrcSib extraBadSrcSib []
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trV3 auxV3 (extraV3 <> [I 99]) []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trV3 auxV3 extraV3 [siblingIn]
      ]

-- =============================================================================
-- P105 + P106: PhaseANativeScripts (17 validators / 34 handlers)
-- =============================================================================

mkPaTrans :: NtTx -> Integer -> PhaseANativeSpec -> PhaseANativeSpec -> (StateSpec, StateSpec, Data)
mkPaTrans tx pc preC postC =
  let preW = encodePhaseANativeModel preC
      postW = encodePhaseANativeModel postC
      pre = mkState tx phasePhaseANativeScripts pc preW
      post = mkState tx phasePhaseANativeScripts (pc + 1) postW
   in (pre, post, transitionD preW (stateD post))

mkPaReject :: NtTx -> Integer -> PhaseANativeSpec -> Data -> (StateSpec, StateSpec, Data)
mkPaReject tx pc preC reason =
  let preW = encodePhaseANativeModel preC
      pre = mkState tx phasePhaseANativeScripts pc preW
      post = mkRejectPost pre reason
   in (pre, post, transitionD preW (stateD post))

mkPrecondPost :: NtTx -> Integer -> PhaseANativeSpec -> Integer -> (StateSpec, StateSpec, Data)
mkPrecondPost tx pc preC containsNonNat =
  let preW = encodePhaseANativeModel preC
      pre = mkState tx phasePhaseANativeScripts pc preW
      pcSpec =
        PreconditionsSpec
          { prCompact = tx.ntCompact
          , prWs = tx.ntWs
          , prLengths = tx.ntLengths
          , prCtx = defaultCtxCbor
          , prResSched = preC.pnResSched
          , prSignerCnt = preC.pnSignerCnt
          , prSignerComm = signerFrontierCommitment sortedSigners
          , prContainsNonNat = containsNonNat
          , prObsCnt = 0
          , prObsSeen = 0
          , prPrevObs = ""
          }
      postW = encodePreconditionsModel pcSpec
      post = mkState tx phasePhaseAScriptPreconditions (pc + 1) postW
   in (pre, post, transitionD preW (stateD post))

-- 5. phase_a_native_scripts_advance_semantic_v1 -------------------------------

paAdvanceCases :: [Case]
paAdvanceCases =
  let -- Stage 0 with empty script_count == 0 -> PhaseAScriptPreconditions
      preS0Empty = (mkBasePhaseACtrl emptyScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 0}
      trS0Empty = mkPrecondPost emptyScriptsTx 20 preS0Empty 0

      -- Stage 2 witness-mode (script 0 of 2, valid) -> resets to stage 0, scriptSeen=1
      (comm0, _, _, _) = itemCommitmentModel 6 0 scriptNative0
      len0 = toInteger (BS.length scriptNative0)
      preS2Mid =
        (mkBasePhaseACtrl baseTx sortedSigners)
          { pnStage = 2
          , pnScriptCnt = 2
          , pnScriptSeen = 0
          , pnItemLen = len0
          , pnItemComm = comm0
          , pnCursor = len0
          , pnNodeCnt = 1
          , pnResult = 1
          }
      postS2Mid = (mkBasePhaseACtrl baseTx sortedSigners) {pnStage = 0, pnScriptCnt = 2, pnScriptSeen = 1}
      trS2Mid = mkPaTrans baseTx 21 preS2Mid postS2Mid

      -- Stage 2 witness-mode last script (script 1 of 2, valid) -> PhaseAScriptPreconditions
      preS2Last = preS2Mid {pnScriptSeen = 1, pnContainsNonNat = 1}
      trS2Last = mkPrecondPost baseTx 22 preS2Last 1

      -- Stage 2 execution-mode (continuation_cbor /= "", valid) -> NativeScripts with execution_cursor+1
      (preNc, _, _, _, _) = mkNsExecFixture 0 scriptNative0 "" 0
      contCbor = encodeNativeControlModel preNc
      preS2Exec =
        (mkBasePhaseACtrl baseTx sortedSigners)
          { pnResSched = blake2b256 contCbor
          , pnStage = 2
          , pnScriptCnt = 1
          , pnScriptSeen = 0
          , pnItemLen = len0
          , pnItemComm = comm0
          , pnCursor = len0
          , pnNodeCnt = 1
          , pnResult = 1
          , pnContCbor = contCbor
          , pnPurpKind = 1
          , pnPurpIdx = 0
          }
      -- The full model encoder must agree even when the cursor grows in width.
      execTransition nc nextCursor =
        let raw = encodeNativeControlModel nc
            preW = encodePhaseANativeModel preS2Exec {pnResSched = blake2b256 raw, pnContCbor = raw}
            postW = encodeNativeControlModel nc {ncExecutionCursor = nextCursor}
            pre = mkState baseTx phasePhaseANativeScripts 42 preW
            post = mkState baseTx phaseNativeScripts 43 postW
         in (pre, post, transitionD preW (stateD post))
      trS2Exec = execTransition preNc 1
      -- A power-of-two count needs just one peak, even for a large cursor.
      boundaryCase cursor height =
        let nc =
              preNc
                { ncExecutionCursor = cursor
                , ncExecutionCount = 2 ^ height
                , ncExecutionPeaks = [(height, h32 0x71)]
                , ncPurposeCount = 2 ^ height
                , ncPurposePeaks = [(height, h32 0x41)]
                , ncLanguageBitmap = 3
                }
         in mkSem2Case ("execution cursor " <> show cursor <> " -> " <> show (cursor + 1)) Accept (execTransition nc (cursor + 1)) noAuxD [] []

      -- Stage 2 rejections: trailing bytes (witness & exec), false verdict (witness & exec)
      trWitMalformed = mkPaReject baseTx 21 preS2Mid {pnCursor = len0 - 1} (Constr reasonWitnessNativeScriptMalformed [I 0])
      trExecMalformed = mkPaReject baseTx 42 preS2Exec {pnCursor = len0 - 1} (Constr reasonExecutionNativeScriptMalformed [I 1, I 0])
      trWitFalse = mkPaReject baseTx 21 preS2Mid {pnResult = 0} (Constr reasonWitnessNativeScriptFalse [I 0])
      trExecFalse = mkPaReject baseTx 42 preS2Exec {pnResult = 0} (Constr reasonExecutionNativeScriptFalse [I 1, I 0])

      -- Rejects: wrong stage (1), non-empty stack_root
      trWrongStage = mkPaTrans baseTx 21 preS2Mid {pnStage = 1, pnResult = -1} postS2Mid
      trNonEmptyStack = mkPaTrans baseTx 21 preS2Mid {pnStackRoot = h32 0xaa, pnStackDepth = 1} postS2Mid
   in [ mkSem2Case "stage 0 empty script witnesses -> PhaseAScriptPreconditions" Accept trS0Empty noAuxD [] []
      , mkSem2Case "stage 2 witness-mode mid script -> resets to stage 0" Accept trS2Mid noAuxD [] []
      , mkSem2Case "stage 2 witness-mode last script -> PhaseAScriptPreconditions" Accept trS2Last noAuxD [] []
      , mkSem2Case "stage 2 execution-mode valid -> NativeScripts cursor+1" Accept trS2Exec noAuxD [] []
      , boundaryCase 23 5
      , boundaryCase 255 8
      , boundaryCase 65_535 16
      , mkSem2Case "unchanged execution cursor refused" Reject (execTransition preNc 0) noAuxD [] []
      , mkSem2Case "stage 2 witness-mode trailing bytes -> WitnessNativeScriptMalformed" Accept trWitMalformed noAuxD [] []
      , mkSem2Case "stage 2 execution-mode trailing bytes -> ExecutionNativeScriptMalformed" Accept trExecMalformed noAuxD [] []
      , mkSem2Case "stage 2 witness-mode false -> WitnessNativeScriptFalse" Accept trWitFalse noAuxD [] []
      , mkSem2Case "stage 2 execution-mode false -> ExecutionNativeScriptFalse" Accept trExecFalse noAuxD [] []
      , mkSem2Case "stage 1 refused" Reject trWrongStage noAuxD [] []
      , mkSem2Case "non-empty stack_root refused" Reject trNonEmptyStack noAuxD [] []
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trS0Empty noAuxD [I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trS0Empty noAuxD [] [siblingIn]
      ]

-- 6. phase_a_native_scripts_frame_semantic_v1 ---------------------------------

paFrameCases :: [Case]
paFrameCases =
  let (comm0, _, _, _) = itemCommitmentModel 6 0 scriptNative0
      len0 = toInteger (BS.length scriptNative0)
      baseS2 root depth res =
        (mkBasePhaseACtrl baseTx sortedSigners)
          { pnStage = 2
          , pnScriptCnt = 2
          , pnScriptSeen = 0
          , pnItemLen = len0
          , pnItemComm = comm0
          , pnCursor = 4
          , pnStackRoot = root
          , pnStackDepth = depth
          , pnNodeCnt = 2
          , pnResult = res
          }
      -- Pending frame: All(count=2, remaining=2, valid=0, required=0) with child_valid=True -> remaining=1, valid=1
      fPending = frameD "" 1 2 2 0 0
      rootPending = hashFrameModel "" 1 2 2 0 0
      rootNext = hashFrameModel "" 1 2 1 1 0
      prePend = baseS2 rootPending 1 1
      postPend = prePend {pnStage = 1, pnStackRoot = rootNext, pnResult = -1}
      trPend = mkPaTrans baseTx 25 prePend postPend

      -- Complete frame: All(count=2, remaining=1, valid=1, required=0) with child_valid=True -> valid=2 == count -> True
      fCompAll = frameD "" 1 2 1 1 0
      preCompAll = baseS2 rootNext 1 1
      postCompAll = preCompAll {pnStackRoot = "", pnStackDepth = 0, pnResult = 1}
      trCompAll = mkPaTrans baseTx 26 preCompAll postCompAll

      -- Complete frame: Any(count=1, remaining=1, valid=0, required=0) with child_valid=False -> False
      fCompAny = frameD "" 2 1 1 0 0
      rootAny = hashFrameModel "" 2 1 1 0 0
      preCompAny = baseS2 rootAny 1 0
      postCompAny = preCompAny {pnStackRoot = "", pnStackDepth = 0, pnResult = 0}
      trCompAny = mkPaTrans baseTx 26 preCompAny postCompAny

      -- Rejects: wrong frame hash, depth 0
      badFrame = frameD "" 1 2 2 0 0
      preWrongRoot = baseS2 (h32 0xee) 1 1
      trWrongRoot = mkPaTrans baseTx 25 preWrongRoot postPend
      preDepth0 = baseS2 "" 0 1
      trDepth0 = mkPaTrans baseTx 25 preDepth0 postCompAll
      -- D1 ShapeOnly: extra trailing field on NativeScriptFrameV1 (NativeScript.Scan note!)
      fPadded = Constr 0 [B "", I 1, I 2, I 2, I 0, I 0, I 999]
   in [ mkSem2Case "pending frame folds child and returns to stage 1" Accept trPend (frameAuxD fPending) [fPending] []
      , mkSem2Case "completing All frame pops stack with valid=1" Accept trCompAll (frameAuxD fCompAll) [fCompAll] []
      , mkSem2Case "completing Any frame pops stack with valid=0" Accept trCompAny (frameAuxD fCompAny) [fCompAny] []
      , mkSem2Case "mismatched frame hash refused" Reject trWrongRoot (frameAuxD badFrame) [badFrame] []
      , mkSem2Case "stack_depth=0 refused" Reject trDepth0 (frameAuxD fCompAll) [fCompAll] []
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trPend (frameAuxD fPending) [fPending, I 99] []
      , mkSem2Case "D1: trailing field on NativeScriptFrameV1" shapeOnlyFrame trPend (frameAuxD fPadded) [fPadded] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trPend (frameAuxD fPending) [fPending] [siblingIn]
      ]

-- 7. phase_a_native_scripts_item_semantic_v1 (3 params, yield dispatcher) -----

paItemDispatchCases :: [Case]
paItemDispatchCases =
  let preCtrl = (mkBasePhaseACtrl baseTx sortedSigners) {pnStage = 0, pnScriptCnt = -1, pnScriptSeen = 0}
      postCtrl = preCtrl {pnStage = 1, pnScriptCnt = 2, pnItemLen = 10, pnItemComm = h32 0x44, pnCursor = 4}
      tr = mkPaTrans baseTx 20 preCtrl postCtrl
      carriage = inlineCarriageD (baseTx.ntFields !! 6)
      aux = fieldChunkAuxD 6 0 carriage
      mkDispCase label expect fi ii yk refs wdrls extraReds extraIns extraTrail =
        let (pre, post, trans) = tr
            res = resolutionStateD (stateD pre) opHighOther (hashState post)
            prep = preparedStateD res (hashOneStepEvidence trans aux)
            red = Constr 1 [Constr 0 ([I 0, I 0, trans, I fi, I ii, carriage, I 0, I yk] <> extraTrail)]
            inLov = 2_000_000
            outLov = if null extraIns then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
            tx = mkItemSpendTx (Just (stepDatumD proverVkh (Just prep))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace extraIns refs wdrls extraReds
         in spendCase sem3Params label expect tx
      natRef = mkYieldRefIn authPolicy phaseANativeRole (Just yieldH)
      forRef = mkYieldRefIn authPolicy phaseAForeignRole (Just yieldH)
      wdrlOk = [(yieldCred, 0)]
      redOk = [(Rewarding yieldCred, I 0)]
   in [ mkDispCase "yield_kind=0 (native yield) accepted" Accept 6 0 0 [natRef] wdrlOk redOk [] []
      , mkDispCase "yield_kind=1 (foreign yield) accepted" Accept 6 0 1 [forRef] wdrlOk redOk [] []
      , mkDispCase "yield_kind=2 refused" Reject 6 0 2 [natRef] wdrlOk redOk [] []
      , mkDispCase "wrong field_index=5 refused" Reject 5 0 0 [natRef] wdrlOk redOk [] []
      , mkDispCase "wrong item_index=1 refused" Reject 6 1 0 [natRef] wdrlOk redOk [] []
      , mkDispCase "missing yield withdrawal refused" Reject 6 0 0 [natRef] [] [] [] []
      , mkDispCase "wrong yield role NFT refused" Reject 6 0 0 [forRef] wdrlOk redOk [] []
      , mkDispCase "L17: zero withdrawal without explicit withdraw redeemer" l17Redundant 6 0 0 [natRef] wdrlOk [] [] []
      , mkDispCase "D1: trailing field on action" shapeOnlyAction 6 0 0 [natRef] wdrlOk redOk [] [I 99]
      , mkDispCase "D2: sibling same-name thread spent alongside" d2Defect 6 0 0 [natRef] wdrlOk redOk [siblingIn] []
      ]

-- Helper for token-head and payload stages (stages 1, 3..8) -------------------

mkScriptStageCtrl :: NtTx -> [ByteString] -> ByteString -> Integer -> Integer -> PhaseANativeSpec
mkScriptStageCtrl tx signers scriptBytes stage cursor =
  let (comm, _, _, _) = itemCommitmentModel 6 0 scriptBytes
      len = toInteger (BS.length scriptBytes)
   in (mkBasePhaseACtrl tx signers)
        { pnStage = stage
        , pnScriptCnt = 2
        , pnScriptSeen = 0
        , pnItemLen = len
        , pnItemComm = comm
        , pnCursor = cursor
        , pnNodeCnt = 1
        }

-- 8. phase_a_native_scripts_token_head_semantic_v1 ----------------------------

paTokenHeadCases :: [Case]
paTokenHeadCases =
  let -- Sig script: "\x82\x00\x58\x20" <> "\x82\x00\x58\x1c" <> sigK0 (payload starts at offset 4)
      sigS = scriptNative0
      cpSig = chunkProofD 6 0 sigS 0
      preSig = (mkScriptStageCtrl baseTx sortedSigners sigS 1 4) {pnNodeCnt = 0}
      postSig = preSig {pnStage = 3, pnCursor = 6, pnNodeCnt = 1}
      trSig = mkPaTrans baseTx 30 preSig postSig

      -- AtLeast head: "\x83\x03\x01\x80" (payload_offset = 3 -> "\x82\x00\x44" is 3 bytes)
      atLeastS = versionedScriptCbor 0 "\x83\x03\x01\x80"
      cpAL = chunkProofD 6 0 atLeastS 0
      preAL = (mkScriptStageCtrl baseTx sortedSigners atLeastS 1 3) {pnNodeCnt = 0}
      postAL = preAL {pnStage = 6, pnCursor = 5, pnNodeCnt = 1}
      trAL = mkPaTrans baseTx 30 preAL postAL

      -- Malformed head (arity 3 with tag 0) -> WitnessNativeScriptMalformed
      badHeadS = versionedScriptCbor 0 "\x83\x00\x00"
      cpBad = chunkProofD 6 0 badHeadS 0
      preBad = (mkScriptStageCtrl baseTx sortedSigners badHeadS 1 3) {pnNodeCnt = 0}
      trBad = mkPaReject baseTx 30 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])

      -- End-of-item (cursor == item_length) -> empty window -> WitnessNativeScriptMalformed
      preEoi = preSig {pnCursor = toInteger (BS.length sigS)}
      trEoi = mkPaReject baseTx 30 preEoi (Constr reasonWitnessNativeScriptMalformed [I 0])

      -- Node limit (node_count == 16384) -> WitnessNativeScriptNodeLimit & ExecutionNativeScriptNodeLimit
      preNodeLim = preSig {pnNodeCnt = maxNativeScriptNodes}
      trNodeLim = mkPaReject baseTx 30 preNodeLim (Constr reasonWitnessNativeScriptNodeLimit [I 0])
      (preNc, _, _, _, _) = mkNsExecFixture 0 sigS "" 0
      contCbor = encodeNativeControlModel preNc
      preExecNodeLim =
        preSig
          { pnResSched = blake2b256 contCbor
          , pnScriptCnt = 1
          , pnNodeCnt = maxNativeScriptNodes
          , pnContCbor = contCbor
          , pnPurpKind = 2
          , pnPurpIdx = 3
          }
      trExecNodeLim = mkPaReject baseTx 30 preExecNodeLim (Constr reasonExecutionNativeScriptNodeLimit [I 2, I 3])

      -- Rejects: wrong stage (3), wrong chunk proof
      trWrongStage = mkPaTrans baseTx 30 preSig {pnStage = 3} postSig
      badCp = chunkProofD 6 0 atLeastS 0
      mkTokCase label expect tr cp =
        mkSem2Case label expect tr (tokenAuxD cp Nothing noSignerProofD) [cp, optionD Nothing] []
   in [ mkTokCase "signature head (82 00) -> stage 3, node_count+1" Accept trSig cpSig
      , mkTokCase "atLeast head (83 03) -> stage 6, node_count+1" Accept trAL cpAL
      , mkTokCase "malformed head (83 00) -> WitnessNativeScriptMalformed" Accept trBad cpBad
      , mkTokCase "end-of-item (cursor == len) -> WitnessNativeScriptMalformed" Accept trEoi cpSig
      , mkTokCase "node limit (16384) witness-mode -> WitnessNativeScriptNodeLimit" Accept trNodeLim cpSig
      , mkTokCase "node limit (16384) execution-mode -> ExecutionNativeScriptNodeLimit" Accept trExecNodeLim cpSig
      , mkTokCase "wrong stage (3) refused" Reject trWrongStage cpSig
      , mkTokCase "mismatched chunk proof commitment refused" Reject trSig badCp
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trSig (tokenAuxD cpSig Nothing noSignerProofD) [cpSig, optionD Nothing, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trSig (tokenAuxD cpSig Nothing noSignerProofD) [cpSig, optionD Nothing] [siblingIn]
      ]

-- 9 & 10. All / Any container frame & empty container -------------------------

paAllOrAnyFrameCases :: [Case]
paAllOrAnyFrameCases =
  let -- All with 2 children: payload "\x82\x01\x82..." -> header 3B + head 2B = offset 5 -> "\x82" (array of 2)
      allS = versionedScriptCbor 0 "\x82\x01\x82\x82\x01\x80\x82\x02\x80"
      cpAll = chunkProofD 6 0 allS 0
      preAll = mkScriptStageCtrl baseTx sortedSigners allS 4 5
      postAll = preAll {pnStage = 1, pnCursor = 6, pnStackRoot = hashFrameModel "" 1 2 2 0 0, pnStackDepth = 1}
      trAll = mkPaTrans baseTx 31 preAll postAll

      -- Any with 1 child: "\x82\x02\x81\x82\x01\x80" -> offset 5 -> "\x81"
      anyS = versionedScriptCbor 0 "\x82\x02\x81\x82\x01\x80"
      cpAny = chunkProofD 6 0 anyS 0
      preAny = mkScriptStageCtrl baseTx sortedSigners anyS 5 5
      postAny = preAny {pnStage = 1, pnCursor = 6, pnStackRoot = hashFrameModel "" 2 1 1 0 0, pnStackDepth = 1}
      trAny = mkPaTrans baseTx 31 preAny postAny

      -- Depth limit -> WitnessNativeScriptDepthLimit
      preDepthLim = preAll {pnStackRoot = h32 0xaa, pnStackDepth = maxNativeScriptDepth}
      trDepthLim = mkPaReject baseTx 31 preDepthLim (Constr reasonWitnessNativeScriptDepthLimit [I 0])

      -- Malformed payload -> WitnessNativeScriptMalformed
      badS = versionedScriptCbor 0 "\x82\x01\x00"
      cpBad = chunkProofD 6 0 badS 0
      preBad = mkScriptStageCtrl baseTx sortedSigners badS 4 5
      trBad = mkPaReject baseTx 31 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])

      -- Rejects: empty container ("\x80") refused by frame resolver, wrong stage (6)
      emptyS = versionedScriptCbor 0 "\x82\x01\x80"
      cpEmpty = chunkProofD 6 0 emptyS 0
      preEmpty = mkScriptStageCtrl baseTx sortedSigners emptyS 4 5
      trEmpty = mkPaTrans baseTx 31 preEmpty preEmpty {pnStage = 2, pnCursor = 6, pnResult = 1}
      trWrongSt = mkPaTrans baseTx 31 preAll {pnStage = 6} postAll
      mkC label expect tr cp = mkSem2Case label expect tr (tokenAuxD cp Nothing noSignerProofD) [cp, optionD Nothing] []
   in [ mkC "All (stage 4, 2 children) pushes frame" Accept trAll cpAll
      , mkC "Any (stage 5, 1 child) pushes frame" Accept trAny cpAny
      , mkC "depth limit (16384) -> WitnessNativeScriptDepthLimit" Accept trDepthLim cpAll
      , mkC "malformed container payload -> WitnessNativeScriptMalformed" Accept trBad cpBad
      , mkC "empty container (0 children) refused by frame resolver" Reject trEmpty cpEmpty
      , mkC "wrong stage (6) refused" Reject trWrongSt cpAll
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trAll (tokenAuxD cpAll Nothing noSignerProofD) [cpAll, optionD Nothing, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trAll (tokenAuxD cpAll Nothing noSignerProofD) [cpAll, optionD Nothing] [siblingIn]
      ]

paAllOrAnyEmptyCases :: [Case]
paAllOrAnyEmptyCases =
  let allEmptyS = versionedScriptCbor 0 "\x82\x01\x80"
      cpAllE = chunkProofD 6 0 allEmptyS 0
      preAllE = mkScriptStageCtrl baseTx sortedSigners allEmptyS 4 5
      postAllE = preAllE {pnStage = 2, pnCursor = 6, pnResult = 1}
      trAllE = mkPaTrans baseTx 31 preAllE postAllE

      anyEmptyS = versionedScriptCbor 0 "\x82\x02\x80"
      cpAnyE = chunkProofD 6 0 anyEmptyS 0
      preAnyE = mkScriptStageCtrl baseTx sortedSigners anyEmptyS 5 5
      postAnyE = preAnyE {pnStage = 2, pnCursor = 6, pnResult = 0}
      trAnyE = mkPaTrans baseTx 31 preAnyE postAnyE

      badS = versionedScriptCbor 0 "\x82\x01\x00"
      cpBad = chunkProofD 6 0 badS 0
      preBad = mkScriptStageCtrl baseTx sortedSigners badS 4 5
      trBad = mkPaReject baseTx 31 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])

      nonEmptyS = versionedScriptCbor 0 "\x82\x01\x81\x82\x01\x80"
      cpNonE = chunkProofD 6 0 nonEmptyS 0
      preNonE = mkScriptStageCtrl baseTx sortedSigners nonEmptyS 4 5
      trNonE = mkPaTrans baseTx 31 preNonE preNonE {pnStage = 2, pnCursor = 6, pnResult = 1}
      trWrongSt = mkPaTrans baseTx 31 preAllE {pnStage = 6} postAllE
      mkC label expect tr cp = mkSem2Case label expect tr (tokenAuxD cp Nothing noSignerProofD) [cp, optionD Nothing] []
   in [ mkC "All [] (stage 4) -> stage 2 result=1" Accept trAllE cpAllE
      , mkC "Any [] (stage 5) -> stage 2 result=0" Accept trAnyE cpAnyE
      , mkC "malformed payload -> WitnessNativeScriptMalformed" Accept trBad cpBad
      , mkC "non-empty container refused by empty resolver" Reject trNonE cpNonE
      , mkC "wrong stage (6) refused" Reject trWrongSt cpAllE
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trAllE (tokenAuxD cpAllE Nothing noSignerProofD) [cpAllE, optionD Nothing, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trAllE (tokenAuxD cpAllE Nothing noSignerProofD) [cpAllE, optionD Nothing] [siblingIn]
      ]

-- 11 & 12. AtLeast container frame & empty container --------------------------

paAtLeastFrameCases :: [Case]
paAtLeastFrameCases =
  let alS = versionedScriptCbor 0 "\x83\x03\x02\x82\x82\x01\x80\x82\x02\x80"
      cpAl = chunkProofD 6 0 alS 0
      preAl = mkScriptStageCtrl baseTx sortedSigners alS 6 5
      postAl = preAl {pnStage = 1, pnCursor = 7, pnStackRoot = hashFrameModel "" 3 2 2 0 2, pnStackDepth = 1}
      trAl = mkPaTrans baseTx 32 preAl postAl

      preDepthLim = preAl {pnStackRoot = h32 0xaa, pnStackDepth = maxNativeScriptDepth}
      trDepthLim = mkPaReject baseTx 32 preDepthLim (Constr reasonWitnessNativeScriptDepthLimit [I 0])

      badS = versionedScriptCbor 0 "\x83\x03\x40\x80"
      cpBad = chunkProofD 6 0 badS 0
      preBad = mkScriptStageCtrl baseTx sortedSigners badS 6 5
      trBad = mkPaReject baseTx 32 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])

      emptyS = versionedScriptCbor 0 "\x83\x03\x00\x80"
      cpEmpty = chunkProofD 6 0 emptyS 0
      preEmpty = mkScriptStageCtrl baseTx sortedSigners emptyS 6 5
      trEmpty = mkPaTrans baseTx 32 preEmpty preEmpty {pnStage = 2, pnCursor = 7, pnResult = 1}
      trWrongSt = mkPaTrans baseTx 32 preAl {pnStage = 4} postAl
      mkC label expect tr cp = mkSem2Case label expect tr (tokenAuxD cp Nothing noSignerProofD) [cp, optionD Nothing] []
   in [ mkC "AtLeast 2 [2 children] (stage 6) pushes frame" Accept trAl cpAl
      , mkC "depth limit (16384) -> WitnessNativeScriptDepthLimit" Accept trDepthLim cpAl
      , mkC "malformed AtLeast payload -> WitnessNativeScriptMalformed" Accept trBad cpBad
      , mkC "empty AtLeast container refused by frame resolver" Reject trEmpty cpEmpty
      , mkC "wrong stage (4) refused" Reject trWrongSt cpAl
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trAl (tokenAuxD cpAl Nothing noSignerProofD) [cpAl, optionD Nothing, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trAl (tokenAuxD cpAl Nothing noSignerProofD) [cpAl, optionD Nothing] [siblingIn]
      ]

paAtLeastEmptyCases :: [Case]
paAtLeastEmptyCases =
  let al0S = versionedScriptCbor 0 "\x83\x03\x00\x80"
      cp0 = chunkProofD 6 0 al0S 0
      pre0 = mkScriptStageCtrl baseTx sortedSigners al0S 6 5
      post0 = pre0 {pnStage = 2, pnCursor = 7, pnResult = 1}
      tr0 = mkPaTrans baseTx 32 pre0 post0

      al1S = versionedScriptCbor 0 "\x83\x03\x01\x80"
      cp1 = chunkProofD 6 0 al1S 0
      pre1 = mkScriptStageCtrl baseTx sortedSigners al1S 6 5
      post1 = pre1 {pnStage = 2, pnCursor = 7, pnResult = 0}
      tr1 = mkPaTrans baseTx 32 pre1 post1

      badS = versionedScriptCbor 0 "\x83\x03\x40\x80"
      cpBad = chunkProofD 6 0 badS 0
      preBad = mkScriptStageCtrl baseTx sortedSigners badS 6 5
      trBad = mkPaReject baseTx 32 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])

      nonEmptyS = versionedScriptCbor 0 "\x83\x03\x01\x81\x82\x01\x80"
      cpNonE = chunkProofD 6 0 nonEmptyS 0
      preNonE = mkScriptStageCtrl baseTx sortedSigners nonEmptyS 6 5
      trNonE = mkPaTrans baseTx 32 preNonE preNonE {pnStage = 2, pnCursor = 7, pnResult = 0}
      trWrongSt = mkPaTrans baseTx 32 pre0 {pnStage = 4} post0
      mkC label expect tr cp = mkSem2Case label expect tr (tokenAuxD cp Nothing noSignerProofD) [cp, optionD Nothing] []
   in [ mkC "AtLeast 0 [] -> stage 2 result=1" Accept tr0 cp0
      , mkC "AtLeast 1 [] -> stage 2 result=0" Accept tr1 cp1
      , mkC "malformed AtLeast payload -> WitnessNativeScriptMalformed" Accept trBad cpBad
      , mkC "non-empty AtLeast refused by empty resolver" Reject trNonE cpNonE
      , mkC "wrong stage (4) refused" Reject trWrongSt cp0
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction tr0 (tokenAuxD cp0 Nothing noSignerProofD) [cp0, optionD Nothing, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect tr0 (tokenAuxD cp0 Nothing noSignerProofD) [cp0, optionD Nothing] [siblingIn]
      ]

-- 13. Timelock payload (stages 7 & 8) -----------------------------------------

paTimelockCases :: [Case]
paTimelockCases =
  let -- baseTx has bStart = 100, bEnd = 200
      after100S = versionedScriptCbor 0 ("\x82\x04" <> cborInt 100) -- "\x82\x00\x44\x82\x04\x18\x64" (offset 5 -> "\x18\x64", len 7)
      cpA100 = chunkProofD 6 0 after100S 0
      preA100 = mkScriptStageCtrl baseTx sortedSigners after100S 7 5
      trA100Ok = mkPaTrans baseTx 33 preA100 preA100 {pnStage = 2, pnCursor = 7, pnResult = 1}

      after101S = versionedScriptCbor 0 ("\x82\x04" <> cborInt 101)
      cpA101 = chunkProofD 6 0 after101S 0
      preA101 = mkScriptStageCtrl baseTx sortedSigners after101S 7 5
      trA101Fail = mkPaTrans baseTx 33 preA101 preA101 {pnStage = 2, pnCursor = 7, pnResult = 0}

      preANoStart = mkScriptStageCtrl timelockNoBoundsTx sortedSigners after100S 7 5
      trANoStart = mkPaTrans timelockNoBoundsTx 33 preANoStart preANoStart {pnStage = 2, pnCursor = 7, pnResult = 0}

      before200S = versionedScriptCbor 0 ("\x82\x05" <> cborInt 200)
      cpB200 = chunkProofD 6 0 before200S 0
      preB200 = mkScriptStageCtrl baseTx sortedSigners before200S 8 5
      trB200Ok = mkPaTrans baseTx 33 preB200 preB200 {pnStage = 2, pnCursor = 7, pnResult = 1}

      before199S = versionedScriptCbor 0 ("\x82\x05" <> cborInt 199)
      cpB199 = chunkProofD 6 0 before199S 0
      preB199 = mkScriptStageCtrl baseTx sortedSigners before199S 8 5
      trB199Fail = mkPaTrans baseTx 33 preB199 preB199 {pnStage = 2, pnCursor = 7, pnResult = 0}

      preBNoEnd = mkScriptStageCtrl timelockNoBoundsTx sortedSigners before200S 8 5
      trBNoEnd = mkPaTrans timelockNoBoundsTx 33 preBNoEnd preBNoEnd {pnStage = 2, pnCursor = 7, pnResult = 0}

      badS = versionedScriptCbor 0 "\x82\x04\x40"
      cpBad = chunkProofD 6 0 badS 0
      preBad = mkScriptStageCtrl baseTx sortedSigners badS 7 5
      trBad = mkPaReject baseTx 33 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])

      trWrongSt = mkPaTrans baseTx 33 preA100 {pnStage = 3} preA100 {pnStage = 2, pnCursor = 7, pnResult = 1}
      mkC label expect tr cp = mkSem2Case label expect tr (tokenAuxD cp Nothing noSignerProofD) [cp, optionD Nothing] []
   in [ mkC "After 100 with bStart=100 -> result=1" Accept trA100Ok cpA100
      , mkC "After 101 with bStart=100 -> result=0" Accept trA101Fail cpA101
      , mkC "After 100 with bStart=-1 (absent) -> result=0" Accept trANoStart cpA100
      , mkC "Before 200 with bEnd=200 -> result=1" Accept trB200Ok cpB200
      , mkC "Before 199 with bEnd=200 -> result=0" Accept trB199Fail cpB199
      , mkC "Before 200 with bEnd=-1 (absent) -> result=0" Accept trBNoEnd cpB200
      , mkC "malformed timelock payload -> WitnessNativeScriptMalformed" Accept trBad cpBad
      , mkC "wrong stage (3) refused" Reject trWrongSt cpA100
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trA100Ok (tokenAuxD cpA100 Nothing noSignerProofD) [cpA100, optionD Nothing, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trA100Ok (tokenAuxD cpA100 Nothing noSignerProofD) [cpA100, optionD Nothing] [siblingIn]
      ]

-- 14..18. All 5 signature payload resolvers (stage 3) -------------------------

sigBadPayloadS :: ByteString
sigBadPayloadS = versionedScriptCbor 0 "\x82\x00\x42\x01\x02"

cpSigBad :: Data
cpSigBad = chunkProofD 6 0 sigBadPayloadS 0

mkSigCase :: String -> Expect -> (StateSpec, StateSpec, Data) -> Data -> Data -> Case
mkSigCase label expect tr cp sigPrf =
  mkSem2Case label expect tr (tokenAuxD cp Nothing sigPrf) [cp, optionD Nothing, sigPrf] []

paSigEmptyCases :: [Case]
paSigEmptyCases =
  let s = nativeScriptSig sigK0
      cp = chunkProofD 6 0 s 0
      preE = mkScriptStageCtrl baseTx [] s 3 6
      postE = preE {pnStage = 2, pnCursor = toInteger (BS.length s), pnResult = 0}
      trE = mkPaTrans baseTx 34 preE postE
      preBad = mkScriptStageCtrl baseTx [] sigBadPayloadS 3 5
      trBad = mkPaReject baseTx 34 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])
      preNonEmpty = mkScriptStageCtrl baseTx sortedSigners s 3 6
      trNonEmpty = mkPaTrans baseTx 34 preNonEmpty preNonEmpty {pnStage = 2, pnCursor = toInteger (BS.length s), pnResult = 0}
   in [ mkSigCase "empty signer set -> stage 2 result=0" Accept trE cp emptySignerProofD
      , mkSigCase "malformed signature payload -> WitnessNativeScriptMalformed" Accept trBad cpSigBad emptySignerProofD
      , mkSigCase "non-empty signer set refused" Reject trNonEmpty cp emptySignerProofD
      , mkSigCase "wrong SignerSetProofV1 tag refused" Reject trE cp noSignerProofD
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trE (tokenAuxD cp Nothing emptySignerProofD) [cp, optionD Nothing, emptySignerProofD, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trE (tokenAuxD cp Nothing emptySignerProofD) [cp, optionD Nothing, emptySignerProofD] [siblingIn]
      ]

paSigBelowFirstCases :: [Case]
paSigBelowFirstCases =
  let sLow = nativeScriptSig sigKLow
      cpLow = chunkProofD 6 0 sLow 0
      preLow = mkScriptStageCtrl baseTx sortedSigners sLow 3 6
      trLow = mkPaTrans baseTx 34 preLow preLow {pnStage = 2, pnCursor = toInteger (BS.length sLow), pnResult = 0}
      prfOk = belowFirstProofD sortedSigners
      preBad = mkScriptStageCtrl baseTx sortedSigners sigBadPayloadS 3 5
      trBad = mkPaReject baseTx 34 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])
      -- Reject: key == sigK0 (not strictly below first), bad sibling
      sEq = nativeScriptSig sigK0
      cpEq = chunkProofD 6 0 sEq 0
      preEq = mkScriptStageCtrl baseTx sortedSigners sEq 3 6
      trEq = mkPaTrans baseTx 34 preEq preEq {pnStage = 2, pnCursor = toInteger (BS.length sEq), pnResult = 0}
      prfBadSib = Constr 3 [peaksD (signerFrontierPeaks sortedSigners), B sigK0, List [B (h32 0xee)]]
   in [ mkSigCase "keyHash < first signer -> stage 2 result=0" Accept trLow cpLow prfOk
      , mkSigCase "malformed signature payload -> WitnessNativeScriptMalformed" Accept trBad cpSigBad prfOk
      , mkSigCase "keyHash == first signer refused" Reject trEq cpEq prfOk
      , mkSigCase "bad Merkle sibling refused" Reject trLow cpLow prfBadSib
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trLow (tokenAuxD cpLow Nothing prfOk) [cpLow, optionD Nothing, prfOk, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trLow (tokenAuxD cpLow Nothing prfOk) [cpLow, optionD Nothing, prfOk] [siblingIn]
      ]

paSigAboveLastCases :: [Case]
paSigAboveLastCases =
  let sHigh = nativeScriptSig sigKHigh
      cpHigh = chunkProofD 6 0 sHigh 0
      preHigh = mkScriptStageCtrl baseTx sortedSigners sHigh 3 6
      trHigh = mkPaTrans baseTx 34 preHigh preHigh {pnStage = 2, pnCursor = toInteger (BS.length sHigh), pnResult = 0}
      prfOk = aboveLastProofD sortedSigners
      preBad = mkScriptStageCtrl baseTx sortedSigners sigBadPayloadS 3 5
      trBad = mkPaReject baseTx 34 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])
      sEq = nativeScriptSig sigK1
      cpEq = chunkProofD 6 0 sEq 0
      preEq = mkScriptStageCtrl baseTx sortedSigners sEq 3 6
      trEq = mkPaTrans baseTx 34 preEq preEq {pnStage = 2, pnCursor = toInteger (BS.length sEq), pnResult = 0}
      prfBadSib = Constr 4 [peaksD (signerFrontierPeaks sortedSigners), B sigK1, List [B (h32 0xee)]]
   in [ mkSigCase "last signer < keyHash -> stage 2 result=0" Accept trHigh cpHigh prfOk
      , mkSigCase "malformed signature payload -> WitnessNativeScriptMalformed" Accept trBad cpSigBad prfOk
      , mkSigCase "keyHash == last signer refused" Reject trEq cpEq prfOk
      , mkSigCase "bad Merkle sibling refused" Reject trHigh cpHigh prfBadSib
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trHigh (tokenAuxD cpHigh Nothing prfOk) [cpHigh, optionD Nothing, prfOk, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trHigh (tokenAuxD cpHigh Nothing prfOk) [cpHigh, optionD Nothing, prfOk] [siblingIn]
      ]

paSigBetweenCases :: [Case]
paSigBetweenCases =
  let sMid = nativeScriptSig sigKMid
      cpMid = chunkProofD 6 0 sMid 0
      preMid = mkScriptStageCtrl baseTx sortedSigners sMid 3 6
      trMid = mkPaTrans baseTx 34 preMid preMid {pnStage = 2, pnCursor = toInteger (BS.length sMid), pnResult = 0}
      prfOk = betweenProofD sortedSigners 0
      preBad = mkScriptStageCtrl baseTx sortedSigners sigBadPayloadS 3 5
      trBad = mkPaReject baseTx 34 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])
      sEq = nativeScriptSig sigK0
      cpEq = chunkProofD 6 0 sEq 0
      preEq = mkScriptStageCtrl baseTx sortedSigners sEq 3 6
      trEq = mkPaTrans baseTx 34 preEq preEq {pnStage = 2, pnCursor = toInteger (BS.length sEq), pnResult = 0}
      prfBadUpper =
        Constr 5 [peaksD (signerFrontierPeaks sortedSigners), I 0, B sigK0, List [B (h32 0xee)], B sigK1, List [B (h32 0xee)]]
   in [ mkSigCase "sigK0 < keyHash < sigK1 -> stage 2 result=0" Accept trMid cpMid prfOk
      , mkSigCase "malformed signature payload -> WitnessNativeScriptMalformed" Accept trBad cpSigBad prfOk
      , mkSigCase "keyHash == lower bound refused" Reject trEq cpEq prfOk
      , mkSigCase "bad Merkle siblings refused" Reject trMid cpMid prfBadUpper
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction trMid (tokenAuxD cpMid Nothing prfOk) [cpMid, optionD Nothing, prfOk, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect trMid (tokenAuxD cpMid Nothing prfOk) [cpMid, optionD Nothing, prfOk] [siblingIn]
      ]

paSigMembershipCases :: [Case]
paSigMembershipCases =
  let s0 = nativeScriptSig sigK0
      cp0 = chunkProofD 6 0 s0 0
      pre0 = mkScriptStageCtrl baseTx sortedSigners s0 3 6
      tr0 = mkPaTrans baseTx 34 pre0 pre0 {pnStage = 2, pnCursor = toInteger (BS.length s0), pnResult = 1}
      prfMem = membershipProofD sortedSigners 0
      preBad = mkScriptStageCtrl baseTx sortedSigners sigBadPayloadS 3 5
      trBad = mkPaReject baseTx 34 preBad (Constr reasonWitnessNativeScriptMalformed [I 0])
      prfBadSib = Constr 1 [peaksD (signerFrontierPeaks sortedSigners), I 0, List [B (h32 0xee)]]
   in [ mkSigCase "SignerMembershipProof for sigK0 -> stage 2 result=1" Accept tr0 cp0 prfMem
      , mkSigCase "NoSignerSetProof on malformed payload -> WitnessNativeScriptMalformed" Accept trBad cpSigBad noSignerProofD
      , mkSigCase "NoSignerSetProof on valid keyHash refused" Reject tr0 cp0 noSignerProofD
      , mkSigCase "wrong SignerSetProofV1 tag (Empty) refused" Reject tr0 cp0 emptySignerProofD
      , mkSigCase "bad Merkle sibling refused" Reject tr0 cp0 prfBadSib
      , mkSem2Case "D1: trailing field on action" shapeOnlyAction tr0 (tokenAuxD cp0 Nothing prfMem) [cp0, optionD Nothing, prfMem, I 99] []
      , mkSem2Case "D2: sibling same-name thread spent alongside" d2Defect tr0 (tokenAuxD cp0 Nothing prfMem) [cp0, optionD Nothing, prfMem] [siblingIn]
      ]

-- 19 & 20. Item withdraw yields (native & foreign) ----------------------------

paItemYieldNativeCases :: [Case]
paItemYieldNativeCases =
  let field6Bytes = yieldScriptsTx.ntFields !! 6
      carriage = inlineCarriageD field6Bytes
      certRefIn = TxInInfo certRef (SF.grammarCertOut yieldScriptsTx.ntTxId 6 [scriptNative0, scriptPlutus3, scriptMidgard128, scriptBadHdr])

      -- Native tag-0 item at index 0
      (comm0, _, _, _) = itemCommitmentModel 6 0 scriptNative0
      pre0 = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = -1, pnScriptSeen = 0}
      post0 = pre0 {pnStage = 1, pnScriptCnt = 4, pnItemLen = toInteger (BS.length scriptNative0), pnItemComm = comm0, pnCursor = 4}
      tr0 = mkPaTrans yieldScriptsTx 20 pre0 post0

      -- Malformed header at index 3 -> WitnessScriptHeaderMalformed(3)
      preBadHdr = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 4, pnScriptSeen = 3}
      trBadHdr = mkPaReject yieldScriptsTx 20 preBadHdr (Constr reasonWitnessScriptHeaderMalformed [I 3])

      -- Foreign tag-3 item at index 1 (must be refused by native yield!)
      preFor = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 4, pnScriptSeen = 1}
      postFor = preFor {pnScriptSeen = 2, pnContainsNonNat = 1}
      trFor = mkPaTrans yieldScriptsTx 20 preFor postFor

      mkCase label expect (pre, post, trans) itemIdx outSh outDat refs route extraDisp =
        let res = resolutionStateD (stateD pre) opHighOther (hashState post)
            prep = preparedStateD res (hashOneStepEvidence trans (fieldChunkAuxD 6 itemIdx carriage))
            inDat = Just (stepDatumD proverVkh (Just prep))
            red = Constr 1 [Constr 0 [I 0, I 0, trans, I 6, I itemIdx, carriage, I 0, I 0]]
            out = mkOut outSh 2_000_000 [] outDat
            tx = mkItemYieldTx ((ownRef, dispH, inDat, red) : extraDisp) refs [out] route
         in rewardCase itemYieldParams label expect tx
      winOutDat = Just (stepDatumD proverVkh (Just winningStateD))
      wrongOutDat = Just (stepDatumD proverVkh (Just (Constr 0 [I 2])))
   in [ mkCase "WalkFieldItem route on tag-0 native script" Accept tr0 0 awardH winOutDat [] walkRouteD []
      , mkCase "CertifiedFieldItem route on tag-0 native script" Accept tr0 0 awardH winOutDat [certRefIn] (certRouteD 0) []
      , mkCase "malformed script header -> WitnessScriptHeaderMalformed(3)" Accept trBadHdr 3 awardH winOutDat [] walkRouteD []
      , mkCase "foreign tag-3 script refused by native yield" Reject trFor 1 awardH winOutDat [] walkRouteD []
      , mkCase "wrong award script hash refused" Reject tr0 0 res0H winOutDat [] walkRouteD []
      , mkCase "wrong winning output datum refused" Reject tr0 0 awardH wrongOutDat [] walkRouteD []
      , mkCase "two matching dispatcher inputs refused" Reject tr0 0 awardH winOutDat [] walkRouteD [(otherRef, dispH, Nothing, I 0)]
      ]

paItemYieldForeignCases :: [Case]
paItemYieldForeignCases =
  let field6Bytes = yieldScriptsTx.ntFields !! 6
      carriage = inlineCarriageD field6Bytes
      certRefIn = TxInInfo certRef (SF.grammarCertOut yieldScriptsTx.ntTxId 6 [scriptNative0, scriptPlutus3, scriptMidgard128, scriptBadHdr])

      -- Foreign tag-3 (PlutusV3) at index 1 -> scriptSeen=2, contains_non_native=1
      pre1 = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = -1, pnScriptSeen = 1}
      post1 = pre1 {pnScriptCnt = 4, pnScriptSeen = 2, pnContainsNonNat = 1}
      tr1 = mkPaTrans yieldScriptsTx 21 pre1 post1

      -- Foreign tag-128 (MidgardV1) at index 2 -> scriptSeen=3, contains_non_native=1
      pre2 = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 4, pnScriptSeen = 2}
      post2 = pre2 {pnScriptSeen = 3, pnContainsNonNat = 1}
      tr2 = mkPaTrans yieldScriptsTx 22 pre2 post2

      -- Native tag-0 at index 0 (refused by foreign yield!)
      (comm0, _, _, _) = itemCommitmentModel 6 0 scriptNative0
      pre0 = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 4, pnScriptSeen = 0}
      post0 = pre0 {pnStage = 1, pnItemLen = toInteger (BS.length scriptNative0), pnItemComm = comm0, pnCursor = 4}
      tr0 = mkPaTrans yieldScriptsTx 20 pre0 post0

      -- Malformed header at index 3 (refused by foreign yield!)
      preBadHdr = (mkBasePhaseACtrl yieldScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 4, pnScriptSeen = 3}
      trBadHdr = mkPaReject yieldScriptsTx 23 preBadHdr (Constr reasonWitnessScriptHeaderMalformed [I 3])

      mkCase label expect (pre, post, trans) itemIdx outSh refs route =
        let res = resolutionStateD (stateD pre) opHighOther (hashState post)
            prep = preparedStateD res (hashOneStepEvidence trans (fieldChunkAuxD 6 itemIdx carriage))
            inDat = Just (stepDatumD proverVkh (Just prep))
            red = Constr 1 [Constr 0 [I 0, I 0, trans, I 6, I itemIdx, carriage, I 0, I 1]]
            out = mkOut outSh 2_000_000 [] (Just (stepDatumD proverVkh (Just winningStateD)))
            tx = mkItemYieldTx [(ownRef, dispH, inDat, red)] refs [out] route
         in rewardCase itemYieldParams label expect tx
   in [ mkCase "CertifiedFieldItem on PlutusV3 (tag 3) advances script_seen" Accept tr1 1 awardH [certRefIn] (certRouteD 0)
      , mkCase "CertifiedFieldItem on MidgardV1 (tag 128) advances script_seen" Accept tr2 2 awardH [certRefIn] (certRouteD 0)
      , mkCase "WalkFieldItem route refused on foreign yield" Reject tr1 1 awardH [certRefIn] walkRouteD
      , mkCase "native tag-0 script refused on foreign yield" Reject tr0 0 awardH [certRefIn] (certRouteD 0)
      , mkCase "malformed script header refused on foreign yield" Reject trBadHdr 3 awardH [certRefIn] (certRouteD 0)
      , mkCase "wrong award script hash refused" Reject tr1 1 res0H [certRefIn] (certRouteD 0)
      ]

-- Direct runtime coverage of K102 & K103 aggregate/monolithic exports ---------

k102k103DirectTests :: TestTree
k102k103DirectTests =
  let evalOk :: Script -> [Data] -> Bool
      evalOk s args = isJust (fst (evaluated s args))

      nsAggScript = compiled $ plam $ \p w a -> pcheck (pverifyNativeScripts # p # w # a)
      nsNatScript = compiled $ plam $ \p w a -> pcheck (pverifyNativeScriptsNativeDescriptor # p # w # a)
      nsEffScript = compiled $ plam $ \p w a -> pcheck (pverifyNativeScriptsEffectfulDescriptor # p # w # a)
      paScanScript =
        compiled $
          plam $ \p w a refsD certPolD ->
            pcheck (pverifyPhaseANativeScriptsScan p w a (MachineFieldDoor (pasList # refsD) (pasByteStr # certPolD)))
      paItemScript =
        compiled $
          plam $ \p w refsD certPolD fiD iiD carD ->
            pcheck (pverifyPhaseANativeItemSemanticsV1 p w (MachineFieldDoor (pasList # refsD) (pasByteStr # certPolD)) (pasInt # fiD) (pasInt # iiD) carD)

      (preT, _, trT) = nsTermTransition
      (preNc, scriptComm, _, _, _) = mkNsExecFixture 3 scriptPlutus3 (h32 0x61) 0
      preEffW = encodeNativeControlModel preNc
      postEffW = encodeNativeControlModel preNc {ncExecutionCursor = 1, ncLanguageBitmap = 1}
      preEff = mkState baseTx phaseNativeScripts 40 preEffW
      postEff = mkState baseTx phaseNativeScripts 41 postEffW
      trEff = transitionD preEffW (stateD postEff)
      auxEff = nativeExecDescAuxD 0 3 1 0 nsScriptH "" [] 0 0 (cborInt 0) (toInteger (BS.length scriptPlutus3)) scriptComm [] (h32 0x61) [] Nothing []

      -- Native tag-0 descriptor for verify_native_scripts_native_descriptor
      (preNcN, commN, _, _, _) = mkNsExecFixture 0 scriptNative0 "" 0
      preNW = encodeNativeControlModel preNcN
      postPaN =
        (mkBasePhaseACtrl baseTx sortedSigners)
          { pnResSched = blake2b256 preNW
          , pnStage = 1
          , pnScriptCnt = 1
          , pnItemLen = toInteger (BS.length scriptNative0)
          , pnItemComm = commN
          , pnCursor = 4
          , pnContCbor = preNW
          , pnPurpKind = 1
          , pnPurpIdx = 0
          }
      preN = mkState baseTx phaseNativeScripts 40 preNW
      postN = mkState baseTx phasePhaseANativeScripts 41 (encodePhaseANativeModel postPaN)
      trN = transitionD preNW (stateD postN)
      auxN =
        nativeExecDescAuxD
          0
          0
          1
          0
          nsScriptH
          ""
          []
          0
          0
          (cborInt 0)
          (toInteger (BS.length scriptNative0))
          commN
          []
          ""
          []
          (Just (chunkProofD 6 0 scriptNative0 0))
          (signerFrontierPeaks sortedSigners)

      -- Phase-A item monolithic step
      field6Bytes = baseTx.ntFields !! 6
      carriage = inlineCarriageD field6Bytes
      (comm0, _, _, _) = itemCommitmentModel 6 0 scriptNative0
      preI = (mkBasePhaseACtrl baseTx sortedSigners) {pnStage = 0, pnScriptCnt = -1, pnScriptSeen = 0}
      postI = preI {pnStage = 1, pnScriptCnt = 2, pnItemLen = toInteger (BS.length scriptNative0), pnItemComm = comm0, pnCursor = 4}
      (preISt, _, trI) = mkPaTrans baseTx 20 preI postI
      auxI = fieldChunkAuxD 6 0 carriage

      -- Phase-A scan stage 3 signature membership
      s0 = nativeScriptSig sigK0
      cp0 = chunkProofD 6 0 s0 0
      preSig = mkScriptStageCtrl baseTx sortedSigners s0 3 6
      (preSigSt, _, trSig) = mkPaTrans baseTx 34 preSig preSig {pnStage = 2, pnCursor = toInteger (BS.length s0), pnResult = 1}
      auxSig = tokenAuxD cp0 Nothing (membershipProofD sortedSigners 0)
   in testGroup
        "K102 + K103 direct library verifiers"
        [ testCase "verify_native_scripts: terminal, native descriptor, and effectful descriptor" $ do
            assertBool "terminal" $ evalOk nsAggScript [stateD preT, trT, noAuxD]
            assertBool "native descriptor" $ evalOk nsAggScript [stateD preN, trN, auxN]
            assertBool "effectful descriptor" $ evalOk nsAggScript [stateD preEff, trEff, auxEff]
            assertBool "wrong aux on terminal rejected" $ not (evalOk nsAggScript [stateD preT, trT, auxEff])
        , testCase "verify_native_scripts_{native,effectful}_descriptor direct" $ do
            assertBool "native descriptor direct" $ evalOk nsNatScript [stateD preN, trN, auxN]
            assertBool "effectful descriptor direct" $ evalOk nsEffScript [stateD preEff, trEff, auxEff]
            assertBool "effectful rejected by native descriptor" $ not (evalOk nsNatScript [stateD preEff, trEff, auxEff])
        , testCase "verify_phase_a_native_item_semantics_v1 & verify_phase_a_native_scripts_scan" $ do
            assertBool "item semantics direct" $ evalOk paItemScript [stateD preISt, trI, List [], B preimageCertPolicy, I 6, I 0, carriage]
            assertBool "scan item" $ evalOk paScanScript [stateD preISt, trI, auxI, List [], B preimageCertPolicy]
            assertBool "scan signature membership" $ evalOk paScanScript [stateD preSigSt, trSig, auxSig, List [], B preimageCertPolicy]
            assertBool "scan wrong aux rejected" $ not (evalOk paScanScript [stateD preSigSt, trSig, noAuxD, List [], B preimageCertPolicy])
        ]

-- Suite assembly (all 21 validators / 42 handlers) ----------------------------

vt :: Text -> Text
vt name = "fraud_proofs/validation_trace/" <> name

spendAndElse :: Ledger -> Text -> [Data] -> [Case] -> TestTree
spendAndElse ledger base ps cs =
  testGroup
    (Text.unpack base)
    [ differentialPort ledger (vt (base <> ".spend")) cs
    , differentialPort ledger (vt (base <> ".else")) (elseCases ps)
    ]

withdrawAndElse :: Ledger -> Text -> [Data] -> [Case] -> TestTree
withdrawAndElse ledger base ps cs =
  testGroup
    (Text.unpack base)
    [ differentialPort ledger (vt (base <> ".withdraw")) cs
    , differentialPort ledger (vt (base <> ".else")) (yieldElseCases ps)
    ]

tests :: Ledger -> TestTree
tests ledger =
  let prepNsPre = nsTermTransition
      prepPaPre = mkPrecondPost emptyScriptsTx 20 ((mkBasePhaseACtrl emptyScriptsTx sortedSigners) {pnStage = 0, pnScriptCnt = 0}) 0
   in testGroup
        "validation-trace native-scripts & phase-a-native-scripts (P104 + P105 + P106: 21 validators / 42 handlers)"
        [ -- P104 (4 spend)
          spendAndElse ledger "native_scripts_v1.main" [List [B res0H, B res1H], B threadPolicy] (mkPrepareCases phaseNativeScripts phaseInputSets prepNsPre noAuxD)
        , spendAndElse ledger "native_scripts_terminal_semantic_v1.main" sem2Params nsTerminalCases
        , spendAndElse ledger "native_scripts_native_semantic_v1.main" sem2Params nsNativeCases
        , spendAndElse ledger "native_scripts_effectful_semantic_v1.main" sem2Params nsEffectfulCases
        , -- P105 + P106 (15 spend + 2 withdraw yields)
          spendAndElse ledger "phase_a_native_scripts_v1.main" [List [B res0H, B res1H], B threadPolicy] (mkPrepareCases phasePhaseANativeScripts phaseInputSets prepPaPre noAuxD)
        , spendAndElse ledger "phase_a_native_scripts_advance_semantic_v1.main" sem2Params paAdvanceCases
        , spendAndElse ledger "phase_a_native_scripts_frame_semantic_v1.main" sem2Params paFrameCases
        , spendAndElse ledger "phase_a_native_scripts_item_semantic_v1.main" sem3Params paItemDispatchCases
        , spendAndElse ledger "phase_a_native_scripts_token_head_semantic_v1.main" sem2Params paTokenHeadCases
        , spendAndElse ledger "phase_a_native_scripts_all_or_any_container_frame_payload_semantic_v1.main" sem2Params paAllOrAnyFrameCases
        , spendAndElse ledger "phase_a_native_scripts_all_or_any_empty_container_payload_semantic_v1.main" sem2Params paAllOrAnyEmptyCases
        , spendAndElse ledger "phase_a_native_scripts_at_least_container_frame_payload_semantic_v1.main" sem2Params paAtLeastFrameCases
        , spendAndElse ledger "phase_a_native_scripts_at_least_empty_container_payload_semantic_v1.main" sem2Params paAtLeastEmptyCases
        , spendAndElse ledger "phase_a_native_scripts_timelock_payload_semantic_v1.main" sem2Params paTimelockCases
        , spendAndElse ledger "phase_a_native_scripts_signature_empty_payload_semantic_v1.main" sem2Params paSigEmptyCases
        , spendAndElse ledger "phase_a_native_scripts_signature_below_first_payload_semantic_v1.main" sem2Params paSigBelowFirstCases
        , spendAndElse ledger "phase_a_native_scripts_signature_above_last_payload_semantic_v1.main" sem2Params paSigAboveLastCases
        , spendAndElse ledger "phase_a_native_scripts_signature_between_payload_semantic_v1.main" sem2Params paSigBetweenCases
        , spendAndElse ledger "phase_a_native_scripts_signature_membership_payload_semantic_v1.main" sem2Params paSigMembershipCases
        , withdrawAndElse ledger "phase_a_native_scripts_item_yields_v1.native" itemYieldParams paItemYieldNativeCases
        , withdrawAndElse ledger "phase_a_native_scripts_item_yields_v1.foreign" itemYieldParams paItemYieldForeignCases
        , k102k103DirectTests
        ]
