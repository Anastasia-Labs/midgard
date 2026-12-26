{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for the final 7 CEK validation-trace blueprint
validators (14 handlers @.spend@/@.withdraw@ + @.else@) directly against
@onchain/aiken/plutus.json@ (P098 + P153):

1. @fraud_proofs/validation_trace/cek_v1.main@
2. @fraud_proofs/validation_trace/cek_finish_semantic_v1.main@
3. @fraud_proofs/validation_trace/cek_execution_selection_semantic_v1.main@
4. @fraud_proofs/validation_trace/cek_execution_selection_yields.authenticate@
5. @fraud_proofs/validation_trace/cek_execution_selection_yields.successor@
6. @fraud_proofs/validation_trace/cek_core_settle.main@
7. @fraud_proofs/validation_trace/cek_core_step_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceCekRest (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as Text
import Kernels.VmWitness1Model (
  CekWitnessSpec (..),
  NativeControlSpec (..),
  blake2b256,
  buildPeaks,
  cborInt,
  encodeCekWitnessModel,
  encodeMidgardTxInputModel,
  encodeValueAndMintWitnessModel,
  h28,
  h32,
  serialiseDataBS,
  transitionD,
 )
import Midgard.FaultProof.ValidationTrace.Core (
  phaseCek,
  phaseNativeScripts,
  phaseValueAndMint,
 )
import Midgard.Lib.Cek.SemanticChain (authenticateRole, successorRole)
import PlutusLedgerApi.V3 (
  Credential (..),
  Data (..),
  ScriptHash (..),
  ScriptPurpose (..),
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Validators.FaultProofs.SubjectFixture qualified as SF
import Validators.FaultProofs.ValidationTraceCekRestModel (
  CekStateSpec (..),
  CoreBoundSpec (..),
  MachineStateSpec (..),
  armHash0,
  armHash11,
  armHash13,
  authYieldH,
  authYieldRef,
  cekStateD,
  coreBoundD,
  decodedRecordD,
  emptyContRootModel,
  emptyEnvRootModel,
  encodeInitialCekContextModel,
  hashCekState,
  hashMachineStateModel,
  machineStateD,
  mkCekRejectPost,
  mkCekState,
  mkCoreSpendTx,
  mkNamedYieldRefIn,
  mkRecordRefIn,
  mkSelSpendTx,
  mkSelYieldTx,
  recordRef,
  referenceSourceLeafHashModel,
  refusedRecordD,
  scriptDecodePolicy,
  selAuxD,
  settleActionD,
  succYieldH,
  succYieldRef,
  verifyCoreStepActionD,
  verifyFinishActionD,
  verifySelectionActionD,
 )
import Validators.FaultProofs.ValidationTraceNativeScriptsModel (
  authPolicy,
  awardH,
  chunkProofD,
  d2Defect,
  dispH,
  elseCases,
  executionLeafHashModel,
  hashOneStepEvidence,
  inlineSourceLeafHashModel,
  itemCommitmentModel,
  merkleSiblings,
  mkBaseNativeCtrl,
  mkNtTx,
  mkSpendTx,
  noAuxD,
  opHighOther,
  otherRef,
  ownRef,
  preparedStateD,
  proverVkh,
  purposeLeafHashModel,
  res0H,
  res1H,
  resolutionStateD,
  rewardCase,
  shapeOnlyAction,
  siblingIn,
  spendCase,
  stepDatumD,
  threadPolicy,
  versionedScriptCbor,
  winningStateD,
  yieldElseCases,
 )

-- Compilation helpers ---------------------------------------------------------

checkSpend :: Ledger -> Text -> [Data] -> [Case] -> TestTree
checkSpend ledger base ps cases =
  testGroup
    (Text.unpack base)
    [ differentialPort ledger (base <> ".spend") cases
    , differentialPort ledger (base <> ".else") (elseCases ps)
    ]

checkWithdraw :: Ledger -> Text -> [Data] -> [Case] -> TestTree
checkWithdraw ledger base ps cases =
  testGroup
    (Text.unpack base)
    [ differentialPort ledger (base <> ".withdraw") cases
    , differentialPort ledger (base <> ".else") (yieldElseCases ps)
    ]

continueR :: Data -> Data
continueR a = Constr 1 [a]

cancelR :: Data
cancelR = Constr 0 []

addTrailingField :: Data -> Data
addTrailingField (Constr t fs) = Constr t (fs <> [I 99])
addTrailingField x = x

-- Shared fixtures -------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  let nt = mkNtTx 0 SF.baseBody
      shNative = h28 0x31
      shPlutusV3 = h28 0x32
      shMidgard = h28 0x33
      subSpend = h32 0x41
      subRecv = shPlutusV3
      subMidRecv = shMidgard

      -- Three versioned script items for execution selection:
      -- 0: inline Native (origin 0, field 6, item 0)
      -- 1: reference PlutusV3 (origin 1, field 2, output index 2)
      -- 2: inline MidgardV1 (origin 0, field 6, item 1)
      bytesNat = versionedScriptCbor 0 ("\x82\x00\x58\x1c" <> h28 0x11)
      bytesV3 = versionedScriptCbor 3 "\x01\x02\x03\x04\x05"
      bytesMid = versionedScriptCbor 128 "\x06\x07\x08\x09"

      (commNat, _, _, _) = itemCommitmentModel 6 0 bytesNat
      (commV3, _, _, _) = itemCommitmentModel 2 2 bytesV3
      (commMid, _, _, _) = itemCommitmentModel 6 1 bytesMid

      cpNat = chunkProofD 6 0 bytesNat 0
      cpV3 = chunkProofD 2 2 bytesV3 0
      cpMid = chunkProofD 6 1 bytesMid 0

      srcKeyNat = cborInt 0
      srcKeyV3 = encodeMidgardTxInputModel (h32 0x55) 2
      srcKeyMid = cborInt 1

      redLeafV3 = h32 0x62
      redLeafMid = h32 0x63
      termRootV3 = h32 0x71
      termRootMid = h32 0x72

      pLeaf0 = purposeLeafHashModel 0 0 shNative subSpend
      pLeaf1 = purposeLeafHashModel 3 0 shPlutusV3 subRecv
      pLeaf2 = purposeLeafHashModel 3 1 shMidgard subMidRecv
      pLeaf3 = purposeLeafHashModel 0 1 shPlutusV3 subSpend
      purpLeaves = [pLeaf0, pLeaf1, pLeaf2, pLeaf3]

      sLeaf0 = inlineSourceLeafHashModel 0 0 shNative (toInteger (lengthC bytesNat)) commNat
      sLeaf1 = referenceSourceLeafHashModel srcKeyV3 3 shPlutusV3 (toInteger (lengthC bytesV3)) commV3
      sLeaf2 = inlineSourceLeafHashModel 1 128 shMidgard (toInteger (lengthC bytesMid)) commMid
      srcLeaves = [sLeaf0, sLeaf1, sLeaf2]

      eLeaf0 = executionLeafHashModel 0 pLeaf0 sLeaf0 ""
      eLeaf1 = executionLeafHashModel 3 pLeaf1 sLeaf1 redLeafV3
      eLeaf2 = executionLeafHashModel 128 pLeaf2 sLeaf2 redLeafMid
      eLeaf3 = executionLeafHashModel 3 pLeaf3 sLeaf1 redLeafV3
      execLeaves = [eLeaf0, eLeaf1, eLeaf2, eLeaf3]

      baseNc =
        (mkBaseNativeCtrl nt [h28 0x11])
          { ncSourceCount = 3
          , ncSourcePeaks = buildPeaks srcLeaves
          , ncPurposeCount = 4
          , ncPurposePeaks = buildPeaks purpLeaves
          , ncExecutionCount = 4
          , ncExecutionPeaks = buildPeaks execLeaves
          , ncExecutionCursor = 4
          , ncLanguageBitmap = 3
          }

      -- Single-execution control for final-cursor -> ValueAndMint cases
      ncOneExec =
        baseNc
          { ncPurposeCount = 1
          , ncPurposePeaks = buildPeaks [pLeaf0]
          , ncExecutionCount = 1
          , ncExecutionPeaks = buildPeaks [eLeaf0]
          , ncExecutionCursor = 1
          }

      -- Zero-execution control for cek_finish_semantic_v1 with 0 executions
      ncZeroExec =
        baseNc
          { ncPurposeCount = 0
          , ncPurposePeaks = []
          , ncExecutionCount = 0
          , ncExecutionPeaks = []
          , ncExecutionCursor = 0
          , ncLanguageBitmap = 0
          }

      -- Selection auxiliaries
      auxNat0 =
        selAuxD
          0 0 0 0 shNative subSpend (merkleSiblings purpLeaves 0)
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) commNat (merkleSiblings srcLeaves 0)
          "" (merkleSiblings execLeaves 0) cpNat
      auxNat0OneExec =
        selAuxD
          0 0 0 0 shNative subSpend []
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) commNat (merkleSiblings srcLeaves 0)
          "" [] cpNat
      auxV3Recv1 =
        selAuxD
          1 3 3 0 shPlutusV3 subRecv (merkleSiblings purpLeaves 1)
          1 1 srcKeyV3 (toInteger (lengthC bytesV3)) commV3 (merkleSiblings srcLeaves 1)
          redLeafV3 (merkleSiblings execLeaves 1) cpV3
      auxMidRecv2 =
        selAuxD
          2 128 3 1 shMidgard subMidRecv (merkleSiblings purpLeaves 2)
          2 0 srcKeyMid (toInteger (lengthC bytesMid)) commMid (merkleSiblings srcLeaves 2)
          redLeafMid (merkleSiblings execLeaves 2) cpMid
      auxV3Spend3 =
        selAuxD
          3 3 0 1 shPlutusV3 subSpend (merkleSiblings purpLeaves 3)
          1 1 srcKeyV3 (toInteger (lengthC bytesV3)) commV3 (merkleSiblings srcLeaves 1)
          redLeafV3 (merkleSiblings execLeaves 3) cpV3

      -- Witness helpers
      mkSelSpec nc cur compCpu compMem =
        CekWitnessSpec
          { ckNatCtrl = nc
          , ckCtxCtrl = ""
          , ckExecCur = cur
          , ckCompCpu = compCpu
          , ckCompMem = compMem
          , ckActiveHash = ""
          , ckProgHash = ""
          , ckCpuLim = 0
          , ckMemLim = 0
          , ckPurpKind = -1
          , ckPurpIdx = -1
          }

      -- 1. cek_v1.main fixtures ----------------------------------------------
      cekV1Params = [List [B res0H, B res1H], B threadPolicy]
      finSpec0 = mkSelSpec ncZeroExec 0 0 0
      finW0 = encodeCekWitnessModel finSpec0
      vamW0 = encodeValueAndMintWitnessModel ncZeroExec
      finPre0 = mkCekState nt phaseCek 10 finW0 0 0
      finPost0 = mkCekState nt phaseValueAndMint 11 vamW0 0 0
      finTrans0 = transitionD finW0 (cekStateD finPost0)
      cekV1ResState = resolutionStateD (cekStateD finPre0) opHighOther (hashCekState finPost0)
      cekV1InDat = Just (stepDatumD proverVkh (Just cekV1ResState))
      cekV1OutDat = Just (stepDatumD proverVkh (Just (preparedStateD cekV1ResState (hashOneStepEvidence finTrans0 noAuxD))))
      cekV1Action idx = Constr 0 [I 0, I 0, I idx, finTrans0, noAuxD]
      cekV1GoodTx idx outH = mkSpendTx cekV1InDat outH cekV1OutDat (continueR (cekV1Action idx)) 5_000_000 5_000_000 200_000 [proverVkh] [] []

      wrongPhasePre = mkCekState nt phaseNativeScripts 10 finW0 0 0
      wrongPhaseRes = resolutionStateD (cekStateD wrongPhasePre) opHighOther (hashCekState finPost0)
      wrongPhaseInDat = Just (stepDatumD proverVkh (Just wrongPhaseRes))
      wrongPhaseOutDat = Just (stepDatumD proverVkh (Just (preparedStateD wrongPhaseRes (hashOneStepEvidence finTrans0 noAuxD))))

      wrongChalRes = resolutionStateD (cekStateD finPre0) opHighOther (h32 0xee)
      wrongChalInDat = Just (stepDatumD proverVkh (Just wrongChalRes))
      wrongChalOutDat = Just (stepDatumD proverVkh (Just (preparedStateD wrongChalRes (hashOneStepEvidence finTrans0 noAuxD))))

      -- 2. cek_finish_semantic_v1.main fixtures ------------------------------
      finParams = [B awardH, B threadPolicy]
      finSpec1 = mkSelSpec ncOneExec 1 50_000 300
      finW1 = encodeCekWitnessModel finSpec1
      vamW1 = encodeValueAndMintWitnessModel ncOneExec
      finPre1 = mkCekState nt phaseCek 12 finW1 50_000 300
      finPost1 = mkCekState nt phaseValueAndMint 13 vamW1 50_000 300
      finTrans1 = transitionD finW1 (cekStateD finPost1)

      mkFinTx preS trans act =
        let resS = resolutionStateD (cekStateD preS) opHighOther (hashCekState finPost1)
            inD = Just (stepDatumD proverVkh (Just (preparedStateD resS (hashOneStepEvidence trans noAuxD))))
            outD = Just (stepDatumD proverVkh (Just winningStateD))
         in mkSpendTx inD awardH outD act 5_000_000 5_000_000 200_000 [] [] []

      mkFinTxExact preS postS trans act =
        let resS = resolutionStateD (cekStateD preS) opHighOther (hashCekState postS)
            inD = Just (stepDatumD proverVkh (Just (preparedStateD resS (hashOneStepEvidence trans noAuxD))))
            outD = Just (stepDatumD proverVkh (Just winningStateD))
         in mkSpendTx inD awardH outD act 5_000_000 5_000_000 200_000 [] [] []

      finBadCurW = encodeCekWitnessModel (mkSelSpec ncOneExec 0 50_000 300)
      finBadCurPre = mkCekState nt phaseCek 12 finBadCurW 50_000 300
      finBadCurTrans = transitionD finBadCurW (cekStateD finPost1)

      finBadActiveW = encodeCekWitnessModel ((mkSelSpec ncOneExec 1 50_000 300) {ckActiveHash = h32 0xaa})
      finBadActivePre = mkCekState nt phaseCek 12 finBadActiveW 50_000 300
      finBadActiveTrans = transitionD finBadActiveW (cekStateD finPost1)

      finBadLimW = encodeCekWitnessModel ((mkSelSpec ncOneExec 1 50_000 300) {ckCpuLim = 1})
      finBadLimPre = mkCekState nt phaseCek 12 finBadLimW 50_000 300
      finBadLimTrans = transitionD finBadLimW (cekStateD finPost1)

      finBadPhasePost = mkCekState nt phaseCek 13 vamW1 50_000 300
      finBadPhaseTrans = transitionD finW1 (cekStateD finBadPhasePost)

      -- 3. cek_execution_selection_semantic_v1.main fixtures -----------------
      selSpendParams = [B awardH, B threadPolicy, B authPolicy]
      selSpec0 = mkSelSpec baseNc 0 100 50
      selW0 = encodeCekWitnessModel selSpec0
      selNextW0 = encodeCekWitnessModel (mkSelSpec baseNc 1 100 50)
      selPre0 = mkCekState nt phaseCek 20 selW0 100 50
      selPost0 = mkCekState nt phaseCek 21 selNextW0 100 50
      selTrans0 = transitionD selW0 (cekStateD selPost0)
      selRes0 = resolutionStateD (cekStateD selPre0) opHighOther (hashCekState selPost0)
      selPrep0 = preparedStateD selRes0 (hashOneStepEvidence selTrans0 auxNat0)
      selInDat0 = Just (stepDatumD proverVkh (Just selPrep0))
      authRefIn = mkNamedYieldRefIn authYieldRef authPolicy authenticateRole (Just authYieldH)
      succRefIn = mkNamedYieldRefIn succYieldRef authPolicy successorRole (Just succYieldH)
      authCred = ScriptCredential (ScriptHash (toBuiltin authYieldH))
      succCred = ScriptCredential (ScriptHash (toBuiltin succYieldH))
      bothWdrls = [(authCred, 0), (succCred, 0)]
      bothReds = [(Rewarding authCred, Constr 0 []), (Rewarding succCred, Constr 0 [])]
      selActGood = verifySelectionActionD 0 0 selTrans0 auxNat0 [0, 1] (-1)
      selSpendGoodTx = mkSelSpendTx selInDat0 (continueR selActGood) [] [authRefIn, succRefIn] bothWdrls bothReds

      -- Selection finish-state witness (cursor == count) rejected on selection validator
      selBadCurW = encodeCekWitnessModel (mkSelSpec baseNc 4 100 50)
      selBadCurPre = mkCekState nt phaseCek 20 selBadCurW 100 50
      selBadCurTrans = transitionD selBadCurW (cekStateD selPost0)
      selBadCurRes = resolutionStateD (cekStateD selBadCurPre) opHighOther (hashCekState selPost0)
      selBadCurIn = Just (stepDatumD proverVkh (Just (preparedStateD selBadCurRes (hashOneStepEvidence selBadCurTrans auxNat0))))
      selBadCurAct = verifySelectionActionD 0 0 selBadCurTrans auxNat0 [0, 1] (-1)

      selBadProgW = encodeCekWitnessModel (selSpec0 {ckProgHash = h28 0x77})
      selBadProgPre = mkCekState nt phaseCek 20 selBadProgW 100 50
      selBadProgTrans = transitionD selBadProgW (cekStateD selPost0)
      selBadProgRes = resolutionStateD (cekStateD selBadProgPre) opHighOther (hashCekState selPost0)
      selBadProgIn = Just (stepDatumD proverVkh (Just (preparedStateD selBadProgRes (hashOneStepEvidence selBadProgTrans auxNat0))))
      selBadProgAct = verifySelectionActionD 0 0 selBadProgTrans auxNat0 [0, 1] (-1)

      selBadLimW = encodeCekWitnessModel (selSpec0 {ckCpuLim = 5})
      selBadLimPre = mkCekState nt phaseCek 20 selBadLimW 100 50
      selBadLimTrans = transitionD selBadLimW (cekStateD selPost0)
      selBadLimRes = resolutionStateD (cekStateD selBadLimPre) opHighOther (hashCekState selPost0)
      selBadLimIn = Just (stepDatumD proverVkh (Just (preparedStateD selBadLimRes (hashOneStepEvidence selBadLimTrans auxNat0))))
      selBadLimAct = verifySelectionActionD 0 0 selBadLimTrans auxNat0 [0, 1] (-1)

      -- 4. cek_execution_selection_yields.authenticate fixtures --------------
      authYieldParams = [B dispH]
      mkAuthTx trans aux =
        let act = verifySelectionActionD 0 0 trans aux [0, 1] (-1)
         in mkSelYieldTx [(ownRef, dispH, selInDat0, continueR act)] []

      selSpec1 = mkSelSpec baseNc 1 100 50
      selW1 = encodeCekWitnessModel selSpec1
      selTrans1 = transitionD selW1 (cekStateD selPost0)

      selSpec2 = mkSelSpec baseNc 2 100 50
      selW2 = encodeCekWitnessModel selSpec2
      selTrans2 = transitionD selW2 (cekStateD selPost0)

      -- Bad header language mismatch: bytesV3 (lang 3) claimed with lang 128
      auxBadLang =
        selAuxD
          0 128 0 0 shNative subSpend (merkleSiblings purpLeaves 0)
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) commNat (merkleSiblings srcLeaves 0)
          "" (merkleSiblings execLeaves 0) cpNat
      -- Bad chunk proof field index (field 2 instead of 6 for origin 0)
      cpWrongField = chunkProofD 2 0 bytesNat 0
      auxWrongField =
        selAuxD
          0 0 0 0 shNative subSpend (merkleSiblings purpLeaves 0)
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) commNat (merkleSiblings srcLeaves 0)
          "" (merkleSiblings execLeaves 0) cpWrongField
      auxBadExecSib =
        selAuxD
          0 0 0 0 shNative subSpend (merkleSiblings purpLeaves 0)
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) commNat (merkleSiblings srcLeaves 0)
          "" [h32 0xff, h32 0xfe] cpNat
      auxBadComm =
        selAuxD
          0 0 0 0 shNative subSpend (merkleSiblings purpLeaves 0)
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) (h32 0xee) (merkleSiblings srcLeaves 0)
          "" (merkleSiblings execLeaves 0) cpNat

      -- 5. cek_execution_selection_yields.successor fixtures -----------------
      succYieldParams = [B dispH, B scriptDecodePolicy]
      mkSuccTx preS trans aux recIdx refs =
        let resS = resolutionStateD (cekStateD preS) opHighOther opHighOther
            prepS = preparedStateD resS (hashOneStepEvidence trans aux)
            inD = Just (stepDatumD proverVkh (Just prepS))
            act = verifySelectionActionD 0 0 trans aux [0, 1] recIdx
         in mkSelYieldTx [(ownRef, dispH, inD, continueR act)] refs

      -- 5a: native advancing cursor (0 -> 1, Cek)
      -- uses selPre0, selTrans0, auxNat0, recIdx = -1

      -- 5b: native final execution (0 -> 1 == count 1, ValueAndMint)
      selOneSpec = mkSelSpec ncOneExec 0 200 100
      selOneW = encodeCekWitnessModel selOneSpec
      selOnePre = mkCekState nt phaseCek 22 selOneW 200 100
      selOnePost = mkCekState nt phaseValueAndMint 23 (encodeValueAndMintWitnessModel ncOneExec) 200 100
      selOneTrans = transitionD selOneW (cekStateD selOnePost)

      -- 5c: PlutusV3 receive purpose -> ReceivePurposePlutusV3Forbidden(3, 0)
      selV3RecvPre = mkCekState nt phaseCek 24 selW1 100 50
      selV3RecvPost = mkCekRejectPost selV3RecvPre (Constr 40 [I 3, I 0]) 100 50
      selV3RecvTrans = transitionD selW1 (cekStateD selV3RecvPost)

      -- 5d: PlutusV3 spend (cursor 3, lang 3, kind 0, Decoded phase2=0 -> stage-0 CekContextControlV1)
      selSpec3 = mkSelSpec baseNc 3 300 150
      selW3 = encodeCekWitnessModel selSpec3
      selV3SpendPre = mkCekState nt phaseCek 26 selW3 300 150
      ctxCborV3 = encodeInitialCekContextModel 3 termRootV3 0 1 shPlutusV3 subSpend redLeafV3
      selV3SpendNextW =
        encodeCekWitnessModel
          (selSpec3 {ckCtxCtrl = ctxCborV3, ckProgHash = shPlutusV3})
      selV3SpendPost = mkCekState nt phaseCek 27 selV3SpendNextW 300 150
      selV3SpendTrans = transitionD selW3 (cekStateD selV3SpendPost)
      recV3Good = mkRecordRefIn recordRef [(scriptDecodePolicy, shPlutusV3, 1)] (Just (decodedRecordD shPlutusV3 3 1 termRootV3 0))
      recV3Refused = mkRecordRefIn recordRef [(scriptDecodePolicy, shPlutusV3, 1)] (Just (refusedRecordD shPlutusV3 3 2 10))
      recV3WrongHash = mkRecordRefIn recordRef [(scriptDecodePolicy, shMidgard, 1)] (Just (decodedRecordD shMidgard 3 1 termRootV3 0))
      recV3NoToken = mkRecordRefIn recordRef [] (Just (decodedRecordD shPlutusV3 3 1 termRootV3 0))

      -- 5e: MidgardV1 receive (cursor 2, lang 128, kind 3, Decoded phase2=0 -> stage-0 CekContextControlV1)
      selMidPre = mkCekState nt phaseCek 28 selW2 100 50
      ctxCborMid = encodeInitialCekContextModel 128 termRootMid 3 1 shMidgard subMidRecv redLeafMid
      selMidNextW =
        encodeCekWitnessModel
          (selSpec2 {ckCtxCtrl = ctxCborMid, ckProgHash = shMidgard})
      selMidPost = mkCekState nt phaseCek 29 selMidNextW 100 50
      selMidTrans = transitionD selW2 (cekStateD selMidPost)
      recMidGood = mkRecordRefIn recordRef [(scriptDecodePolicy, shMidgard, 1)] (Just (decodedRecordD shMidgard 128 1 termRootMid 0))

      -- 5f: Decoded with phase2_class = 5 -> PlutusExecutionFailed(0, 1)
      selV3FailPost = mkCekRejectPost selV3SpendPre (Constr 41 [I 0, I 1]) 300 150
      selV3FailTrans = transitionD selW3 (cekStateD selV3FailPost)
      recV3Phase2Fail = mkRecordRefIn recordRef [(scriptDecodePolicy, shPlutusV3, 1)] (Just (decodedRecordD shPlutusV3 3 (-1) termRootV3 5))

      -- Native with non-empty redeemer leaf (rejected!)
      auxNatBadRed =
        selAuxD
          0 0 0 0 shNative subSpend (merkleSiblings purpLeaves 0)
          0 0 srcKeyNat (toInteger (lengthC bytesNat)) commNat (merkleSiblings srcLeaves 0)
          (h32 0xaa) (merkleSiblings execLeaves 0) cpNat

      -- 6 & 7. cek_core_step_semantic_v1 & cek_core_settle fixtures ----------
      mPre0 =
        MachineStateSpec
          { msMode = 0 -- Compute
          , msExecIdx = 0
          , msFocus = h32 0x81
          , msEnv = emptyEnvRootModel
          , msCont = emptyContRootModel
          , msAux = 0
          , msCpu = 100
          , msMem = 100
          }
      mPostCont =
        mPre0
          { msMode = 0
          , msFocus = h32 0x82
          , msCpu = 16_100
          , msMem = 200
          }
      mPostHaltOk =
        mPre0
          { msMode = 4 -- HaltSuccess
          , msFocus = h32 0x83
          , msCpu = 20_000
          , msMem = 300
          }
      mPostHaltErr =
        mPre0
          { msMode = 5 -- HaltError
          , msFocus = h32 0x84
          , msAux = 0
          , msCpu = 16_100
          , msMem = 200
          }
      mPostCpuOver = mPostHaltOk {msCpu = 100_001}
      mPostMemOver = mPostHaltOk {msMem = 50_001}

      -- Core CekWitnessControl (multi-exec baseNc, cursor 0)
      coreSpecMulti =
        CekWitnessSpec
          { ckNatCtrl = baseNc
          , ckCtxCtrl = ""
          , ckExecCur = 0
          , ckCompCpu = 1_000
          , ckCompMem = 500
          , ckActiveHash = hashMachineStateModel mPre0
          , ckProgHash = shPlutusV3
          , ckCpuLim = 100_000
          , ckMemLim = 50_000
          , ckPurpKind = 0
          , ckPurpIdx = 1
          }
      coreWMulti = encodeCekWitnessModel coreSpecMulti
      corePreMulti = mkCekState nt phaseCek 30 coreWMulti (1_000 + 100) (500 + 100)

      -- Core CekWitnessControl (single-exec ncOneExec, cursor 0 -> HaltSuccess to ValueAndMint)
      coreSpecOne = coreSpecMulti {ckNatCtrl = ncOneExec}
      coreWOne = encodeCekWitnessModel coreSpecOne
      corePreOne = mkCekState nt phaseCek 30 coreWOne (1_000 + 100) (500 + 100)

      armWitComputeErr = Constr 6 [] -- ComputeError -> group 0
      armWitHashCompute = blake2b256 (serialiseDataBS armWitComputeErr)

      -- Arm script hashes list (14 groups 0..13) & hop counts list
      armHashesList =
        [ B (case i of 0 -> armHash0; 11 -> armHash11; 13 -> armHash13; _ -> h28 (0xd0 + fromIntegral i))
        | i <- [0 :: Int .. 13]
        ]
      armHopsList = [I (if i == 0 then 1 else 2) | i <- [0 :: Int .. 13]]

      coreSettleParams = [B awardH, List armHopsList, B threadPolicy]
      coreStepParams = [List armHashesList, B threadPolicy]

      -- Settle helper
      mkSettleFixture preS workW mPost postS armWit grp prog =
        let trans = transitionD workW (cekStateD postS)
            preMD = machineStateD mPre0
            postMD = machineStateD mPost
            aux = Constr 12 [Constr 0 [preMD, postMD, armWit]]
            resS = resolutionStateD (cekStateD preS) opHighOther (hashCekState postS)
            prepS = preparedStateD resS (hashOneStepEvidence trans aux)
            bound =
              coreBoundD
                CoreBoundSpec
                  { cbPrepared = prepS
                  , cbPre = preMD
                  , cbPost = postMD
                  , cbWitnessHash = blake2b256 (serialiseDataBS armWit)
                  , cbArm = 6
                  , cbGroup = grp
                  , cbProgress = prog
                  , cbFacts = Constr 0 []
                  }
            inDat = Just (stepDatumD proverVkh (Just bound))
            outDat = Just (stepDatumD proverVkh (Just winningStateD))
            act = settleActionD 0 0 trans armWit
         in (inDat, outDat, act, trans)

      -- 6a: Continuing step (mode 0, within budget -> Cek with updated active_state_hash)
      contNextW = encodeCekWitnessModel (coreSpecMulti {ckActiveHash = hashMachineStateModel mPostCont})
      contPostS = mkCekState nt phaseCek 31 contNextW (1_000 + 16_100) (500 + 200)
      (settleContIn, settleContOut, settleContAct, settleContTrans) =
        mkSettleFixture corePreMulti coreWMulti mPostCont contPostS armWitComputeErr 0 1

      -- 6b: HaltSuccess advancing cursor (0 -> 1 < 4 -> Cek with reset active_state_hash)
      haltNextW =
        encodeCekWitnessModel
          (mkSelSpec baseNc 1 (1_000 + 20_000) (500 + 300))
      haltPostS = mkCekState nt phaseCek 31 haltNextW (1_000 + 20_000) (500 + 300)
      (settleHaltIn, settleHaltOut, settleHaltAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostHaltOk haltPostS armWitComputeErr 0 1

      -- 6c: Final HaltSuccess (0 -> 1 == 1 -> ValueAndMint)
      haltFinalPostS = mkCekState nt phaseValueAndMint 31 (encodeValueAndMintWitnessModel ncOneExec) (1_000 + 20_000) (500 + 300)
      (settleFinalIn, settleFinalOut, settleFinalAct, _) =
        mkSettleFixture corePreOne coreWOne mPostHaltOk haltFinalPostS armWitComputeErr 0 1

      -- 6d: HaltError -> PlutusExecutionFailed(0, 1)
      errPostS = mkCekRejectPost corePreMulti (Constr 41 [I 0, I 1]) (1_000 + 16_100) (500 + 200)
      (settleErrIn, settleErrOut, settleErrAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostHaltErr errPostS armWitComputeErr 0 1

      -- 6e: CPU budget exceeded (even with mode = HaltSuccess) -> PlutusExecutionFailed(0, 1)
      cpuOverPostS = mkCekRejectPost corePreMulti (Constr 41 [I 0, I 1]) (1_000 + 100_001) (500 + 300)
      (settleCpuOverIn, settleCpuOverOut, settleCpuOverAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostCpuOver cpuOverPostS armWitComputeErr 0 1

      -- 6f: Memory budget exceeded -> PlutusExecutionFailed(0, 1)
      memOverPostS = mkCekRejectPost corePreMulti (Constr 41 [I 0, I 1]) (1_000 + 20_000) (500 + 50_001)
      (settleMemOverIn, settleMemOverOut, settleMemOverAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostMemOver memOverPostS armWitComputeErr 0 1

      -- 6g: Progress mismatch (0 /= 1)
      (settleBadProgIn, settleBadProgOut, settleBadProgAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostCont contPostS armWitComputeErr 0 0

      -- 6h: Wrong claimed_successor.execution_cpu
      contBadCpuPostS = contPostS {csExecCpu = 1_000 + 16_101}
      (settleBadCpuIn, settleBadCpuOut, settleBadCpuAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostCont contBadCpuPostS armWitComputeErr 0 1

      -- 6i: Out-of-bounds group (14)
      (settleBadGrpIn, settleBadGrpOut, settleBadGrpAct, _) =
        mkSettleFixture corePreMulti coreWMulti mPostCont contPostS armWitComputeErr 14 1

      -- 7. cek_core_step_semantic_v1 fixtures --------------------------------
      mkCoreStepFixture preS workW mPre mPost armWit armTag grp =
        let preMD = machineStateD mPre
            postMD = machineStateD mPost
            stepD = Constr 0 [preMD, postMD, armWit]
            aux = Constr 12 [stepD]
            trans = transitionD workW (cekStateD contPostS)
            resS = resolutionStateD (cekStateD preS) opHighOther (hashCekState contPostS)
            prepS = preparedStateD resS (hashOneStepEvidence trans aux)
            inDat = Just (stepDatumD proverVkh (Just prepS))
            outBound =
              coreBoundD
                CoreBoundSpec
                  { cbPrepared = prepS
                  , cbPre = preMD
                  , cbPost = postMD
                  , cbWitnessHash = blake2b256 (serialiseDataBS armWit)
                  , cbArm = armTag
                  , cbGroup = grp
                  , cbProgress = 0
                  , cbFacts = Constr 0 []
                  }
            outDat = Just (stepDatumD proverVkh (Just outBound))
            act = verifyCoreStepActionD 0 0 trans stepD
         in (inDat, outDat, act, prepS, preMD, postMD)

      -- 7a: ComputeError (mode 0, arm 6 -> group 0)
      (cs0In, cs0Out, cs0Act, cs0Prep, cs0PreMD, cs0PostMD) =
        mkCoreStepFixture corePreMulti coreWMulti mPre0 mPostCont armWitComputeErr 6 0

      -- 7b: Return case-constant (mode 1, arm 41 -> group 11)
      mPreRet = mPre0 {msMode = 1}
      coreSpecRet = coreSpecMulti {ckActiveHash = hashMachineStateModel mPreRet}
      coreWRet = encodeCekWitnessModel coreSpecRet
      corePreRet = mkCekState nt phaseCek 30 coreWRet (1_000 + 100) (500 + 100)
      (cs11In, cs11Out, cs11Act, _, _, _) =
        mkCoreStepFixture corePreRet coreWRet mPreRet mPostCont (Constr 41 []) 41 11

      -- 7c: Builtin PV11 (mode 3, arm 30 with tag 90 -> group 13)
      mPreBi = mPre0 {msMode = 3}
      coreSpecBi = coreSpecMulti {ckActiveHash = hashMachineStateModel mPreBi}
      coreWBi = encodeCekWitnessModel coreSpecBi
      corePreBi = mkCekState nt phaseCek 30 coreWBi (1_000 + 100) (500 + 100)
      (cs13In, cs13Out, cs13Act, _, _, _) =
        mkCoreStepFixture corePreBi coreWBi mPreBi mPostCont (Constr 30 [I 90, I 0, I 0]) 30 13

      -- 7d: active_state_hash mismatch
      coreSpecBadHash = coreSpecMulti {ckActiveHash = h32 0xdd}
      coreWBadHash = encodeCekWitnessModel coreSpecBadHash
      corePreBadHash = mkCekState nt phaseCek 30 coreWBadHash (1_000 + 100) (500 + 100)
      (csBadHashIn, csBadHashOut, csBadHashAct, _, _, _) =
        mkCoreStepFixture corePreBadHash coreWBadHash mPre0 mPostCont armWitComputeErr 6 0

      -- 7e: pre.execution_cpu mismatch
      corePreBadCpu = mkCekState nt phaseCek 30 coreWMulti (1_000 + 101) (500 + 100)
      (csBadCpuIn, csBadCpuOut, csBadCpuAct, _, _, _) =
        mkCoreStepFixture corePreBadCpu coreWMulti mPre0 mPostCont armWitComputeErr 6 0

      -- 7f: execution_index mismatch between pre and post
      (csBadIdxIn, csBadIdxOut, csBadIdxAct, _, _, _) =
        mkCoreStepFixture corePreMulti coreWMulti mPre0 (mPostCont {msExecIdx = 1}) armWitComputeErr 6 0

      -- 7g: malformed machine_post (mode 9)
      (csBadModeIn, csBadModeOut, csBadModeAct, _, _, _) =
        mkCoreStepFixture corePreMulti coreWMulti mPre0 (mPostCont {msMode = 9}) armWitComputeErr 6 0

      -- 7h: non-empty context_control_cbor
      coreSpecNonEmptyCtx = coreSpecMulti {ckCtxCtrl = "\x01"}
      coreWNonEmptyCtx = encodeCekWitnessModel coreSpecNonEmptyCtx
      corePreNonEmptyCtx = mkCekState nt phaseCek 30 coreWNonEmptyCtx (1_000 + 100) (500 + 100)
      (csBadCtxIn, csBadCtxOut, csBadCtxAct, _, _, _) =
        mkCoreStepFixture corePreNonEmptyCtx coreWNonEmptyCtx mPre0 mPostCont armWitComputeErr 6 0

      -- 7i: execution_cpu_limit == 0
      coreSpecZeroLim = coreSpecMulti {ckCpuLim = 0}
      coreWZeroLim = encodeCekWitnessModel coreSpecZeroLim
      corePreZeroLim = mkCekState nt phaseCek 30 coreWZeroLim (1_000 + 100) (500 + 100)
      (csZeroLimIn, csZeroLimOut, csZeroLimAct, _, _, _) =
        mkCoreStepFixture corePreZeroLim coreWZeroLim mPre0 mPostCont armWitComputeErr 6 0

      -- 7j: wrong output CoreBound (progress = 1 instead of 0)
      csBadOutBound =
        Just
          ( stepDatumD
              proverVkh
              ( Just
                  ( coreBoundD
                      CoreBoundSpec
                        { cbPrepared = cs0Prep
                        , cbPre = cs0PreMD
                        , cbPost = cs0PostMD
                        , cbWitnessHash = armWitHashCompute
                        , cbArm = 6
                        , cbGroup = 0
                        , cbProgress = 1
                        , cbFacts = Constr 0 []
                        }
                  )
              )
          )

      p = "fraud_proofs/validation_trace/"
   in testGroup
        "CEK remaining 7 validators (14 handlers)"
        [ -- 1. cek_v1.main
          checkSpend
            ledger
            (p <> "cek_v1.main")
            cekV1Params
            [ spendCase cekV1Params "accepts PrepareSelected for Cek resolver 0" Accept (cekV1GoodTx 0 res0H)
            , spendCase cekV1Params "accepts PrepareSelected for Cek resolver 1" Accept (cekV1GoodTx 1 res1H)
            , spendCase cekV1Params "rejects wrong phase (NativeScripts != Cek)" Reject $
                mkSpendTx wrongPhaseInDat res0H wrongPhaseOutDat (continueR (cekV1Action 0)) 5_000_000 5_000_000 200_000 [proverVkh] [] []
            , spendCase cekV1Params "rejects claimed_successor != challenger_high_state_hash" Reject $
                mkSpendTx wrongChalInDat res0H wrongChalOutDat (continueR (cekV1Action 0)) 5_000_000 5_000_000 200_000 [proverVkh] [] []
            , spendCase cekV1Params "rejects missing prover signature" Reject $
                mkSpendTx cekV1InDat res0H cekV1OutDat (continueR (cekV1Action 0)) 5_000_000 5_000_000 200_000 [] [] []
            , spendCase cekV1Params "rejects out-of-range semantic_resolver_index" Reject (cekV1GoodTx 2 res0H)
            , spendCase cekV1Params "D1: trailing field on PrepareSelected" shapeOnlyAction $
                mkSpendTx cekV1InDat res0H cekV1OutDat (continueR (addTrailingField (cekV1Action 0))) 5_000_000 5_000_000 200_000 [proverVkh] [] []
            , spendCase cekV1Params "D2: same-name sibling thread refused" d2Defect $
                mkSpendTx cekV1InDat res0H cekV1OutDat (continueR (cekV1Action 0)) 5_000_000 5_000_000 200_000 [proverVkh] [siblingIn] []
            ]
        , -- 2. cek_finish_semantic_v1.main
          checkSpend
            ledger
            (p <> "cek_finish_semantic_v1.main")
            finParams
            [ spendCase finParams "accepts 0 executions finish -> ValueAndMint" Accept $
                mkFinTxExact finPre0 finPost0 finTrans0 (continueR (verifyFinishActionD 0 0 finTrans0))
            , spendCase finParams "accepts 1 completed execution finish -> ValueAndMint" Accept $
                mkFinTx finPre1 finTrans1 (continueR (verifyFinishActionD 0 0 finTrans1))
            , spendCase finParams "rejects execution_cursor < execution_count" Reject $
                mkFinTx finBadCurPre finBadCurTrans (continueR (verifyFinishActionD 0 0 finBadCurTrans))
            , spendCase finParams "rejects non-empty active_state_hash" Reject $
                mkFinTx finBadActivePre finBadActiveTrans (continueR (verifyFinishActionD 0 0 finBadActiveTrans))
            , spendCase finParams "rejects non-zero execution_cpu_limit" Reject $
                mkFinTx finBadLimPre finBadLimTrans (continueR (verifyFinishActionD 0 0 finBadLimTrans))
            , spendCase finParams "rejects wrong claimed_successor phase (Cek != ValueAndMint)" Reject $
                mkFinTxExact finPre1 finBadPhasePost finBadPhaseTrans (continueR (verifyFinishActionD 0 0 finBadPhaseTrans))
            , spendCase finParams "rejects Cancel redeemer" Reject $
                mkFinTx finPre1 finTrans1 cancelR
            , spendCase finParams "D1: trailing field on VerifyFinish" shapeOnlyAction $
                mkFinTx finPre1 finTrans1 (continueR (addTrailingField (verifyFinishActionD 0 0 finTrans1)))
            , spendCase finParams "D2: same-name sibling thread refused" d2Defect $
                let resS = resolutionStateD (cekStateD finPre1) opHighOther (hashCekState finPost1)
                    inD = Just (stepDatumD proverVkh (Just (preparedStateD resS (hashOneStepEvidence finTrans1 noAuxD))))
                    outD = Just (stepDatumD proverVkh (Just winningStateD))
                 in mkSpendTx inD awardH outD (continueR (verifyFinishActionD 0 0 finTrans1)) 5_000_000 5_000_000 200_000 [] [siblingIn] []
            ]
        , -- 3. cek_execution_selection_semantic_v1.main
          checkSpend
            ledger
            (p <> "cek_execution_selection_semantic_v1.main")
            selSpendParams
            [ spendCase selSpendParams "accepts valid selection dispatch with both yields" Accept selSpendGoodTx
            , spendCase selSpendParams "rejects missing authenticate yield withdrawal" Reject $
                mkSelSpendTx selInDat0 (continueR selActGood) [] [authRefIn, succRefIn] [(succCred, 0)] [(Rewarding succCred, Constr 0 [])]
            , spendCase selSpendParams "rejects missing successor yield withdrawal" Reject $
                mkSelSpendTx selInDat0 (continueR selActGood) [] [authRefIn, succRefIn] [(authCred, 0)] [(Rewarding authCred, Constr 0 [])]
            , spendCase selSpendParams "rejects 1 yield index (needs 2)" Reject $
                mkSelSpendTx selInDat0 (continueR (verifySelectionActionD 0 0 selTrans0 auxNat0 [0] (-1))) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "rejects 3 yield indices (needs 2)" Reject $
                mkSelSpendTx selInDat0 (continueR (verifySelectionActionD 0 0 selTrans0 auxNat0 [0, 1, 0] (-1))) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "rejects finish state (cursor == count)" Reject $
                mkSelSpendTx selBadCurIn (continueR selBadCurAct) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "rejects non-empty program_script_hash" Reject $
                mkSelSpendTx selBadProgIn (continueR selBadProgAct) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "rejects non-zero execution_cpu_limit" Reject $
                mkSelSpendTx selBadLimIn (continueR selBadLimAct) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "rejects evidence hash mismatch" Reject $
                mkSelSpendTx selInDat0 (continueR (verifySelectionActionD 0 0 selTrans0 noAuxD [0, 1] (-1))) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "D1: trailing field on VerifyExecutionSelection" shapeOnlyAction $
                mkSelSpendTx selInDat0 (continueR (addTrailingField selActGood)) [] [authRefIn, succRefIn] bothWdrls bothReds
            , spendCase selSpendParams "D2: same-name sibling thread refused" d2Defect $
                mkSelSpendTx selInDat0 (continueR selActGood) [siblingIn] [authRefIn, succRefIn] bothWdrls bothReds
            ]
        , -- 4. cek_execution_selection_yields.authenticate
          checkWithdraw
            ledger
            (p <> "cek_execution_selection_yields.authenticate")
            authYieldParams
            [ rewardCase authYieldParams "accepts inline Native script (origin 0, lang 0, field 6)" Accept (mkAuthTx selTrans0 auxNat0)
            , rewardCase authYieldParams "accepts reference PlutusV3 script (origin 1, lang 3, field 2)" Accept (mkAuthTx selTrans1 auxV3Recv1)
            , rewardCase authYieldParams "accepts inline MidgardV1 script (origin 0, lang 128, field 6)" Accept (mkAuthTx selTrans2 auxMidRecv2)
            , rewardCase authYieldParams "rejects execution_index /= execution_cursor" Reject (mkAuthTx selTrans1 auxNat0)
            , rewardCase authYieldParams "rejects header language_tag mismatch" Reject (mkAuthTx selTrans0 auxBadLang)
            , rewardCase authYieldParams "rejects wrong first_chunk_proof field_index" Reject (mkAuthTx selTrans0 auxWrongField)
            , rewardCase authYieldParams "rejects bad execution Merkle siblings" Reject (mkAuthTx selTrans0 auxBadExecSib)
            , rewardCase authYieldParams "rejects bad script_item_commitment" Reject (mkAuthTx selTrans0 auxBadComm)
            , rewardCase authYieldParams "rejects duplicate dispatcher inputs" Reject $
                let act = verifySelectionActionD 0 0 selTrans0 auxNat0 [0, 1] (-1)
                 in mkSelYieldTx [(ownRef, dispH, selInDat0, continueR act), (otherRef, dispH, selInDat0, continueR act)] []
            , rewardCase authYieldParams "rejects non-dispatcher input" Reject $
                let act = verifySelectionActionD 0 0 selTrans0 auxNat0 [0, 1] (-1)
                 in mkSelYieldTx [(ownRef, h28 0xee, selInDat0, continueR act)] []
            ]
        , -- 5. cek_execution_selection_yields.successor
          checkWithdraw
            ledger
            (p <> "cek_execution_selection_yields.successor")
            succYieldParams
            [ rewardCase succYieldParams "accepts native selection advancing cursor -> Cek" Accept $
                mkSuccTx selPre0 selTrans0 auxNat0 (-1) []
            , rewardCase succYieldParams "accepts final native selection -> ValueAndMint" Accept $
                mkSuccTx selOnePre selOneTrans auxNat0OneExec (-1) []
            , rewardCase succYieldParams "accepts PlutusV3 receive -> ReceivePurposePlutusV3Forbidden" Accept $
                mkSuccTx selV3RecvPre selV3RecvTrans auxV3Recv1 (-1) []
            , rewardCase succYieldParams "accepts PlutusV3 spend Decoded -> stage-0 CekContext" Accept $
                mkSuccTx selV3SpendPre selV3SpendTrans auxV3Spend3 0 [recV3Good]
            , rewardCase succYieldParams "accepts MidgardV1 receive Decoded -> stage-0 CekContext" Accept $
                mkSuccTx selMidPre selMidTrans auxMidRecv2 0 [recMidGood]
            , rewardCase succYieldParams "accepts Decoded phase2_class 5 -> PlutusExecutionFailed" Accept $
                mkSuccTx selV3SpendPre selV3FailTrans auxV3Spend3 0 [recV3Phase2Fail]
            , rewardCase succYieldParams "rejects native with non-empty redeemer_leaf" Reject $
                mkSuccTx selPre0 selTrans0 auxNatBadRed (-1) []
            , rewardCase succYieldParams "rejects Plutus selection with record_ref_idx = -1" Reject $
                mkSuccTx selV3SpendPre selV3SpendTrans auxV3Spend3 (-1) []
            , rewardCase succYieldParams "rejects Plutus selection with Refused record" Reject $
                mkSuccTx selV3SpendPre selV3SpendTrans auxV3Spend3 0 [recV3Refused]
            , rewardCase succYieldParams "rejects record script_hash mismatch" Reject $
                mkSuccTx selV3SpendPre selV3SpendTrans auxV3Spend3 0 [recV3WrongHash]
            , rewardCase succYieldParams "rejects record ref missing script_decode token" Reject $
                mkSuccTx selV3SpendPre selV3SpendTrans auxV3Spend3 0 [recV3NoToken]
            , rewardCase succYieldParams "rejects duplicate dispatcher inputs" Reject $
                let resS = resolutionStateD (cekStateD selPre0) opHighOther opHighOther
                    prepS = preparedStateD resS (hashOneStepEvidence selTrans0 auxNat0)
                    inD = Just (stepDatumD proverVkh (Just prepS))
                    act = verifySelectionActionD 0 0 selTrans0 auxNat0 [0, 1] (-1)
                 in mkSelYieldTx [(ownRef, dispH, inD, continueR act), (otherRef, dispH, inD, continueR act)] []
            ]
        , -- 6. cek_core_settle.main
          checkSpend
            ledger
            (p <> "cek_core_settle.main")
            coreSettleParams
            [ spendCase coreSettleParams "accepts continuing step -> Cek with updated active_state_hash" Accept $
                mkCoreSpendTx settleContIn awardH settleContOut (continueR settleContAct) [] []
            , spendCase coreSettleParams "accepts HaltSuccess advancing cursor -> Cek" Accept $
                mkCoreSpendTx settleHaltIn awardH settleHaltOut (continueR settleHaltAct) [] []
            , spendCase coreSettleParams "accepts final HaltSuccess -> ValueAndMint" Accept $
                mkCoreSpendTx settleFinalIn awardH settleFinalOut (continueR settleFinalAct) [] []
            , spendCase coreSettleParams "accepts HaltError -> PlutusExecutionFailed" Accept $
                mkCoreSpendTx settleErrIn awardH settleErrOut (continueR settleErrAct) [] []
            , spendCase coreSettleParams "accepts CPU budget exceeded -> PlutusExecutionFailed" Accept $
                mkCoreSpendTx settleCpuOverIn awardH settleCpuOverOut (continueR settleCpuOverAct) [] []
            , spendCase coreSettleParams "accepts memory budget exceeded -> PlutusExecutionFailed" Accept $
                mkCoreSpendTx settleMemOverIn awardH settleMemOverOut (continueR settleMemOverAct) [] []
            , spendCase coreSettleParams "rejects progress /= arm_hop_counts[group]" Reject $
                mkCoreSpendTx settleBadProgIn awardH settleBadProgOut (continueR settleBadProgAct) [] []
            , spendCase coreSettleParams "rejects unbound witness" Reject $
                mkCoreSpendTx settleContIn awardH settleContOut (continueR (settleActionD 0 0 settleContTrans (Constr 7 [I 0]))) [] []
            , spendCase coreSettleParams "rejects wrong claimed_successor.execution_cpu" Reject $
                mkCoreSpendTx settleBadCpuIn awardH settleBadCpuOut (continueR settleBadCpuAct) [] []
            , spendCase coreSettleParams "rejects out-of-bounds group" Reject $
                mkCoreSpendTx settleBadGrpIn awardH settleBadGrpOut (continueR settleBadGrpAct) [] []
            , spendCase coreSettleParams "D1: trailing field on Settle" shapeOnlyAction $
                mkCoreSpendTx settleContIn awardH settleContOut (continueR (addTrailingField settleContAct)) [] []
            , spendCase coreSettleParams "D2: same-name sibling thread refused" d2Defect $
                mkCoreSpendTx settleContIn awardH settleContOut (continueR settleContAct) [] [siblingIn]
            ]
        , -- 7. cek_core_step_semantic_v1.main
          checkSpend
            ledger
            (p <> "cek_core_step_semantic_v1.main")
            coreStepParams
            [ spendCase coreStepParams "accepts ComputeError (mode 0, arm 6 -> group 0)" Accept $
                mkCoreSpendTx cs0In armHash0 cs0Out (continueR cs0Act) [proverVkh] []
            , spendCase coreStepParams "accepts Return case-constant (mode 1, arm 41 -> group 11)" Accept $
                mkCoreSpendTx cs11In armHash11 cs11Out (continueR cs11Act) [proverVkh] []
            , spendCase coreStepParams "accepts Builtin PV11 (mode 3, arm 30 tag 90 -> group 13)" Accept $
                mkCoreSpendTx cs13In armHash13 cs13Out (continueR cs13Act) [proverVkh] []
            , spendCase coreStepParams "rejects missing prover signature (ProverOnly)" Reject $
                mkCoreSpendTx cs0In armHash0 cs0Out (continueR cs0Act) [] []
            , spendCase coreStepParams "rejects active_state_hash mismatch" Reject $
                mkCoreSpendTx csBadHashIn armHash0 csBadHashOut (continueR csBadHashAct) [proverVkh] []
            , spendCase coreStepParams "rejects pre.execution_cpu mismatch" Reject $
                mkCoreSpendTx csBadCpuIn armHash0 csBadCpuOut (continueR csBadCpuAct) [proverVkh] []
            , spendCase coreStepParams "rejects machine_pre.execution_index /= machine_post.execution_index" Reject $
                mkCoreSpendTx csBadIdxIn armHash0 csBadIdxOut (continueR csBadIdxAct) [proverVkh] []
            , spendCase coreStepParams "rejects malformed machine_post (mode 9)" Reject $
                mkCoreSpendTx csBadModeIn armHash0 csBadModeOut (continueR csBadModeAct) [proverVkh] []
            , spendCase coreStepParams "rejects non-empty context_control_cbor" Reject $
                mkCoreSpendTx csBadCtxIn armHash0 csBadCtxOut (continueR csBadCtxAct) [proverVkh] []
            , spendCase coreStepParams "rejects execution_cpu_limit == 0" Reject $
                mkCoreSpendTx csZeroLimIn armHash0 csZeroLimOut (continueR csZeroLimAct) [proverVkh] []
            , spendCase coreStepParams "rejects wrong output CoreBound (progress = 1)" Reject $
                mkCoreSpendTx cs0In armHash0 csBadOutBound (continueR cs0Act) [proverVkh] []
            , spendCase coreStepParams "D1: trailing field on VerifyCoreStep" shapeOnlyAction $
                mkCoreSpendTx cs0In armHash0 cs0Out (continueR (addTrailingField cs0Act)) [proverVkh] []
            , spendCase coreStepParams "D2: same-name sibling thread refused" d2Defect $
                mkCoreSpendTx cs0In armHash0 cs0Out (continueR cs0Act) [proverVkh] [siblingIn]
            ]
        ]

lengthC :: ByteString -> Int
lengthC = BS.length
