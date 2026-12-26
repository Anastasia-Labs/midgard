{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P088 (5 validation-trace @script_integrity@
validators, `.spend` + `.else`):

* @fraud_proofs/validation_trace/script_integrity_v1.main@
* @fraud_proofs/validation_trace/script_integrity_authentication_semantic_v1.main@
* @fraud_proofs/validation_trace/script_integrity_compact_semantic_v1.main@
* @fraud_proofs/validation_trace/script_integrity_witness_set_semantic_v1.main@
* @fraud_proofs/validation_trace/script_integrity_finalize_semantic_v1.main@
-}
module Validators.FaultProofs.ValidationTraceScriptIntegrity (tests) where

import Data.ByteString (ByteString)
import Kernels.VmSharedModel (
  NativeControlSpec (..),
  StateSpec (..),
  TxFixture (..),
  blake2b256,
  cborInt,
  defBytes,
  defaultCtxCbor,
  encodeCekWitnessModel,
  encodeScriptIntegrityW0,
  encodeScriptIntegrityW1,
  encodeScriptIntegrityW2,
  encodeScriptIntegrityW3,
  expectedScriptIntegrityHashModel,
  h28,
  h32,
  hashRejectionCode,
  hashValidationContext,
  hashWorkWitness,
  mkDefaultControl,
  mkTxFixture,
  noAuxD,
  serialiseDataBS,
  stateD,
  transitionD,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationMachine.ScriptIntegrity (reasonScriptIntegrityHashMismatch)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseCek,
  phaseCompactBinding,
  phaseScriptIntegrity,
  phaseTerminal,
  verdictPending,
  verdictRejected,
 )
import PlutusLedgerApi.V3 (
  Address (..),
  Credential (..),
  CurrencySymbol (..),
  Data (..),
  Datum (..),
  OutputDatum (..),
  PubKeyHash (..),
  ScriptHash (..),
  ScriptPurpose (..),
  TokenName (..),
  TxId (..),
  TxInInfo (..),
  TxOut (..),
  TxOutRef (..),
  dataToBuiltinData,
  toBuiltin,
 )
import Test.Tasty (TestTree, testGroup)
import Testing.Differential (Case (..), Expect (..), Ledger, differentialPort)
import Testing.Tx (Tx (..), adaValue, emptyTx, mintingContext, rewardingContext, spendingContext, value)

-- Shared identities & transaction helpers -------------------------------------

threadPolicy, proverVkh, resAuthH, resCompH, resWsH, resFinH, awardH, ownH :: ByteString
threadPolicy = h28 0xc1
proverVkh = h28 0xa1
resAuthH = h28 0xb1
resCompH = h28 0xb2
resWsH = h28 0xb3
resFinH = h28 0xb4
awardH = h28 0xb7
ownH = h28 0xbf

threadTokenName, priorRoot, opHighOther :: ByteString
threadTokenName = h32 0x77
priorRoot = h32 0xbb
opHighOther = h32 0x99

ownRef, otherRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0

hashState :: StateSpec -> ByteString
hashState s =
  blake2b256 $
    "MidgardValidationMachineStateV1\x8e\x01"
      <> defBytes (h32 0x11)
      <> defBytes s.stTxId
      <> defBytes s.stTxComm
      <> defBytes s.stCtxHash
      <> cborInt s.stSourceKind
      <> defBytes s.stPriorRoot
      <> cborInt s.stPhase
      <> cborInt s.stPc
      <> defBytes s.stWorkRoot
      <> cborInt 1_000_000_000
      <> cborInt 10_000_000
      <> cborInt s.stVerdict
      <> defBytes s.stRejHash

hashOneStepEvidence :: Data -> Data -> ByteString
hashOneStepEvidence trans aux =
  blake2b256 ("MidgardValidationOneStepEvidenceV1" <> serialiseDataBS (List [trans, aux]))

encodeTerminalRejW :: Data -> ByteString -> ByteString
encodeTerminalRejW reason pr =
  "\x84\x02" <> serialiseDataBS reason <> defBytes pr <> "\x41\x80"

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mState = Constr 0 [B prover, maybe (Constr 1 []) (\s -> Constr 0 [s]) mState]

resolutionStateD :: Data -> ByteString -> ByteString -> Data
resolutionStateD pre opHigh chalHigh = Constr 0 [I 1, pre, B opHigh, B chalHigh]

preparedStateD :: Data -> ByteString -> Data
preparedStateD res evHash = Constr 0 [I 1, res, B evHash]

winningStateD :: Data
winningStateD = Constr 0 [I 1]

mkOut :: ByteString -> Integer -> [(ByteString, ByteString, Integer)] -> Maybe Data -> TxOut
mkOut sh lov toks mDatum =
  TxOut
    { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin sh))) Nothing
    , txOutValue =
        if null toks
          then adaValue lov
          else value lov [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin n), q) | (p, n, q) <- toks]
    , txOutDatum = maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData) mDatum
    , txOutReferenceScript = Nothing
    }

mkSpendTx ::
  Maybe Data ->
  ByteString ->
  Maybe Data ->
  Data ->
  Integer ->
  Integer ->
  Integer ->
  [ByteString] ->
  [TxInInfo] ->
  Tx
mkSpendTx inDat outSh outDat red inLov outLov feeVal sigs extraIns =
  let ownIn = TxInInfo ownRef (mkOut ownH inLov [(threadPolicy, threadTokenName, 1)] inDat)
      contOut = mkOut outSh outLov [(threadPolicy, threadTokenName, 1)] outDat
   in emptyTx
        { inputs = ownIn : extraIns
        , outputs = [contOut]
        , fee = feeVal
        , signatories = PubKeyHash . toBuiltin <$> sigs
        , redeemers = [(Spending ownRef, red)]
        }

spendCase :: [Data] -> String -> Expect -> Tx -> Case
spendCase ps label expect tx =
  Case
    { name = label
    , params = ps
    , scriptContext = spendingContext tx ownRef
    , expect
    }

elseCases :: [Data] -> [Case]
elseCases ps =
  let mCs = CurrencySymbol (toBuiltin threadPolicy)
      rCred = ScriptCredential (ScriptHash (toBuiltin ownH))
   in [ Case "else: minting rejected" ps (mintingContext emptyTx {redeemers = [(Minting mCs, I 0)]} mCs) Reject
      , Case "else: rewarding rejected" ps (rewardingContext emptyTx {redeemers = [(Rewarding rCred, I 0)]} rCred) Reject
      ]

siblingIn :: TxInInfo
siblingIn = TxInInfo otherRef (mkOut ownH 2_000_000 [(threadPolicy, threadTokenName, 1)] Nothing)

d2Defect :: Expect
d2Defect =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

shapeOnlyAction :: Expect
shapeOnlyAction =
  ShapeOnly
    "D1: unread trailing field on single-constructor action changes no decision and reaches no output"

-- ScriptIntegrity stage transition fixtures (stages 0..3) ---------------------

ctxHash :: ByteString
ctxHash = hashValidationContext defaultCtxCbor

txOk :: TxFixture
txOk = mkTxFixture 0 [] Nothing

txMismatch :: TxFixture
txMismatch = mkTxFixture 0 [] (Just (h32 0xde))

txBitmap0 :: TxFixture
txBitmap0 = mkTxFixture 0 [] (Just (expectedScriptIntegrityHashModel (mkTxFixture 0 [] Nothing).fxRedeemerWitsHash 0))

ctrlOk, ctrlMismatch, ctrlBitmap0 :: NativeControlSpec
ctrlOk = mkDefaultControl txOk
ctrlMismatch = mkDefaultControl txMismatch
ctrlBitmap0 = (mkDefaultControl txBitmap0) {ncLanguageBitmap = 0}

mkSiState :: TxFixture -> Integer -> Integer -> ByteString -> StateSpec
mkSiState fx phase pc w =
  StateSpec
    { stTxId = fx.fxTxId
    , stTxComm = fx.fxTxComm
    , stCtxHash = ctxHash
    , stSourceKind = fx.fxSourceKind
    , stPriorRoot = priorRoot
    , stPhase = phase
    , stPc = pc
    , stWorkRoot = hashWorkWitness phase pc w
    , stVerdict = verdictPending
    , stRejHash = noRejectionCodeHash
    }

stage0Pair :: (StateSpec, StateSpec, Data)
stage0Pair =
  let w0 = encodeScriptIntegrityW0 ctrlOk
      w1 = encodeScriptIntegrityW1 ctrlOk
      pre = mkSiState txOk phaseScriptIntegrity 50 w0
      post = mkSiState txOk phaseScriptIntegrity 51 w1
   in (pre, post, transitionD w0 (stateD post))

stage1Pair :: (StateSpec, StateSpec, Data)
stage1Pair =
  let w1 = encodeScriptIntegrityW1 ctrlOk
      w2 = encodeScriptIntegrityW2 ctrlOk txOk.fxScriptIntegrityHash txOk.fxWitnessSetHash
      pre = mkSiState txOk phaseScriptIntegrity 51 w1
      post = mkSiState txOk phaseScriptIntegrity 52 w2
   in (pre, post, transitionD w1 (stateD post))

stage2Pair :: (StateSpec, StateSpec, Data)
stage2Pair =
  let w2 = encodeScriptIntegrityW2 ctrlOk txOk.fxScriptIntegrityHash txOk.fxWitnessSetHash
      w3 = encodeScriptIntegrityW3 ctrlOk txOk.fxScriptIntegrityHash txOk.fxRedeemerWitsHash
      pre = mkSiState txOk phaseScriptIntegrity 52 w2
      post = mkSiState txOk phaseScriptIntegrity 53 w3
   in (pre, post, transitionD w2 (stateD post))

stage3MatchPair :: TxFixture -> NativeControlSpec -> (StateSpec, StateSpec, Data)
stage3MatchPair fx ctrl =
  let w3 = encodeScriptIntegrityW3 ctrl fx.fxScriptIntegrityHash fx.fxRedeemerWitsHash
      wCek = encodeCekWitnessModel ctrl "" 0 0 0 "" 0 0 "" (-1) (-1)
      pre = mkSiState fx phaseScriptIntegrity 53 w3
      post = mkSiState fx phaseCek 54 wCek
   in (pre, post, transitionD w3 (stateD post))

stage3MismatchPair :: (StateSpec, StateSpec, Data)
stage3MismatchPair =
  let w3 = encodeScriptIntegrityW3 ctrlMismatch txMismatch.fxScriptIntegrityHash txMismatch.fxRedeemerWitsHash
      reason = Constr reasonScriptIntegrityHashMismatch []
      wRej = encodeTerminalRejW reason priorRoot
      pre = mkSiState txMismatch phaseScriptIntegrity 53 w3
      post =
        pre
          { stPhase = phaseTerminal
          , stPc = 54
          , stWorkRoot = hashWorkWitness phaseTerminal 54 wRej
          , stVerdict = verdictRejected
          , stRejHash = hashRejectionCode reason
          }
   in (pre, post, transitionD w3 (stateD post))

-- 1. script_integrity_v1.main -------------------------------------------------

prepareParams :: [Data]
prepareParams = [List [B resAuthH, B resCompH, B resWsH, B resFinH], B threadPolicy]

prepareCases :: [Case]
prepareCases =
  let (pre0, post0, trans0) = stage0Pair
      res0 = resolutionStateD (stateD pre0) opHighOther (hashState post0)
      ev0 = hashOneStepEvidence trans0 noAuxD
      out0 = preparedStateD res0 ev0
      red resIdx = Constr 1 [Constr 0 [I 0, I 0, I resIdx, trans0, noAuxD]]
      txSel0 = mkSpendTx (Just (stepDatumD proverVkh (Just res0))) resAuthH (Just (stepDatumD proverVkh (Just out0))) (red 0) 2_000_000 1_800_000 200_000 [proverVkh] []
      txSel3 = mkSpendTx (Just (stepDatumD proverVkh (Just res0))) resFinH (Just (stepDatumD proverVkh (Just out0))) (red 3) 2_000_000 1_800_000 200_000 [proverVkh] []
      txOutOfRange = mkSpendTx (Just (stepDatumD proverVkh (Just res0))) resAuthH (Just (stepDatumD proverVkh (Just out0))) (red 4) 2_000_000 1_800_000 200_000 [proverVkh] []
      txNoSig = mkSpendTx (Just (stepDatumD proverVkh (Just res0))) resAuthH (Just (stepDatumD proverVkh (Just out0))) (red 0) 2_000_000 1_800_000 200_000 [] []
      txWrongPhase =
        let preBad = pre0 {stPhase = phaseCompactBinding}
            resBad = resolutionStateD (stateD preBad) opHighOther (hashState post0)
            outBad = preparedStateD resBad ev0
         in mkSpendTx (Just (stepDatumD proverVkh (Just resBad))) resAuthH (Just (stepDatumD proverVkh (Just outBad))) (red 0) 2_000_000 1_800_000 200_000 [proverVkh] []
      txD2 = mkSpendTx (Just (stepDatumD proverVkh (Just res0))) resAuthH (Just (stepDatumD proverVkh (Just out0))) (red 0) 2_000_000 2_000_000 200_000 [proverVkh] [siblingIn]
      redShape = Constr 1 [Constr 0 [I 0, I 0, I 0, trans0, noAuxD, I 99]]
      txShape = mkSpendTx (Just (stepDatumD proverVkh (Just res0))) resAuthH (Just (stepDatumD proverVkh (Just out0))) redShape 2_000_000 1_800_000 200_000 [proverVkh] []
   in [ spendCase prepareParams "selects resolver 0 (authentication) with ProverOnly sig" Accept txSel0
      , spendCase prepareParams "selects resolver 3 (finalize)" Accept txSel3
      , spendCase prepareParams "resolver index out of bounds refused" Reject txOutOfRange
      , spendCase prepareParams "missing prover signature refused" Reject txNoSig
      , spendCase prepareParams "wrong pre_state phase (CompactBinding) refused" Reject txWrongPhase
      , spendCase prepareParams "D1: trailing field on PrepareSelected action" shapeOnlyAction txShape
      , spendCase prepareParams "D2: sibling same-name thread spent alongside" d2Defect txD2
      ]

-- 2-5. script_integrity_*_semantic_v1.main ------------------------------------

semParams :: [Data]
semParams = [B awardH, B threadPolicy]

mkSemCase :: String -> Expect -> (StateSpec, StateSpec, Data) -> [TxInInfo] -> Case
mkSemCase label expect (pre, post, trans) extra =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
      red = Constr 1 [Constr 0 [I 0, I 0, trans]]
      inLov = 2_000_000
      outLov = if null extra then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace [] extra
   in spendCase semParams label expect tx

mkSemShapeCase :: (StateSpec, StateSpec, Data) -> Case
mkSemShapeCase (pre, post, trans) =
  let res = resolutionStateD (stateD pre) opHighOther (hashState post)
      prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
      red = Constr 1 [Constr 0 [I 0, I 0, trans, I 99]]
      tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 preprodTesting.maxDisputeMoveFeeLovelace [] []
   in spendCase semParams "D1: trailing field on Verify action" shapeOnlyAction tx

authSemCases :: [Case]
authSemCases =
  let (pre0, post0, trans0) = stage0Pair
      txWrongTarget =
        let res = resolutionStateD (stateD pre0) opHighOther (hashState post0)
            prep = preparedStateD res (hashOneStepEvidence trans0 noAuxD)
            red = Constr 1 [Constr 0 [I 0, I 0, trans0]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep))) resCompH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 200_000 [] []
   in [ mkSemCase "stage 0 auth -> stage 1 compact (Anyone, no sig)" Accept stage0Pair []
      , mkSemCase "stage 1 witness rejected by auth semantic" Reject stage1Pair []
      , spendCase semParams "wrong output script hash refused" Reject txWrongTarget
      , mkSemShapeCase stage0Pair
      , mkSemCase "D2: sibling same-name thread spent alongside" d2Defect stage0Pair [siblingIn]
      ]

compactSemCases :: [Case]
compactSemCases =
  [ mkSemCase "stage 1 compact -> stage 2 witness_set (Anyone, no sig)" Accept stage1Pair []
  , mkSemCase "stage 0 witness rejected by compact semantic" Reject stage0Pair []
  , mkSemCase "stage 2 witness rejected by compact semantic" Reject stage2Pair []
  , mkSemShapeCase stage1Pair
  , mkSemCase "D2: sibling same-name thread spent alongside" d2Defect stage1Pair [siblingIn]
  ]

wsSemCases :: [Case]
wsSemCases =
  let (pre2, post2, _) = stage2Pair
      badW2 = encodeScriptIntegrityW2 ctrlOk txOk.fxScriptIntegrityHash (h32 0xee)
      badPre = pre2 {stWorkRoot = hashWorkWitness phaseScriptIntegrity 52 badW2}
   in [ mkSemCase "stage 2 witness_set -> stage 3 finalize (Anyone, no sig)" Accept stage2Pair []
      , mkSemCase "stage 1 witness rejected by witness_set semantic" Reject stage1Pair []
      , mkSemCase "mismatched witness_set_hash rejected" Reject (badPre, post2, transitionD badW2 (stateD post2)) []
      , mkSemShapeCase stage2Pair
      , mkSemCase "D2: sibling same-name thread spent alongside" d2Defect stage2Pair [siblingIn]
      ]

finalizeSemCases :: [Case]
finalizeSemCases =
  let match1 = stage3MatchPair txOk ctrlOk
      match0 = stage3MatchPair txBitmap0 ctrlBitmap0
   in [ mkSemCase "stage 3 bitmap=1 matching hash -> Cek (Anyone, no sig)" Accept match1 []
      , mkSemCase "stage 3 bitmap=0 empty hash -> Cek" Accept match0 []
      , mkSemCase "stage 3 mismatched hash -> Rejected(ScriptIntegrityHashMismatch)" Accept stage3MismatchPair []
      , mkSemCase "stage 2 witness rejected by finalize semantic" Reject stage2Pair []
      , mkSemShapeCase match1
      , mkSemCase "D2: sibling same-name thread spent alongside" d2Defect match1 [siblingIn]
      ]

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation_trace script_integrity (P088)"
    [ diff "fraud_proofs/validation_trace/script_integrity_v1.main" prepareCases (elseCases prepareParams)
    , diff "fraud_proofs/validation_trace/script_integrity_authentication_semantic_v1.main" authSemCases (elseCases semParams)
    , diff "fraud_proofs/validation_trace/script_integrity_compact_semantic_v1.main" compactSemCases (elseCases semParams)
    , diff "fraud_proofs/validation_trace/script_integrity_witness_set_semantic_v1.main" wsSemCases (elseCases semParams)
    , diff "fraud_proofs/validation_trace/script_integrity_finalize_semantic_v1.main" finalizeSemCases (elseCases semParams)
    ]
  where
    diff title spCases elCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
