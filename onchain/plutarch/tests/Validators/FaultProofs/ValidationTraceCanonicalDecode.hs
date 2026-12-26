{-# LANGUAGE OverloadedStrings #-}

{- | Differential test suite for P087 (7 validation-trace @canonical_decode@
validators, `.spend` + `.else`):

* @fraud_proofs/validation_trace/canonical_decode_v1.main@
* @fraud_proofs/validation_trace/canonical_decode_empty_semantic_v1.main@
* @fraud_proofs/validation_trace/canonical_decode_item_semantic_v1.main@
* @fraud_proofs/validation_trace/canonical_decode_item_source_v1.main@
* @fraud_proofs/validation_trace/canonical_decode_item_observe_v1.main@
* @fraud_proofs/validation_trace/canonical_decode_item_proof_v1.main@
* @fraud_proofs/validation_trace/canonical_decode_item_settlement_v1.main@
-}
module Validators.FaultProofs.ValidationTraceCanonicalDecode (tests) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Kernels.NativeTxSupport (inlineC)
import Kernels.VmDecodeModel (
  F (..),
  StateSpec (..),
  TxFixture (..),
  blake2b256,
  canonicalArgHeaderSize,
  cborInt,
  certRouteD,
  defBytes,
  defaultCtxCbor,
  encodeCompactBindingW,
  encodeFieldScanW,
  encodeTerminalRejW,
  f0,
  f0BadOrder,
  f2,
  f2Many,
  f5,
  f5WithEmpty,
  f7,
  fCount,
  fTotal,
  fieldItemEncodedLen,
  grammarCertIn,
  grammarCompleteD,
  grammarH,
  h28,
  h32,
  hashRejectionCode,
  hashValidationContext,
  hashWorkWitness,
  mkTxFixture,
  noAuxD,
  observationD,
  preparedStateD,
  proofD,
  resolutionStateD,
  serialiseDataBS,
  sourceD,
  stateD,
  transitionD,
  walkRouteD,
 )
import Midgard.Env (Env (..), preprodTesting)
import Midgard.FaultProof.ValidationTrace.Core (
  noRejectionCodeHash,
  phaseCanonicalDecode,
  phaseCompactBinding,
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

-- Shared hashes, datums & tx builders -----------------------------------------

threadPolicy, proverVkh, otherVkh :: ByteString
threadPolicy = h28 0xc1
proverVkh = h28 0xa1
otherVkh = h28 0xa2

emptySemH, itemSemH, sourceBinderH, observerH, proofVerH, succVerH, awardH, proofItemH, preimageCertPol, grammarCertPol, ownH :: ByteString
emptySemH = h28 0xb1
itemSemH = h28 0xb2
sourceBinderH = h28 0xb3
observerH = h28 0xb4
proofVerH = h28 0xb5
succVerH = h28 0xb6
awardH = h28 0xb7
proofItemH = h28 0xb8
preimageCertPol = h28 0xb9
grammarCertPol = grammarH
ownH = h28 0xbf

threadTokenName :: ByteString
threadTokenName = h32 0x77

ownRef, otherRef, proofItemRef :: TxOutRef
ownRef = TxOutRef (TxId (toBuiltin (h32 0x01))) 0
otherRef = TxOutRef (TxId (toBuiltin (h32 0x02))) 0
proofItemRef = TxOutRef (TxId (toBuiltin (h32 0x03))) 0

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

stepDatumD :: ByteString -> Maybe Data -> Data
stepDatumD prover mState = Constr 0 [B prover, maybe (Constr 1 []) (\s -> Constr 0 [s]) mState]

authStateD :: Data -> Data -> Data
authStateD base trans = Constr 0 [I 1, base, trans]

prepItemStateD :: Data -> Data -> Data
prepItemStateD auth src = Constr 0 [I 1, auth, src]

obsItemStateD :: Data -> Data -> Data
obsItemStateD prep obs = Constr 0 [I 1, prep, obs]

verItemStateD :: Data -> Data -> Data
verItemStateD obs prf = Constr 0 [I 1, obs, prf]

winningStateD :: Data
winningStateD = Constr 0 [I 1]

mkOut :: ByteString -> Integer -> [(ByteString, ByteString, Integer)] -> Maybe Data -> Maybe ScriptHash -> TxOut
mkOut sh lov toks mDatum mRefScript =
  TxOut
    { txOutAddress = Address (ScriptCredential (ScriptHash (toBuiltin sh))) Nothing
    , txOutValue =
        if null toks
          then adaValue lov
          else value lov [(CurrencySymbol (toBuiltin p), TokenName (toBuiltin n), q) | (p, n, q) <- toks]
    , txOutDatum = maybe NoOutputDatum (OutputDatum . Datum . dataToBuiltinData) mDatum
    , txOutReferenceScript = mRefScript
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
  [TxInInfo] ->
  Tx
mkSpendTx inDat outSh outDat red inLov outLov feeVal sigs extraIns refs =
  let ownIn = TxInInfo ownRef (mkOut ownH inLov [(threadPolicy, threadTokenName, 1)] inDat Nothing)
      contOut = mkOut outSh outLov [(threadPolicy, threadTokenName, 1)] outDat Nothing
   in emptyTx
        { inputs = ownIn : extraIns
        , referenceInputs = refs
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
siblingIn = TxInInfo otherRef (mkOut ownH 2_000_000 [(threadPolicy, threadTokenName, 1)] Nothing Nothing)

d2Defect :: Expect
d2Defect =
  AikenDefect
    "D2: threads of one name spent together are all satisfied by one continued output (lib/midgard/fraud-proofs/common.ak:979; PORT-STATE, Aiken defects)"

shapeOnlyAction :: Expect
shapeOnlyAction =
  ShapeOnly
    "D1: all used action fields are read and checked; an unread trailing field on the action constructor changes no decision of any script and reaches no output"

-- Canonical-decode transition fixtures ----------------------------------------

ctxCbor :: ByteString
ctxCbor = defaultCtxCbor

ctxHash :: ByteString
ctxHash = hashValidationContext ctxCbor

priorRoot :: ByteString
priorRoot = h32 0xbb

opHighOther :: ByteString
opHighOther = h32 0x99

txMixed :: TxFixture
txMixed = mkTxFixture 0 [(0, f0), (2, f2), (5, f5), (7, f7)] Nothing

txBadEmptyLen :: TxFixture
txBadEmptyLen = mkTxFixture 0 [(5, f5)] (Just [1, 1, 1, 1, 1, 9, 1, 1, 1])

txBadF0Order :: TxFixture
txBadF0Order = mkTxFixture 0 [(0, f0BadOrder)] Nothing

txManyOutputs :: TxFixture
txManyOutputs = mkTxFixture 0 [(2, f2Many)] Nothing

txF5EmptyItem :: TxFixture
txF5EmptyItem = mkTxFixture 0 [(5, f5WithEmpty)] Nothing

mkScanPre :: TxFixture -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> (StateSpec, ByteString)
mkScanPre fx pc fi ii ci cnt enc =
  let w = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor ctxCbor fi ii ci cnt enc
      st =
        StateSpec
          { stTxId = fx.fxTxId
          , stTxComm = fx.fxTxComm
          , stCtxHash = ctxHash
          , stSourceKind = fx.fxSourceKind
          , stPriorRoot = priorRoot
          , stPhase = phaseCanonicalDecode
          , stPc = pc
          , stWorkRoot = hashWorkWitness phaseCanonicalDecode pc w
          , stVerdict = verdictPending
          , stRejHash = noRejectionCodeHash
          }
   in (st, w)

mkScanPost :: TxFixture -> StateSpec -> Integer -> Integer -> Integer -> Integer -> Integer -> StateSpec
mkScanPost fx pre fi ii ci cnt enc =
  let pc' = pre.stPc + 1
      w' = encodeFieldScanW fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor ctxCbor fi ii ci cnt enc
   in pre {stPc = pc', stWorkRoot = hashWorkWitness phaseCanonicalDecode pc' w'}

mkCompactPost :: TxFixture -> StateSpec -> StateSpec
mkCompactPost fx pre =
  let pc' = pre.stPc + 1
      w' = encodeCompactBindingW fx.fxTxId fx.fxTxComm fx.fxCompactCbor fx.fxWitnessSetCbor fx.fxLengthsCbor ctxCbor
   in pre {stPhase = phaseCompactBinding, stPc = pc', stWorkRoot = hashWorkWitness phaseCompactBinding pc' w'}

mkRejectPost :: StateSpec -> Data -> StateSpec
mkRejectPost pre reason =
  let pc' = pre.stPc + 1
      w' = encodeTerminalRejW reason priorRoot
   in pre
        { stPhase = phaseTerminal
        , stPc = pc'
        , stWorkRoot = hashWorkWitness phaseTerminal pc' w'
        , stVerdict = verdictRejected
        , stRejHash = hashRejectionCode reason
        }

-- Prebuilt end-to-end transitions:
-- (A) Empty field 5 -> field 6 (normal)
emptyF5Pair :: (StateSpec, StateSpec, Data)
emptyF5Pair =
  let (pre, w) = mkScanPre txMixed 10 5 0 0 (-1) 0
      post = mkScanPost txMixed pre 6 0 0 (-1) 0
   in (pre, post, transitionD w (stateD post))

-- (B) Empty field 8 -> CompactBinding
emptyF8Pair :: (StateSpec, StateSpec, Data)
emptyF8Pair =
  let (pre, w) = mkScanPre txMixed 20 8 0 0 (-1) 0
      post = mkCompactPost txMixed pre
   in (pre, post, transitionD w (stateD post))

-- (C) Empty field 5 with wrong declared length (9 /= 1) -> Rejected(FieldPreimageLengthMismatch(5))
emptyF5MismatchPair :: (StateSpec, StateSpec, Data)
emptyF5MismatchPair =
  let (pre, w) = mkScanPre txBadEmptyLen 10 5 0 0 (-1) 0
      post = mkRejectPost pre (Constr 0 [I 5])
   in (pre, post, transitionD w (stateD post))

-- (D) Non-empty field 0 item 0 -> item 1 (normal)
itemF0Idx0Pair :: (StateSpec, StateSpec, Data, Data, Data, Data)
itemF0Idx0Pair =
  let (pre, w) = mkScanPre txMixed 0 0 0 0 (-1) 0
      cnt = fCount f0
      hdr = canonicalArgHeaderSize cnt
      len0 = toInteger (maybe 0 id (fieldItemEncodedLen 0 (toInteger (BS.length (head f0.fItems)))))
      enc1 = hdr + len0
      post = mkScanPost txMixed pre 0 1 0 cnt enc1
      trans = transitionD w (stateD post)
      src = sourceD (blake2b256 f0.fBytes) (fTotal f0)
      obs = observationD cnt (toInteger (BS.length (head f0.fItems))) True
      prf = proofD cnt True enc1
   in (pre, post, trans, src, obs, prf)

-- (E) Non-empty field 0 item 2 (last item, exact length) -> field 1
itemF0LastPair :: (StateSpec, StateSpec, Data, Data, Data, Data)
itemF0LastPair =
  let cnt = fCount f0
      hdr = canonicalArgHeaderSize cnt
      lenOne = maybe 0 id (fieldItemEncodedLen 0 (toInteger (BS.length (head f0.fItems))))
      encBefore = hdr + 2 * lenOne
      encAfter = hdr + 3 * lenOne
      (pre, w) = mkScanPre txMixed 2 0 2 0 cnt encBefore
      post = mkScanPost txMixed pre 1 0 0 (-1) 0
      trans = transitionD w (stateD post)
      src = sourceD (blake2b256 f0.fBytes) (fTotal f0)
      obs = observationD cnt (toInteger (BS.length (head f0.fItems))) True
      prf = proofD cnt True encAfter
   in (pre, post, trans, src, obs, prf)

-- (F) Bad ordering on field 0 item 1 -> Rejected(FieldItemWidthIllegal(0, 1))
itemF0BadOrderPair :: (StateSpec, StateSpec, Data, Data, Data, Data)
itemF0BadOrderPair =
  let cnt = fCount f0BadOrder
      hdr = canonicalArgHeaderSize cnt
      len0 = maybe 0 id (fieldItemEncodedLen 0 (toInteger (BS.length (head f0BadOrder.fItems))))
      (pre, w) = mkScanPre txBadF0Order 1 0 1 0 cnt (hdr + len0)
      post = mkRejectPost pre (Constr 1 [I 0, I 1])
      trans = transitionD w (stateD post)
      src = sourceD (blake2b256 f0BadOrder.fBytes) (fTotal f0BadOrder)
      obs = observationD cnt (toInteger (BS.length (f0BadOrder.fItems !! 1))) False
      prf = proofD cnt False 0
   in (pre, post, trans, src, obs, prf)

-- (G) Empty item on field 5 item 1 -> Rejected(FieldItemWidthIllegal(5, 1))
itemF5EmptyPair :: (StateSpec, StateSpec, Data, Data, Data, Data)
itemF5EmptyPair =
  let cnt = fCount f5WithEmpty
      hdr = canonicalArgHeaderSize cnt
      len0 = maybe 0 id (fieldItemEncodedLen 5 (toInteger (BS.length (head f5WithEmpty.fItems))))
      (pre, w) = mkScanPre txF5EmptyItem 11 5 1 0 cnt (hdr + len0)
      post = mkRejectPost pre (Constr 1 [I 5, I 1])
      trans = transitionD w (stateD post)
      src = sourceD (blake2b256 f5WithEmpty.fBytes) (fTotal f5WithEmpty)
      obs = observationD cnt 0 True
      prf = proofD cnt False 0
   in (pre, post, trans, src, obs, prf)

-- (H) Variable field 2 with 40 items (grammar-certificate route at item 33!)
itemF2ManyCertPair :: (StateSpec, StateSpec, Data, Data, Data, Data)
itemF2ManyCertPair =
  let cnt = fCount f2Many
      idx = 33
      itemLen = toInteger (BS.length (f2Many.fItems !! fromInteger idx))
      encBefore = 5000 -- arbitrary previous encLen (not last item, so only encBefore + itemEnc matters)
      itemEnc = maybe 0 id (fieldItemEncodedLen 2 itemLen)
      (pre, w) = mkScanPre txManyOutputs 33 2 idx 0 cnt encBefore
      post = mkScanPost txManyOutputs pre 2 (idx + 1) 0 cnt (encBefore + itemEnc)
      trans = transitionD w (stateD post)
      src = sourceD (blake2b256 f2Many.fBytes) (fTotal f2Many)
      obs = observationD cnt itemLen True
      prf = proofD cnt True (encBefore + itemEnc)
   in (pre, post, trans, src, obs, prf)

-- 1. canonical_decode_v1.main -------------------------------------------------

prepareParams :: [Data]
prepareParams = [List [B emptySemH, B itemSemH], B threadPolicy]

prepareCases :: [Case]
prepareCases =
  let (preE, postE, transE) = emptyF5Pair
      resE = resolutionStateD (stateD preE) opHighOther (hashState postE)
      evE = hashOneStepEvidence transE noAuxD
      outE = preparedStateD resE evE
      redE resIdx = Constr 1 [Constr 0 [I 0, I 0, I resIdx, transE]]
      txOk = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) emptySemH (Just (stepDatumD proverVkh (Just outE))) (redE 0) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txSel1 = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) itemSemH (Just (stepDatumD proverVkh (Just outE))) (redE 1) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txBadResIdx = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) emptySemH (Just (stepDatumD proverVkh (Just outE))) (redE 2) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txNoSig = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) emptySemH (Just (stepDatumD proverVkh (Just outE))) (redE 0) 2_000_000 1_800_000 200_000 [] [] []
      txCancel = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) emptySemH (Just (stepDatumD proverVkh (Just outE))) (Constr 0 []) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txWrongPhase =
        let preBad = preE {stPhase = phaseCompactBinding}
            resBad = resolutionStateD (stateD preBad) opHighOther (hashState postE)
            outBad = preparedStateD resBad evE
         in mkSpendTx (Just (stepDatumD proverVkh (Just resBad))) emptySemH (Just (stepDatumD proverVkh (Just outBad))) (redE 0) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txWrongTarget = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) itemSemH (Just (stepDatumD proverVkh (Just outE))) (redE 0) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) emptySemH (Just (stepDatumD proverVkh (Just outE))) (Constr 1 [Constr 0 [I 0, I 0, I 0, transE, I 99]]) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txD2 = mkSpendTx (Just (stepDatumD proverVkh (Just resE))) emptySemH (Just (stepDatumD proverVkh (Just outE))) (redE 0) 2_000_000 2_000_000 200_000 [proverVkh] [siblingIn] []
   in [ spendCase prepareParams "selects resolver 0 (empty semantic) with ProverOnly sig" Accept txOk
      , spendCase prepareParams "selects resolver 1 (item semantic)" Accept txSel1
      , spendCase prepareParams "resolver index out of bounds refused" Reject txBadResIdx
      , spendCase prepareParams "missing prover signature refused" Reject txNoSig
      , spendCase prepareParams "Cancel redeemer refused" Reject txCancel
      , spendCase prepareParams "wrong pre_state phase (CompactBinding) refused" Reject txWrongPhase
      , spendCase prepareParams "output sent to unselected resolver refused" Reject txWrongTarget
      , spendCase prepareParams "D1: trailing field on PrepareSelected action" shapeOnlyAction txShape
      , spendCase prepareParams "D2: sibling same-name thread spent alongside" d2Defect txD2
      ]

-- 2. canonical_decode_empty_semantic_v1.main ----------------------------------

emptySemParams :: [Data]
emptySemParams = [B awardH, B threadPolicy]

emptySemCases :: [Case]
emptySemCases =
  let run label expect (pre, post, trans) sigs extra =
        let res = resolutionStateD (stateD pre) opHighOther (hashState post)
            prep = preparedStateD res (hashOneStepEvidence trans noAuxD)
            red = Constr 1 [Constr 0 [I 0, I 0, trans]]
            inLov = 2_000_000
            outLov = if null extra then inLov - preprodTesting.maxDisputeMoveFeeLovelace else inLov
            tx = mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red inLov outLov preprodTesting.maxDisputeMoveFeeLovelace sigs extra []
         in spendCase emptySemParams label expect tx
      (pre5, post5, trans5) = emptyF5Pair
      (_, _, transBadW) = emptyF5MismatchPair
      txWrongEvidence =
        let res = resolutionStateD (stateD pre5) opHighOther (hashState post5)
            prep = preparedStateD res (h32 0x44)
            red = Constr 1 [Constr 0 [I 0, I 0, trans5]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 200_000 [] [] []
      txNonEmptyFieldRefused =
        let (pre0, post0, trans0, _, _, _) = itemF0Idx0Pair
         in run "non-empty field 0 refused by empty semantic" Reject (pre0, post0, trans0) [] []
      txShape =
        let res = resolutionStateD (stateD pre5) opHighOther (hashState post5)
            prep = preparedStateD res (hashOneStepEvidence trans5 noAuxD)
            red = Constr 1 [Constr 0 [I 0, I 0, trans5, I 99]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 (2_000_000 - preprodTesting.maxDisputeMoveFeeLovelace) preprodTesting.maxDisputeMoveFeeLovelace [] [] []
   in [ run "empty field 5 -> field 6 (Anyone, no sig)" Accept emptyF5Pair [] []
      , run "empty field 8 -> CompactBinding" Accept emptyF8Pair [] []
      , run "empty field 5 length mismatch -> Rejected" Accept emptyF5MismatchPair [] []
      , txNonEmptyFieldRefused
      , spendCase emptySemParams "mismatched evidence_hash refused" Reject txWrongEvidence
      , run "wrong transition for committed evidence refused" Reject (pre5, post5, transBadW) [] []
      , spendCase emptySemParams "D1: trailing field on VerifyEmpty action" shapeOnlyAction txShape
      , run "D2: sibling same-name thread spent alongside" d2Defect emptyF5Pair [] [siblingIn]
      ]

-- 3. canonical_decode_item_semantic_v1.main -----------------------------------

itemSemParams :: [Data]
itemSemParams = [B sourceBinderH, B threadPolicy]

itemSemCases :: [Case]
itemSemCases =
  let (pre, post, trans, _, _, _) = itemF0Idx0Pair
      res = resolutionStateD (stateD pre) opHighOther (hashState post)
      base = preparedStateD res (hashOneStepEvidence trans noAuxD)
      outAuth = authStateD base trans
      red = Constr 1 [Constr 0 [I 0, I 0, trans]]
      txOk = mkSpendTx (Just (stepDatumD proverVkh (Just base))) sourceBinderH (Just (stepDatumD proverVkh (Just outAuth))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txNoSig = mkSpendTx (Just (stepDatumD proverVkh (Just base))) sourceBinderH (Just (stepDatumD proverVkh (Just outAuth))) red 2_000_000 1_800_000 200_000 [] [] []
      txBadEv =
        let badBase = preparedStateD res (h32 0xee)
         in mkSpendTx (Just (stepDatumD proverVkh (Just badBase))) sourceBinderH (Just (stepDatumD proverVkh (Just (authStateD badBase trans)))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txWrongPhase =
        let preBad = pre {stPhase = phaseCompactBinding}
            resBad = resolutionStateD (stateD preBad) opHighOther (hashState post)
            baseBad = preparedStateD resBad (hashOneStepEvidence trans noAuxD)
         in mkSpendTx (Just (stepDatumD proverVkh (Just baseBad))) sourceBinderH (Just (stepDatumD proverVkh (Just (authStateD baseBad trans)))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape = mkSpendTx (Just (stepDatumD proverVkh (Just base))) sourceBinderH (Just (stepDatumD proverVkh (Just outAuth))) (Constr 1 [Constr 0 [I 0, I 0, trans, I 99]]) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txD2 = mkSpendTx (Just (stepDatumD proverVkh (Just base))) sourceBinderH (Just (stepDatumD proverVkh (Just outAuth))) red 2_000_000 2_000_000 200_000 [proverVkh] [siblingIn] []
   in [ spendCase itemSemParams "authenticates committed transition -> source binder" Accept txOk
      , spendCase itemSemParams "missing prover sig refused" Reject txNoSig
      , spendCase itemSemParams "evidence_hash mismatch refused" Reject txBadEv
      , spendCase itemSemParams "non-CanonicalDecode base refused" Reject txWrongPhase
      , spendCase itemSemParams "D1: trailing field on Authenticate action" shapeOnlyAction txShape
      , spendCase itemSemParams "D2: sibling same-name thread spent alongside" d2Defect txD2
      ]

-- 4. canonical_decode_item_source_v1.main -------------------------------------

itemSourceParams :: [Data]
itemSourceParams = [B observerH, B threadPolicy]

itemSourceCases :: [Case]
itemSourceCases =
  let (pre, post, trans, src, _, _) = itemF0Idx0Pair
      res = resolutionStateD (stateD pre) opHighOther (hashState post)
      base = preparedStateD res (hashOneStepEvidence trans noAuxD)
      auth = authStateD base trans
      prep = prepItemStateD auth src
      red = Constr 1 [Constr 0 [I 0, I 0]]
      txOk = mkSpendTx (Just (stepDatumD proverVkh (Just auth))) observerH (Just (stepDatumD proverVkh (Just prep))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txBadVer =
        let badAuth = Constr 0 [I 2, base, trans]
         in mkSpendTx (Just (stepDatumD proverVkh (Just badAuth))) observerH (Just (stepDatumD proverVkh (Just (prepItemStateD badAuth src)))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txWrongOut = mkSpendTx (Just (stepDatumD proverVkh (Just auth))) observerH (Just (stepDatumD proverVkh (Just (prepItemStateD auth (sourceD (h32 0x00) 1))))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape = mkSpendTx (Just (stepDatumD proverVkh (Just auth))) observerH (Just (stepDatumD proverVkh (Just prep))) (Constr 1 [Constr 0 [I 0, I 0, I 99]]) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txD2 = mkSpendTx (Just (stepDatumD proverVkh (Just auth))) observerH (Just (stepDatumD proverVkh (Just prep))) red 2_000_000 2_000_000 200_000 [proverVkh] [siblingIn] []
   in [ spendCase itemSourceParams "binds source commitment & length -> observer" Accept txOk
      , spendCase itemSourceParams "wrong staging version 2 refused" Reject txBadVer
      , spendCase itemSourceParams "tampered source output refused" Reject txWrongOut
      , spendCase itemSourceParams "D1: trailing field on BindSource action" shapeOnlyAction txShape
      , spendCase itemSourceParams "D2: sibling same-name thread spent alongside" d2Defect txD2
      ]

-- 5. canonical_decode_item_observe_v1.main ------------------------------------

itemObserveParams :: [Data]
itemObserveParams = [B proofVerH, B threadPolicy, B proofItemH, B preimageCertPol, B grammarCertPol]

proofItemRefIn :: ByteString -> ByteString -> ByteString -> ByteString -> Integer -> Maybe ScriptHash -> TxInInfo
proofItemRefIn sh txId txComm preimg ver mRefScript =
  TxInInfo
    proofItemRef
    (mkOut sh 2_000_000 [] (Just (Constr 0 [I ver, B txId, B txComm, B preimg])) mRefScript)

itemObserveCases :: [Case]
itemObserveCases =
  let (pre0, post0, trans0, src0, obs0, _) = itemF0Idx0Pair
      res0 = resolutionStateD (stateD pre0) opHighOther (hashState post0)
      prep0 = prepItemStateD (authStateD (preparedStateD res0 (hashOneStepEvidence trans0 noAuxD)) trans0) src0
      outObs0 = obsItemStateD prep0 obs0
      obsInlineRed = Constr 1 [Constr 0 [I 0, I 0, inlineC f0.fBytes, walkRouteD]]
      obsRefRed = Constr 1 [Constr 1 [I 0, I 0, I 0, walkRouteD]]
      txInline = mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsInlineRed 2_000_000 1_800_000 200_000 [proverVkh] [] []
      refGood = proofItemRefIn proofItemH txMixed.fxTxId txMixed.fxTxComm f0.fBytes 1 Nothing
      txRef = mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsRefRed 2_000_000 1_800_000 200_000 [proverVkh] [] [refGood]
      -- ObserveReference negative guards
      txRefWrongHash =
        let refBad = proofItemRefIn otherVkh txMixed.fxTxId txMixed.fxTxComm f0.fBytes 1 Nothing
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsRefRed 2_000_000 1_800_000 200_000 [proverVkh] [] [refBad]
      txRefWrongVer =
        let refBad = proofItemRefIn proofItemH txMixed.fxTxId txMixed.fxTxComm f0.fBytes 2 Nothing
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsRefRed 2_000_000 1_800_000 200_000 [proverVkh] [] [refBad]
      txRefWrongTxId =
        let refBad = proofItemRefIn proofItemH (h32 0xee) txMixed.fxTxComm f0.fBytes 1 Nothing
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsRefRed 2_000_000 1_800_000 200_000 [proverVkh] [] [refBad]
      txRefWithScript =
        let refBad = proofItemRefIn proofItemH txMixed.fxTxId txMixed.fxTxComm f0.fBytes 1 (Just (ScriptHash (toBuiltin proofItemH)))
         in mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsRefRed 2_000_000 1_800_000 200_000 [proverVkh] [] [refBad]
      -- Grammar-certificate route on 40-item field 2 (item 33)
      (preM, postM, transM, srcM, obsM, _) = itemF2ManyCertPair
      resM = resolutionStateD (stateD preM) opHighOther (hashState postM)
      prepM = prepItemStateD (authStateD (preparedStateD resM (hashOneStepEvidence transM noAuxD)) transM) srcM
      outObsM = obsItemStateD prepM obsM
      certIn = grammarCertIn grammarCertPol 1 (grammarCompleteD txManyOutputs.fxTxId 2 f2Many)
      certRed = Constr 1 [Constr 0 [I 0, I 0, inlineC f2Many.fBytes, certRouteD 0]]
      txCert = mkSpendTx (Just (stepDatumD proverVkh (Just prepM))) proofVerH (Just (stepDatumD proverVkh (Just outObsM))) certRed 2_000_000 1_800_000 200_000 [proverVkh] [] [certIn]
      -- Bad-order field 0 item 1 observed as order_ok = False
      (preB, postB, transB, srcB, obsB, _) = itemF0BadOrderPair
      resB = resolutionStateD (stateD preB) opHighOther (hashState postB)
      prepB = prepItemStateD (authStateD (preparedStateD resB (hashOneStepEvidence transB noAuxD)) transB) srcB
      outObsB = obsItemStateD prepB obsB
      obsBadRed = Constr 1 [Constr 0 [I 0, I 0, inlineC f0BadOrder.fBytes, walkRouteD]]
      txBadOrd = mkSpendTx (Just (stepDatumD proverVkh (Just prepB))) proofVerH (Just (stepDatumD proverVkh (Just outObsB))) obsBadRed 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txCancel = mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) (Constr 0 []) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShapeInline = mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) (Constr 1 [Constr 0 [I 0, I 0, inlineC f0.fBytes, walkRouteD, I 99]]) 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShapeRef = mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) (Constr 1 [Constr 1 [I 0, I 0, I 0, walkRouteD, I 99]]) 2_000_000 1_800_000 200_000 [proverVkh] [] [refGood]
      txD2 = mkSpendTx (Just (stepDatumD proverVkh (Just prep0))) proofVerH (Just (stepDatumD proverVkh (Just outObs0))) obsInlineRed 2_000_000 2_000_000 200_000 [proverVkh] [siblingIn] []
   in [ spendCase itemObserveParams "Observe inline walk route (field 0 item 0)" Accept txInline
      , spendCase itemObserveParams "ObserveReference via proof_item UTxO (field 0 item 0)" Accept txRef
      , spendCase itemObserveParams "Observe grammar-certificate route (40-item field 2 item 33)" Accept txCert
      , spendCase itemObserveParams "Observe bad-order field 0 item 1 records order_ok=False" Accept txBadOrd
      , spendCase itemObserveParams "ObserveReference wrong proof_item script hash refused" Reject txRefWrongHash
      , spendCase itemObserveParams "ObserveReference wrong datum version 2 refused" Reject txRefWrongVer
      , spendCase itemObserveParams "ObserveReference wrong transaction_id refused" Reject txRefWrongTxId
      , spendCase itemObserveParams "ObserveReference with reference_script refused" Reject txRefWithScript
      , spendCase itemObserveParams "Cancel redeemer returns False" Reject txCancel
      , spendCase itemObserveParams "D1: trailing field on Observe action" shapeOnlyAction txShapeInline
      , spendCase itemObserveParams "D1: trailing field on ObserveReference action" shapeOnlyAction txShapeRef
      , spendCase itemObserveParams "D2: sibling same-name thread spent alongside" d2Defect txD2
      ]

-- 6. canonical_decode_item_proof_v1.main --------------------------------------

itemProofParams :: [Data]
itemProofParams = [B succVerH, B threadPolicy]

itemProofCases :: [Case]
itemProofCases =
  let run label expect (pre, post, trans, src, obs, prf) extra =
        let res = resolutionStateD (stateD pre) opHighOther (hashState post)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans noAuxD)) trans) src
            inObs = obsItemStateD prep obs
            outVer = verItemStateD inObs prf
            red = Constr 1 [Constr 0 [I 0, I 0]]
            outLov = if null extra then 1_800_000 else 2_000_000
            tx = mkSpendTx (Just (stepDatumD proverVkh (Just inObs))) succVerH (Just (stepDatumD proverVkh (Just outVer))) red 2_000_000 outLov 200_000 [proverVkh] extra []
         in spendCase itemProofParams label expect tx
      (pre0, post0, trans0, src0, obs0, prf0) = itemF0Idx0Pair
      txBadOut =
        let res = resolutionStateD (stateD pre0) opHighOther (hashState post0)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans0 noAuxD)) trans0) src0
            inObs = obsItemStateD prep obs0
            red = Constr 1 [Constr 0 [I 0, I 0]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just inObs))) succVerH (Just (stepDatumD proverVkh (Just (verItemStateD inObs (proofD 99 True 0))))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txBadWf =
        let res = resolutionStateD (stateD pre0) opHighOther (hashState post0)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans0 noAuxD)) trans0) src0
            inObs = Constr 0 [I 2, prep, obs0]
            red = Constr 1 [Constr 0 [I 0, I 0]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just inObs))) succVerH (Just (stepDatumD proverVkh (Just (verItemStateD inObs prf0)))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
      txShape =
        let res = resolutionStateD (stateD pre0) opHighOther (hashState post0)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans0 noAuxD)) trans0) src0
            inObs = obsItemStateD prep obs0
            outVer = verItemStateD inObs prf0
            red = Constr 1 [Constr 0 [I 0, I 0, I 99]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just inObs))) succVerH (Just (stepDatumD proverVkh (Just outVer))) red 2_000_000 1_800_000 200_000 [proverVkh] [] []
   in [ run "valid item 0 proof -> successor verifier" Accept itemF0Idx0Pair []
      , run "bad-order item -> encoding_valid=False proof" Accept itemF0BadOrderPair []
      , run "empty mint item (field 5) -> encoding_valid=False proof" Accept itemF5EmptyPair []
      , spendCase itemProofParams "wrong output proof refused" Reject txBadOut
      , spendCase itemProofParams "wrong observed staging version 2 refused" Reject txBadWf
      , spendCase itemProofParams "D1: trailing field on VerifyProof action" shapeOnlyAction txShape
      , run "D2: sibling same-name thread spent alongside" d2Defect itemF0Idx0Pair [siblingIn]
      ]

-- 7. canonical_decode_item_settlement_v1.main ---------------------------------

itemSettleParams :: [Data]
itemSettleParams = [B awardH, B threadPolicy]

itemSettleCases :: [Case]
itemSettleCases =
  let run label expect (pre, post, trans, src, obs, prf) sigs extra =
        let res = resolutionStateD (stateD pre) opHighOther (hashState post)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans noAuxD)) trans) src
            inVer = verItemStateD (obsItemStateD prep obs) prf
            red = Constr 1 [Constr 0 [I 0, I 0]]
            outLov = if null extra then 1_800_000 else 2_000_000
            tx = mkSpendTx (Just (stepDatumD proverVkh (Just inVer))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 outLov 200_000 sigs extra []
         in spendCase itemSettleParams label expect tx
      (pre0, post0, trans0, src0, obs0, prf0) = itemF0Idx0Pair
      txWrongTarget =
        let res = resolutionStateD (stateD pre0) opHighOther (hashState post0)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans0 noAuxD)) trans0) src0
            inVer = verItemStateD (obsItemStateD prep obs0) prf0
            red = Constr 1 [Constr 0 [I 0, I 0]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just inVer))) succVerH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 200_000 [] [] []
      txBadSucc =
        let (_, _, _, src, obs, prf) = itemF0Idx0Pair
            badPost = post0 {stWorkRoot = h32 0xee}
            badTrans = transitionD (encodeFieldScanW txMixed.fxCompactCbor txMixed.fxWitnessSetCbor txMixed.fxLengthsCbor ctxCbor 0 0 0 (-1) 0) (stateD badPost)
         in run "mismatched successor work root refused" Reject (pre0, badPost, badTrans, src, obs, prf) [] []
      txShape =
        let res = resolutionStateD (stateD pre0) opHighOther (hashState post0)
            prep = prepItemStateD (authStateD (preparedStateD res (hashOneStepEvidence trans0 noAuxD)) trans0) src0
            inVer = verItemStateD (obsItemStateD prep obs0) prf0
            red = Constr 1 [Constr 0 [I 0, I 0, I 99]]
         in mkSpendTx (Just (stepDatumD proverVkh (Just inVer))) awardH (Just (stepDatumD proverVkh (Just winningStateD))) red 2_000_000 1_800_000 200_000 [] [] []
   in [ run "item 0 -> item 1 settles to award (Anyone, no sig)" Accept itemF0Idx0Pair [] []
      , run "last item of field 0 -> field 1 settles to award" Accept itemF0LastPair [] []
      , run "bad-order item -> Rejected(FieldItemWidthIllegal) settles" Accept itemF0BadOrderPair [] []
      , run "empty mint item -> Rejected(FieldItemWidthIllegal) settles" Accept itemF5EmptyPair [] []
      , txBadSucc
      , spendCase itemSettleParams "output sent to non-award script refused" Reject txWrongTarget
      , spendCase itemSettleParams "D1: trailing field on Settle action" shapeOnlyAction txShape
      , run "D2: sibling same-name thread spent alongside" d2Defect itemF0Idx0Pair [] [siblingIn]
      ]

-- Test tree -------------------------------------------------------------------

tests :: Ledger -> TestTree
tests ledger =
  testGroup
    "validation_trace canonical_decode (P087)"
    [ diff "fraud_proofs/validation_trace/canonical_decode_v1.main" prepareCases (elseCases prepareParams)
    , diff "fraud_proofs/validation_trace/canonical_decode_empty_semantic_v1.main" emptySemCases (elseCases emptySemParams)
    , diff "fraud_proofs/validation_trace/canonical_decode_item_semantic_v1.main" itemSemCases (elseCases itemSemParams)
    , diff "fraud_proofs/validation_trace/canonical_decode_item_source_v1.main" itemSourceCases (elseCases itemSourceParams)
    , diff "fraud_proofs/validation_trace/canonical_decode_item_observe_v1.main" itemObserveCases (elseCases itemObserveParams)
    , diff "fraud_proofs/validation_trace/canonical_decode_item_proof_v1.main" itemProofCases (elseCases itemProofParams)
    , diff "fraud_proofs/validation_trace/canonical_decode_item_settlement_v1.main" itemSettleCases (elseCases itemSettleParams)
    ]
  where
    diff title spCases elCases =
      testGroup
        (show title)
        [ differentialPort ledger (title <> ".spend") spCases
        , differentialPort ledger (title <> ".else") elCases
        ]
